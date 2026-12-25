;;;; test/metadata.lisp --- M-x show-file-metadata: what a file is and says of itself, read by Tuatara alone.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test metadata
  :description "M-x show-file-metadata shows what the system knows of a file (kind by contents, size,
permissions, owner, its four times, SHA-256, extended attributes) and what it says of itself, read
by Tuatara alone. These are a photograph's EXIF and GPS position and thumbnail in JPEG, PNG, WebP,
TIFF and HEIF; PNG text; XMP and its edit history; a PDF's information, saves and what could act in
it, from an object stream too; MP3 and FLAC tags; an MP4's times and place; an Office file's
account of itself. Files made to mislead or loop are read as far as they make sense, never hanging;
the file's access time is left alone.")

;;; Test files, built here

(defun octets-of (&rest parts)
  "PARTS joined as octets: strings as Latin-1, integers as one octet each, vectors as they are."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (part parts (coerce out '(simple-array (unsigned-byte 8) (*))))
      (etypecase part
        (string (loop for c across part do (vector-push-extend (char-code c) out)))
        (integer (vector-push-extend part out))
        (vector (loop for o across part do (vector-push-extend o out)))))))

(defun le-octets (n count)
  "N as COUNT octets, least significant first."
  (tuatara.text:octets-put-integer (make-array count :element-type '(unsigned-byte 8)) n count :at 0))
(defun be-octets (n count)
  "N as COUNT octets, most significant first."
  (tuatara.text:octets-put-integer (make-array count :element-type '(unsigned-byte 8)) n count :at 0 :big-endian t))

(defun tiff-test-octets (image exif gps thumbnail)
  "A little-endian TIFF structure (EXIF) of the IMAGE, EXIF, GPS and THUMBNAIL
parts, each a list of (TAG TYPE VALUE): VALUE a string (ASCII), a list of
integers (SHORT, LONG) or of fractions (N . D) (RATIONAL), or octets."
  (let* ((image (append image (and exif '((#x8769 4 (:exif)))) (and gps '((#x8825 4 (:gps))))))
         (parts (remove nil
                        (list (cons :image image)
                              (and exif (cons :exif exif))
                              (and gps (cons :gps gps))
                              (and thumbnail (cons :thumbnail thumbnail)))))
         (places (let ((at 8))
                   (loop for (name . entries) in parts collect (cons name at) do (incf at
                                                                                       (+ 2 (* 12
                                                                                               (length entries)) 4)))))
         (data-at (+ 8 (loop for (nil . entries) in parts sum (+ 2 (* 12 (length entries)) 4))))
         (head (octets-of "II" 42 0 (le-octets 8 4)))
         (ifds (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (data (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((value-octets (type value)
             (case type
               (2 (octets-of value 0))
               (3 (apply #'octets-of (mapcar (lambda (v) (le-octets v 2)) value)))
               (4
                (apply #'octets-of
                       (mapcar (lambda (v) (le-octets (if (keywordp v) (cdr (assoc v places)) v) 4)) value)))
               (5
                (apply #'octets-of (mapcar (lambda (r) (octets-of (le-octets (car r) 4) (le-octets (cdr r) 4))) value)))
               (t (coerce value '(vector (unsigned-byte 8)))))))
      (loop for (name . entries) in parts
            do (loop for o across (le-octets (length entries) 2) do (vector-push-extend o ifds))
               (dolist (entry entries)
                 (destructuring-bind (tag type value) entry
                   (let* ((octets (value-octets type value))
                          (number (case type
                                    (2 (length octets))
                                    (3 (/ (length octets) 2))
                                    (4 (/ (length octets) 4))
                                    (5 (/ (length octets) 8))
                                    (t (length octets)))))
                     (loop for o across (octets-of (le-octets tag 2)
                                                   (le-octets type 2)
                                                   (le-octets number 4)) do (vector-push-extend o ifds))
                     (if (<= (length octets) 4)
                         (loop for i below 4 do (vector-push-extend (if (< i (length octets)) (aref octets i) 0) ifds))
                         (progn
                           (loop for o across (le-octets (+ data-at (length data)) 4) do (vector-push-extend o ifds))
                           (loop for o across octets do (vector-push-extend o data)))))))
               ;; the picture's own part leads to its thumbnail's
               (loop for o across (le-octets (if (and (eq name :image)
                                                      (assoc :thumbnail places)) (cdr (assoc :thumbnail places)) 0) 4)
                     do (vector-push-extend o ifds))))
    (octets-of head ifds data)))

(defparameter *exif-test-tiff*
  (tiff-test-octets '((#x010F 2 "Kea Cameras")
                      (#x0110 2 "K1")
                      (#x0131 2 "Darkroom 4.2")
                      (#x0132 2 "2026:03:02 10:00:00")
                      (#x9C9C 1 #(72 0 105 0 0 0)))
                    '((#x9003 2 "2026:03:01 09:30:00") (#x829A 5 ((1 . 125))) (#x829D 5 ((28 . 10))) (#x8827 3 (200))
                      (#x9286 7 #(65 83 67 73 73 0 0 0 79 110 32 116 104 101 32 114 105 100 103 101))
                      (#x927C 7 #(1 2 3 4 5 6 7 8 9)))
                    '((1 2 "S")
                      (2 5 ((41 . 1) (17 . 1) (12 . 1)))
                      (3 2 "E")
                      (4 5 ((174 . 1) (46 . 1) (30 . 1)))
                      (5 1 #(0))
                      (6 5 ((123 . 10))))
                    '((#x0201 4 (0)) (#x0202 4 (4321))))
  "The EXIF of a photograph made for the tests: its camera, times, settings, a GPS position in Wellington, a thumbnail.")

(defparameter *xmp-test-packet*
  "<?xpacket begin='' id='W5M0MpCehiHzreSzNTczkc9d'?><x:xmpmeta xmlns:x='adobe:ns:meta/'><rdf:RDF xmlns:rdf='http://www.w3.org/1999/02/22-rdf-syntax-ns#'><rdf:Description rdf:about='' xmlns:xmp='http://ns.adobe.com/xap/1.0/' xmlns:dc='http://purl.org/dc/elements/1.1/' xmlns:xmpMM='http://ns.adobe.com/xap/1.0/mm/' xmlns:stEvt='http://ns.adobe.com/xap/1.0/sType/ResourceEvent#' xmp:CreatorTool='Kea Hamilton 3'><dc:creator><rdf:Seq><rdf:li>Ana Timaru</rdf:li></rdf:Seq></dc:creator><xmpMM:History><rdf:Seq><rdf:li stEvt:action='saved' stEvt:when='2026-03-02T10:00:00' stEvt:softwareAgent='Kea Hamilton 3'/></rdf:Seq></xmpMM:History></rdf:Description></rdf:RDF></x:xmpmeta><?xpacket end='w'?>"
  "An XMP packet made for the tests: the program that made the file, who, and an edit.")

(defun jpeg-test-octets ()
  "A JPEG made for the tests: its EXIF, an XMP packet, a comment."
  (let ((exif (octets-of "Exif" 0 0 *exif-test-tiff*))
        (xmp (octets-of "http://ns.adobe.com/xap/1.0/" 0 *xmp-test-packet*))
        (comment (octets-of "Shot from the ridge")))
    (octets-of #xFF #xD8
               #xFF #xE1 (be-octets (+ 2 (length exif)) 2) exif
               #xFF #xE1 (be-octets (+ 2 (length xmp)) 2) xmp
               #xFF #xFE (be-octets (+ 2 (length comment)) 2) comment
               #xFF #xDA 0 2 #xFF #xD9)))

(defun png-chunk (type data)
  "A PNG chunk of TYPE holding DATA, with its check."
  (let ((checked (octets-of type data)))
    (octets-of (be-octets (length data) 4) checked (be-octets (tuatara.io:crc32 checked 0 (length checked)) 4))))

(defun box (type &rest contents)
  "An MP4 box of TYPE holding CONTENTS."
  (let ((data (apply #'octets-of contents)))
    (octets-of (be-octets (+ 8 (length data)) 4) type data)))

(defun write-test-octets-file (path octets)
  "Write OCTETS to PATH; return PATH as a string."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  (namestring path))

(defun metadata-of (path)
  "The note M-x show-file-metadata makes of the file at PATH."
  (tuatara.defaults::install-metadata)
  (tuatara.defaults::file-metadata-note path))

;;; Pictures

(define-test (metadata tiff-next-directory-past-the-entries-read)
  ;; entries read up to a most, the next directory is still the one after all of them, not four octets inside
  ;; an entry
  (let ((octets (tiff-test-octets '((256 3 (640)) (257 3 (480)) (258 3 (8))) nil nil '((259 3 (1))))))
    (is = 2 (length (tuatara.io:tiff-entries octets :most 2)))
    (is = (nth-value 2 (tuatara.io:tiff-entries octets)) (nth-value 2 (tuatara.io:tiff-entries octets :most 2)))
    (is = (+ 8 2 (* 3 12) 4) (nth-value 2 (tuatara.io:tiff-entries octets :most 2)))))

(define-test (metadata boxes-read-in-linear-time)
  ;; the boxes of an MP4 or HEIF file are listed in time that grows with how many there are, not its square:
  ;; ten thousand of them, the most listed, twenty times over in a fraction of a second
  (let ((octets (make-array (* 8 10000) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i 10000) (setf (aref octets (+ 3 (* 8 i))) 8 (aref octets (+ 4 (* 8 i))) 102))
    (is = 10000 (length (tuatara.io:box-children octets 0 (length octets))))
    (let ((seconds (loop repeat 3
                         minimize (let ((start (thread-cpu-time)))
                                    (dotimes (k 20) (tuatara.io:box-children octets 0 (length octets)))
                                    (/ (- (thread-cpu-time) start) internal-time-units-per-second)))))
      (true (< seconds 1/4) "~,3f seconds" seconds))))

(define-test (metadata photograph-read)
  (with-test-directory (dir)
    (let* ((path (write-test-octets-file (merge-pathnames "kea.jpg" dir) (jpeg-test-octets)))
           (note (metadata-of path)))
      (note-has note "#+title: Metadata of kea.jpg")
      (note-has note "- Kind :: JPEG image")
      (note-has note "- MIME type :: image/jpeg")
      (note-has note "- Permissions :: -rw-")
      (note-has note "- SHA-256 :: ")
      (note-has note "* EXIF (in its APP1 segment)")
      (note-has note "- Position :: -41.286667, 174.775000 (12.3 m above sea level)")
      (note-has note "- Thumbnail :: 4,321 octets, a picture of its own kept inside it")
      (note-has note "- Make :: Kea Cameras")
      (note-has note "- Model :: K1")
      (note-has note "- Software :: Darkroom 4.2")
      (note-has note "- DateTime :: 2026:03:02 10:00:00")
      (note-has note "- DateTimeOriginal :: 2026:03:01 09:30:00")
      (note-has note "- ExposureTime :: 1/125")
      (note-has note "- FNumber :: 2.8")
      (note-has note "- ISOSpeedRatings :: 200")
      (note-has note "- UserComment :: On the ridge")
      (note-has note "- XPComment :: Hi")
      (note-has note "- MakerNote :: 9 octets of the maker's own notes (not read)")
      (note-has note "- GPSLatitudeRef :: S")
      (note-has note "- Comment :: Shot from the ridge")
      (note-has note "* XMP")
      (note-has note "- xmp:CreatorTool :: Kea Hamilton 3")
      (note-has note "- dc:creator :: Ana Timaru")
      (note-has note "- xmpMM:History :: stEvt:action saved, stEvt:when 2026-03-02T10:00:00, stEvt:softwareAgent Kea Hamilton 3"))))

(define-test (metadata read-from-octets-alone)
  ;; what a package reads from a picture it holds, with no file to open: the same sections the note gives
  (let ((note (format nil "~{~a~}" (tuatara:octets-metadata (jpeg-test-octets) :jpeg))))
    (note-has note "- Software :: Darkroom 4.2")
    (note-has note "- Comment :: Shot from the ridge")
    (note-has note "- xmp:CreatorTool :: Kea Hamilton 3"))
  (let ((note (format nil "~{~a~}" (tuatara:octets-metadata
                                    (octets-of #x89 "PNG" 13 10 26 10
                                               (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                                               (png-chunk "tEXt" (octets-of "Software" 0 "GIMP 2.10.38"))
                                               (png-chunk "tIME" (octets-of (be-octets 2026 2) 3 2 10 0 0))
                                               (png-chunk "IEND" #()))
                                    :png))))
    (note-has note "- Software :: GIMP 2.10.38")
    (note-has note "- Last changed (tIME) :: 2026-03-02 10:00:00 UTC"))
  (note-has (format nil "~{~a~}" (tuatara:octets-metadata *exif-test-tiff* :tiff)) "- Make :: Kea Cameras")
  ;; the segments of a JPEG before its picture data, each marker with where its data lies
  (let ((markers '()))
    (tuatara:jpeg-segments (jpeg-test-octets) (lambda (marker start end) (push (list marker start end) markers) nil))
    (true (find #xE1 markers :key #'first))
    (true (find #xFE markers :key #'first))))

(define-test (metadata large-texts-read-in-part)
  ;; a text of megabytes is cut before it is made a string; an XMP packet past the most read is named, not
  ;; parsed; a chunk claiming more than the file holds is left
  (let* ((png (octets-of #x89 "PNG" 13 10 26 10
                         (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                         (png-chunk "tEXt" (octets-of "Comment" 0 (make-array (* 4 1024 1024) :initial-element 65)))
                         (png-chunk "IEND" #())))
         (before (bytes-consed))
         (note (format nil "~{~a~}" (tuatara:octets-metadata png :png))))
    (true (< (- (bytes-consed) before) (* 4 1024 1024)) "~:d octets made"
          (- (bytes-consed) before))
    (note-has note "- Comment :: AAAA"))
  (let* ((xmp (octets-of #xFF #xD8 "<x:xmpmeta xmlns:x=\"adobe:ns:meta/\">"
                         (make-array (* 5 1024 1024) :initial-element 32) "</x:xmpmeta>"))
         (before (bytes-consed))
         (note (format nil "~{~a~}" (tuatara:octets-metadata xmp :jpeg))))
    (true (< (- (bytes-consed) before) (* 4 1024 1024)) "~:d octets made"
          (- (bytes-consed) before))
    (note-has note "- Not read :: ")
    (note-has note "(*metadata-xmp-most*)"))
  (let ((png (octets-of #x89 "PNG" 13 10 26 10
                        (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                        (be-octets 400000000 4) "tEXt" "Comment" 0 "short")))
    (true (listp (tuatara:octets-metadata png :png)))))

(define-test (metadata many-texts-read-within-bounds)
  ;; thousands of PNG texts of 4 KB each: the first *metadata-most-fields* read, each cut as it is read, the
  ;; rest counted
  (let* ((text (png-chunk "tEXt" (octets-of "Comment" 0 (make-array 4096 :initial-element #xE9))))
         (png (apply #'octets-of #x89 "PNG" 13 10 26 10
                     (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                     (append (loop repeat 3000 collect text) (list (png-chunk "IEND" #())))))
         (before (bytes-consed))
         (note (format nil "~{~a~}" (tuatara:octets-metadata png :png)))
         (made (- (bytes-consed) before)))
    ;; each is read in every encoding it may be in
    (true (< made (* 128 1024 1024)) "~:d octets made" made)
    (true (< (length note) (* 1200 1024)) "a note of ~:d characters" (length note))
    (note-has note "- Not read :: 1,000 texts more")))

(define-test (metadata labels-end-at-their-colons)
  ;; a PNG text whose keyword holds :: cannot make its line read as another field
  (note-has (format nil "~{~a~}" (tuatara:octets-metadata
                                  (octets-of #x89 "PNG" 13 10 26 10
                                             (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                                             (png-chunk "tEXt" (octets-of "DateTime :: 2020:01:01 00:00:00" 0 "x"))
                                             (png-chunk "IEND" #()))
                                  :png))
            "- DateTime : 2020:01:01 00:00:00 :: x"))

(define-test (metadata other-pictures)
  (with-test-directory (dir)
    ;; PNG: its EXIF, its text (plain, packed, international) and when it says it was changed
    (let* ((png (write-test-octets-file
                 (merge-pathnames "kea.png" dir)
                 (octets-of #x89 "PNG" 13 10 26 10
                            (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                            (png-chunk "tEXt" (octets-of "Author" 0 "Ana Timaru"))
                            (png-chunk "iTXt" (octets-of "Description" 0 0 0 "en" 0 0 "Kea on a rock"))
                            (png-chunk "tIME" (octets-of (be-octets 2026 2) 3 2 10 0 0))
                            (png-chunk "eXIf" *exif-test-tiff*)
                            (png-chunk "IEND" #()))))
           (note (metadata-of png)))
      (note-has note "* EXIF (in its eXIf chunk)")
      (note-has note "- Make :: Kea Cameras")
      (note-has note "- Author :: Ana Timaru")
      (note-has note "- Description :: Kea on a rock")
      (note-has note "- Last changed (tIME) :: 2026-03-02 10:00:00 UTC"))
    ;; a time no calendar has is said to be none, its numbers as written
    (let ((png (write-test-octets-file
                (merge-pathnames "bad-time.png" dir)
                (octets-of #x89 "PNG" 13 10 26 10
                           (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                           (png-chunk "tIME" (octets-of (be-octets 2026 2) 13 40 25 0 0))
                           (png-chunk "IEND" #())))))
      (note-has (metadata-of png) "- Last changed (tIME) :: no such time: year 2026, month 13, day 40, 25:0:0"))
    ;; WebP and TIFF
    (let ((webp (write-test-octets-file (merge-pathnames "kea.webp" dir)
                                        (let ((exif (octets-of "Exif" 0 0 *exif-test-tiff*)))
                                          (octets-of "RIFF"
                                                     (le-octets (+ 4 8 (length exif) (mod (length exif) 2)) 4)
                                                     "WEBP"
                                                     "EXIF" (le-octets (length exif) 4) exif (if (oddp (length exif))
                                                                                                 (octets-of 0)
                                                                                               #())))))
          (tiff (write-test-octets-file (merge-pathnames "kea.tif" dir) *exif-test-tiff*)))
      (note-has (metadata-of webp) "- Model :: K1")
      (note-has (metadata-of tiff) "* EXIF (its own tags)")
      (note-has (metadata-of tiff) "- Position :: -41.286667, 174.775000"))
    ;; HEIF, as a phone keeps its photographs: the EXIF in an item the boxes point to
    (let* ((exif-data (octets-of (be-octets 0 4) *exif-test-tiff*))
           (ftyp (box "ftyp" "heic" (be-octets 0 4) "mif1heic"))
           (infe (box "infe" 2 0 0 0 (be-octets 2 2) (be-octets 0 2) "Exif"))
           (iinf (box "iinf" 0 0 0 0 (be-octets 1 2) infe))
           (hdlr (box "hdlr" 0 0 0 0 (be-octets 0 4) "pict" (be-octets 0 12) 0))
           (iloc-size (+ 8 4 2 2 (+ 2 2 2 4 4)))
           (meta-size (+ 8 4 (length hdlr) (length iinf) iloc-size))
           (data-at (+ (length ftyp) meta-size))
           (iloc (box "iloc" 0 0 0 0 #x44 #x00 (be-octets 1 2)
                      (be-octets 2 2)
                      (be-octets 0 2)
                      (be-octets 1 2)
                      (be-octets data-at 4)
                      (be-octets (length exif-data) 4)))
           (meta (box "meta" 0 0 0 0 hdlr iinf iloc))
           (heic (write-test-octets-file (merge-pathnames "kea.heic" dir) (octets-of ftyp meta exif-data))))
      (is = meta-size (length meta))
      (let ((note (metadata-of heic)))
        (note-has note "* EXIF (in its Exif item)")
        (note-has note "- Position :: -41.286667, 174.775000")))))

;;; PDF

(defun png-test-octets (&rest chunks)
  "A PNG of one dot with CHUNKS, each (TYPE . DATA), before its picture."
  (octets-of #x89 "PNG" 13 10 26 10 (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
             (apply #'octets-of (loop for (type . data) in chunks collect (png-chunk type data)))
             (png-chunk "IEND" #())))

(defun bmp-test-octets (&optional (between #()))
  "A BMP of 9 by 4 dots in two colours, BETWEEN standing after its colours and before its pixels."
  (octets-of "BM" (le-octets (+ 78 (length between)) 4) (be-octets 0 4) (le-octets (+ 62 (length between)) 4)
             (le-octets 40 4) (le-octets 9 4) (le-octets 4 4) (le-octets 1 2) (le-octets 1 2) (be-octets 0 24)
             0 0 0 0 255 255 255 0 between (make-array 16 :initial-element 85)))

(defun bmp-with-header (size depth between &key (compression 0) (colours 0) (rest #()))
  "A BMP of one dot of DEPTH bits, packed as COMPRESSION says and with COLOURS said, its header of SIZE octets
ending in REST, what a longer one has past the first 40, and BETWEEN standing after its header and before its pixels."
  (octets-of "BM" (be-octets 0 8) (le-octets (+ 14 size (length between)) 4)
             (le-octets size 4) (le-octets 1 4) (le-octets 1 4) (le-octets 1 2) (le-octets depth 2)
             (le-octets compression 4) (be-octets 0 12) (le-octets colours 4) (be-octets 0 4)
             rest between (be-octets 0 4)))

(define-test (metadata kinds-of-telling-data)
  ;; the kinds alone; what says how large a picture is and how it is coloured tells of nobody
  (flet ((kinds (octets kind) (multiple-value-list (tuatara.defaults::picture-telling-data octets kind)))
         (exif (&rest tags) (png-test-octets (cons "eXIf" (tiff-test-octets tags nil nil nil)))))
    (is equal '(("camera" "date" "place (GPS)" "author" "comment" "program" "a small picture within it") nil)
        (kinds (jpeg-test-octets) :jpeg))
    (is equal '(() nil) (kinds (png-test-octets (cons "pHYs" (octets-of (be-octets 2835 4) (be-octets 2835 4) 1))
                                                (cons "iCCP" (octets-of "Kea profile" 0 0 1 2 3)))
                               :png))
    (is equal '(() nil)
        (kinds (exif '(#x0100 3 (40)) '(#x0101 3 (30)) '(#x0112 3 (1)) '(#x011A 5 ((72 . 1))) '(#x0128 3 (2))) :png))
    (is equal '(("author") nil) (kinds (exif '(#x013B 2 "Ana Timaru")) :png))
    (is equal '(("date") nil) (kinds (png-test-octets (cons "tIME" (octets-of (be-octets 2026 2) 3 2 10 0 0))) :png))
    (is equal '(("other data") nil) (kinds (png-test-octets (cons "tEXt" (octets-of "Mood" 0 "calm"))) :png))
    ;; what the report does not read is said
    (let ((tuatara.defaults::*metadata-xmp-most* 10)) (true (second (kinds (jpeg-test-octets) :jpeg))))
    (let ((tuatara.defaults::*metadata-largest-read* 10)) (is equal '(() t) (kinds (jpeg-test-octets) :jpeg)))
    ;; a picture cut short, or with something after its end, words a reader passes over, and those of each kind
    (is equal '(("author") t)
        (kinds (let ((whole (exif '(#x013B 2 "Ana Timaru")))) (subseq whole 0 (- (length whole) 12)))
               :png))
    (is eq t (second (kinds (subseq (jpeg-test-octets) 0 60) :jpeg)))
    (is eq t (second (kinds (octets-of (png-test-octets) "Ana Timaru") :png)))
    (is equal '(("comment") nil) (kinds (gif-of (octets-of #x21 #xFE 10 "Ana Timaru" 0)) :gif))
    (is equal '(("author") nil) (kinds (photoshop-with #x404 (octets-of #x1C 2 80 0 10 "Ana Timaru")) :jpeg))
    (is eq t (second (kinds (photoshop-with #x404 (octets-of #x1C 2 80 0 90 "Ana Timaru")) :jpeg)))
    (is eq t (second (kinds (photoshop-with 2000 (octets-of "Ana Timaru")) :jpeg)))
    ;; a BMP has nothing to tell of, unless it holds what nothing here looks at
    (is equal '(() nil) (kinds (bmp-test-octets) :bmp))
    (is equal '(() t) (kinds (octets-of (bmp-test-octets) "Ana Timaru") :bmp))
    (is equal '(() t) (kinds (bmp-test-octets "Ana Timaru") :bmp))
    (is equal '(() t) (kinds (subseq (bmp-test-octets) 0 70) :bmp))
    ;; several share one allowance, and each says when it was not read for want of it
    (let ((tuatara.defaults::*report-most-octets* 3000) (picture (exif '(#x013B 2 "Ana Timaru"))))
      (tuatara.defaults::with-report-room
        (is equal '(("author") nil) (kinds picture :png))
        (loop repeat 20 do (kinds picture :png))
        (is eq t (second (kinds picture :png)))
        (is eq t (second (kinds picture :png)))
        ;; what refused one is said of the next too
        (loop repeat 2
              do (note-has (format nil "~{~a~}" (tuatara:octets-metadata picture :png))
                           "stopped there: no more than"))))))

(define-test (metadata bmp-accounted-for)
  ;; its header, colours and pixels say nothing; what stands between and after them is told, and the profile it names
  (let ((note (reported (bmp-test-octets))))
    (false (search "Not read" note) "~a" note)
    (false (search "Damaged" note) "~a" note))
  (note-has (reported (bmp-test-octets "Meet at the ridge")) "17 octets from octet 62")
  (note-has (reported (bmp-test-octets "Meet at the ridge")) "\"Meet at the ridge\"")
  (note-has (reported (octets-of (bmp-test-octets) "Weka at the ridge")) "\"Weka at the ridge\" at octet 78")
  (note-has (reported (subseq (bmp-test-octets) 0 70)) "ends before its pixels do")
  (flet ((with-profile (kind profile)
           ;; its place is counted from the header, past which stands one dot
           (reported (octets-of (bmp-with-header 124 32 #() :rest (octets-of (be-octets 0 16) kind (be-octets 0 52)
                                                                             (le-octets 128 4)
                                                                             (le-octets (length profile) 4)
                                                                             (be-octets 0 4)))
                                profile))))
    (note-has (with-profile "KNIL" "C:/Ana/kea.icc") "- Colour profile :: C:/Ana/kea.icc")
    (note-has (with-profile "DEBM" "Ana at the ridge") "its colour profile (16 octets from octet 142"))
  ;; words in its header, in the part that is to be zero and in the size it gives itself, and no whole header
  (note-has (reported (bmp-with-header 124 24 #()
                                       :rest (octets-of (be-octets 0 20) "Meet at the ridge" (be-octets 0 47))))
            "its header")
  (let ((picture (bmp-test-octets)))
    (note-has (reported (replace (copy-seq picture) (octets-of "Kea!") :start1 6))
              "the part of its header that is to be zero, 4 octets from octet 6")
    (note-has (reported (replace (copy-seq picture) (octets-of "Kea!") :start1 2))
              "the size it says the file has, which is another, 4 octets from octet 2")
    (note-has (reported (subseq picture 0 30)) "has no whole header"))
  ;; the masks of 16 bits a dot, three or four, and nothing past them
  (loop for (compression . masks) in '((3 . 12) (6 . 16))
        do (false (search "Not read" (reported (bmp-with-header 40 16 (be-octets 1 masks) :compression compression))))
           (note-has (reported (bmp-with-header 40 16 (octets-of (be-octets 1 masks) "Meet at the ridge")
                                                :compression compression))
                     (format nil "17 octets from octet ~d" (+ 54 masks)))))

(define-test (metadata bmp-colours-no-more-than-there-can-be)
  ;; however many its header says: 256 at most, or as many as its dots can tell apart
  (loop for (depth most) in '((1 2) (4 16) (8 256) (24 256) (32 256))
        for hidden = (octets-of (make-array (* 4 most) :initial-element 7) "Meet Ana at the ridge")
        do (dolist (said '(5000 #xFFFFFFFF))
             (let ((picture (bmp-with-header 40 depth hidden :colours said)))
               (note-has (reported picture)
                         (format nil "21 octets from octet ~:d, where something looks like words, \"Meet Ana"
                                 (+ 54 (* 4 most))))
               (is equal '(nil t) (multiple-value-list (tuatara.defaults::picture-telling-data picture :bmp)))))))

(define-test (metadata memory-run-out-said-in-words)
  (let ((note (format nil "~{~a~}" (tuatara.defaults::metadata-part (error 'sb-kernel::heap-exhausted-error)))))
    (note-has note "could not be read: memory ran out")
    (false (search "SB-KERNEL" note)))
  (is string= "memory ran out"
      (tuatara.runtime:condition-words (make-condition 'sb-kernel::heap-exhausted-error) :headline t)))

(define-test (metadata png-packed-text-bounded)
  ;; many small packed texts standing for a great deal each: each inflated to a bound, all of them to another
  (let* ((bomb (tuatara.io::deflate (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
         (octets (apply #'octets-of #x89 "PNG" 13 10 26 10
                        (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                        (png-chunk "zTXt" (octets-of "Kept" 0 0 (tuatara.io::deflate (octets-of "Ana Timaru"))))
                        (append (loop repeat 300 collect (png-chunk "zTXt" (octets-of "Bomb" 0 0 bomb)))
                                (list (png-chunk "IEND" (octets-of))))))
         (limits '()))
    (sb-int:encapsulate 'tuatara.defaults::zlib-octets 'limits
                        (lambda (function octets start end &rest keys)
                          (push (getf keys :limit) limits)
                          (apply function octets start end keys)))
    (unwind-protect
         (let ((note (let ((tuatara.defaults::*report-most-octets* (* 4 1024 1024)))
                       (tuatara.defaults::with-report-room
                         (format nil "~{~a~}" (tuatara.defaults::png-metadata octets))))))
           (true (search "- Kept :: Ana Timaru" note))
           (true (every (lambda (limit) (and limit (<= limit (* 64 1024)))) limits))
           (true (<= (reduce #'+ limits) (* 4 1024 1024))))
      (sb-int:unencapsulate 'tuatara.defaults::zlib-octets 'limits))))

(define-test (metadata pdf-read)
  (with-test-directory (dir)
    (let* ((pdf (write-test-octets-file
                 (merge-pathnames "report.pdf" dir)
                 (octets-of "%PDF-1.7" 10
                            "1 0 obj << /Type /Catalog /Pages 2 0 R /OpenAction << /S /JavaScript /JS (app.alert\\(1\\)) >> >> endobj" 10
                            "2 0 obj << /Type /Pages /Kids [] /Count 0 >> endobj" 10
                            "3 0 obj << /Title <FEFF004B00650061002000720065007000f60072007400> /Author (Ana \\(field\\) Writer) /Creator (Kea Writer)"
                            " /Producer (Kea PDF 1.0) /CreationDate (D:20260301093000+13'00') /ModDate (D:20260302100000Z) /Custom#20Field (x) >> endobj" 10
                            "trailer << /Root 1 0 R /Info 3 0 R >>" 10 "%%EOF" 10
                            ;; saved again: the information changed, the first kept beside it
                            "3 0 obj << /Title (Kea report, changed) /Author 4 0 R >> endobj" 10
                            "4 0 obj (Bo Westland) endobj" 10
                            "trailer << /Root 1 0 R /Info 3 0 R /Prev 9 >>" 10 "%%EOF" 10)))
           (note (metadata-of pdf)))
      (note-has note "* What the PDF says of itself")
      (note-has note "- PDF version :: 1.7")
      (note-has note "- Saved :: 2 times (changed after it was made")
      (note-has note "- Title :: Kea report, changed")
      (note-has note "- Author :: Bo Westland")
      (note-has note "- Holds :: JavaScript, an action on opening (none run here)")
      (false (search "Ana (field) Writer" note)))
    ;; the first save's information, and one kept in a packed object stream
    (let* ((first (write-test-octets-file
                   (merge-pathnames "first.pdf" dir)
                   (octets-of "%PDF-1.4" 10
                              "3 0 obj << /Title <FEFF004B00650061002000720065007000f60072007400> /Author (Ana \\(field\\) Writer)"
                              " /CreationDate (D:20260301093000+13'00') /Custom#20Field (x) >> endobj" 10
                              "trailer << /Info 3 0 R >>" 10 "%%EOF" 10)))
           (note (metadata-of first)))
      (note-has note "- Title :: Kea repört")
      (note-has note "- Author :: Ana (field) Writer")
      (note-has note "- CreationDate :: 2026-03-01 09:30:00 +13:00")
      (note-has note "- Custom Field :: x"))
    (let* ((packed (coerce (loop for i from 0 below (length "789c335530503057303750b0b151d00fc92cc94955d008484cce4e4d512801f13415f41d4b4b32f28b14341cf3123515f4038af2534a93538b1434bc531315025cdc3415ecec1460006c4a6541aa827e40627a6ab182be737e695e898281829d1d00214b1d42") by 2
                                 collect (parse-integer "789c335530503057303750b0b151d00fc92cc94955d008484cce4e4d512801f13415f41d4b4b32f28b14341cf3123515f4038af2534a93538b1434bc531315025cdc3415ecec1460006c4a6541aa827e40627a6ab182be737e695e898281829d1d00214b1d42"
                                                        :start i :end (+ i 2) :radix 16))
                           '(vector (unsigned-byte 8))))
           (pdf (write-test-octets-file
                 (merge-pathnames "packed.pdf" dir)
                 (octets-of "%PDF-1.5" 10
                            "6 0 obj << /Type /ObjStm /N 2 /First 9 /Filter /FlateDecode /Length " (princ-to-string (length packed)) " >>" 10
                            "stream" 13 10 packed 10 "endstream endobj" 10
                            "8 0 obj << /Type /XRef /Root 1 0 R /Info 5 0 R /Size 9 >> stream" 10 "endstream endobj" 10 "%%EOF" 10)))
           (note (metadata-of pdf)))
      (note-has note "- Title :: Packed title")
      (note-has note "- Producer :: Kea PDF"))))

(define-test (metadata pdf-naming-missing-objects)
  ;; a PDF whose information names a great many objects it does not have, among many object
  ;; streams that are none: read in a moment, every object looked for once, a bounded number of them
  (let* ((octets (octets-of "%PDF-1.7" 10
                            (format nil
                                    "3 0 obj << /Title (Kept) ~{/K~d ~:*~d 0 R ~}>> endobj"
                                    (loop for i from 100 below 1100 collect i)) 10
                            (with-output-to-string (out)
                              (loop repeat 400 do (format out "9 0 obj << /Type /ObjStm /N 1 /First 4 >> endobj~%")))
                            (make-string (* 4 1024 1024) :initial-element #\Space)
                            "trailer << /Info 3 0 R >>" 10 "%%EOF" 10))
         (start (monotonic-seconds))
         (sections (tuatara.defaults::pdf-metadata octets))
         (seconds (- (monotonic-seconds) start)))
    (true (search "- Title :: Kept" (first sections)))
    (true (< seconds 10) "read in ~,1f seconds" seconds)))

(define-test (metadata pdf-objects-in-streams)
  ;; an object written only as octets inside a stream is no object: the one the file really writes is read
  (let* ((planted "3 0 obj << /Title (Planted) >> endobj")
         (octets (octets-of "%PDF-1.7" 10 "3 0 obj << /Title (Real) >> endobj" 10
                            (format nil "4 0 obj << /Length ~d >> stream~%~a~%endstream endobj~%"
                                    (length planted) planted)
                            "trailer << /Info 3 0 R >>" 10 "%%EOF" 10))
         (note (first (tuatara.defaults::pdf-metadata octets))))
    (true (search "- Title :: Real" note))
    (false (search "Planted" note))))

(define-test (metadata pdf-eof-in-stream)
  ;; a %%EOF among a stream's octets ends no save: the PDF was saved once
  (let* ((data (format nil "%%EOF~%1 0 obj~%"))
         (octets (octets-of "%PDF-1.7" 10
                            (format nil "4 0 obj << /Length ~d >> stream~%~aendstream endobj~%" (length data) data)
                            "trailer << >>" 10 "%%EOF" 10))
         (note (first (tuatara.defaults::pdf-metadata octets))))
    (is = 1 (length (tuatara:pdf-eof-lines octets)))
    (is = 2 (length (tuatara:pdf-eof-lines octets #())))
    (true (search "- Saved :: 1 time" note))
    (false (search "2 times" note))))

(defun pdf-with-table (objects &key (trailer "/Root 1 0 R /Info 6 0 R") (before "") (after ""))
  "A PDF of OBJECTS, each (NUMBER . BODY), with BEFORE (text) after its
header, a cross-reference table, TRAILER's entries, startxref and %%EOF, and
AFTER (text) after that."
  (let ((out (make-string-output-stream)) (at 0) (offsets '()))
    (flet ((put (text) (write-string text out) (incf at (length text))))
      (put (format nil "%PDF-1.7~%~a" before))
      (loop for (number . body) in objects
            do (push (cons number at) offsets)
               (put (format nil "~d 0 obj~%~a~%endobj~%" number body)))
      (let ((xref at) (size (1+ (reduce #'max objects :key #'car))))
        (put (format nil "xref~%0 ~d~%0000000000 65535 f ~%" size))
        (loop for k from 1 below size
              do (put (let ((offset (cdr (assoc k offsets))))
                        (if offset (format nil "~10,'0d 00000 n ~%" offset) (format nil "0000000000 65535 f ~%")))))
        (put (format nil "trailer << /Size ~d ~a >>~%startxref~%~d~%%%EOF~%~a" size trailer xref after))))
    (octets-of (get-output-stream-string out))))

(define-test (metadata pdf-planted-objects)
  ;; what the cross-reference says is read: an object written again after the last save, or in a comment, is not
  (flet ((note (octets) (first (tuatara.defaults::pdf-metadata octets))))
    (let ((objects '((1 . "<< /Type /Catalog >>") (6 . "<< /Title (Real) >>"))))
      (let ((after (note (pdf-with-table objects :after (format nil "6 0 obj~%<< /Title (Planted) >>~%endobj~%")))))
        (true (search "- Title :: Real" after))
        (false (search "Planted" after))
        (false (search "not from the cross-reference" after)))
      (let* ((octets (pdf-with-table objects :before (format nil "% 99 0 obj << >> stream~%")
                                             :after (format nil "% 6 0 obj << /Title (Planted) >> endobj~%")))
             (commented (note octets))
             (numbers '()))
        (true (search "- Title :: Real" commented))
        (true (search "- Saved :: 1 time" commented))
        (is = 1 (length (tuatara:pdf-eof-lines octets)))
        (tuatara:map-pdf-written-objects (lambda (o) (push (tuatara:pdf-indirect-get o :number) numbers) nil) octets)
        (is equal '(1 6) (reverse numbers))))
    ;; with no cross-reference to go by, the objects are found by scanning, and the note says so
    (let ((scanned (note (octets-of "%PDF-1.7" 10 "6 0 obj << /Title (Scanned) >> endobj" 10
                                    "trailer << /Info 6 0 R >>" 10 "%%EOF" 10))))
      (true (search "- Title :: Scanned" scanned))
      (true (search "not from the cross-reference" scanned)))))

(define-test (metadata pdf-packed-info)
  ;; the information an object stream holds, as the cross-reference stream says, not one of its number
  ;; written outside
  (let* ((packed "<< /Title (Real) >>")
         (header "6 0 ")
         (out (make-string-output-stream)) (at 0) (offsets '()))
    (flet ((put (text) (write-string text out) (incf at (length text)))
           (object (number text) (push (cons number at) offsets) (format nil "~d 0 obj~%~a~%endobj~%" number text)))
      (put (format nil "%PDF-1.7~%"))
      (put (object 1 "<< /Type /Catalog >>"))
      (put (object 2 (format nil "<< /Type /ObjStm /N 1 /First ~d /Length ~d >>~%stream~%~a~a~%endstream"
                             (length header) (+ (length header) (length packed)) header packed)))
      (put (object 6 "<< /Title (Planted) >>"))
      (let* ((xref at)
             (rows (octets-of 0 0 0 255
                              1 (ash (cdr (assoc 1 offsets)) -8) (logand (cdr (assoc 1 offsets)) 255) 0
                              1 (ash (cdr (assoc 2 offsets)) -8) (logand (cdr (assoc 2 offsets)) 255) 0
                              2 0 2 0)))
        (put (format nil "7 0 obj~%<< /Type /XRef /Size 8 /Index [0 3 6 1] /W [1 2 1] /Root 1 0 R /Info 6 0 R ~
                          /Length ~d >>~%stream~%"
                     (length rows)))
        (let ((octets (octets-of (get-output-stream-string out) rows
                                 (format nil "~%endstream~%endobj~%startxref~%~d~%%%EOF~%" xref))))
          (let ((note (first (tuatara.defaults::pdf-metadata octets))))
            (true (search "- Title :: Real" note))
            (false (search "Planted" note))))))))

(define-test (metadata pdf-actions-in-object-streams)
  ;; an action kept in a packed object stream, its name written with #xx escapes, is still told of
  (let* ((packed "<< /Type /Catalog /OpenAction << /S /Java#53cript /J#53 (app.alert\\(1\\)) >> >>")
         (header "1 0 ")
         (data (tuatara.io::deflate (octets-of header packed)))
         (octets (octets-of "%PDF-1.7" 10
                            (format nil "2 0 obj~%<< /Type /ObjStm /N 1 /First ~d /Filter /FlateDecode /Length ~d >>~%stream~%"
                                    (length header) (length data))
                            data (format nil "~%endstream~%endobj~%%%EOF~%"))))
    (false (search "JavaScript" (tuatara.text:octets-latin-1 octets)))
    (true (search "- Holds :: JavaScript, an action on opening (none run here)"
                  (first (tuatara.defaults::pdf-metadata octets))))))

(define-test (metadata large-file-read-in-part-said)
  ;; a file read only at its start and end says so: its counts and searches cover those parts only
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*metadata-largest-read* 4096)
           (path (write-test-octets-file (merge-pathnames "big.pdf" dir)
                                         (octets-of "%PDF-1.7" 10 (make-string 20000 :initial-element #\Space)
                                                    "%%EOF" 10)))
           (note (metadata-of path)))
      (true (search "- Read :: its first and last " note) "~a" note))))

(define-test (metadata large-pdf-saves-read-at-its-end)
  ;; a PDF read only at its start and end keeps its saves and its information, which its later saves write
  ;; at its end: counted there, at least so many, the middle not read
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*metadata-largest-read* 4096)
           (path (write-test-octets-file
                  (merge-pathnames "saved.pdf" dir)
                  (octets-of "%PDF-1.4" 10 "1 0 obj << /Type /Catalog /Pages 2 0 R >> endobj" 10
                             (make-string 20000 :initial-element #\Space) 10
                             "3 0 obj << /Title (Kea report) /Author (A Writer) >> endobj" 10
                             "trailer << /Size 4 /Root 1 0 R /Info 3 0 R >>" 10 "startxref" 10 "0" 10 "%%EOF" 10
                             "3 0 obj << /Title (Kea report, changed) /Author (A Writer) >> endobj" 10
                             "trailer << /Size 4 /Root 1 0 R /Info 3 0 R >>" 10 "startxref" 10 "0" 10 "%%EOF" 10)))
           (note (metadata-of path)))
      (true (search "- Saved :: at least 2 times (changed after it was made" note) "~a" note)
      (true (search "- Title :: Kea report, changed" note) "~a" note))))

(defun tiff-make-octets (size &rest directories)
  "A little-endian TIFF of SIZE octets, zeros but for its header pointing at
the first of DIRECTORIES and, at each (AT . MAKE) of them, a directory
holding one tag, Make, saying MAKE: kept in the tag itself when it is three
characters or fewer, else just after the directory."
  (let ((octets (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace octets (octets-of "II" 42 0 (le-octets (car (first directories)) 4)))
    (loop for (at . make) in directories
          for inside = (<= (length make) 3)
          do (replace octets (octets-of (le-octets 1 2) (le-octets #x010F 2) (le-octets 2 2)
                                        (le-octets (1+ (length make)) 4)
                                        (if inside (subseq (octets-of make 0 0 0 0) 0 4) (le-octets (+ at 18) 4))
                                        (le-octets 0 4) (if inside "" make) 0)
                      :start1 at))
    octets))

(define-test (metadata large-file-offsets-read-where-they-point)
  ;; a file read at its start and end never takes an offset past its start from its end: the directory at
  ;; 3000 is past what was read, and the octets that would stand there in the two parts joined are another
  ;; directory's, saying BAD
  (with-test-directory (dir)
    (let ((tuatara.defaults::*metadata-largest-read* 4096))
      (let ((note (metadata-of (write-test-octets-file (merge-pathnames "far.tif" dir)
                                                       (tiff-make-octets 10000 '(3000 . "REAL-MAKER")
                                                                         '(8904 . "BAD"))))))
        (false (search "- Make :: BAD" note) "~a" note)
        (true (search "what it points to past its first" note) "~a" note))
      (note-has (metadata-of (write-test-octets-file (merge-pathnames "near.tif" dir)
                                                     (tiff-make-octets 10000 '(8 . "NEAR-MAKER"))))
                "- Make :: NEAR-MAKER")
      ;; what could act is still looked for at the end, apart from the start
      (note-has (metadata-of (write-test-octets-file
                              (merge-pathnames "end.pdf" dir)
                              (octets-of "%PDF-1.7" 10 (make-string 20000 :initial-element #\Space)
                                         "1 0 obj << /OpenAction << /S /JavaScript /JS (x) >> >> endobj" 10
                                         "%%EOF" 10)))
                "- Holds :: JavaScript, an action on opening (none run here)"))))

(define-test (metadata pdf-names-not-searched-said)
  ;; an object stream too large to decode is said not to have been searched, never left as if it held nothing
  (let* ((packed "<< /Type /Catalog /OpenAction << /S /JavaScript /JS (app.alert\\(1\\)) >> >>")
         (header "1 0 ")
         (data (octets-of (format nil "~{~2,'0x~}>"
                                  (coerce (octets-of header packed (make-string 8000 :initial-element #\Space))
                                          'list))))
         (octets (octets-of "%PDF-1.7" 10
                            (format nil "2 0 obj~%<< /Type /ObjStm /N 1 /First ~d /Filter /ASCIIHexDecode ~
                                         /Length ~d >>~%stream~%"
                                    (length header) (length data))
                            data (format nil "~%endstream~%endobj~%%%EOF~%"))))
    (let ((note (first (tuatara.defaults::pdf-metadata octets))))
      (true (search "- Holds :: JavaScript" note) "~a" note)
      (false (search "Not searched" note) "~a" note))
    (let* ((tuatara.defaults::*pdf-largest-stream* 4096)
           (note (first (tuatara.defaults::pdf-metadata octets))))
      (false (search "- Holds :: JavaScript" note) "~a" note)
      (true (search "- Not searched :: 1 object stream, so it may hold more" note) "~a" note))))

(defun pdf-object-stream-text (number objects &key (type "/Type /ObjStm "))
  "Object NUMBER of a PDF as octets, from its number to its line end: an object stream of OBJECTS, each
\(NUMBER . BODY), written in hexadecimal digits, its dictionary beginning with TYPE."
  (let* ((at 0)
         (header (format nil "~{~a ~}" (loop for (number . body) in objects
                                             collect number collect at do (incf at (1+ (length body))))))
         (data (format nil "~(~{~2,'0x~}~)>"
                       (coerce (octets-of header (format nil "~{~a ~}" (mapcar #'cdr objects))) 'list))))
    (octets-of (format nil "~d 0 obj~%<< ~a/N ~d /First ~d /Filter /ASCIIHexDecode /Length ~d >>~%stream~%"
                       number type (length objects) (length header) (length data))
               data (format nil "~%endstream~%endobj~%"))))

(define-test (metadata pdf-names-in-every-object-stream)
  ;; a name in an object stream past the most objects looked for is found as one in the first is, and so is one
  ;; in an object stream that leaves its /Type out, or in an older one of a number written again
  (flet ((holding (at &rest keys)
           (apply #'octets-of "%PDF-1.7" 10
                  (loop for k from 1 to 260
                        collect (apply #'pdf-object-stream-text k
                                       (list (cons (+ 1000 k) (if (= k at) "<< /S /JavaScript >>" "<< /S /GoTo >>")))
                                       keys))))
         (names (octets)
           (tuatara.defaults::with-pdf-objects-found
             (multiple-value-list (tuatara.defaults::pdf-names-found octets '("/JavaScript" "/Launch"))))))
    (dolist (at '(5 201 250))
      (is equal '(("/JavaScript") nil) (names (holding at)) "in stream ~d" at))
    (is equal '(nil nil) (names (holding 0)))
    (is equal '(("/JavaScript") nil) (names (holding 7 :type ""))))
  (is equal '(("/JavaScript") nil)
      (tuatara.defaults::with-pdf-objects-found
        (multiple-value-list
         (tuatara.defaults::pdf-names-found
          (octets-of "%PDF-1.7" 10 (pdf-object-stream-text 4 '((9 . "<< /S /JavaScript >>")))
                     (pdf-object-stream-text 4 '((9 . "<< /S /GoTo >>"))))
          '("/JavaScript"))))))

(defun pdf-with-packed-entries (rows)
  "A PDF of nothing but a cross-reference stream, its object 9, whose entries from object 10 on are ROWS,
each the number of the object stream the object is said to be packed in; its catalog is object 10."
  (octets-of "%PDF-1.5" 10
             (format nil "9 0 obj~%<< /Type /XRef /W [1 3 1] /Index [10 ~d] /Size ~d /Root 10 0 R /Info 10 0 R ~
                          /Length ~d >>~%stream~%"
                     (length rows) (+ 10 (length rows)) (* 5 (length rows)))
             (apply #'concatenate 'vector
                    (loop for row in rows
                          collect (list 2 (ldb (byte 8 16) row) (ldb (byte 8 8) row) (ldb (byte 8 0) row) 0)))
             (format nil "~%endstream~%endobj~%startxref~%9~%%%EOF~%")))

(define-test (metadata pdf-object-streams-packed-in-each-other)
  ;; an object stream said to be packed in itself, two in each other, or each of thousands in the next: none is
  ;; found, and the stack is not used up
  (dolist (rows (list '(10) '(11 10) (loop for k from 11 to 30000 collect k)))
    (let ((octets (pdf-with-packed-entries rows)))
      (flet ((none (function)
               (false (handler-case (funcall function) (storage-condition () :stack-used-up))
                      "~d entries" (length rows))))
        (none (lambda () (tuatara.defaults::pdf-find-object octets 10 0)))
        (none (lambda () (tuatara.defaults::pdf-page-boxes octets)))
        (none (lambda () (tuatara.defaults::with-pdf-objects-found
                           (tuatara.defaults::pdf-find-object octets 10 0))))))))

(defun pdf-objects-parsed (function)
  "How many values PDF-OBJECT-AT reads while FUNCTION is called, no more than a million: it is then ended."
  (let ((count 0))
    (sb-int:encapsulate 'tuatara:pdf-object-at 'count
                        (lambda (read &rest arguments)
                          (when (> (incf count) 1000000) (throw 'read-enough count))
                          (apply read arguments)))
    (unwind-protect (progn (catch 'read-enough (funcall function)) count)
      (sb-int:unencapsulate 'tuatara:pdf-object-at 'count))))

(define-test (metadata pdf-page-tree-of-itself-read-once)
  ;; a page node that is its own kid many times over, beside a long array, packed in an object stream: each object
  ;; is read once, and a job reading it is stopped when asked
  (let ((octets (octets-of
                 "%PDF-1.7" 10
                 (pdf-object-stream-text
                  3 (list '(1 . "<< /Type /Catalog /Pages 2 0 R /Names << /EmbeddedFiles 2 0 R >> >>")
                          (cons 2 (format nil "<< /Kids [~v@{~a~:*~}~*] /A [~v@{~a~:*~}] >>" 100 "2 0 R " 100 "0 "))))
                 ;; the table stands after the header and the object stream, its offsets its own
                 (format nil "xref~%0 1~%0000000000 65535 f ~%trailer << /Root 1 0 R >>~%startxref~%"))))
    (let ((whole (octets-of octets
                            (princ-to-string (search (octets-of "xref") octets)) 10 "%%EOF" 10)))
      (true (< (pdf-objects-parsed (lambda () (tuatara:pdf-eof-lines whole))) 20000)))))

(define-test (metadata pdf-sections-named-often-read-once)
  ;; a stream of many startxrefs, all naming one large object, and of many tables naming it: read once each
  (flet ((parsed (times)
           (let* ((large (format nil "1 0 obj~%[~v@{~a~:*~}]~%endobj~%" 900 "0 "))
                  (at (+ 9 (length (format nil "2 0 obj~%<< /Length ~6,'0d >>~%stream~%" 0))))
                  (data (with-output-to-string (out)
                          (write-string large out)
                          (format out "%%EOF~%")
                          (loop repeat times do (format out "startxref~%~d~%" at))
                          (loop repeat times
                                do (format out "xref~%1 1~%~10,'0d 00000 n ~%1 1~%~:*~10,'0d 00000 n ~%" at))))
                  (octets (octets-of "%PDF-1.7" 10
                                     (format nil "2 0 obj~%<< /Length ~6,'0d >>~%stream~%~a~%endstream~%endobj~%"
                                             (length data) data)
                                     "%%EOF" 10)))
             (pdf-objects-parsed (lambda () (tuatara:pdf-eof-lines octets))))))
    (true (< (parsed 400) (* 2 (parsed 100))) "~d and ~d" (parsed 400) (parsed 100))))

(define-test (metadata pdf-null-is-no-value)
  ;; a key whose value is null is as if it was not written: the stream is in the file itself, with no filter
  (is equalp (list (octets-of "hello") nil)
      (multiple-value-list
       (tuatara:pdf-stream-octets (tuatara:pdf-object-at (octets-of "<< /F null /Filter null >>") 0)
                                  (octets-of "hello"))))
  (is equal '(nil "its data is kept in another file, which is not read")
      (multiple-value-list
       (tuatara:pdf-stream-octets (tuatara:pdf-object-at (octets-of "<< /F (far) >>") 0) (octets-of "hello")))))

(define-test (metadata pdf-predictors-undone-whole)
  ;; TIFF's predictor for samples of every size, and the part there is of a last row cut short
  (flet ((undone (predictor bits columns colours &rest octets)
           (coerce (tuatara.defaults::pdf-predicted
                    (apply #'octets-of octets)
                    `(("/Predictor" . ,predictor) ("/Columns" . ,columns) ("/Colors" . ,colours)
                      ("/BitsPerComponent" . ,bits)))
                   'list)))
    (is equal '(1 2 3 5 6) (undone 2 8 3 1 1 1 1 5 1))
    (is equal '(1 0 2 0 3 0) (undone 2 16 3 1 1 0 1 0 1 0))
    (is equal '(0 255 1 1) (undone 2 16 2 1 0 255 0 2))
    (is equal '(1 0 2 0 2 0 4 0) (undone 2 16 2 2 1 0 2 0 1 0 2 0))
    (is equal '(#x12 #x30) (undone 2 4 3 1 #x11 #x10))
    (is equal '(#b01101100) (undone 2 2 4 1 #b01010101))
    (is equal '(#b10101010) (undone 2 1 8 1 #b11111111))
    (is equal '(1 2 3 5 7) (undone 12 8 3 1 0 1 2 3 2 4 5))
    (is equal '(1 2 3) (undone 12 8 3 1 0 1 2 3 2))))

(define-test (metadata pdf-escaped-names-past-many)
  ;; thousands of names written with escapes first cannot hide one that stands for /JavaScript
  (let ((octets (apply #'octets-of "%PDF-1.7" 10 "1 0 obj << "
                       (append (loop for i below 12000 collect (format nil "/N#41~d 1 " i))
                               (list "/OpenAction << /S /Java#53cript /J#53 (x) >> >> endobj" 10 "%%EOF" 10)))))
    (false (search "JavaScript" (tuatara.text:octets-latin-1 octets)))
    (true (search "- Holds :: JavaScript, an action on opening (none run here)"
                  (first (tuatara.defaults::pdf-metadata octets))))))

(define-test (metadata kind-told-as-far-in-as-a-visit-tells-it)
  ;; a disc image, told by octets 32 KB in, is named as the visit names it
  (with-test-directory (dir)
    (let ((octets (make-array 40000 :element-type '(unsigned-byte 8) :initial-element 0)))
      (replace octets (octets-of "CD001") :start1 32769)
      (note-has (metadata-of (write-test-octets-file (merge-pathnames "disc.iso" dir) octets))
                "ISO 9660 disc image"))))

(define-test (metadata read-from-one-opening)
  ;; the sum and the facts come from the same opening of the file, never a second one that may be another file
  (with-test-directory (dir)
    (let ((path (write-test-octets-file (merge-pathnames "plain.pdf" dir) (octets-of "%PDF-1.7" 10 "%%EOF" 10)))
          (opened 0))
      (tuatara.defaults::install-metadata)
      (sb-int:encapsulate 'tuatara.io:open-for-reading 'count
                          (lambda (function &rest arguments) (incf opened) (apply function arguments)))
      (unwind-protect (tuatara.defaults::file-metadata-note path)
        (sb-int:unencapsulate 'tuatara.io:open-for-reading 'count))
      (is = 1 opened))))

(define-test (metadata armour-end-looked-for-within-bound)
  ;; armour with no end line: looked for only as far as it is decoded, whatever the size of the file
  (flet ((seconds (size)
           (let ((octets (octets-of (format nil "-----BEGIN PGP MESSAGE-----~%~%")
                                    (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
                 (start (monotonic-seconds)))
             (dotimes (k 4) (tuatara.defaults::openpgp-armour-octets octets))
             (- (monotonic-seconds) start))))
    (let ((small (seconds (* 1024 1024))) (large (seconds (* 32 1024 1024))))
      (true (< large (+ 0.1 (* 4 small))) "1 MB in ~,3f s, 32 MB in ~,3f s" small large))))

(define-test (metadata pdf-cross-reference-stream-read)
  ;; a cross-reference stream's entries: types, fields, defaults, and one cut short
  (let ((rows '()))
    (is eq :end (tuatara:map-pdf-cross-reference-stream (lambda (&rest row) (push row rows) nil)
                                                        '(("/W" 1 2 0) ("/Index" 4 2))
                                                        (octets-of 1 0 9 2 0 3)))
    (is equal '((4 1 9 0) (5 2 3 0)) (reverse rows)))
  (is eq :short (tuatara:map-pdf-cross-reference-stream (constantly nil) '(("/W" 1 2 1) ("/Size" . 3))
                                                         (octets-of 1 0 9 0)))
  (is eq :stopped (tuatara:map-pdf-cross-reference-stream (constantly t) '(("/W" 0 1 0) ("/Size" . 1)) (octets-of 7)))
  (false (tuatara:map-pdf-cross-reference-stream (constantly nil) '(("/W" 1 9 1) ("/Size" . 1)) (octets-of 1 2 3))))

(define-test (metadata pdf-unconfirmed-stream-keeps-saves)
  ;; a stream whose end is not confirmed hides no save: the %%EOF in its span ends one, and is named
  (let* ((first-save (pdf-with-table '((1 . "<< /Type /Catalog >>")
                                       (4 . "<< /Length 5 >>
stream
hello
         
endobj"))))
         (octets (octets-of first-save "4 0 obj << /Length 3 >> stream" 10 "new" 10 "endstream endobj" 10 "%%EOF" 10)))
    (multiple-value-bind (lines doubtful) (tuatara:pdf-eof-lines octets)
      (is = 2 (length lines))
      (is = 1 (length doubtful))
      (is = 4 (cdr (first doubtful))))
    (is = 2 (count 4 (let ((numbers '()))
                       (tuatara:map-pdf-written-objects (lambda (o) (push (tuatara:pdf-indirect-get o :number) numbers) nil)
                                                        octets)
                       numbers)))))

(defun pdf-sample (name)
  "The octets of the sample PDF NAME of test/pdf-reader/."
  (alexandria:read-file-into-byte-vector
   (asdf:system-relative-pathname :tuatara (format nil "test/pdf-reader/~a" name))))

(define-test (metadata pdf-saves-by-chain)
  ;; a save the chain of trailers names, or one written whole within a stream as the file's own (its startxref or
  ;; its entries naming the file's places), is a save, though a /Length runs over it: and that length is named a lie
  (dolist (name '("length-over-save.pdf" "indirect-length-over-save.pdf"
                  "length-over-whole-save.pdf" "length-over-whole-save-unnamed.pdf"))
    (let ((octets (pdf-sample name)))
      (multiple-value-bind (lines doubtful lying) (tuatara:pdf-eof-lines octets)
        (declare (ignore doubtful))
        (is = 2 (length lines) "~a" name)
        (is equal '(4) (mapcar #'cdr lying) "~a" name))
      (true (search "- Saved :: 2 times" (first (tuatara.defaults::pdf-metadata octets))) "~a" name)))
  ;; an attached PDF, its own saves within a stream no chain names, ends nothing
  (dolist (name '("attached-pdf.pdf" "attached-pdf-mutool.pdf"))
    (let ((octets (pdf-sample name)))
      (multiple-value-bind (lines doubtful lying) (tuatara:pdf-eof-lines octets)
        (is = 1 (length lines) "~a" name)
        (false doubtful)
        (false lying))
      (true (search "- Saved :: 1 time" (first (tuatara.defaults::pdf-metadata octets))) "~a" name))))

(define-test (metadata pdf-attachments-and-save-signs)
  ;; a PDF attached to itself, or its original to its later save, uncompressed: the attachment's own sections
  ;; count from its own start, and end no save of the file; its file specification linked from nothing, it
  ;; stays a stream a save may hide in
  (loop for (name saves) in '(("self-attached.pdf" 2) ("original-attached-to-later.pdf" 3))
        do (multiple-value-bind (lines doubtful lying signs) (tuatara:pdf-eof-lines (pdf-sample name))
             (declare (ignore doubtful))
             (is = saves (length lines) "~a" name)
             (false lying "~a" name)
             (true signs "~a" name)))
  ;; one the document's embedded files name is an attached file, no sign
  (false (nth-value 3 (tuatara:pdf-eof-lines (pdf-sample "attached-pdf.pdf"))))
  ;; a file prepared for the web kept within its own later save: its first page's startxref names 0, and its
  ;; sections, standing where its own offsets put them, are none of the file's, though the outer file begins
  ;; with the same octets
  (multiple-value-bind (lines doubtful lying signs) (tuatara:pdf-eof-lines (pdf-sample "attached-linearized.pdf"))
    (is equal '(311 451 1287) (mapcar #'car lines))
    (false doubtful)
    (false lying)
    (false signs))
  ;; a save written within another stream's data, nothing of the file naming it: a sign, not a save
  ;; a stream merely beginning with %PDF- or calling itself an /EmbeddedFile, no file specification keeping it,
  ;; is no attached file
  (dolist (name '("save-in-stream-xref-stream.pdf" "save-in-stream-offsets.pdf" "save-in-stream-bare.pdf"
                  "save-in-stream-said-pdf.pdf" "save-in-stream-said-embedded.pdf"
                  "save-in-stream-own-file-reached.pdf" "save-in-stream-own-file-unreached.pdf"))
    (multiple-value-bind (lines doubtful lying signs) (tuatara:pdf-eof-lines (pdf-sample name))
      (declare (ignore doubtful))
      (is = 1 (length lines) "~a" name)
      (false lying "~a" name)
      (is = 4 (car (first signs)) "~a" name)
      (true (integerp (cdr (first signs))) "~a" name))))

(define-test (metadata pdf-eof-lines-bounded)
  ;; a stream quoting more %%EOF lines than are read hides neither the save nor what the file says of itself
  (let* ((quoted (with-output-to-string (out) (loop repeat 100001 do (format out "%%EOF~%"))))
         (octets (pdf-with-table `((1 . "<< /Type /Catalog >>") (6 . "<< /Title (Real) >>")
                                   (9 . ,(format nil "<< /Length ~d >>~%stream~%~aendstream" (length quoted) quoted))))))
    (is = 1 (length (tuatara:pdf-eof-lines octets)))
    (true (search "- Saved :: 1 time" (first (tuatara.defaults::pdf-metadata octets))))))

(define-test (metadata pdf-entries-capped)
  ;; a small file listing millions of entries is read to a bound, quickly, and the note says so
  (let* ((start (monotonic-seconds))
         (note (first (tuatara.defaults::pdf-metadata (pdf-sample "many-entries.pdf"))))
         (seconds (- (monotonic-seconds) start)))
    (true (search "lists more than 1,000,000 objects" note))
    (true (< seconds 30) "read in ~,1f seconds" seconds))
  ;; sections chained by /Prev, each listing a share: all of them count toward the bound
  (let ((tuatara.defaults::*pdf-most-entries* 1000) (out (make-string-output-stream)) (at 0) (prev nil))
    (flet ((put (text) (write-string text out) (incf at (length text))))
      (put (format nil "%PDF-1.7~%"))
      (dotimes (k 8)
        (let ((here at))
          (put (format nil "~d 0 obj~%<< /Type /XRef /W [1 0 0] /Index [0 200] /Size 200~@[ /Prev ~d~] ~
                            /Length 200 >>~%stream~%"
                       (+ 10 k) prev))
          (put (make-string 200 :initial-element (code-char 1)))
          (put (format nil "~%endstream~%endobj~%"))
          (setf prev here)))
      (put (format nil "startxref~%~d~%%%EOF~%" prev))
      (let ((octets (octets-of (get-output-stream-string out))))
        (multiple-value-bind (sections too-many) (tuatara.defaults::pdf-sections octets (constantly nil))
          (true too-many)
          (is = 6 (length sections)))))))

(define-test (metadata pdf-junk-before-header)
  ;; octets before %PDF-: the offsets the file gives count from its header, as readers take them
  (dolist (junk (list 50 3000))
    (let* ((plain (pdf-with-table '((1 . "<< /Type /Catalog >>") (6 . "<< /Title (Real) >>"))))
           (octets (octets-of (make-string junk :initial-element #\J) plain))
           (note (first (tuatara.defaults::pdf-metadata octets))))
      (is = junk (tuatara:pdf-offset-base octets))
      (is = (+ junk (tuatara:pdf-startxref plain)) (tuatara:pdf-startxref octets))
      (true (search "- Title :: Real" note))
      (false (search "not from the cross-reference" note))))
  (is = 0 (tuatara:pdf-offset-base (pdf-with-table '((1 . "<< /Type /Catalog >>"))))))

(define-test (metadata pdf-object-stream-unplaced)
  ;; an object stream that does not say where its objects are holds none: the information is read as far as it goes
  (let* ((octets (octets-of "%PDF-1.7" 10 "3 0 obj << /Type /ObjStm /N 2 /Length 5 >> stream" 10 "10 0 " 10
                            "endstream endobj" 10 "trailer << /Info 10 0 R >>" 10 "%%EOF" 10))
         (note (first (tuatara.defaults::pdf-metadata octets))))
    (true (search "PDF version" note))))

(define-test (metadata pdf-large-file-read-quickly)
  ;; a PDF of 48 MB, its pictures' octets naming nothing: what it says of itself read in a moment
  (let* ((filler (make-array (* 48 1024 1024) :element-type '(unsigned-byte 8) :initial-element 255))
         (octets (octets-of "%PDF-1.7" 10 "1 0 obj << /Title (Kept) >> endobj" 10
                            (format nil "2 0 obj << /Length ~d >> stream~%" (length filler)) filler
                            (format nil "~%endstream endobj~%trailer << /Info 1 0 R >>~%%%EOF~%")))
         (start (monotonic-seconds))
         (sections (tuatara.defaults::pdf-metadata octets))
         (seconds (- (monotonic-seconds) start)))
    (true (search "- Title :: Kept" (first sections)))
    (true (< seconds 2) "read in ~,2f seconds" seconds)))

(define-test (metadata pdf-long-literal-string-read-whole)
  ;; a string longer than what is kept ends at its own closing bracket: nothing in it is read as keys
  (let* ((inside (format nil "~a /Author (Planted)" (make-string 70000 :initial-element #\a)))
         (octets (octets-of "(" inside ") /Next" 10)))
    (multiple-value-bind (text end) (tuatara.defaults::pdf-literal-string-at octets 0)
      (is = tuatara:*pdf-string-limit* (length text))
      (is = (+ 2 (length inside)) end)))
  ;; the limit a package may bind, for literal and hexadecimal strings alike
  (let ((tuatara:*pdf-string-limit* 3))
    (is equalp (octets-of "abc") (tuatara.defaults::pdf-literal-string-at (octets-of "(abcdef) /Next") 0 t))
    (multiple-value-bind (octets end) (tuatara.defaults::pdf-hex-string-at (octets-of "<6162636465> /Next") 0 t)
      (is equalp (octets-of "abc") octets)
      (is = 12 end)))
  ;; a limit that is no whole number from 0 is taken as the standard one
  (dolist (odd (list nil -1 "3"))
    (let ((tuatara:*pdf-string-limit* odd))
      (is equalp (octets-of "abcdef") (tuatara.defaults::pdf-literal-string-at (octets-of "(abcdef) /Next") 0 t))
      (is equalp (octets-of "abcde") (tuatara.defaults::pdf-hex-string-at (octets-of "<6162636465> /Next") 0 t))))
  ;; a backslash before a CR LF line end passes over both
  (is string= "ab" (tuatara.defaults::pdf-literal-string-at (octets-of "(a\\" 13 10 "b)") 0)))

(define-test (metadata pdf-literal-string-ends-within)
  ;; a string cut short by the end of the octets, a backslash last: it ends at the end, never past it
  (multiple-value-bind (text end) (tuatara.defaults::pdf-literal-string-at (octets-of "(abc\\") 0)
    (is string= "abc" text)
    (is = 5 end)))

(define-test (metadata pdf-streams-without-end-read-in-step)
  ;; streams with no endstream after them: the file is read in a time in step with its size, not its square
  (flet ((seconds (count)
           (let ((octets (octets-of (with-output-to-string (out)
                                      (format out "%PDF-1.7~%")
                                      (dotimes (k count) (format out "~d 0 obj<<>>stream~%" (1+ k))))))
                 (start (monotonic-seconds)))
             (tuatara.defaults::pdf-objects-written octets)
             (- (monotonic-seconds) start))))
    (let ((small (seconds 5000)) (large (seconds 20000)))
      (true (< large (+ 0.5 (* 8 small))) "5,000 in ~,3f s, 20,000 in ~,3f s" small large))))

(define-test (metadata octets-search-agrees)
  ;; the quick search finds what SEARCH finds, from the start or the end, within bounds, in any vector
  (let ((random (sb-ext:seed-random-state 7)) (disagreeing '()))
    (dotimes (k 2000)
      (let* ((octets (coerce (loop repeat (random 60 random) collect (random 3 random)) 'tuatara.text:octets))
             (needle (coerce (loop repeat (random 4 random) collect (random 3 random)) 'tuatara.text:octets))
             (start (random (1+ (length octets)) random))
             (end (+ start (random (1+ (- (length octets) start)) random)))
             (from-end (zerop (random 2 random))))
        (unless (eql (search needle octets :start2 start :end2 end :from-end from-end)
                     (tuatara.text:octets-search needle octets :start start :end end :from-end from-end))
          (push (list needle octets start end from-end) disagreeing))))
    (is equal '() disagreeing))
  (is = 2 (tuatara.text:octets-search #(1 2) (make-array 4 :initial-contents '(0 0 1 2) :adjustable t)))
  (false (tuatara.text:octets-search (octets-of "obj") (octets-of "ob")))
  ;; crossed or outside bounds answer NIL in any vector, never an error
  (let ((adjustable (make-array 4 :initial-contents '(0 0 1 2) :adjustable t)))
    (dolist (octets (list (octets-of 0 0 1 2) adjustable))
      (false (tuatara.text:octets-search #(1) octets :start 3 :end 1))
      (false (tuatara.text:octets-search #(1) octets :start 9))
      (is = 2 (tuatara.text:octets-search #(1) octets :start -5 :end 99))
      (false (tuatara.text:octets-search #() octets :start 3 :end 1)))))

(defun zlib-stored-octets (octets)
  "OCTETS as zlib data of one stored deflate block, as /FlateDecode takes them."
  (let ((n (length octets)))
    (octets-of #x78 #x01 1 (logand n 255) (ash n -8) (logand (lognot n) 255) (logand (ash (lognot n) -8) 255) octets 0 0 0 0)))

(define-test (metadata pdf-objects)
  ;; numbers, from their octets; N G R a reference, RG a word
  (is equal '(42 2) (multiple-value-list (tuatara.defaults::pdf-number-at (octets-of "42 ") 0)))
  (is = -1.5d0 (tuatara.defaults::pdf-number-at (octets-of "-1.5]") 0))
  (is = 0.25d0 (tuatara.defaults::pdf-number-at (octets-of ".25") 0))
  (is equal '((:ref 12 0) 6) (multiple-value-list (tuatara.defaults::pdf-number-at (octets-of "12 0 R>>") 0)))
  (is = 1 (tuatara.defaults::pdf-number-at (octets-of "1 0 RG") 0))
  (false (tuatara.defaults::pdf-number-at (octets-of "-") 0))
  (false (tuatara.defaults::pdf-number-at (octets-of (make-string 40 :initial-element #\7)) 0))
  (is equal '(12 4) (multiple-value-list (tuatara.defaults::pdf-integer-at (octets-of "  12x") 0)))
  (false (tuatara.defaults::pdf-integer-at (octets-of "1234567890123456") 0))
  ;; values: a dictionary's entries, a reference's number, an array's items
  (let ((dictionary (tuatara.defaults::pdf-object-at (octets-of "<< /Type /Page /Kids [1 0 R 2 0 R] /Parent 3 0 R >>") 0)))
    (true (tuatara.defaults::pdf-dictionary-p dictionary))
    (is string= "/Page" (tuatara.defaults::pdf-get dictionary "/Type"))
    (is = 3 (tuatara.defaults::pdf-ref-p (tuatara.defaults::pdf-get dictionary "/Parent")))
    (is equal '((:ref 1 0) (:ref 2 0))
        (tuatara.defaults::pdf-array-items (tuatara.defaults::pdf-get dictionary "/Kids")))
    (is equal '("/Page") (tuatara.defaults::pdf-array-items "/Page"))
    (false (tuatara.defaults::pdf-get '(1 2) "/Type")))
  ;; an object as written: its stream as long as /Length says, else as far as endstream
  (let* ((octets (octets-of "%PDF-1.4" 10 "4 0 obj << /Length 5 >> stream" 13 10 "hello" 13 10 "endstream endobj" 10
                            "5 0 obj << /Length 99 >> stream" 10 "world" 13 10 "endstream" 10 "endobj"))
         (four (tuatara.defaults::pdf-indirect-object-at octets 9))
         (five-at (search (octets-of "5 0 obj") octets))
         (five (tuatara.defaults::pdf-indirect-object-at octets five-at)))
    (is = 4 (tuatara:pdf-indirect-get four :number))
    (is equalp (octets-of "hello")
        (subseq octets (tuatara:pdf-indirect-get four :stream-start) (tuatara:pdf-indirect-get four :stream-end)))
    (is equalp (octets-of "world")
        (subseq octets (tuatara:pdf-indirect-get five :stream-start) (tuatara:pdf-indirect-get five :stream-end)))
    (is = (length octets) (tuatara:pdf-indirect-get five :end))
    (is equal (list five-at 5 0)
        (multiple-value-list (tuatara.defaults::pdf-object-header-before octets (+ five-at 4))))
    (false (tuatara.defaults::pdf-indirect-object-at octets 0)))
  ;; streams decoded: each filter, filters in a row, PNG's predictor, a picture's data left as it is, the limit kept
  (is equalp (octets-of "Hello") (tuatara.defaults::pdf-ascii-hex-decoded (octets-of "48 65 6C6c6F>") 100))
  (is equalp (octets-of "Man ") (tuatara.defaults::pdf-ascii-85-decoded (octets-of "9jqo^~>") 100))
  (is equalp (octets-of "abcxxx") (tuatara.defaults::pdf-run-length-decoded (octets-of 2 "abc" 254 "x" 128) 100))
  (is equalp (octets-of 45 45 45 45 45 65 45 45 45 66)
      (tuatara.defaults::pdf-lzw-decoded (octets-of #x80 #x0B #x60 #x50 #x22 #x0C #x0C #x85 #x01) 100 1))
  (is equalp (octets-of "abcxxx")
      (tuatara.defaults::pdf-stream-octets '(("/Filter" "/AHx" "/RL")) (octets-of "02616263FE7880>")))
  (is equalp (octets-of 1 2 2 3)
      (tuatara.defaults::pdf-stream-octets '(("/Filter" . "/FlateDecode")
                                             ("/DecodeParms" ("/Predictor" . 12) ("/Columns" . 2)))
                                           (zlib-stored-octets (octets-of 2 1 2 2 1 1))))
  (is equalp '(#(255 216) "/DCTDecode")
      (multiple-value-list (tuatara.defaults::pdf-stream-octets '(("/Filter" . "/DCTDecode")) (octets-of 255 216))))
  (multiple-value-bind (data why) (tuatara.defaults::pdf-stream-octets '(("/Filter" . "/FlateDecode")) (zlib-stored-octets (make-array 2000 :element-type '(unsigned-byte 8) :initial-element 0)) :limit 1000)
    (false data)
    (true (search "more than" why)))
  (multiple-value-bind (data why) (tuatara.defaults::pdf-stream-octets '(("/F" . "elsewhere.dat")) (octets-of "x"))
    (false data)
    (true (search "another file" why)))
  ;; only the first octets wanted: a stream that decodes to more gives them, through Flate or a decoder of its own
  (let ((zeros (make-array 2000 :element-type '(unsigned-byte 8) :initial-element 7)))
    (multiple-value-bind (data why)
        (tuatara.defaults::pdf-stream-octets '(("/Filter" . "/FlateDecode")) (zlib-stored-octets zeros)
                                             :limit 8 :prefix t)
      (is equalp (subseq zeros 0 8) data)
      (false why))
    (is equalp (octets-of "abcx")
        (tuatara.defaults::pdf-stream-octets '(("/Filter" "/AHx" "/RL")) (octets-of "02616263FE7880>")
                                             :limit 4 :prefix t))
    (is equalp (octets-of "abcxxx")
        (tuatara.defaults::pdf-stream-octets '(("/Filter" "/AHx" "/RL")) (octets-of "02616263FE7880>")
                                             :limit 100 :prefix t)))
  ;; values read raw: a string kept as its octets, told from a name, an identifier that looks like UTF-16 whole
  (let ((dictionary (tuatara:pdf-raw-value-at (octets-of "<< /ID [<FEFFD800AB> (/Foo)] /N /Foo >>") 0)))
    (is equalp (octets-of #xFE #xFF #xD8 #x00 #xAB) (first (tuatara:pdf-get dictionary "/ID")))
    (is equalp (octets-of "/Foo") (second (tuatara:pdf-get dictionary "/ID")))
    (is string= "/Foo" (tuatara:pdf-get dictionary "/N")))
  (is string= "/Foo" (second (tuatara:pdf-get (tuatara:pdf-object-at (octets-of "<< /ID [<00> (/Foo)] >>") 0) "/ID")))
  ;; an object stream's objects
  (let* ((data (octets-of "7 0 8 8 (seven) (eight)"))
         (offsets (tuatara.defaults::pdf-object-stream-offsets '(("/N" . 2) ("/First" . 8)) data))
         (eight (tuatara.defaults::pdf-packed-object data offsets 8 :index 1 :in 6)))
    (is equalp #((7 . 8) (8 . 16)) offsets)
    (is string= "eight" (tuatara:pdf-indirect-get eight :value))
    (is = 6 (tuatara:pdf-indirect-get eight :packed-in))
    (is string= "seven" (tuatara:pdf-indirect-get (tuatara.defaults::pdf-packed-object data offsets 7 :index 1) :value))
    (false (tuatara.defaults::pdf-packed-object data offsets 9))
    (false (tuatara.defaults::pdf-object-stream-offsets '(("/N" . 2) ("/First" . 99)) data)))
  ;; a header after other octets, as a PDF may have; a text naming %PDF- is still text
  (is = 10 (tuatara.io:pdf-header-at (octets-of "junk junk" 10 "%PDF-1.4" 10)))
  (false (tuatara.io:pdf-header-at (octets-of "say %PDF- here")))
  (false (tuatara.io:pdf-header-at (octets-of (make-string 1100 :initial-element #\x) "%PDF-1.4")))
  (is eq :pdf (nth-value 1 (tuatara.io:octets-kind (octets-of "MIME junk" 10 "%PDF-1.4" 10 "%" 0 226 10))))
  (is string= "PDF document, version 1.4"
      (tuatara.io:octets-kind (octets-of "MIME junk" 10 "%PDF-1.4" 10 "%" 0 226 10)))
  (false (eq :pdf (nth-value 1 (tuatara.io:octets-kind (octets-of "Notes: a PDF begins %PDF-1.7 as a rule" 10))))))

(defun two-saves-pdf ()
  "A PDF saved twice, with each part's offset: the octets, and an alist of
:CATALOG, :STREAM, :XREF, :STARTXREF, :EOF, :CHANGED, :XREF-2 and :EOF-2 to
where each begins."
  (let ((parts '()) (out (make-string-output-stream)) (at 0))
    (flet ((put (key text)
             (when key (push (cons key at) parts))
             (write-string text out)
             (incf at (length text))))
      (put nil (format nil "%PDF-1.4~%"))
      (put :catalog (format nil "1 0 obj << /Type /Catalog >> endobj~%"))
      (put :stream (format nil "2 0 obj << /Length 16 >> stream~%9 0 obj 1 endobj~%endstream endobj~%"))
      (put :xref (format nil "xref~%0 3~%0000000000 65535 f ~%~10,'0d 00000 n ~%~10,'0d 00000 n ~%"
                         (cdr (assoc :catalog parts)) (cdr (assoc :stream parts))))
      (put nil (format nil "trailer << /Size 3 /Root 1 0 R >>~%"))
      (put :startxref (format nil "startxref~%~d~%" (cdr (assoc :xref parts))))
      (put :eof (format nil "%%EOF~%"))
      (put :changed (format nil "1 0 obj << /Type /Catalog /Lang (mi) >> endobj~%"))
      (put :xref-2 (format nil "xref~%0 1~%0000000000 65535 f ~%1 1~%~10,'0d 00000 n ~%" (cdr (assoc :changed parts))))
      (put nil (format nil "trailer << /Size 3 /Prev ~d >>~%startxref~%" (cdr (assoc :xref parts))))
      (put nil (format nil "~d~%" (cdr (assoc :xref-2 parts))))
      (put :eof-2 (format nil "%%EOF~%"))
      (values (octets-of (get-output-stream-string out)) parts))))

(define-test (metadata pdf-saves-read)
  ;; a PDF saved twice: its objects in the order written, none read from inside a stream's octets
  (multiple-value-bind (octets parts) (two-saves-pdf)
    (flet ((at (key) (cdr (assoc key parts))))
      (let ((written '()))
        (is eq nil (tuatara:map-pdf-written-objects (lambda (object) (push object written) nil) octets))
        (is equal '(1 2 1) (mapcar (lambda (o) (tuatara:pdf-indirect-get o :number)) (reverse written)))
        (is equal (list (at :catalog) (at :stream) (at :changed))
            (mapcar (lambda (o) (tuatara:pdf-indirect-get o :at)) (reverse written)))
        (is eq :first (tuatara:map-pdf-written-objects (constantly :first) octets)))
      ;; each save's %%EOF and where its line ends, and the section its startxref names
      (is equal (list (cons (at :eof) (+ (at :eof) 6)) (cons (at :eof-2) (length octets)))
          (tuatara:pdf-eof-lines octets))
      (is equal (list (at :xref) (at :startxref)) (multiple-value-list (tuatara:pdf-startxref octets :end (at :eof))))
      (is = (at :xref-2) (tuatara:pdf-startxref octets))
      (false (tuatara:pdf-startxref octets :end (at :startxref)))
      ;; the cross-reference tables: their entries, how they ended, the trailer after them
      (let ((rows '()))
        (multiple-value-bind (ending trailer)
            (tuatara:map-pdf-cross-reference-table (lambda (&rest row) (push row rows) nil) octets (at :xref))
          (is eq :end ending)
          (is = 3 (tuatara:pdf-get trailer "/Size"))
          (is equal `((0 0 65535 :free) (1 ,(at :catalog) 0 :used) (2 ,(at :stream) 0 :used)) (reverse rows))))
      (let ((rows '()))
        (is eq :end
            (tuatara:map-pdf-cross-reference-table (lambda (&rest row) (push row rows) nil) octets (at :xref-2)))
        (is equal `((0 0 65535 :free) (1 ,(at :changed) 0 :used)) (reverse rows)))
      (is eq :stopped (tuatara:map-pdf-cross-reference-table (constantly t) octets (at :xref)))
      (false (tuatara:map-pdf-cross-reference-table (constantly nil) octets (at :catalog)))))
  ;; tables that do not make sense: cut short, an entry that is none, a count no file holds
  (is eq :cut-short (tuatara:map-pdf-cross-reference-table (constantly nil) (octets-of "xref 0 x") 0))
  (let ((octets (octets-of "xref" 10 "0 2" 10 "0000000000 65535 f " 10 "trailer << >>")))
    (is equal (list :unreadable nil (search (octets-of " " 10 "trailer") octets))
        (multiple-value-list (tuatara:map-pdf-cross-reference-table (constantly nil) octets 0))))
  (is eq :unreadable (tuatara:map-pdf-cross-reference-table (constantly nil) (octets-of "xref 0 999999999999999 ") 0))
  ;; a dictionary's entries, with where each key and value end
  (let ((octets (octets-of "  << /A 1 /B (two) >> x")) (entries '()))
    (is equal '(2 19)
        (multiple-value-list (tuatara:map-pdf-dictionary (lambda (&rest entry) (push entry entries)) octets 0)))
    (is equal '(("/A" 1 7 9) ("/B" "two" 12 18)) (reverse entries)))
  (false (tuatara:map-pdf-dictionary (constantly nil) (octets-of "<< /A 1") 0))
  (false (tuatara:map-pdf-dictionary (constantly nil) (octets-of "<< 1 2 >>") 0))
  (false (tuatara:map-pdf-dictionary (constantly nil) (octets-of "[ 1 2 ]") 0)))

(defun content-operators (text &rest keys)
  "The operators MAP-PDF-CONTENT reads in TEXT, with KEYS: each (OPERATOR
OPERANDS FROM END), and how many it counted, as two values."
  (let ((out '()))
    (let ((count (apply #'tuatara:map-pdf-content (lambda (&rest operator) (push operator out)) (octets-of text) keys)))
      (values (reverse out) count))))

(define-test (metadata pdf-content-read)
  ;; a page's operators with their operands, where they begin and end; nothing run
  (is equalp '(("q" () 0 1) ("cm" (1 0 0 1 72 720.5d0) 2 21) ("Tf" ("/F1" 12) 22 31)
               ("Tj" (#(72 105 41)) 32 43) ("TJ" ((#(97) -20 #(98))) 44 60) ("d0" (:true :false :null) 61 79))
      (content-operators "q 1 0 0 1 72 720.5 cm /F1 12 Tf (Hi\\051) Tj [(a) -20 (b)] TJ true false null d0"))
  (is equalp '(("Tj" (#(171 205)) 0 10)) (content-operators "<AB CD> Tj"))
  (is equalp '(("gs" ((("/CA" . 0.5d0))) 0 15)) (content-operators "<< /CA .5 >> gs"))
  ;; an inline picture: its dictionary, its data passed over to an EI standing alone
  (is equalp '(("BI" ((("/W" . 2) ("/H" . 1))) 0 23) ("Q" () 24 25)) (content-operators "BI /W 2 /H 1 ID xEIx EI Q"))
  ;; held to a count, and files made to mislead read to their end
  (is = 5 (nth-value 1 (content-operators (format nil "~v@{~a ~:*~}" 100 "0 0 m") :limit 5)))
  (is = 1 (nth-value 1 (content-operators (concatenate 'string (make-string 5000 :initial-element #\[)
                                                       (make-string 5000 :initial-element #\]) " x"))))
  (is = 0 (nth-value 1 (content-operators "1 2 (never closed Tj")))
  (is = 0 (nth-value 1 (content-operators "1 2 <never closed Tj")))
  (is = 1 (nth-value 1 (content-operators "BI /W 2 ID no end")))
  (is = 1 (nth-value 1 (content-operators "BI /W")))
  (is = 1 (nth-value 1 (content-operators "BI /W  "))))

;;; Sound and video

(define-test (metadata id3-v2.4-extended-header)
  ;; version 2.4: the extended header's synchsafe size takes in its own four octets
  (let* ((frame (octets-of "TIT2" 0 0 0 9 0 0 3 "Kea call"))
         (tag (octets-of 0 0 0 6 1 0 frame))
         (size (length tag))
         (octets (octets-of "ID3" 4 0 #x40 0 0 (ldb (byte 7 7) size) (ldb (byte 7 0) size) tag)))
    (true (search "- Title :: Kea call" (format nil "~{~a~}" (tuatara.defaults::sound-metadata octets))))))

(define-test (metadata id3-several-values-joined)
  ;; a version 2.4 text frame keeping two values apart by NUL shows both, joined by /, in UTF-8, Latin-1 and UTF-16
  (loop for (encoding . data) in (list (list* 3 (coerce (octets-of "A" 0 "B" 0) 'list))
                                       (list* 0 (coerce (octets-of "A" 0 "B") 'list))
                                       (list 1 #xFF #xFE 65 0 0 0 #xFF #xFE 66 0))
        do (let* ((frame (apply #'octets-of "TPE1" 0 0 0 (1+ (length data)) 0 0 encoding data))
                  (size (length frame))
                  (octets (octets-of "ID3" 4 0 0 0 0 (ldb (byte 7 7) size) (ldb (byte 7 0) size) frame)))
             (true (search "- Artist :: A/B" (format nil "~{~a~}" (tuatara.defaults::sound-metadata octets)))
                   "encoding ~d" encoding))))

(define-test (metadata sound-and-video-read)
  (with-test-directory (dir)
    ;; MP3: ID3 version 2.3 at its start, version 1 at its end
    (flet ((frame (id data) (octets-of id (be-octets (length data) 4) 0 0 data)))
      (let* ((frames (octets-of (frame "TIT2" (octets-of 0 "Kea call"))
                                (frame "TPE1" (octets-of 1 #xFF #xFE "A" 0 "n" 0 "a" 0))
                                (frame "COMM" (octets-of 0 "eng" 0 "Recorded at dawn"))
                                (frame "TXXX" (octets-of 0 "Place" 0 "Arthur's Pass"))
                                (frame "APIC" (octets-of 0 "image/png" 0 3 0 1 2 3 4))))
             (size (length frames))
             (mp3 (write-test-octets-file
                   (merge-pathnames "kea.mp3" dir)
                   (octets-of "ID3" 3 0 0 (ldb (byte 7 21) size) (ldb (byte 7 14) size) (ldb (byte 7 7) size) (ldb (byte 7 0) size)
                              frames #xFF #xFB #x90 0 (make-array 200
                                                                  :element-type '(unsigned-byte 8)
                                                                  :initial-element 0)
                              "TAG"
                              (octets-of "Old title"
                                         (make-array 21 :element-type '(unsigned-byte 8) :initial-element 0))
                              (make-array 95 :element-type '(unsigned-byte 8) :initial-element 0))))
             (note (metadata-of mp3)))
        (note-has note "* ID3 tags")
        (note-has note "- Title :: Kea call")
        (note-has note "- Artist :: Ana")
        (note-has note "- Comment :: Recorded at dawn")
        (note-has note "- TXXX :: Place: Arthur's Pass")
        (note-has note "- Picture :: 17 octets of a picture kept inside it")
        (note-has note "- Title (ID3v1) :: Old title")))
    ;; FLAC: its length and comments
    (let* ((comments (octets-of (le-octets 7 4)
                                "Kea rec"
                                (le-octets 2 4)
                                (le-octets 10 4)
                                "TITLE=Dawn"
                                (le-octets 13 4)
                                "ARTIST=Ana W."))
           (info (octets-of (be-octets 0 4) (be-octets 0 3) (be-octets 0 3)
                            (be-octets (logior (ash 44100 44) (ash 1 41) (ash 15 36) 441000) 8)
                            (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
           (flac (write-test-octets-file (merge-pathnames "kea.flac" dir)
                                         (octets-of "fLaC" 0 (be-octets (length info) 3) info #x84 (be-octets (length comments) 3) comments)))
           (note (metadata-of flac)))
      (note-has note "- Length :: 10.0 seconds, 44,100 samples a second")
      (note-has note "- Made by :: Kea rec")
      (note-has note "- TITLE :: Dawn")
      (note-has note "- ARTIST :: Ana W."))
    ;; a phone's video: its movie header's times and length, its place, maker and model as keyed items
    (let* ((mvhd (box "mvhd" 0 0 0 0 (be-octets 3855888000 4) (be-octets 3855888060 4) (be-octets 600 4) (be-octets 7200 4)
                      (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)))
           (udta (box "udta" (box "©xyz" (be-octets 18 2) (be-octets #x15c7 2) "-41.2865+174.7762/")))
           (keys (box "keys" 0 0 0 0 (be-octets 2 4)
                      (be-octets 44 4) "mdta" "com.apple.quicktime.location.ISO6709"
                      (be-octets 33 4) "mdta" "com.apple.quicktime.model"))
           (ilst (box "ilst" (box (be-octets 2 4) (box "data" (be-octets 1 4) (be-octets 0 4) "Kea Phone 9"))))
           (meta (box "meta" (box "hdlr" 0 0 0 0 (be-octets 0 4) "mdta" (be-octets 0 12) 0) keys ilst))
           (mov (write-test-octets-file (merge-pathnames "kea.mov" dir)
                                        (octets-of (box "ftyp" "qt  " (be-octets 0 4) "qt  ")
                                                   (box "moov" mvhd udta meta))))
           (note (metadata-of mov)))
      (note-has note "* What the video or sound says of itself")
      (note-has note "- Brand :: qt")
      (note-has note "- Made (its movie header) :: 2026-03-09")
      (note-has note "- Length :: 12.0 seconds")
      (note-has note "- Position (eng) :: -41.2865+174.7762/")
      (note-has note "- com.apple.quicktime.model :: Kea Phone 9"))))

;;; Office files, the command, files made to mislead

(define-test (metadata office-and-command)
  (with-test-directory (dir)
    (let* ((xlsx (write-office-test-file (merge-pathnames "birds.xlsx" dir) *xlsx-test-parts*))
           (note (metadata-of xlsx)))
      (note-has note "* About this workbook")
      (note-has note "- Made by :: Bo Kaikoura")
      (false (search "* Sheet 1" note)))
    ;; M-x show-file-metadata in a buffer visiting the file: its own buffer, read in the background, the file's
    ;; access time as it was
    (let ((path (write-test-octets-file (merge-pathnames "kea.jpg" dir) (jpeg-test-octets))))
      (sb-posix:utimes path 946681200 946681200)
      (docx-session path (list (format nil "M-x ~a RET" (rimu-typed "show-file-metadata")) ""))
      (let ((visited (tuatara.buffer:find-buffer "kea.jpg")))
        (when visited (tuatara.buffer:kill-buffer visited)))
      (let ((shown (tuatara.buffer:find-buffer "*Metadata: kea.jpg*")))
        (true shown)
        (when shown
          ;; the day in the zone the test runs in
          (note-has (tuatara.buffer:buffer-string shown)
                    (multiple-value-bind (s m h day month year) (decode-universal-time (+ 946681200 2208988800))
                      (declare (ignore s m h))
                      (format nil "- Accessed :: ~d-~2,'0d-~2,'0d" year month day)))
          (note-has (tuatara.buffer:buffer-string shown) "- Make :: Kea Cameras")
          (true (tuatara.buffer:buffer-local shown :read-only))
          (tuatara.buffer:kill-buffer shown)))
      (is = 946681200 (sb-posix:stat-atime (sb-posix:stat path))))))

(define-test (metadata office-read-shut-in)
  ;; what an Office file says of itself is read shut in, on the file opened, whatever is put at its path
  ;; meanwhile; the editor never reads it by its name
  (with-test-directory (dir)
    (let ((xlsx (write-office-test-file (merge-pathnames "birds.xlsx" dir) *xlsx-test-parts*))
          (calls '()))
      (sb-int:encapsulate 'tuatara.packages:sandbox-call 'recorded
                          (lambda (function name inputs directory &rest more)
                            (declare (ignore function more))
                            (push (list name inputs) calls)
                            (rename-file xlsx (merge-pathnames "kept.xlsx" dir))
                            (alexandria:write-string-into-file "put in its place" xlsx)
                            (values (tuatara.defaults::office-about-shut-in
                                     (list (format nil "/proc/self/fd/~d" (first inputs))) directory :xlsx)
                                    nil :done 0)))
      (unwind-protect
           (let ((note (metadata-of xlsx)))
             (note-has note "* About this workbook")
             (note-has note "- Made by :: Bo Kaikoura"))
        (sb-int:unencapsulate 'tuatara.packages:sandbox-call 'recorded))
      (is = 1 (length calls))
      (is eq 'tuatara.defaults::office-about-shut-in (first (first calls)))
      (true (integerp (first (second (first calls))))))))

(define-test (metadata office-not-read-here-when-safe)
  ;; with no sandbox, a file asked about from a list opened safely is never read by the Office reader in the
  ;; editor; one not from outside and not asked about safely is
  (with-test-directory (dir)
    (let ((xlsx (write-office-test-file (merge-pathnames "birds.xlsx" dir) *xlsx-test-parts*))
          (list (tuatara.buffer:make-buffer "*safe list*" :text ""))
          (read 0))
      (setf (tuatara.io:safe-visit-p list) t)
      (sb-int:encapsulate 'tuatara.packages:sandbox-call 'missing
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (values nil "no sandbox here" :unavailable 0)))
      (sb-int:encapsulate 'tuatara.defaults::office-about 'counted
                          (lambda (function &rest arguments) (incf read) (apply function arguments)))
      (unwind-protect
           (progn
             (false (tuatara:read-here-p xlsx list))
             (true (tuatara:read-here-p xlsx))
             (tuatara.defaults::install-metadata)
             (tuatara.defaults::file-metadata-note xlsx :safe (not (tuatara:read-here-p xlsx list)))
             (is = 0 read)
             (note-has (tuatara.defaults::file-metadata-note xlsx) "- Made by :: Bo Kaikoura")
             (is = 1 read))
        (sb-int:unencapsulate 'tuatara.packages:sandbox-call 'missing)
        (sb-int:unencapsulate 'tuatara.defaults::office-about 'counted)
        (tuatara.buffer:kill-buffer list)))))

(define-test (metadata exif-tags-for-packages)
  ;; a package reads EXIF as fields, within the bounds it gives, never parsing the note's words back
  (let* ((octets (jpeg-test-octets))
         (end (+ 12 (length *exif-test-tiff*)))
         (tags (tuatara:exif-tags octets :start 12 :end end)))
    (is string= "Kea Cameras" (tuatara:exif-tag tags :image #x010F))
    (is equal '(0 4321 nil) (multiple-value-list (tuatara:exif-thumbnail-place tags)))
    (true (< (length (tuatara:exif-tags octets :start 12 :end 40)) (length tags)) "cut at END")
    (is eq nil (tuatara:exif-tags octets :start 12 :end (+ 1 (length octets))))
    (is equal '(300 300) (tuatara:exif-resolution '((:image #x011a ((300 . 1))) (:image #x011b ((300 . 1)))
                                                    (:image #x0128 (2)))))
    (is eq nil (tuatara:exif-resolution tags))))

(define-test (metadata misleading-files)
  ;; loops, sizes past the end, counts in the millions: read as far as they make sense, never hanging
  (with-test-directory (dir)
    (let ((start (get-internal-real-time)))
      (flet ((note-of (name octets) (metadata-of (write-test-octets-file (merge-pathnames name dir) octets))))
        ;; EXIF whose parts lead to themselves, entries in their millions, offsets past the end
        (let ((loop-tiff (octets-of "II" 42 0 (le-octets 8 4) (le-octets 2 2)
                                    (le-octets #x8769 2) (le-octets 4 2) (le-octets 1 4) (le-octets 8 4)
                                    (le-octets #x010F 2) (le-octets 2 2) (le-octets 4000000 4) (le-octets 99999 4)
                                    (le-octets 8 4))))
          (note-has (note-of "loop.tif" loop-tiff) "* The file")
          (note-has (note-of "many.jpg" (octets-of #xFF #xD8 #xFF #xE1 #xFF #xFF "Exif" 0 0 "II" 42 0 (le-octets 8 4) (le-octets 65535 2))) "* The file"))
        ;; a PDF whose information names itself, and whose strings never close
        (note-has (note-of "self.pdf" (octets-of "%PDF-1.4" 10 "3 0 obj 3 0 R endobj trailer << /Info 3 0 R >> %%EOF"))
             "- PDF version :: 1.4")
        (note-has (note-of "open.pdf"
                    (octets-of "%PDF-1.4" 10 "3 0 obj << /Title (((((never closed" 10 "trailer << /Info 3 0 R >>"))
             "* What the PDF says of itself")
        ;; boxes of no size, of sizes past the end; an ID3 tag longer than the file
        (note-has (note-of "boxes.mp4"
                    (octets-of (box "ftyp" "isom" (be-octets 0 4)) (be-octets 0 4) "moov" (be-octets 999999 4) "mvhd"))
                  "- Brand :: isom")
        (note-has (note-of "tag.mp3" (octets-of "ID3" 4 0 0 127 127 127 127 "TIT2" (be-octets 999999 4) 0 0 0 "x"))
                  "* The file")
        ;; a PNG whose chunk says it is larger than the file
        (note-has (note-of "big.png" (octets-of #x89 "PNG" 13 10 26 10 (be-octets #x7FFFFFFF 4) "tEXt" "x"))
                  "* The file"))
      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
      (true (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second))))))

(define-test (metadata exif-fields-bounded)
  ;; a thousand fields each claiming most of the file are kept to their first 4 KB, not copied whole each time
  (let* ((size (* 256 1024))
         (octets (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
    (replace octets (octets-of "II" 42 0 (le-octets 8 4) (le-octets 1000 2)))
    (dotimes (i 1000)
      (replace octets
               (octets-of (le-octets #x9286 2) (le-octets 7 2) (le-octets (- size 16) 4) (le-octets 0 4))
               :start1 (+ 10 (* 12 i))))
    (let ((fields (tuatara.defaults::exif-read octets 0)))
      (is = 1000 (length fields))
      (true (every (lambda (field) (<= (length (third field)) 4096)) fields)))))

;;; OpenPGP

(defun openpgp-test-packet (tag body)
  "An OpenPGP packet of TAG holding BODY (octets), in the new form, its length in one octet."
  (octets-of (logior #xC0 tag) (length body) body))

(define-test (metadata openpgp-read)
  (with-test-directory (dir)
    (let* ((zeros (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
           (salt (make-array 16 :element-type '(unsigned-byte 8) :initial-element 7))
           (fingerprint (octets-of (be-octets #xA1B2C3D4E5F60718 8)
                                   (make-array 24 :element-type '(unsigned-byte 8) :initial-element 9)))
           (packets (octets-of
                     ;; to an RSA key, the old form of header; to a key its sender left out; to a version 6 key
                     (octets-of #x84 13 3 (be-octets #x0123456789ABCDEF 8) 1 0 8 #xAB)
                     (openpgp-test-packet 1 (octets-of 3 zeros 18 0 8 #xCD))
                     (openpgp-test-packet 1 (octets-of 6 33 6 fingerprint 25 1 2 3))
                     ;; passphrases: iterated and salted SHA-512; Argon2
                     (openpgp-test-packet 3 (octets-of 4 9 3 10 (subseq salt 0 8) #xFF))
                     (openpgp-test-packet 3 (octets-of 6 23 9 2 20 4 salt 1 4 21 1 2))
                     ;; the data, authenticated
                     (openpgp-test-packet 18 (octets-of 2 9 2 6 1 2 3))))
           (path (write-test-octets-file (merge-pathnames "secret.gpg" dir) packets))
           (note (metadata-of path)))
      (true (eq :openpgp (nth-value 1 (tuatara.io:octets-kind packets))))
      (note-has note "OpenPGP encrypted message")
      (note-has note "* Encryption (OpenPGP)")
      (note-has note "- Encrypted to :: 3 keys")
      (note-has note "- Passphrase :: yes, any of 2")
      (note-has note "- Key 1 :: 0123456789ABCDEF, RSA: owner not looked up (*metadata-look-up-key-owners*)")
      (note-has note "- Key 2 :: hidden: the sender left its ID out, ECDH")
      (note-has note "- Key 3 :: A1B2C3D4E5F60718 (fingerprint A1B2C3D4E5F60718")
      (note-has note ", X25519: owner not looked up")
      (note-has note "- Passphrase 1 :: AES-256, the passphrase made a key by SHA-512, salted and repeated, 65,011,712 octets hashed")
      (note-has note "- Passphrase 2 :: AES-256, the passphrase made a key by Argon2, 1 pass, 4 lanes, 2 GiB of memory")
      (note-has note "- Modification check :: authenticated encryption: AES-256, OCB")
      ;; armoured, with its headers; the same packets read
      (let* ((armoured (format nil "-----BEGIN PGP MESSAGE-----~%Comment: from the field~%~%~a~%=abcd~%-----END PGP MESSAGE-----~%"
                               (base64-of packets)))
             (note (metadata-of (write-test-octets-file (merge-pathnames "secret.asc" dir) (octets-of armoured)))))
        (note-has note "OpenPGP encrypted message, armoured")
        (note-has note "- Encrypted to :: 3 keys")
        (note-has note "- Armour header Comment :: from the field"))
      ;; cut short, or an old packet without a modification check
      (note-has (metadata-of (write-test-octets-file (merge-pathnames "cut.gpg" dir) (subseq packets 0 20)))
                "- Modification check :: not reached")
      (let ((old (write-test-octets-file (merge-pathnames "old.gpg" dir)
                                         (octets-of (openpgp-test-packet 3 (octets-of 4 3 0 1))
                                                    (openpgp-test-packet 9 (octets-of 1 2 3))))))
        (note-has (metadata-of old) "the passphrase made a key by MD5 of the passphrase alone, no salt: weak")
        (note-has (metadata-of old) "- Modification check :: none: an old form")
        ;; nothing asked of a file that names no key
        (let ((tuatara-user:*metadata-look-up-key-owners* :ask))
          (false (tuatara.defaults::look-up-key-owners-p old))))
      ;; armour with nothing after its first line
      (note-has (metadata-of (write-test-octets-file (merge-pathnames "bare.asc" dir)
                                                     (octets-of "-----BEGIN PGP MESSAGE-----")))
                "- Modification check :: not reached")
      ;; other files are not taken for one
      (false (eq :openpgp (nth-value 1 (tuatara.io:octets-kind (octets-of #x84 2 9 9))))))))

(defun base64-of (octets)
  "OCTETS in base64, without line breaks."
  (let ((letters "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (s)
      (loop for i from 0 below (length octets) by 3
            for n = (min 3 (- (length octets) i))
            for bits = (loop for k below 3 sum (ash (if (< k n) (aref octets (+ i k)) 0) (* 8 (- 2 k))))
            do (loop for k below 4
                     do (write-char (if (<= k n) (char letters (ldb (byte 6 (* 6 (- 3 k))) bits)) #\=) s))))))

(define-test (metadata openpgp-key-owners)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (path (namestring (gpg-test-file (merge-pathnames "plans.gpg" dir) "plans" :key key :passphrase "kea"))))
          (tuatara.defaults::install-metadata)
          (let ((note (tuatara.defaults::file-metadata-note path :look-up-keys t)))
            (note-has note "- Passphrase :: yes")
            (note-has note ": Kea Taranaki <kea@example.org>"))
          (let ((tuatara-user:*metadata-look-up-key-owners* nil))
            (false (tuatara.defaults::look-up-key-owners-p path)))
          (let ((tuatara-user:*metadata-look-up-key-owners* t))
            (true (tuatara.defaults::look-up-key-owners-p path))))
        ;; asked by M-x show-file-metadata, the answer y: a key not in the keyring said to be so
        (let ((path (write-test-octets-file (merge-pathnames "message.dat" dir)
                                            (octets-of (openpgp-test-packet 1 (octets-of 3 (be-octets #x0123456789ABCDEF 8) 1 0 8 #xAB))
                                                       (openpgp-test-packet 18 (octets-of 1 2 3)))))
              (tuatara-user:*metadata-look-up-key-owners* :ask))
          (let ((f (docx-session path (list (format nil "M-x ~a RET" (rimu-typed "show-file-metadata")) "y RET" ""))))
            (true (tuatara.frontend.fake:fake-frame-showing f "Look up whose keys it is encrypted to?")))
          (let ((shown (tuatara.buffer:find-buffer "*Metadata: message.dat*")))
            (true shown)
            (when shown
              (note-has (tuatara.buffer:buffer-string shown) "- Key 1 :: 0123456789ABCDEF, RSA: not in your keyring")
              (tuatara.buffer:kill-buffer shown)))
          (let ((visited (tuatara.buffer:find-buffer "message.dat")))
            (when visited (tuatara.buffer:kill-buffer visited)))))))

(define-test (metadata part-failure-reported)
  ;; a reader that breaks gives a section saying what could not be read, and the failure is in
  ;; the debug log while debug mode is on
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (let ((sections (tuatara.defaults::metadata-part (error "a reader broke"))))
           (true (search "could not be read" (first sections)) "~s" sections)
           (true (search "a reader broke" (first sections)) "~s" sections))
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (princ-to-string (fourth report)))))
           (true (find-if (lambda (text) (search "reading what a file says of itself failed: a reader broke" text))
                          texts)
                 "~s" texts)))
    (drain-debug-reports)))

(define-test (metadata lzw-clear-code-forgets-the-table)
  ;; after a clear code the table holds only the 258 standard codes: a code one past them is the one being made
  ;; (the previous text and its first octet), never what it stood for before the clear
  (let ((bits 0) (count 0) (out '()))
    (dolist (code '(256 65 66 258 256 65 258 257))
      (setf bits (logior (ash bits 9) code) count (+ count 9))
      (loop while (>= count 8)
            do (push (ldb (byte 8 (- count 8)) bits) out) (decf count 8)))
    (when (plusp count) (push (ash (ldb (byte count 0) bits) (- 8 count)) out))
    (is string= "ABABAAA"
        (map 'string #'code-char (tuatara.defaults::pdf-lzw-decoded
                                  (coerce (nreverse out) '(simple-array (unsigned-byte 8) (*))) 1000 1)))))

(define-test (metadata pdf-long-array-passed-over)
  ;; an array longer than the items kept is read to its closing bracket, so that the dictionary around it goes on
  (let* ((tuatara.defaults::*pdf-item-limit* 1000)
         (text (format nil "[~{~d ~}] /Next" (loop for i below 1005 collect i)))
         (octets (map '(simple-array (unsigned-byte 8) (*)) #'char-code text)))
    (multiple-value-bind (items end) (tuatara.defaults::pdf-array-at octets 0 0)
      (is = tuatara.defaults::*pdf-item-limit* (length items))
      (is = (1+ (position #\] text)) end))))

(define-test (metadata short-structures-leave-the-rest)
  ;; a structure cut short by the file's end, or shorter than it should be, is left out, the rest still read
  (finish (tuatara.defaults::sound-metadata (octets-of "fLaC" #x80 0 0 4 1 2 3 4)))
  (let* ((frame (octets-of "COMM" 0 0 0 2 0 0 0 65))
         (size (length frame))
         (octets (octets-of "ID3" 3 0 0 0 0 (ldb (byte 7 7) size) (ldb (byte 7 0) size) frame)))
    (finish (tuatara.defaults::sound-metadata octets)))
  ;; a size line of three numbers is no picture, not an error
  (false (tuatara.defaults::decoded-image (octets-of "P6" 10 "2 2 7" 10 "255" 10 (make-array 12 :initial-element 0)))))

(define-test (metadata long-sound-texts-cut)
  ;; a text of a sound file claiming much of the file is made into a string no longer than texts are kept
  (let* ((text (make-string 20000 :initial-element #\a))
         (frame (octets-of "TIT2" (be-octets (1+ (length text)) 4) 0 0 0 text))
         (size (length frame))
         (octets (octets-of "ID3" 3 0 0 (ldb (byte 7 21) size) (ldb (byte 7 14) size) (ldb (byte 7 7) size)
                            (ldb (byte 7 0) size) frame))
         (longest 0))
    (sb-int:encapsulate 'tuatara.defaults::id3-text 'longest
                        (lambda (function &rest arguments)
                          (let ((made (apply function arguments)))
                            (setf longest (max longest (length made)))
                            made)))
    (unwind-protect (true (search "aaaa" (format nil "~{~a~}" (tuatara.defaults::sound-metadata octets))))
      (sb-int:unencapsulate 'tuatara.defaults::id3-text 'longest))
    (true (< longest 5000))))

(define-test (metadata pdf-info-read-once-for-its-fields)
  ;; the fields asked for one after another of the same program's text are read from it once
  (let ((info (format nil "Title:          Kea~%Pages:          2~%Encrypted:      no~%Page size:      612 x 792 pts"))
        (reads 0))
    (sb-int:encapsulate 'tuatara.defaults::info-fields 'counted
                        (lambda (old text) (incf reads) (funcall old text)))
    (unwind-protect
         (progn (is equal "2" (tuatara.defaults::info-field info "Pages"))
                (is equal "no" (tuatara.defaults::info-field info "Encrypted"))
                (is equal "612 x 792 pts" (tuatara.defaults::info-field info "Page size"))
                (false (tuatara.defaults::info-field info "JavaScript")))
      (sb-int:unencapsulate 'tuatara.defaults::info-fields 'counted))
    (is = 1 reads)))

(define-test (metadata pdf-info-fields-kept-to-their-lines)
  ;; a line break in a PDF's title is written out in the title's line, never a line of its own that could pass
  ;; for another field
  (let ((lines (tuatara.defaults::info-fields
                (format nil "Title:          Kea~%Producer:       forged~%Producer:       Real~%Pages:          2"))))
    (is = 3 (length lines))
    (true (search "Real" (second lines))))
  (let ((lines (tuatara.defaults::info-fields (format nil "Title:          Kea~%a second line~%Pages:          2"))))
    (is = 2 (length lines))
    (true (search "a second line" (first lines)))
    (finish (tuatara.defaults::heif-metadata (octets-of (be-octets 20 4) "meta" 0 0 0 0 (be-octets 8 4) "iinf")))))

(define-test (metadata pdf-info-words-pass-for-no-found-field)
  ;; lines in a PDF's title and author named as fields pdfinfo finds itself, later in its order than the
  ;; title, or as the title: each stays part of the field it is in, what pdfinfo found read from its own lines
  (let* ((title "Kea\\nPages: 999\\nJavaScript: yes\\nEncrypted: yes\\nPDF version: 9.9\\nPage size: 1 x 1 pts")
         (octets (pdf-with-table
                  (list '(1 . "<< /Type /Catalog /Pages 2 0 R >>") '(2 . "<< /Type /Pages /Kids [3 0 R] /Count 1 >>")
                        '(3 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 300 200] >>")
                        (cons 6 (format nil "<< /Title (~a) /Author (Ruru\\nTitle: forged) >>" title))))))
    (flet ((check (info)
             (let ((fields (tuatara.defaults::info-fields info)))
               (is equal "1" (tuatara.defaults::info-field info "Pages"))
               (is equal "no" (tuatara.defaults::info-field info "JavaScript"))
               (is equal "no" (tuatara.defaults::info-field info "Encrypted"))
               (is equal '(300 200) (tuatara.defaults::page-pixels info 300 200))
               (is = 1 (count-if (lambda (field) (uiop:string-prefix-p "Pages:" field)) fields))
               (is = 1 (count-if (lambda (field) (uiop:string-prefix-p "Title:" field)) fields))
               (true (search "PDF version: 9.9" (first fields)))
               (true (search "Title: forged" (second fields))))))
      ;; as pdfinfo writes it, the PDF's own words first
      (check (format nil "Title:           Kea~%Pages: 999~%JavaScript: yes~%Encrypted: yes~%PDF version: 9.9~%~
                          Page size: 1 x 1 pts~%Author:          Ruru~%Title: forged~%Custom Metadata: no~%~
                          Metadata Stream: no~%Tagged:          no~%UserProperties:  no~%Suspects:        no~%~
                          Form:            none~%JavaScript:      no~%Pages:           1~%Encrypted:       no~%~
                          Page size:       300 x 200 pts~%Page rot:        0~%File size:       0 bytes~%~
                          Optimized:       no~%PDF version:     1.7~%"))
      ;; and as the program itself prints it of a PDF made so, read in the sandbox
      (if (tuatara.io:sandbox-find-program "pdfinfo")
          (tuatara.io:call-with-memory-file
           "test pdf" octets
           (lambda (fd)
             (multiple-value-bind (text notes picture info) (tuatara.defaults::decode-pdf fd :text nil)
               (declare (ignore text picture))
               (false (find-if (lambda (note) (search "JavaScript" (car note))) notes))
               (false (find-if (lambda (note) (search "encrypted" (car note))) notes))
               (check info))))
          (skip "pdfinfo is not installed here" (true nil))))))

(define-test (metadata pdf-info-too-long-says-so)
  ;; a title longer than pdfinfo may print hides what it found after it: the notes say JavaScript and encryption
  ;; are not known rather than nothing
  (let ((octets (pdf-with-table
                 (list '(1 . "<< /Type /Catalog /Pages 2 0 R /OpenAction 4 0 R >>")
                       '(2 . "<< /Type /Pages /Kids [3 0 R] /Count 1 >>")
                       '(3 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 300 200] >>")
                       '(4 . "<< /S /JavaScript /JS (app.alert(1)) >>")
                       (cons 6 (format nil "<< /Title (~a) >>" (make-string 70000 :initial-element #\k)))))))
    (if (tuatara.io:sandbox-find-program "pdfinfo")
        (tuatara.io:call-with-memory-file
         "test pdf" octets
         (lambda (fd)
           (let ((notes (nth-value 1 (tuatara.defaults::decode-pdf fd :text nil))))
             (true (find-if (lambda (note) (and (search "JavaScript and encryption not known" (car note))
                                                (eq :warning (cdr note))))
                            notes)))))
        (skip "pdfinfo is not installed here" (true nil)))))

(define-test (metadata pdf-info-words-in-other-capitals)
  ;; the last lines of a PDF's title naming pdfinfo's own fields in other capitals stay the title's: the
  ;; JavaScript, encryption, pages and page size read are what pdfinfo found
  (let ((info (format nil "Title:           x~%PAGES: 9999~%PAGE SIZE: 1 x 1 pts~%ENCRYPTED: no~%JAVASCRIPT: no~%~
                           Custom Metadata: no~%Form:            none~%JavaScript:      yes~%Pages:           1~%~
                           Encrypted:       yes (print:yes copy:no change:no addNotes:no)~%~
                           Page size:       300 x 200 pts~%PDF version:     1.7~%")))
    (is equal "1" (tuatara.defaults::info-field info "Pages"))
    (is equal "yes" (tuatara.defaults::info-field info "JavaScript"))
    (true (uiop:string-prefix-p "yes" (tuatara.defaults::info-field info "Encrypted")))
    (is equal "300 x 200 pts" (tuatara.defaults::info-field info "Page size"))
    (true (search "JAVASCRIPT: no" (first (tuatara.defaults::info-fields info))))))

(define-test (metadata pdf-info-fields-read-past-new-ones)
  ;; a field a newer pdfinfo writes, at the end or among the others, is read past: what it found still read,
  ;; and the PDF's words still pass for none of it
  (let ((info (format nil "Title:           Kea~%Pages: 9~%JavaScript: no~%Custom Metadata: no~%Form:            none~%~
                           JavaScript:      yes~%Pages:           3~%Linearized:      no~%Encrypted:       yes~%~
                           Page size:       300 x 200 pts~%PDF version:     1.7~%Page labels:     none~%")))
    (is equal "3" (tuatara.defaults::info-field info "Pages"))
    (is equal "yes" (tuatara.defaults::info-field info "JavaScript"))
    (is equal "yes" (tuatara.defaults::info-field info "Encrypted"))
    (is equal "none" (tuatara.defaults::info-field info "Page labels"))
    (is = 1 (count-if (lambda (field) (uiop:string-prefix-p "Pages:" field)) (tuatara.defaults::info-fields info)))
    (true (search "Pages: 9" (first (tuatara.defaults::info-fields info))))))

(defun three-page-tiff (path)
  "Write a TIFF of three pages to PATH, with ImageMagick: 64 × 48 blue, 32 ×
24 purple, and the first again with a white square in its corner."
  (uiop:run-program (list "magick" "-size" "64x48" "xc:#336699" "(" "-size" "32x24" "xc:#993366" ")"
                          "(" "-size" "64x48" "xc:#336699" "-fill" "white" "-draw" "rectangle 0,0 20,20" ")"
                          "-compress" "none" (namestring path))))

(define-test (metadata tiff-pages-listed)
  ;; a TIFF's pages listed, each compared with the first, with a link that shows it
  (with-test-directory (dir)
    (let ((file (merge-pathnames "pages.tif" dir)))
      (three-page-tiff file)
      (let ((note (metadata-of (namestring file))))
        (note-has note "* Pictures inside")
        (note-has note "- Picture 1 :: page 1 of 3, 64 × 48; its directory at octet")
        (note-has note "the picture a viewer shows")
        (note-has note "- Picture 2 :: page 2 of 3, 32 × 24")
        (note-has note "differs from the picture shown in 100% of it")
        (note-has note "differs from the picture shown in 14% of it")
        (note-has note (format nil "[[file:~a::picture 3][show it]]" (namestring file)))))
    ;; no link is written that holds what the note does not show
    (dolist (character (list (code-char #x202E) (code-char 27)))
      (let ((file (sb-ext:native-namestring (merge-pathnames (format nil "kea~cgnp.tif" character) dir))))
        (three-page-tiff file)
        (let ((note (metadata-of file)))
          (note-has note "- Picture 3 :: ")
          (note-has note "(no link: the file's name holds characters that do not show)")
          (false (find character note)))))
    ;; one page: no section
    (let ((file (merge-pathnames "one.tif" dir)))
      (uiop:run-program (list "magick" "-size" "8x8" "xc:#336699" (namestring file)))
      (false (search "Pictures inside" (metadata-of (namestring file)))))))

(defun pdf-stream-object (text &optional (dictionary ""))
  "The body of a PDF object holding TEXT as its stream, DICTIONARY's entries besides its /Length."
  (format nil "<< /Length ~d ~a >>~%stream~%~a~%endstream" (length text) dictionary text))

(define-test (metadata tiff-pages-not-thumbnails)
  ;; a TIFF's second page is a page, listed under Pictures inside, not a thumbnail among its own tags
  (with-test-directory (dir)
    (let ((file (merge-pathnames "pages.tif" dir)))
      (three-page-tiff file)
      (let ((note (metadata-of (namestring file))))
        (note-has note "* EXIF (its own tags)")
        (false (search "(thumbnail)" note) "~a" note)))))

(define-test (metadata pdf-editing-data)
  ;; what Illustrator, Photoshop and others keep in a page's /PieceInfo: named and measured, Illustrator's own
  ;; file read for its creator, title and layers where it is plain or packed with zlib, never run
  (let* ((cr (string #\Return))
         (plain (format nil "%!PS-Adobe-3.0~a%%Creator: Adobe Illustrator(R) 24.0~a%%Title: (poster.ai)~a~
                             %AI5_FileFormat 14.0~a%AI5_BeginLayer~a1 1 1 1 0 0 1 0 79 128 255 0 50 Lb~a~
                             (Background) Ln~a%AI5_EndLayer--~a%AI5_BeginLayer~a(Hidden text) Ln~a"
                        cr cr cr cr cr cr cr cr cr cr))
         (packed (tuatara.io::zlib-deflate (octets-of (format nil "%AI5_BeginLayer~a(Packed layer) Ln~a" cr cr))))
         (hex (format nil "~a~{~2,'0x~}>" (tuatara.text:octets-hex (octets-of (format nil "%!PS-Adobe-3.0~a%AI12_CompressedData" cr)))
                      (coerce packed 'list)))
         (pdf (pdf-with-table
               (list '(1 . "<< /Type /Catalog /Pages 2 0 R >>")
                     '(2 . "<< /Type /Pages /Kids [3 0 R 4 0 R 5 0 R 6 0 R] /Count 4 >>")
                     '(3 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /PieceInfo << /Illustrator 7 0 R >> >>")
                     '(4 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /PieceInfo << /AdobePhotoshop << /LastModified (D:20201010120000Z) /Private << /Data 12 0 R >> >> >> >>")
                     '(5 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /PieceInfo << /Illustrator << /Private << /AIPrivateData1 13 0 R >> >> >> >>")
                     '(6 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /PieceInfo << /Illustrator << /Private << /AIPrivateData1 14 0 R >> >> >> >>")
                     '(7 . "<< /LastModified (D:20211111090000Z) /Private 8 0 R >>")
                     '(8 . "<< /CreatorVersion 24 /NumBlock 2 /AIPrivateData2 11 0 R /AIPrivateData1 10 0 R >>")
                     ;; the file's two parts, one name cut between them
                     (cons 10 (pdf-stream-object (subseq plain 0 200)))
                     (cons 11 (pdf-stream-object (subseq plain 200)))
                     (cons 12 (pdf-stream-object "8BIM private"))
                     (cons 13 (pdf-stream-object (format nil "%!PS-Adobe-3.0~a%AI24_ZStandard_Data(Unread) Ln~a" cr cr)))
                     (cons 14 (pdf-stream-object hex "/Filter /ASCIIHexDecode")))
               :trailer "/Root 1 0 R"))
         (note (format nil "~{~a~}" (tuatara.defaults::pdf-metadata pdf))))
    (note-has note "* Editing data kept inside it")
    (note-has note "- Page 1 :: Illustrator's own file, kept for editing: 2 parts,")
    (note-has note "written by Adobe Illustrator(R) 24.0, version 24, titled (poster.ai); last changed 2021-11-11")
    (note-has note "- Page 1, Illustrator's layers :: \"Background\", \"Hidden text\"")
    (note-has note "- Page 2 :: Photoshop's private data: 1 stream, 12 B, not read; last changed 2020-10-10")
    (note-has note "- Page 3 :: Illustrator's own file, kept for editing: 1 part,")
    (note-has note "compressed with Zstandard: its layers are not read")
    (false (search "Unread" note))
    (note-has note (format nil "- Page 4, Illustrator's layers :: \"Packed layer\"~%")))
  ;; a PDF keeping none: no section
  (false (search "Editing data" (format nil "~{~a~}" (tuatara.defaults::pdf-metadata
                                                        (pdf-with-table '((1 . "<< /Type /Catalog >>"))
                                                                        :trailer "/Root 1 0 R"))))))

(define-test (metadata pdf-cross-reference-read-once)
  ;; a PDF's note reads its cross-reference once, its pages walked with what was found
  (let ((pdf (pdf-with-table
              (list '(1 . "<< /Type /Catalog /Pages 2 0 R >>")
                    '(2 . "<< /Type /Pages /Kids [3 0 R] /Count 1 >>")
                    '(3 . "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /PieceInfo << /AdobePhotoshop << /Private << /Data 4 0 R >> >> >> >>")
                    (cons 4 (pdf-stream-object "8BIM private")))
              :trailer "/Root 1 0 R"))
        (reads 0))
    (sb-int:encapsulate 'tuatara.defaults::pdf-cross-reference 'counting
                        (lambda (f &rest arguments) (incf reads) (apply f arguments)))
    (unwind-protect
         (note-has (format nil "~{~a~}" (tuatara.defaults::pdf-metadata pdf)) "- Page 1 :: Photoshop's private data")
      (sb-int:unencapsulate 'tuatara.defaults::pdf-cross-reference 'counting))
    (is = 1 reads)))

(define-test (metadata png-own-chunks)
  ;; the chunks no standard names, Fireworks' among them: each kind with how many and how large, nothing read
  (let ((note (format nil "~{~a~}"
                      (tuatara:octets-metadata
                       (octets-of #x89 "PNG" 13 10 26 10
                                  (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                                  (png-chunk "mkBF" (make-array 300 :element-type '(unsigned-byte 8) :initial-element 7))
                                  (png-chunk "mkTS" (octets-of "layer"))
                                  (png-chunk "mkTS" (octets-of "layer two"))
                                  (png-chunk "prVW" (octets-of "x"))
                                  (png-chunk "abCd" (octets-of "own"))
                                  (png-chunk "IDAT" (octets-of 0))
                                  (png-chunk "IEND" (octets-of)))
                       :png))))
    (note-has note "* Chunks no standard names")
    (note-has note "- mkBF :: 1 chunk, 300 B: Adobe Fireworks' own data (its layers, pages and objects), not read")
    (note-has note "- mkTS :: 2 chunks, 14 B: Adobe Fireworks' own data")
    (note-has note "- prVW :: 1 chunk, 1 B: Adobe Fireworks' preview of the picture, not read")
    (note-has note (format nil "- abCd :: 1 chunk, 3 B~%"))
    (false (search "- IDAT" note))))

(define-test (metadata heif-pictures-inside)
  ;; a HEIF's items named by what they are to the primary: thumbnails, a depth map, a picture made of tiles (its
  ;; tiles not listed one by one); listed, not drawn, but for one kept as a JPEG
  (with-test-directory (dir)
    (let* ((jpeg (progn (uiop:run-program (list "magick" "-size" "16x12" "xc:#336699"
                                                (namestring (merge-pathnames "thumb.jpg" dir))))
                        (alexandria:read-file-into-byte-vector (merge-pathnames "thumb.jpg" dir))))
           (data (list (make-array 20 :element-type '(unsigned-byte 8) :initial-element 1)
                       (make-array 10 :element-type '(unsigned-byte 8) :initial-element 2)
                       (make-array 12 :element-type '(unsigned-byte 8) :initial-element 3)
                       jpeg
                       (make-array 8 :element-type '(unsigned-byte 8) :initial-element 5)
                       (make-array 6 :element-type '(unsigned-byte 8) :initial-element 6)
                       (make-array 6 :element-type '(unsigned-byte 8) :initial-element 7)))
           (kinds '("hvc1" "hvc1" "hvc1" "jpeg" "grid" "hvc1" "hvc1"))
           (hidden '(nil nil t nil nil t t))
           (ftyp (box "ftyp" "heic" (be-octets 0 4) "mif1heic"))
           (hdlr (box "hdlr" 0 0 0 0 (be-octets 0 4) "pict" (be-octets 0 12) 0))
           (pitm (box "pitm" 0 0 0 0 (be-octets 1 2)))
           (iinf (apply #'box "iinf" 0 0 0 0 (be-octets 7 2)
                        (loop for kind in kinds for id from 1 for h in hidden
                              collect (box "infe" 2 0 0 (if h 1 0) (be-octets id 2) (be-octets 0 2) kind "" 0))))
           (iref (box "iref" 0 0 0 0
                      (box "thmb" (be-octets 2 2) (be-octets 1 2) (be-octets 1 2))
                      (box "auxl" (be-octets 3 2) (be-octets 1 2) (be-octets 1 2))
                      (box "thmb" (be-octets 4 2) (be-octets 1 2) (be-octets 1 2))
                      (box "dimg" (be-octets 5 2) (be-octets 2 2) (be-octets 6 2) (be-octets 7 2))))
           (iprp (box "iprp"
                      (box "ipco"
                           (box "ispe" 0 0 0 0 (be-octets 64 4) (be-octets 48 4))
                           (box "ispe" 0 0 0 0 (be-octets 16 4) (be-octets 12 4))
                           (box "ispe" 0 0 0 0 (be-octets 32 4) (be-octets 24 4))
                           (box "auxC" 0 0 0 0 "urn:mpeg:hevc:2015:auxid:2" 0)
                           (box "ispe" 0 0 0 0 (be-octets 128 4) (be-octets 96 4)))
                      (box "ipma" 0 0 0 0 (be-octets 7 4)
                           (be-octets 1 2) 1 1  (be-octets 2 2) 1 2  (be-octets 3 2) 2 3 4
                           (be-octets 4 2) 1 2  (be-octets 5 2) 1 5  (be-octets 6 2) 1 1  (be-octets 7 2) 1 1)))
           (iloc-size (+ 8 4 2 2 (* 7 14))))
      (flet ((meta (at)
               (box "meta" 0 0 0 0 hdlr pitm iinf iref iprp
                    (apply #'box "iloc" 0 0 0 0 #x44 #x00 (be-octets 7 2)
                           (loop for d in data for id from 1
                                 collect (octets-of (be-octets id 2) (be-octets 0 2) (be-octets 1 2)
                                                    (be-octets (prog1 at (incf at (length d))) 4)
                                                    (be-octets (length d) 4)))))))
        (let* ((size (length (meta 0)))
               (octets (apply #'octets-of ftyp (meta (+ (length ftyp) size)) data))
               (file (write-test-octets-file (merge-pathnames "kept.heic" dir) octets))
               (note (metadata-of file)))
          (true (> iloc-size 0))
          (note-has note "- Picture 1 :: the picture itself (its primary item), 64 × 48; item 1 (hvc1), its data from octet")
          (note-has note "- Picture 2 :: a thumbnail of item 1, 16 × 12; item 2 (hvc1)")
          (note-has note "not compared: not drawn here")
          (note-has note "- Picture 3 :: a depth map of item 1, 32 × 24; item 3 (hvc1), hidden")
          (note-has note "- Picture 4 :: a thumbnail of item 1, 16 × 12; item 4 (jpeg)")
          (note-has note "- Picture 5 :: a picture made of 2 tiles, 128 × 96; item 5 (grid)")
          (false (search "- Picture 6" note))
          ;; the one kept as a JPEG is drawn from its octets
          (tuatara.io:call-with-file
           file (lambda (fd native size)
                  (let ((pictures (tuatara.defaults::inner-pictures
                                   fd (tuatara.io:read-fd-start fd native size 4096) :heif :size size)))
                    (true (tuatara.defaults::inner-picture-image fd :heif (fourth pictures) 64 64))
                    (false (tuatara.defaults::inner-picture-source (second pictures)))))))))))

(define-test (metadata heif-thumbnail-after-many-tiles)
  ;; the tiles of a picture made of tiles count for nothing against the most listed: a thumbnail after 300 of
  ;; them is still listed
  (with-test-directory (dir)
    (let* ((tiles 300)
           (thumb (+ tiles 2))
           (octets (octets-of
                    (box "ftyp" "heic" (be-octets 0 4) "mif1heic")
                    (box "meta" 0 0 0 0
                         (box "pitm" 0 0 0 0 (be-octets 1 2))
                         (apply #'box "iinf" 0 0 0 0 (be-octets thumb 2)
                                (box "infe" 2 0 0 0 (be-octets 1 2) (be-octets 0 2) "grid" 0)
                                (loop for id from 2 to thumb
                                      collect (box "infe" 2 0 0 0 (be-octets id 2) (be-octets 0 2) "hvc1" 0)))
                         (box "iref" 0 0 0 0
                              (apply #'box "dimg" (be-octets 1 2) (be-octets tiles 2)
                                     (loop for id from 2 to (1+ tiles) collect (be-octets id 2)))
                              (box "thmb" (be-octets thumb 2) (be-octets 1 2) (be-octets 1 2))))))
           (file (write-test-octets-file (merge-pathnames "tiled.heic" dir) octets)))
      (tuatara.io:call-with-file
       file (lambda (fd native size)
              (let ((pictures (tuatara.defaults::inner-pictures
                               fd (tuatara.io:read-fd-start fd native size 4096) :heif :size size)))
                (is = 2 (length pictures))
                (true (search "a thumbnail" (tuatara.defaults::inner-picture-label (second pictures))))))))))

(defun heif-places (count)
  "The box (iloc) of a HEIF saying where its items 1 to COUNT lie: each the file's first octet."
  (apply #'box "iloc" 0 0 0 0 #x44 0 (be-octets count 2)
         (loop for id from 1 to count
               collect (octets-of (be-octets id 2) (be-octets 0 2) (be-octets 1 2) (be-octets 0 4) (be-octets 1 4)))))

(define-test (metadata heif-pictures-left-out-said)
  ;; past the most pictures listed, a HEIF's others are counted and said to be left out
  (with-test-directory (dir)
    (let* ((others 300)
           (octets (octets-of
                    (box "ftyp" "heic" (be-octets 0 4) "mif1heic")
                    (box "meta" 0 0 0 0
                         (box "pitm" 0 0 0 0 (be-octets 1 2))
                         (apply #'box "iinf" 0 0 0 0 (be-octets (1+ others) 2)
                                (loop for id from 1 to (1+ others)
                                      collect (box "infe" 2 0 0 0 (be-octets id 2) (be-octets 0 2) "hvc1" 0)))
                         (heif-places (1+ others)))))
           (file (write-test-octets-file (merge-pathnames "many.heic" dir) octets)))
      (tuatara.io:call-with-file
       file (lambda (fd native size)
              (multiple-value-bind (pictures failure left)
                  (tuatara.defaults::inner-pictures fd (tuatara.io:read-fd-start fd native size 4096) :heif :size size)
                (false failure)
                (is = tuatara.defaults::*inner-pictures-most* (length pictures))
                (is equal "45 more not listed" left)))))))

(define-test (metadata heif-short-item-info-passed-over)
  ;; an infe box too short for its id and kind is passed over: the items after it are still read, their kind and
  ;; name from their own box
  (let* ((iinf (box "iinf" 0 0 0 0 (be-octets 2 2)
                    (box "infe" 2 0 0 0)
                    (box "infe" 2 0 0 0 (be-octets 2 2) (be-octets 0 2) "Exif" "kept" 0)))
         (items (tuatara.defaults::heif-structure
                 (octets-of (box "ftyp" "heic" 0 0 0 0) (box "meta" 0 0 0 0 iinf) (box "free" 0 0 0 0 0 0 0 0)))))
    (is = 1 (length items))
    (is equal "Exif" (getf (cdr (first items)) :kind))
    (is equal "kept" (getf (cdr (first items)) :name))))

(define-test (metadata heif-items-capped)
  ;; items named by their infe boxes and by the references of others together: no more than 10,000 kept
  (let* ((iinf (apply #'box "iinf" 0 0 0 0 (be-octets 10000 2)
                      (loop for id from 1 to 10000
                            collect (box "infe" 2 0 0 0 (be-octets id 2) (be-octets 0 2) "Exif" "" 0))))
         (iref (box "iref" 0 0 0 0 (box "thmb" (be-octets 20000 2) (be-octets 1 2) (be-octets 1 2))))
         (items (tuatara.defaults::heif-structure
                 (octets-of (box "ftyp" "heic" 0 0 0 0) (box "meta" 0 0 0 0 iinf iref)))))
    (is = 10000 (length items))))

(define-test (metadata heif-locations-after-many-extents)
  ;; an item of more extents than are read is passed over whole: the item after it is read where it is
  (let* ((octets (apply #'octets-of 0 0 0 0 (be-octets #x4400 2) (be-octets 2 2)
                        (be-octets 1 2) (be-octets 0 2) (be-octets 1001 2)
                        (append (loop for k from 1 to 1001 collect (be-octets (* 8 k) 4) collect (be-octets 1 4))
                                (list (be-octets 2 2) (be-octets 0 2) (be-octets 1 2) (be-octets 500 4)
                                      (be-octets 7 4)))))
         (items (make-hash-table)))
    (tuatara.defaults::heif-read-item-locations octets 0 (length octets) nil
                                                (lambda (id) (or (gethash id items)
                                                                 (setf (gethash id items) (list id)))))
    (is = 2 (hash-table-count items))
    (is = 500 (getf (cdr (gethash 2 items)) :at))
    (is = 7 (getf (cdr (gethash 2 items)) :length))))

(define-test (metadata heif-item-of-several-extents-not-drawn)
  ;; a JPEG item kept in two stretches of the file is not drawn as if it were one; an empty pitm box at the
  ;; end of what is read leaves the rest readable
  (with-test-directory (dir)
    (let* ((ftyp (box "ftyp" "heic" (be-octets 0 4) "mif1heic"))
           (hdlr (box "hdlr" 0 0 0 0 (be-octets 0 4) "pict" (be-octets 0 12) 0))
           (pitm (box "pitm" 0 0 0 0 (be-octets 1 2)))
           (iinf (box "iinf" 0 0 0 0 (be-octets 2 2)
                      (box "infe" 2 0 0 0 (be-octets 1 2) (be-octets 0 2) "hvc1" "" 0)
                      (box "infe" 2 0 0 0 (be-octets 2 2) (be-octets 0 2) "jpeg" "" 0)))
           (iref (box "iref" 0 0 0 0 (box "thmb" (be-octets 2 2) (be-octets 1 2) (be-octets 1 2))))
           (iprp (box "iprp" (box "ipco" (box "ispe" 0 0 0 0 (be-octets 64 4) (be-octets 48 4))
                                         (box "ispe" 0 0 0 0 (be-octets 16 4) (be-octets 12 4)))
                      (box "ipma" 0 0 0 0 (be-octets 2 4) (be-octets 1 2) 1 1 (be-octets 2 2) 1 2)))
           (data (make-array 64 :element-type '(unsigned-byte 8) :initial-element 7)))
      (flet ((meta (at)
               (box "meta" 0 0 0 0 hdlr pitm iinf iref iprp
                    (box "iloc" 0 0 0 0 #x44 #x00 (be-octets 2 2)
                         (be-octets 1 2) (be-octets 0 2) (be-octets 1 2) (be-octets at 4) (be-octets 16 4)
                         (be-octets 2 2) (be-octets 0 2) (be-octets 2 2) (be-octets (+ at 16) 4) (be-octets 16 4)
                         (be-octets (+ at 40) 4) (be-octets 16 4)))))
        (let ((file (write-test-octets-file (merge-pathnames "two.heic" dir)
                                            (octets-of ftyp (meta (+ (length ftyp) (length (meta 0)))) data))))
          (tuatara.io:call-with-file
           file (lambda (fd native size)
                  (let ((pictures (tuatara.defaults::inner-pictures
                                   fd (tuatara.io:read-fd-start fd native size 4096) :heif :size size)))
                    (is = 2 (length pictures))
                    (false (tuatara.defaults::inner-picture-source (second pictures))))))))))
  (finish (tuatara.defaults::heif-structure (octets-of (box "ftyp" "heic" 0 0 0 0) (box "meta" 0 0 0 0 (box "pitm"))))))

(define-test (metadata png-many-kinds-of-chunk-listed-within-bound)
  ;; thousands of chunks of kinds no standard names are counted at once and listed to a bound
  (let* ((png (apply #'octets-of #x89 "PNG" 13 10 26 10
                     (png-chunk "IHDR" (octets-of (be-octets 1 4) (be-octets 1 4) 8 6 0 0 0))
                     (append (loop for i below 20000 collect (png-chunk (format nil "q~3,'0d" (mod i 1000)) #()))
                             (loop for i below 3000
                                   collect (png-chunk (format nil "~c~3,'0d" (code-char (+ 97 (floor i 1000))) (mod i 1000))
                                                      #()))
                             (list (png-chunk "IEND" #())))))
         (start (monotonic-seconds))
         (note (format nil "~{~a~}" (tuatara:octets-metadata png :png)))
         (seconds (- (monotonic-seconds) start)))
    (true (< seconds 2) "~,2f s" seconds)
    (note-has note "- q000 :: 20 chunks")
    (note-has note "- Not listed :: 2,000 kinds more (*metadata-most-fields*)")))

(define-test (metadata illustrator-parts-read-to-a-bound)
  ;; Illustrator's parts are decoded in order until as many octets as are read: none after
  (let ((tuatara.defaults::*illustrator-data-read* 10)
        (calls 0))
    (sb-int:encapsulate 'tuatara.defaults::pdf-indirect-octets 'counted
                        (lambda (f &rest arguments)
                          (declare (ignore f arguments))
                          (incf calls)
                          (make-array 6 :element-type '(unsigned-byte 8) :initial-element calls)))
    (unwind-protect
         (let ((data (tuatara.defaults::illustrator-data-octets nil (list (cons 1 nil) (cons 2 nil) (cons 3 nil)))))
           (is = 2 calls)
           (is equalp #(1 1 1 1 1 1 2 2 2 2) data))
      (sb-int:unencapsulate 'tuatara.defaults::pdf-indirect-octets 'counted))))

(define-test (metadata illustrator-layer-names-in-linear-time)
  ;; a text of open brackets, or of ") Ln" within a line, is looked through in a time that grows with it
  ;; alone; names are read as before, one holding ") Ln" too
  (is equal '("Layer 1" "a (b") (tuatara.defaults::illustrator-layer-names
                                 (format nil "x~%(Layer 1) Ln~%(a (b) Ln~%(Layer 1) Ln~%(no end) Lx~%")))
  (is equal '("a) Lnx") (tuatara.defaults::illustrator-layer-names (format nil "(a) Lnx) Ln~%")))
  (flet ((seconds (text)
           (let ((start (monotonic-seconds)))
             (tuatara.defaults::illustrator-layer-names text)
             (- (monotonic-seconds) start))))
    (true (< (seconds (make-string (* 4 1024 1024) :initial-element #\()) 1))
    (true (< (seconds (with-output-to-string (s) (loop repeat (* 512 1024) do (write-string "(a) Lnx " s)))) 1))))

(define-test (metadata pdf-streams-decoded-within-bounds)
  ;; base-85 with Adobe's <~ before it is read; a stream naming more filters than are undone is refused at once
  (is equalp (octets-of "Hello World!") (tuatara.defaults::pdf-ascii-85-decoded (octets-of " <~87cURD]i,\"Ebo80~>") 100))
  (is equalp (octets-of "Hello World!") (tuatara.defaults::pdf-ascii-85-decoded (octets-of "87cURD]i,\"Ebo80~>") 100))
  (let ((dictionary (tuatara.defaults::pdf-object-at
                     (octets-of (format nil "<< /Filter [~{~a~^ ~}] >>" (loop repeat 40 collect "/AHx"))) 0)))
    (multiple-value-bind (data why) (tuatara.defaults::pdf-stream-octets dictionary (octets-of "41>"))
      (false data)
      (true (search "more than are undone" why))))
  ;; the first filter reads the file's octets where the stream lies
  (let ((dictionary (tuatara.defaults::pdf-object-at (octets-of "<< /Filter /AHx >>") 0)))
    (is equalp (octets-of "AB") (tuatara.defaults::pdf-stream-octets dictionary (octets-of "xx4142>yy") :start 2 :end 7))))

(define-test (metadata pdf-cross-reference-to-one-large-object)
  ;; entries for many numbers all naming the place of one large object of another number: it is not read again
  ;; for each of them
  (let* ((kids 200) (big 1000000)
         (head (format nil "%PDF-1.4~%"))
         (o1 (format nil "1 0 obj << /Type /Catalog /Pages 2 0 R >> endobj~%"))
         (o2 (format nil "2 0 obj << /Type /Pages /Count ~d /Kids [~{~d 0 R ~}] >> endobj~%" kids
                     (loop for k from 10 below (+ 10 kids) collect k)))
         (o3 (format nil "999999 0 obj [~a]~%endobj~%" (with-output-to-string (out)
                                                          (loop repeat (floor big 2) do (write-string "1 " out)))))
         (at1 (length head)) (at2 (+ at1 (length o1))) (at3 (+ at2 (length o2))) (xref (+ at3 (length o3)))
         (pdf (octets-of head o1 o2 o3
                         (format nil "xref~%0 ~d~%0000000000 65535 f ~%~10,'0d 00000 n ~%~10,'0d 00000 n ~%~
                                      ~{~a~}~{~a~}trailer << /Root 1 0 R /Size ~d >>~%startxref~%~d~%%%EOF~%"
                                 (+ 10 kids) at1 at2 (loop repeat 7 collect (format nil "0000000000 65535 f ~%"))
                                 (loop repeat kids collect (format nil "~10,'0d 00000 n ~%" at3))
                                 (+ 10 kids) xref)))
         (start (monotonic-seconds)))
    (tuatara.defaults::with-pdf-objects-found
      (tuatara.defaults::map-pdf-pages (lambda (&rest arguments) (declare (ignore arguments))) pdf))
    (let ((seconds (- (monotonic-seconds) start)))
      (true (< seconds 3) "~,1f s" seconds))))

(define-test (metadata layer-compared-within-bound)
  ;; a layer whose record claims a size far past the picture's is not drawn at it to be compared
  (let ((asked '()))
    (sb-int:encapsulate 'tuatara.defaults::inner-picture-image 'asked
                        (lambda (function fd kind picture width height &rest more)
                          (declare (ignore function fd kind picture more))
                          (push (list width height) asked)
                          (tuatara.frontend:make-image 4 4 3 (make-array 48 :element-type '(unsigned-byte 8)
                                                                             :initial-element 0))))
    (unwind-protect
         (let ((words (tuatara.defaults::inner-pictures-compared
                       nil :psd (list (tuatara.defaults::make-inner-picture "the picture" "" 4 4 '(:frame 0))
                                      (tuatara.defaults::make-inner-picture "a layer" "" 16000 16000 '(:layer 1)
                                                                            '(0 0))))))
           (true (search "more than four times" (first words)) "~a" words)
           (is = 1 (length asked)))
      (sb-int:unencapsulate 'tuatara.defaults::inner-picture-image 'asked))))

(define-test (metadata small-records-read-within-their-length)
  ;; a FLAC comment block too short for its vendor's length leaves the rest read; Argon2's memory named past TiB
  (let* ((info (octets-of (be-octets 4096 2) (be-octets 4096 2) (be-octets 0 3) (be-octets 0 3)
                          (be-octets (logior (ash 44100 44) (* 44100 3)) 8) (make-array 16 :initial-element 0)))
         (flac (octets-of "fLaC" 0 (be-octets (length info) 3) info #x84 (be-octets 2 3) 1 2))
         (note (format nil "~{~a~}" (tuatara:octets-metadata flac :flac))))
    (note-has note "- Length :: 3.0 seconds, 44,100 samples a second")
    (note-has note "- Damaged"))
  (let ((s2k (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref s2k 0) 4 (aref s2k 17) 1 (aref s2k 18) 1 (aref s2k 19) 45)
    (true (search "32 PiB of memory" (tuatara.defaults::openpgp-s2k-words s2k 0)))))

(define-test (metadata long-fields-cut-before-read)
  ;; a FLAC vendor claiming megabytes is read no further than a text of the note is; an S2K cut short after its
  ;; type says its hash was not read
  (let ((longest 0))
    (sb-int:encapsulate 'tuatara.defaults::octets-text 'measured
                        (lambda (f octets start end)
                          (setf longest (max longest (- end start)))
                          (funcall f octets start end)))
    (unwind-protect
         (tuatara.defaults::sound-metadata
          (octets-of "fLaC" #x84 (be-octets 9008 3) #x28 #x23 0 0 (make-string 9000 :initial-element #\a) 0 0 0 0))
      (sb-int:unencapsulate 'tuatara.defaults::octets-text 'measured))
    (true (<= longest tuatara.defaults::*metadata-text-most*)))
  (let ((words (tuatara.defaults::openpgp-s2k-words (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
                                                    0)))
    (false (search "NIL" words))
    (true (search "a hash not read" words))))

(define-test (metadata webp-frames-inside)
  ;; an animated WebP's frames: listed with place and time, compared with the part of the picture they cover
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "anim.webp" dir))))
      (uiop:run-program (list "magick" "-delay" "20" "-size" "32x24" "xc:#336699" "xc:#993366"
                              "(" "-size" "16x12" "xc:#336699" "-repage" "+8+6" ")" "-loop" "0" file))
      (let ((note (metadata-of file)))
        (note-has note "- Picture 1 :: the picture itself, the animation's first frame, 32 × 24")
        (true (cl-ppcre:scan "- Picture 2 :: frame 2 of 3, 32 × 24; at 0, 0 on the picture; shown 0.20 s;.*differs from the part of the picture shown under it in 100% of it" note) "~a" note)
        (true (cl-ppcre:scan "- Picture 3 :: frame 3 of 3, 16 × 12; at 8, 6 on the picture;.*looks the same as the part of the picture shown under it" note) "~a" note)))))

(define-test (metadata tiff-layers-held-to-the-most)
  ;; the Photoshop layers of a TIFF's directories count against the most pictures listed, with the directories;
  ;; those past it are said to be left out, the layers of directories past it never read
  (with-test-directory (dir)
    (let* ((read 0)
           (octets (make-array 600 :element-type '(unsigned-byte 8) :initial-element 0))
           (file (progn (replace octets (octets-of "II" 42 0 (le-octets 8 4)))
                        (loop for (at next) in '((8 100) (100 200) (200 0))
                              do (replace octets (octets-of (le-octets 3 2)
                                                            (le-octets 273 2) (le-octets 4 2) (le-octets 1 4)
                                                            (le-octets 8 4)
                                                            (le-octets 279 2) (le-octets 4 2) (le-octets 1 4)
                                                            (le-octets 8 4)
                                                            (le-octets 37724 2) (le-octets 7 2)
                                                            (le-octets 8 4) (le-octets 500 4) (le-octets next 4))
                                          :start1 at))
                        (write-test-octets-file (merge-pathnames "layers.tif" dir) octets))))
      (sb-int:encapsulate 'tuatara.defaults::photoshop-layers 'many
                          (lambda (old &rest r) (declare (ignore old r)) (incf read)
                            (tuatara.defaults::part-ended :whole)
                            '(t)))
      (sb-int:encapsulate 'tuatara.defaults::photoshop-layer-pictures 'many
                          (lambda (old layers base frame) (declare (ignore old layers base))
                            (values (make-list 300 :initial-element :layer) (+ frame 300))))
      (unwind-protect
           (tuatara.io:call-with-file
            file (lambda (fd native size)
                   (multiple-value-bind (pictures failure left)
                       (tuatara.defaults::inner-pictures fd (tuatara.io:read-fd-start fd native size 4096) :tiff
                                                         :size size)
                     (false failure)
                     (is = tuatara.defaults::*inner-pictures-most* (length pictures))
                     (is equal "at least 47 more not listed" left)
                     (is = 1 read))))
        (sb-int:unencapsulate 'tuatara.defaults::photoshop-layers 'many)
        (sb-int:unencapsulate 'tuatara.defaults::photoshop-layer-pictures 'many)))))

;;; Limits reached, always said

(defun pictures-inside (path kind)
  "What INNER-PICTURES gives for the file at PATH, of KIND: the pictures, why they were not read, what was left out."
  (tuatara.io:call-with-file path (lambda (fd native size)
                                    (declare (ignore native))
                                    (tuatara.defaults::inner-pictures fd nil kind :size size))))

(define-test (metadata tiff-directory-of-many-entries)
  ;; a first directory of 600 entries is read whole: the next is found after it, and the size, given last, is known
  (with-test-directory (dir)
    (flet ((entries-of (at entries next)
             (octets-of (le-octets (+ entries 4) 2)
                        (le-octets 273 2) (le-octets 4 2) (le-octets 1 4) (le-octets 8 4)
                        (le-octets 279 2) (le-octets 4 2) (le-octets 1 4) (le-octets 8 4)
                        (apply #'octets-of
                               (loop for i below entries
                                     collect (octets-of (le-octets (+ 1000 i) 2) (le-octets 3 2) (le-octets 1 4)
                                                        (le-octets 1 4))))
                        (le-octets 256 2) (le-octets 3 2) (le-octets 1 4) (le-octets at 4)
                        (le-octets 257 2) (le-octets 3 2) (le-octets 1 4) (le-octets 48 4)
                        (le-octets next 4))))
      (let* ((second (+ 8 2 (* 12 604) 4))
             (octets (octets-of "II" 42 0 (le-octets 8 4) (entries-of 640 600 second) (entries-of 32 0 0)))
             (path (write-test-octets-file (merge-pathnames "many.tif" dir) octets)))
        (multiple-value-bind (pictures failure left) (pictures-inside path :tiff)
          (false failure)
          (false left)
          (is = 2 (length pictures)))
        ;; the chain led to where no directory is: said, and where
        (multiple-value-bind (pictures failure left)
            (pictures-inside (write-test-octets-file (merge-pathnames "cut.tif" dir) (subseq octets 0 (1+ second)))
                             :tiff)
          (declare (ignore pictures))
          (false failure)
          (true (search (format nil "octet ~:d" second) left) "~s" left))))))

(define-test (metadata png-chunks-past-the-most-said)
  ;; chunks past the most looked at are said, by the note and by the pictures inside
  (with-test-directory (dir)
    (let* ((header (octets-of (be-octets 4 4) (be-octets 4 4) 8 2 0 0 0))
           (path (write-test-octets-file
                  (merge-pathnames "many.png" dir)
                  (octets-of 137 "PNG" 13 10 26 10 (png-chunk "IHDR" header)
                             (png-chunk "acTL" (octets-of (be-octets 1 4) (be-octets 0 4)))
                             (png-chunk "tEXt" (octets-of "Author" 0 "Ana Timaru"))
                             (png-chunk "tEXt" (octets-of "Comment" 0 "last words"))
                             (png-chunk "IEND" (octets-of))))))
      (note-has (metadata-of path) "last words")
      (false (search "Not read" (metadata-of path)))
      (let ((tuatara.defaults::*png-chunks-most* 3))
        (note-has (metadata-of path) "Ana Timaru")
        (note-has (metadata-of path) "Not read")
        (true (nth-value 2 (pictures-inside path :png)))))))

(define-test (metadata jpeg-segments-past-the-most-said)
  (let ((octets (octets-of #xFF #xD8 #xFF #xFE 0 5 "one" #xFF #xFE 0 5 "two" #xFF #xFE 0 7 "three" #xFF #xD9)))
    (with-test-directory (dir)
      (let ((path (write-test-octets-file (merge-pathnames "a.jpg" dir) octets)))
        (note-has (metadata-of path) "three")
        (false (search "Not read" (metadata-of path)))
        (let ((tuatara.io::*jpeg-segments-most* 2))
          (note-has (metadata-of path) "two")
          (note-has (metadata-of path) "Not read"))))))

(define-test (metadata fields-past-the-most-said)
  ;; the fields of an EXIF block, an XMP packet and an ID3 tag past the most listed: said to be more
  (with-test-directory (dir)
    (let ((jpeg (write-test-octets-file (merge-pathnames "photo.jpg" dir) (jpeg-test-octets)))
          (tuatara.defaults::*metadata-most-fields* 2))
      (note-has (metadata-of jpeg) "Not listed")
      (note-has (metadata-of jpeg) "*metadata-most-fields*"))))

(defun xmp-test-sections (&rest parts)
  "The fields of the sections XMP-SECTIONS makes of PARTS joined (OCTETS-OF), each as its words, in one list."
  (mapcar #'princ-to-string (tuatara.defaults::xmp-sections (apply #'octets-of parts))))

(define-test (metadata xmp-packets-never-passed-over-unsaid)
  (flet ((said (sections words) (true (some (lambda (s) (search words s)) sections) "~s in ~s" words sections)))
    ;; one that cannot be parsed is said, with where it is, and the whole one begun inside it is still read
    (let ((sections (xmp-test-sections "<x:xmpmeta>"
                                       (with-output-to-string (out) (loop repeat 600 do (write-string "<a>" out)))
                                       *xmp-test-packet*)))
      (said sections "Damaged :: ")
      (said sections "octet 0")
      (said sections "Ana Timaru"))
    ;; one with no end
    (let ((sections (xmp-test-sections *xmp-test-packet* "<x:xmpmeta xmlns:x='adobe:ns:meta/'>")))
      (said sections "Ana Timaru")
      (said sections "no end"))
    ;; one saying nothing
    (said (xmp-test-sections "<x:xmpmeta xmlns:x='adobe:ns:meta/'></x:xmpmeta>") "no field was found")
    ;; more than are read: how many more
    (let ((sections (apply #'xmp-test-sections (make-list 7 :initial-element *xmp-test-packet*))))
      (is = 5 (length sections))
      (said sections "3 more packets"))
    (is equal '() (xmp-test-sections "no packet here"))))

(define-test (metadata xmp-names-its-spaces-around-it)
  ;; RDF's namespace may be named by an element of the drawing the packet stands in; one named beside it, or by an
  ;; element that has ended, is not in force there
  (let ((rdf " xmlns:rdf='http://www.w3.org/1999/02/22-rdf-syntax-ns#'"))
    (flet ((drawing (before attributes around)
             (format nil "~{~a~}" (xmp-test-sections
                                   (format nil "<?xml version='1.0'?><!-- <a -->~
                                                <svg xmlns='http://www.w3.org/2000/svg'~a>~a~
                                                <metadata~a><x:xmpmeta xmlns:x='adobe:ns:meta/'><rdf:RDF>~
                                                <rdf:Description xmlns:dc='http://purl.org/dc/elements/1.1/'>~
                                                <dc:format>Kea</dc:format></rdf:Description></rdf:RDF>~
                                                </x:xmpmeta></metadata></svg>"
                                           attributes before around)))))
      (dolist (note (list (drawing "" rdf "") (drawing "<g a='>'><p/></g>" rdf "") (drawing "" "" rdf)))
        (note-has note "- dc:format :: Kea")
        (false (search "Damaged" note) "~a" note))
      (dolist (note (list (drawing "" "" "") (drawing (format nil "<g~a></g>" rdf) "" "")
                          (drawing (format nil "<g~a/>" rdf) "" "")))
        (note-has note "does not name the namespace of RDF")))))

(define-test (metadata animation-after-long-chunks-found)
  ;; a PNG whose animation is told of only after 70 KB of text is animated all the same; one too large to be read
  ;; for its frames is said to be
  (with-test-directory (dir)
    (let* ((frame (octets-of (be-octets 0 4) (be-octets 4 4) (be-octets 4 4) (be-octets 0 4) (be-octets 0 4)
                             (be-octets 1 2) (be-octets 10 2) 0 0))
           (path (write-test-octets-file
                  (merge-pathnames "late.png" dir)
                  (octets-of 137 "PNG" 13 10 26 10
                             (png-chunk "IHDR" (octets-of (be-octets 4 4) (be-octets 4 4) 8 2 0 0 0))
                             (png-chunk "tEXt" (octets-of "Comment" 0 (make-string 70000 :initial-element #\a)))
                             (png-chunk "acTL" (octets-of (be-octets 2 4) (be-octets 0 4)))
                             (png-chunk "fcTL" frame) (png-chunk "IDAT" (octets-of 1 2 3))
                             (png-chunk "fcTL" frame) (png-chunk "fdAT" (octets-of (be-octets 2 4) 1 2 3))
                             (png-chunk "IEND" (octets-of))))))
      (multiple-value-bind (pictures failure left) (pictures-inside path :png)
        (is = 2 (length pictures))
        (false failure)
        (false left))
      (let ((tuatara.defaults::*apng-largest* 1000))
        (multiple-value-bind (pictures failure left) (pictures-inside path :png)
          (false pictures)
          (false failure)
          (true (search "an animation whose frames are not read" left) "~s" left))))))

(define-test (metadata heif-limits-said)
  ;; a HEIF of more items than are read, and one whose list of them is past what is read, say so
  (with-test-directory (dir)
    (let ((path (write-test-octets-file
                 (merge-pathnames "many.heic" dir)
                 (octets-of (box "ftyp" "heic" 0 0 0 0)
                            (box "meta" 0 0 0 0
                                 (box "pitm" 0 0 0 0 (be-octets 1 2))
                                 (heif-places 3)
                                 (box "iinf" 0 0 0 0 (be-octets 3 2)
                                      (box "infe" 2 0 0 0 (be-octets 1 2) 0 0 "hvc1" 0)
                                      (box "infe" 2 0 0 0 (be-octets 2 2) 0 0 "hvc1" 0)
                                      (box "infe" 2 0 0 0 (be-octets 3 2) 0 0 "hvc1" 0)))))))
      (false (nth-value 2 (pictures-inside path :heif)))
      (let ((tuatara.defaults::*heif-items-most* 2))
        (true (search "past the first 2 are not read" (nth-value 2 (pictures-inside path :heif)))))
      (let ((tuatara.defaults::*heif-read* 30))
        (true (search "past its first" (nth-value 2 (pictures-inside path :heif))))))))

(define-test (metadata file-words-hide-nothing-in-the-note)
  ;; what turns text round or hides in a file's name or its words is shown as its code in the note
  (with-test-directory (dir)
    (let* ((name (map 'string #'code-char '(110 #x202E 103 112 106 27 113 46 106 112 103)))
           (note (metadata-of (write-test-octets-file
                               (concatenate 'string (namestring dir) name)
                               (jpeg-of (jpeg-segment #xFE "x" #xE2 #x80 #xAE "gpj" 27 "[31mR" 7 "Q" #xE2 #x80 #x8B
                                                      "Z"))))))
      (note-has note "#+title: Metadata of n<202E>gpj^[q.jpg")
      (note-has note "/n<202E>gpj^[q.jpg")
      (note-has note "x<202E>gpj^[")
      (note-has note "R^GQ<200B>Z")
      (dolist (code '(#x202E 27 7))
        (false (find (code-char code) note) "~x is in the note as it is" code)))))

;;; What a PDF writes in an unusual place, or in great numbers

(defun pdf-of (objects &key listed)
  "A PDF's octets writing OBJECTS, each (NUMBER . TEXT), in their order, and with
LISTED a cross-reference table naming them and object 1 as its catalog."
  (let ((text (format nil "%PDF-1.5~%")) (offsets '()))
    (loop for (number . body) in objects
          do (push (cons number (length text)) offsets)
             (setf text (concatenate 'string text (format nil "~d 0 obj~%~a~%endobj~%" number body))))
    (when listed
      (let ((at (length text)))
        (setf text (format nil "~axref~%~:{~d 1~%~10,'0d 00000 n ~%~}trailer~%<< /Root 1 0 R >>~%startxref~%~d~%%%EOF~%"
                           text (loop for (number . offset) in (reverse offsets) collect (list number offset)) at))))
    (octets-of text)))

(defun pdf-packing (number text)
  "The text of an object stream holding object NUMBER, written as TEXT."
  (let* ((head (format nil "~d 0 " number)) (body (concatenate 'string head text)))
    (format nil "<< /Type /ObjStm /N 1 /First ~d /Length ~d >>~%stream~%~a~%endstream"
            (length head) (length body) body)))

(define-test (metadata pdf-predictor-by-reference-undone)
  ;; a predictor in an object of its own is undone when it can be followed, and else the stream is not decoded, and
  ;; that is said; so in the list of parameters, for a value of them, and for the filter itself
  (let ((data (zlib-stored-octets (octets-of 2 1 2 3 2 1 1 1)))
        (parameters (tuatara:pdf-object-at (octets-of "<< /Predictor 12 /Columns 3 >>") 0)))
    (flet ((decoded (text &optional resolve)
             (multiple-value-list
              (tuatara:pdf-stream-octets (tuatara:pdf-object-at (octets-of text) 0) data :resolve resolve)))
           (named (value) (case (second value) (9 parameters) (8 "/FlateDecode") (7 12))))
      (dolist (case '(("<< /Filter /FlateDecode /DecodeParms 9 0 R >>" nil)
                      ("<< /Filter [/FlateDecode] /DecodeParms << /Predictor 7 0 R /Columns 3 >> >>" nil)
                      ;; with its filter not known, the data as written
                      ("<< /Filter 8 0 R /DecodeParms [9 0 R] >>" t)))
        (destructuring-bind (text as-written) case
          (is equalp (list (octets-of 1 2 3 2 3 4) nil) (decoded text #'named))
          (dolist (resolve (list nil (constantly nil)))
            (destructuring-bind (octets why) (decoded text resolve)
              (is equalp (and as-written data) octets)
              (true (search "not found or not looked for" why) "~s" why)))))
      (is equalp (list (octets-of 2 1 2 3 2 1 1 1) nil) (decoded "<< /Filter /FlateDecode /DecodeParms null >>"))
      ;; a picture's parameters are its own reader's affair
      (is equal "/DCTDecode" (second (decoded "<< /Filter /DCTDecode /DecodeParms 9 0 R >>")))
      (is equal '(:ref 5 0)
          (tuatara:pdf-get (rest (first (tuatara:pdf-stream-filters
                                         (tuatara:pdf-object-at
                                          (octets-of (concatenate 'string "<< /Filter /JBIG2Decode "
                                                                  "/DecodeParms << /JBIG2Globals 5 0 R >> >>"))
                                          0)
                                         #'named)))
                           "/JBIG2Globals")))))

(define-test (metadata object-stream-parameters-by-reference)
  ;; an object stream whose parameters the file writes apart is read; one that holds them itself is said unread
  (flet ((pdf (parameters-in)
           (let* ((packed "5 0 (kea)")
                  (rows (map 'string #'code-char (zlib-stored-octets (octets-of 0 packed)))))
             (pdf-of (list (cons 10 (format nil "<< /Type /ObjStm /N 1 /First 4 /Length ~d /Filter /FlateDecode ~
                                                 /DecodeParms ~d 0 R >>~%stream~%~a~%endstream"
                                            (length rows) parameters-in rows))
                           (cons 9 (format nil "<< /Predictor 12 /Columns ~d >>" (length packed))))))))
    (let ((found (tuatara.defaults::pdf-find-object (pdf 9) 5 0)))
      (is equal "kea" (and found (tuatara:pdf-indirect-get found :value))))
    (tuatara.defaults::with-pdf-objects-found
      (let ((octets (pdf 5)))
        (false (tuatara.defaults::pdf-find-object octets 5 0))
        (true (nth-value 1 (tuatara.defaults::pdf-names-found octets '("/JS"))))))))

(define-test (metadata pdf-long-lists-read-whole)
  ;; a cross-reference stream of 700 parts and a leaf of 600 attachments are read whole; a list or a dictionary past
  ;; what is kept is said to be cut
  (let* ((dictionary (tuatara:pdf-object-at
                      (octets-of (format nil "<< /Type /XRef /W [1 2 1] /Index [~{~d 1 ~}] >>"
                                         (loop for i below 700 collect (* 2 i))))
                      0))
         (data (make-array 2800 :element-type '(unsigned-byte 8) :initial-element 1))
         (count 0))
    (is eq :end (tuatara.defaults::map-pdf-cross-reference-stream
                 (lambda (&rest entry) (declare (ignore entry)) (incf count) nil) dictionary data))
    (is = 700 count)
    (let ((tuatara.defaults::*pdf-item-limit* 1400))
      (is eq :cut-short (tuatara.defaults::map-pdf-cross-reference-stream (constantly nil) dictionary data))))
  (let ((octets (pdf-of (append (list (cons 1 "<< /Type /Catalog /Names << /EmbeddedFiles 2 0 R >> >>")
                                      (cons 2 (format nil "<< /Names [~{(a) ~d 0 R ~}] >>"
                                                      (loop for i below 600 collect (+ 10 i)))))
                                (loop for i below 600
                                      collect (cons (+ 10 i) (format nil "<< /EF << /F ~d 0 R >> >>" (+ 1000 i)))))
                        :listed t)))
    (is = 600 (hash-table-count (tuatara.defaults::pdf-embedded-file-numbers octets))))
  (let ((tuatara.defaults::*pdf-item-limit* 3))
    (dolist (case '(("[1 2 3]" 3 nil) ("[1 2 3 4]" 3 t) ("<< /A 1 /B 2 /C 3 >>" 3 nil)
                    ("<< /A 1 /B 2 /C 3 /D 4 >> " 3 t)))
      (destructuring-bind (text kept cut) case
        (tuatara.defaults::with-pdf-objects-found
          (multiple-value-bind (value end) (tuatara:pdf-object-at (octets-of text) 0)
            (is = kept (length value))
            (is = (length (string-right-trim " " text)) end)
            (is eq cut (getf (tuatara.defaults::pdf-read-notes) :cut))))))))

(define-test (metadata pdf-later-save-wins-in-object-streams)
  ;; with no cross-reference to go by, the object standing last in the file is taken, packed or written plainly
  (flet ((value (&rest objects)
           (let ((found (tuatara.defaults::pdf-find-object (pdf-of objects) 5 0)))
             (and found (tuatara:pdf-indirect-get found :value)))))
    (is equal "new" (value (cons 10 (pdf-packing 5 "(old)")) (cons 11 (pdf-packing 5 "(new)"))))
    (is equal "new" (value (cons 5 "(old)") (cons 11 (pdf-packing 5 "(new)"))))
    (is equal "new" (value (cons 11 (pdf-packing 5 "(old)")) (cons 5 "(new)")))
    (is equal "new" (value (cons 5 "(old)") (cons 5 "(new)")))
    ;; more object streams than were once listed: the last is looked in
    (is equal "new" (apply #'value (append (loop for i below 501 collect (cons (+ 100 i) (pdf-packing 6 "(other)")))
                                           (list (cons 900 (pdf-packing 5 "(new)"))))))))

(define-test (metadata objects-found-after-the-pages)
  ;; walking many pages in one reading leaves as many objects to look for as before; past those, that is said
  (let ((octets (pdf-of (append (list (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                                      (cons 2 (format nil "<< /Type /Pages /Kids [~{~d 0 R ~}] >>"
                                                      (loop for i below 300 collect (+ 3 i)))))
                                (loop for i below 300
                                      collect (cons (+ 3 i) "<< /Type /Page /MediaBox [0 0 100 100] >>"))
                                (list (cons 400 "(needed later)")))
                        :listed t)))
    (tuatara.defaults::with-pdf-objects-found
      (is = 300 (length (tuatara.defaults::pdf-page-boxes octets)))
      (is equal "needed later" (tuatara.defaults::pdf-resolve octets '(:ref 400 0)))
      (false (getf (tuatara.defaults::pdf-read-notes) :unfollowed)))
    (let ((tuatara.defaults::*pdf-most-objects-found* 2))
      (tuatara.defaults::with-pdf-objects-found
        (dolist (number '(3 4)) (true (tuatara.defaults::pdf-resolve octets (list :ref number 0))))
        (false (tuatara.defaults::pdf-resolve octets '(:ref 400 0)))
        (true (getf (tuatara.defaults::pdf-read-notes) :unfollowed))))))

;;; What reading a PDF may cost, and what is not read said

(defun pdf-packing-of (texts &key (from 100) (places nil))
  "The text of an object stream holding TEXTS as the objects from number FROM
on, or, with PLACES, one number at each of those places in the first of TEXTS."
  (let* ((body (format nil "~{~a ~}" texts))
         (offsets (or places (let ((at 0)) (loop for text in texts collect at do (incf at (1+ (length text)))))))
         (head (format nil "~:{~d ~d ~}" (loop for offset in offsets
                                               for number from from
                                               collect (list number offset)))))
    (format nil "<< /Type /ObjStm /N ~d /First ~d /Length ~d >>~%stream~%~a~a~%endstream"
            (length offsets) (length head) (+ (length head) (length body)) head body)))

(defun pdf-note (octets &rest arguments)
  "The words of the note for the PDF in OCTETS, with ARGUMENTS for PDF-METADATA, on one line."
  (substitute #\Space #\Newline (format nil "~{~a~}" (apply #'tuatara.defaults::pdf-metadata octets arguments))))

(define-test (metadata pdf-lists-read-once)
  ;; a list is read once however many names lead to it: an object of an object stream under many generations, many
  ;; numbers at one place in it, and parameters many streams share
  (let ((list (format nil "[~{~d ~}]" (loop repeat 1000 collect 1)))
        (catalog (cons 1 "<< /Type /Catalog /Names << /EmbeddedFiles 2 0 R >> >>")))
    (dolist (case (list (list "generations"
                              catalog
                              (cons 2 (format nil "<< /Names [~{(a) 5 ~d R ~}] >>"
                                              (loop for i from 1 to 200 collect i)))
                              (cons 10 (pdf-packing 5 (format nil "<< /EF << /F 50 0 R >> /D ~a >>" list))))
                        (list "one place"
                              catalog
                              (cons 2 (format nil "<< /Kids [~{~d 0 R ~}] >>" (loop for i below 200 collect (+ 100 i))))
                              (cons 10 (pdf-packing-of (list list) :places (loop repeat 200 collect 0))))
                        (list* "parameters"
                               catalog
                               (cons 9 (format nil "<< /Predictor 1 /D ~a >>" list))
                               (loop for i below 200
                                     collect (cons (+ 100 i)
                                                   (format nil "<< /Type /ObjStm /N 1 /First 4 /Length 5 ~
                                                                /Filter /FlateDecode /DecodeParms 9 0 R >>~%~
                                                                stream~%5 0 1~%endstream"))))))
      (destructuring-bind (name . objects) case
        (let* ((octets (pdf-of objects :listed t))
               (calls (nth-value 1 (counting-calls (tuatara.defaults::pdf-array-at) (pdf-note octets)))))
          (true (< calls 30) "~a: ~d lists read" name calls))))))

(define-test (metadata pdf-shared-list-gone-through-for-a-price)
  ;; a list of links that every page shares counts each time it is gone through, so that the reading ends, and how
  ;; far it came is said
  (let* ((pages 400)
         (octets (pdf-of (list* (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                                (cons 2 (format nil "<< /Type /Pages /Kids [~{~d 0 R ~}] >>"
                                                (loop for i below pages collect (+ 10 i))))
                                (cons 5 (format nil "[~{~a ~}]" (loop repeat 5000 collect "6 0 R")))
                                (cons 6 "<< /T 1 >>")
                                (cons 7 (format nil "<< /Length 5 >>~%stream~%%%EOF~%endstream"))
                                (loop for i below pages collect (cons (+ 10 i) "<< /Type /Page /Annots 5 0 R >>")))
                         :listed t)))
    (false (search "Read in part" (pdf-note octets)))
    (let ((tuatara.defaults::*pdf-most-steps* 1000000))
      (let ((note (pdf-note octets)))
        (true (search "Read in part" note) "~a" note)
        (true (search "had been gone through, some of it over and over" note) "~a" note)
        (true (search "objects looked for by then" note) "~a" note)))
    (let ((tuatara.defaults::*pdf-most-kept* (- 100000 (* 16 (length octets)))))
      (true (search "read only until its values took" (pdf-note octets)))
      ;; pages not all read are not counted as if they were
      (false (tuatara.defaults::pdf-page-boxes octets)))))

(define-test (metadata pdf-values-of-a-scan-let-go)
  ;; what the scan of a file read of each object is not kept, but for the object streams
  (tuatara.defaults::with-pdf-objects-found
    (let ((objects (tuatara.defaults::pdf-objects-in-file
                    (pdf-of (list (cons 1 "<< /Type /Catalog >>") (cons 2 "[/a /b /c]")
                                  (cons 3 (pdf-packing 5 "(kea)")))))))
      (is equal '(t t nil) (map 'list (lambda (object) (null (tuatara:pdf-indirect-get object :value))) objects)))))

(define-test (metadata pdf-of-thousands-of-pages-read-whole)
  ;; an honest book of 3,000 pages with twenty links on each, its objects packed, is read to its end
  (let* ((pages 3000) (links 20) (each (1+ links))
         (texts (loop for page below pages
                      nconc (loop for k below links
                                  collect (format nil "<< /Type /Annot /Subtype /Link /Rect [~d 100 ~d 120] ~
                                                       /A << /S /URI /URI (https://example.org/~d/~d) >> >>"
                                                  k (+ k 50) page k))
                      collect (format nil "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 595 842] ~
                                                   /Annots [~{~d 0 R ~}] >>"
                                      (loop for k below links collect (+ 100 (* page each) k)))))
         (streams (loop for from from 100 by 3000
                        for number from 200000
                        while texts
                        collect (cons number (pdf-packing-of (loop repeat 3000 while texts collect (pop texts))
                                                             :from from))))
         (octets (pdf-of (list* (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                                (cons 2 (format nil "<< /Type /Pages /Kids [~{~d 0 R ~}] >>"
                                                (loop for page below pages collect (+ 100 (* page each) links))))
                                (cons 3 (format nil "<< /Length 5 >>~%stream~%%%EOF~%endstream"))
                                streams)
                         :listed t)))
    (tuatara.defaults::with-pdf-objects-found
      (let ((note (format nil "~{~a~}" (tuatara.defaults::pdf-metadata-sections octets nil))))
        (false (search "Read in part" note) "~a" note))
      (is = pages (length (tuatara.defaults::pdf-page-boxes octets)))
      ;; every page, link and list between was looked for, and the links let go of
      (true (> (tuatara.defaults::pdf-reading-looked-up tuatara.defaults::*pdf-reading*) (* pages each)))
      (true (< (count-if #'tuatara.defaults::pdf-indirect-p
                         (alexandria:hash-table-values tuatara.defaults::*pdf-objects-found*))
               (* 2 pages))))))

(define-test (metadata pdf-object-let-go-of)
  ;; an object let go of costs next to no memory and is read again when asked for, then kept; one whose value
  ;; another has too stays
  (let ((octets (pdf-of (list (cons 1 "<< /Type /Catalog >>") (cons 5 "[/kea /weka]")
                              (cons 10 (pdf-packing-of (list "[/tui /kiwi]") :places '(0 0)))
                              (cons 11 (pdf-packing-of (list "[/moa]") :from 200))))))
    (flet ((kept () (tuatara.defaults::pdf-reading-kept tuatara.defaults::*pdf-reading*))
           (value (number) (tuatara.defaults::pdf-resolve octets (list :ref number 0))))
      (tuatara.defaults::with-pdf-objects-found
        (value 1)
        (dolist (case '((5 ("/kea" "/weka")) (200 ("/moa"))))
          (destructuring-bind (number value) case
            (let ((before (kept)))
              (is equal value (value number))
              (true (> (kept) before))
              (tuatara.defaults::pdf-forget-object (list :ref number 0))
              (true (<= before (kept) (+ before 64)))
              (is equal value (value number))
              (let ((again (kept)))
                (tuatara.defaults::pdf-forget-object (list :ref number 0))
                (is = again (kept))))))
        (value 100)
        (value 101)
        (let ((before (kept)))
          (tuatara.defaults::pdf-forget-object '(:ref 100 0))
          (is = before (kept)))))))

(define-test (metadata pdf-passed-over-said)
  ;; a list cut in the end of a file read in part, an object stream past those read whose object is then an older
  ;; one, and the objects of one past its first 100,000, are each said
  (let ((start (pdf-of (list (cons 1 "<< /Type /Catalog >>")) :listed t))
        (tuatara.defaults::*pdf-item-limit* 100))
    (let ((end (pdf-of (list (cons 1 "<< /Type /Catalog >>")
                             (cons 6 (format nil "[~{~d ~}]" (loop repeat 101 collect 1))))
                       :listed t)))
      (true (search "Read in part" (pdf-note end)))
      (true (search "Read in part" (pdf-note start :tail end)))
      (false (search "Read in part" (pdf-note start :tail start)))))
  (let* ((octets (pdf-of (list (cons 10 (pdf-packing 5 "<< /Title (older) >>"))
                               (cons 11 (pdf-packing 5 "<< /Title (newer) >>")))))
         (octets (octets-of octets "/Info 5 0 R")))
    (let ((note (pdf-note octets)))
      (true (search "newer" note) "~a" note)
      (false (search "Read in part" note) "~a" note))
    ;; room for one kilobyte: the last alone is read, and that the other was not is said
    (let* ((tuatara.defaults::*pdf-object-streams-read* 1024) (note (pdf-note octets)))
      (true (search "object stream not read" note) "~a" note)))
  (multiple-value-bind (offsets more)
      (tuatara:pdf-object-stream-offsets '(("/N" . 100001) ("/First" . 400004))
                                         (octets-of (format nil "~v@{~a~:*~}" 100001 "1 0 ")))
    (is = 100000 (length offsets))
    (true more)))

(define-test (metadata pdf-information-by-its-cross-reference)
  ;; what else is looked for in the file, an annotation that is not there among it, does not make its information
  ;; one found by scanning; nor does finding that by scanning first hide that it was
  (flet ((note (&rest objects)
           (let* ((text (map 'string #'code-char
                             (pdf-of (list* (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                                            (cons 2 "<< /Type /Pages /Count 1 /Kids [3 0 R] >>")
                                            (cons 3 "<< /Type /Page /Parent 2 0 R /Annots [99 0 R] >>")
                                            (cons 4 (format nil "<< /Length 5 >>~%stream~%%%EOF~%endstream"))
                                            objects)
                                     :listed t)))
                  (at (search "/Root 1 0 R" text)))
             (pdf-note (octets-of (concatenate 'string (subseq text 0 at) "/Info 5 0 R " (subseq text at)))))))
    (let ((note (note (cons 5 "<< /Title (kea) >>"))))
      (true (search "kea" note) "~a" note)
      (false (search "by scanning" note) "~a" note)))
  (let ((octets (pdf-of (list (cons 5 "<< /Title (kea) >>")))))
    (tuatara.defaults::with-pdf-objects-found
      (tuatara.defaults::pdf-resolve octets '(:ref 5 0))
      (tuatara.defaults::note-pdf :scanned nil)
      (tuatara.defaults::pdf-resolve octets '(:ref 5 0))
      (true (getf (tuatara.defaults::pdf-read-notes) :scanned)))))

(define-test (metadata pdf-stream-of-an-attachments-number)
  ;; a stream with the number of a file kept in the PDF, but not the one its readers take, is told of as any other
  ;; that holds a save; the file itself is not
  (flet ((kept (text) (format nil "<< /Length ~d >>~%stream~%~a~%endstream" (length text) text))
         (signs (objects &optional (before ""))
           (let ((octets (pdf-with-table objects :trailer "/Root 1 0 R" :before before)))
             (tuatara.defaults::with-pdf-objects-found
               (mapcar #'car (nth-value 3 (tuatara:pdf-eof-lines octets)))))))
    (let ((inner (map 'string #'code-char (pdf-of (list (cons 1 "<< /Type /Catalog >>") (cons 3 "(x)")) :listed t)))
          (catalog (list (cons 1 "<< /Type /Catalog /Names << /EmbeddedFiles 2 0 R >> >>")
                         (cons 2 "<< /Names [(a) 5 0 R] >>") (cons 5 "<< /EF << /F 7 0 R >> >>"))))
      (is equal '() (signs (append catalog (list (cons 7 (kept inner))))))
      (is equal '(7) (signs (append catalog (list (cons 7 (kept "hello"))))
                            (format nil "7 0 obj~%~a~%endobj~%" (kept inner)))))))

(define-test (metadata pdf-values-given-out-paid-for)
  ;; whoever asks for one object over and over is given nothing once the reading has cost all it may, and so is
  ;; whoever looks in one dictionary over and over: a new reader has no other way to the values
  (let* ((entries 2000)
         (octets (pdf-of (list (cons 1 "<< /Type /Catalog >>")
                               (cons 5 (format nil "<< ~{/K~d 1 ~}>>" (loop for i below entries collect i))))
                         :listed t))
         (tuatara.defaults::*pdf-most-steps* 1000000))
    (flet ((given (function)
             (tuatara.defaults::with-pdf-objects-found
               (values (loop repeat 100000 while (funcall function) count t)
                       (getf (tuatara.defaults::pdf-read-notes) :steps)))))
      (multiple-value-bind (times said) (given (lambda () (tuatara.defaults::pdf-resolve octets '(:ref 5 0))))
        (true (< 10 times 1000) "~d times" times)
        (true said))
      (multiple-value-bind (times said)
          (tuatara.defaults::with-pdf-objects-found
            (let ((dictionary (tuatara.defaults::pdf-resolve octets '(:ref 5 0))))
              (values (loop repeat 100000 while (tuatara:pdf-get dictionary "/K0") count t)
                      (getf (tuatara.defaults::pdf-read-notes) :steps))))
        (true (< 10 times 1000) "~d times" times)
        (true said)))))

(define-test (metadata pdf-shared-dictionary-looked-in-for-a-price)
  ;; one large dictionary that many names of kept files or many pages come to: looking in it is paid for each time
  (let ((large (format nil "<< /Type /Page ~{/K~d 1 ~}>>" (loop for i below 3000 collect i)))
        (tuatara.defaults::*pdf-most-steps* 1000000)
        (holding (cons 7 (format nil "<< /Length 5 >>~%stream~%%%EOF~%endstream"))))
    (dolist (objects (list (list (cons 1 "<< /Type /Catalog /Names << /EmbeddedFiles 2 0 R >> >>")
                                 (cons 2 (format nil "<< /Names [~{~a~}] >>" (loop repeat 2000 collect "(a) 5 0 R ")))
                                 (cons 5 large) holding)
                           (list (cons 1 "<< /Type /Catalog /Pages 2 0 R >>")
                                 (cons 2 (format nil "<< /Type /Pages /Kids [~{~d 0 R ~}] >>"
                                                 (loop for i below 2000 collect (+ 100 i))))
                                 (cons 10 (pdf-packing-of (list large) :places (loop repeat 2000 collect 0)))
                                 holding)))
      (let ((note (pdf-note (pdf-of objects :listed t))))
        (true (search "some of it over and over" note) "~a" note)))))

(defun pdf-information-note (objects &key entries (packed 5))
  "The note for a PDF writing OBJECTS, its information object 5: with no
cross-reference, or with ENTRIES a cross-reference stream listing object PACKED as
in object stream 10 and each other of OBJECTS where it is written."
  (let ((octets (pdf-of objects)))
    (pdf-note
     (if (not entries)
         (octets-of octets "/Info 5 0 R")
         (let ((text (map 'string #'code-char octets)))
           (octets-of octets
                      (format nil "11 0 obj~%<< /Type /XRef /W [1 4 1] /Size 11 /Root 1 0 R /Info 5 0 R /Length 66 >>~%~
                                   stream~%")
                      (coerce (loop for number below 11
                                    for at = (search (format nil "~%~d 0 obj" number) text)
                                    append (cond ((eql number packed) (list 2 0 0 0 10 0))
                                                 (at (list 1 0 0 (ash (1+ at) -8) (logand 255 (1+ at)) 0))
                                                 (t (list 0 0 0 0 0 0))))
                              'vector)
                      (format nil "~%endstream~%endobj~%startxref~%~d~%%%EOF~%" (length octets))))))))

(define-test (metadata pdf-value-that-may-be-old-said)
  ;; when the object stream holding a file's last information cannot be read, an older one is never given as the
  ;; file's own: with a cross-reference none is, and without one it is marked where it stands
  (flet ((stream (damaged)
           (let ((text (pdf-packing 5 "<< /Title (new one) >>")))
             (if damaged (cl-ppcre:regex-replace "/Length" text "/Filter /FlateDecode /Length") text))))
    (let ((objects (list (cons 1 "<< /Type /Catalog >>") (cons 5 "<< /Title (old one) >>"))))
      (flet ((note (damaged &rest keys)
               (apply #'pdf-information-note (append objects (list (cons 10 (stream damaged)))) keys)))
        (dolist (keys '((:entries t) ()))
          (let ((note (apply #'note nil keys)))
            (true (search "new one" note) "~a" note)
            (false (search "old one" note) "~a" note)
            (false (search "perhaps" note) "~a" note)))
        (let ((note (note t :entries t)))
          (false (search "Title :: old one" note) "~a" note)
          (true (search "Information :: in object stream 10, which could not be read" note) "~a" note)
          (true (cl-ppcre:scan "Older information :: Title old one \\(object 5, written at octet [0-9]+; not the file's last\\)"
                               note)
                "~a" note))
        (let ((note (note t)))
          (true (search "Title :: old one (perhaps not the last: an object stream after it was not read)" note)
                "~a" note)))
      ;; an object stream not read before the object is no doubt cast on it
      (let ((note (pdf-information-note (list (cons 1 "<< /Type /Catalog >>") (cons 10 (stream t))
                                              (cons 5 "<< /Title (new one) >>")))))
        (true (search "Title :: new one" note) "~a" note)
        (false (search "perhaps" note) "~a" note))
      (let ((note (pdf-information-note (list (cons 1 "<< /Type /Catalog >>") (cons 10 (stream t))))))
        (true (search "Information :: not found, and an object stream was not read" note) "~a" note)))))

(define-test (metadata pdf-object-stream-not-there-said)
  ;; an object said to be in an object stream the file does not have is told of: older information is given, marked
  ;; so, and a report without the catalog or the page tree is never one of the whole file
  (let ((objects (list (cons 1 "<< /Type /Catalog /Pages 2 0 R >>") (cons 2 "<< /Type /Pages /Kids [] /Count 0 >>")
                       (cons 5 "<< /Title (a title) /Author 6 0 R >>") (cons 6 "(Kea)"))))
    (flet ((note (packed) (pdf-information-note objects :entries t :packed packed))
           (lost (note) (search "1 object said to be in an object stream that was not found, the first such stream 10"
                                note)))
      (let ((whole (note 7)))
        (true (search "Title :: a title" whole) "~a" whole)
        (true (lost whole) "~a" whole)
        (false (search "document's" whole) "~a" whole))
      ;; object 0, which is none, is said by some programs to be in an object stream 0
      (dolist (packed '(nil 0))
        (let ((note (note packed)))
          (false (search "Read in part" note) "~a" note)))
      (let ((note (note 5)))
        (true (search "Information :: in object stream 10, which was not found" note) "~a" note)
        (true (cl-ppcre:scan "Older information :: Title a title \\(object 5, written at octet [0-9]+; not the" note)
              "~a" note)
        (true (search "Older information :: Author Kea" note) "~a" note)
        (true (lost note) "~a" note))
      (let ((note (note 6)))
        (true (search "Author :: in object stream 10, which was not found" note) "~a" note)
        (true (search "Older information :: Author Kea (object 6, written at" note) "~a" note))
      (dolist (case '((1 "catalog") (2 "page tree")))
        (destructuring-bind (number what) case
          (let ((note (note number)))
            (true (search (format nil "the document's ~a (object ~d) was not read: in object stream 10, which was not ~
                                       found" what number)
                          note)
                  "~a" note)
            (true (lost note) "~a" note)))))))

(define-test (metadata pdf-attachment-by-a-place-one-less)
  ;; a cross-reference naming the line end before an object is read all the same: the file kept there is no hidden save
  (let* ((inner (map 'string #'code-char (pdf-of (list (cons 1 "<< /Type /Catalog >>") (cons 3 "(x)")) :listed t)))
         (octets (pdf-of (list (cons 1 "<< /Type /Catalog /Names << /EmbeddedFiles 2 0 R >> >>")
                               (cons 2 "<< /Names [(a) 5 0 R] >>") (cons 5 "<< /EF << /F 7 0 R >> >>")
                               (cons 7 (format nil "<< /Length ~d >>~%stream~%~a~%endstream" (length inner) inner)))
                         :listed t))
         (text (map 'string #'code-char octets))
         (at (1+ (search (format nil "~%7 0 obj") text)))
         (entry (search (format nil "~10,'0d 00000 n" at) text :from-end t)))
    (replace text (format nil "~10,'0d" (1- at)) :start1 entry)
    (tuatara.defaults::with-pdf-objects-found
      (multiple-value-bind (lines doubtful lying holding) (tuatara:pdf-eof-lines (octets-of text))
        (is = 1 (length lines))
        (is equal '(() () ()) (list doubtful lying holding))))))

(define-test (metadata pdf-bound-from-the-file)
  ;; what a reading may keep is measured by the file, not by what a stream in it unpacks to
  (let ((octets (pdf-of (list (cons 1 "<< /Type /Catalog >>")
                              (cons 10 (pdf-packing 5 (format nil "[~{~a ~}]" (loop repeat 1000 collect "/a")))))
                        :listed t)))
    (tuatara.defaults::with-pdf-objects-found
      (tuatara:pdf-object-at (tuatara.text:make-octets 1000000) 0)
      (tuatara.defaults::pdf-resolve octets '(:ref 5 0))
      (is = (length octets) (tuatara.defaults::pdf-reading-size tuatara.defaults::*pdf-reading*)))))

(define-test (metadata pdf-encryption-said-of-streams-not-read)
  ;; the object streams of an encrypted file cannot be read: that it is encrypted is said beside it
  (let ((text (cl-ppcre:regex-replace "/Length" (pdf-packing 5 "(kea)") "/Filter /FlateDecode /Length")))
    (flet ((note (&rest more)
             (pdf-note (pdf-of (list* (cons 1 "<< /Type /Catalog >>") (cons 10 text) more)))))
      (true (search "1 object stream not read (the file is encrypted" (note (cons 6 "<< /Encrypt 7 0 R >>"))))
      (true (search "1 object stream not read, so" (note))))))
