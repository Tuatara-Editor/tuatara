;;;; lisp/viewers/metadata.lisp --- What a file is and what it says of itself, read by Tuatara alone.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x show-file-metadata shows, in a buffer of its own, an Org note of what the
;;;; system knows of a file (its kind by its contents, size, permissions,
;;;; owner, its four times, its SHA-256 sum and extended attributes) and what
;;;; the file says of itself: a photograph's EXIF (camera, times, settings,
;;;; GPS position, the thumbnail kept inside it) in JPEG, TIFF and raw, PNG,
;;;; WebP and HEIF; a PNG's text; XMP, wherever a file keeps it (its edit
;;;; history too); a PDF's document information, how many times it was saved,
;;;; and whether it holds JavaScript, actions or files; an MP3's ID3 tags, a
;;;; FLAC's comments; a video's or sound's times, maker, model and place
;;;; (MP4, QuickTime, M4A); an Office or OpenDocument file's own account of
;;;; itself, as its text view gives it; an OpenPGP message's keys and
;;;; passphrases, from the packets before its encrypted data.
;;;;
;;;; Everything is read here, by Tuatara: no program is run (but gpg
;;;; --list-keys, to name the owners of an encrypted file's keys from your
;;;; keyring, when *METADATA-LOOK-UP-KEY-OWNERS* allows it), nothing in the
;;;; file is run, nothing it names is fetched. The file is read without
;;;; changing its access time, at most *METADATA-LARGEST-READ* octets of it
;;;; at once, every offset and length it gives checked against what was read,
;;;; every structure held to a count; what does not make sense is left out.
;;;; A PDF's values, objects and streams are read by the PDF reader
;;;; (pdf-reader.lisp).

(in-package #:tuatara.defaults)

(defparameter *metadata-largest-read* (* 64 1024 1024)
  "The most octets of a file read at once to find what it says of itself:
a larger one is read at its start and its end, which is where its metadata
is kept.")

(defparameter *metadata-most-fields* 2000
  "The most fields read of one kind of metadata in a file: past them the
rest is left out, and that is said.")

(defparameter *metadata-xmp-most* (* 4 1024 1024)
  "The most octets of one XMP packet read for the note: a larger one is
named, its size given, and not read.")

(defvar *metadata-file* nil
  "While what a file says of itself is read from its start and its end alone, a
list of its open file descriptor (FD), its size and where the part read at its
end begins, so that a packet of XMP lying over the edge of either is read on in
the file; else NIL.")

(defvar *file-metadata-functions* '()
  "Functions of a file's PATH and its kind (TUATARA.IO:OCTETS-KIND's keyword),
given besides the keys :FD, the open file descriptor (FD), :SIZE, its size,
:HEAD, its first octets (TUATARA.IO:+BINARY-SAMPLE+ of them, or all), and
:SAFE, true when the file is not to be read in the editor (READ-HERE-P),
each returning a section of an Org note of what the file says of
itself, or NIL: the readers M-x show-file-metadata asks, each taking the keys
it uses.")

;;; The note's sections

(defun metadata-section (heading fields)
  "A section of the note headed HEADING listing FIELDS, each (LABEL . VALUE),
those with no value left out; an empty string when none has one."
  (let ((fields (remove-if (lambda (f) (or (null (cdr f)) (zerop (length (cdr f))))) fields)))
    (if (null fields)
        ""
        (with-output-to-string (s)
          (format s "* ~a~%" heading)
          (metadata-lines fields s)
          (terpri s)))))

;;; Reading octets safely

(defun fields-kept (fields)
  "FIELDS, each (LABEL . VALUE), as the note lists them: the first
*METADATA-MOST-FIELDS* of them, and for more, a field saying how many of those
read were left out."
  (let ((more (- (length fields) *metadata-most-fields*)))
    (if (plusp more)
        (append (subseq fields 0 *metadata-most-fields*)
                (list (cons "Not listed" (format nil "at least ~:d field~:p more (*metadata-most-fields*)" more))))
        fields)))

(defun file-octets-for-metadata (fd size)
  "The octets of the file open as file descriptor (FD), of SIZE octets, read
to find what it says of itself, as two values. When the file is no larger
than *METADATA-LARGEST-READ* they are all of it and NIL. When it is larger
they are its first half of *METADATA-LARGEST-READ* octets and its last half,
kept apart: the first is the file's own start, so that an offset read in it
stands where the file has it, and one past it is out of reach, never taken
from the end."
  (let ((limit *metadata-largest-read*))
    (if (<= size limit)
        (let* ((octets (make-array size :element-type '(unsigned-byte 8)))
               (read (tuatara.io:read-fd-at fd octets 0)))
          ;; copied only for a short read
          (values (if (= read size) octets (subseq octets 0 read)) nil))
        (let* ((half (floor limit 2))
               (head (make-array half :element-type '(unsigned-byte 8)))
               (tail (make-array half :element-type '(unsigned-byte 8))))
          (tuatara.io:read-fd-at fd head 0)
          (tuatara.io:read-fd-at fd tail (- size half))
          (values head tail)))))

;;; EXIF: a TIFF structure of tags

(defparameter *exif-tags*
  '((#x00FE . "SubfileType") (#x0100 . "ImageWidth") (#x0101 . "ImageLength") (#x0102 . "BitsPerSample")
    (#x0103 . "Compression") (#x0106 . "PhotometricInterpretation") (#x010E . "ImageDescription") (#x010F . "Make")
    (#x0110 . "Model") (#x0111 . "StripOffsets") (#x0112 . "Orientation") (#x0115 . "SamplesPerPixel")
    (#x0116 . "RowsPerStrip") (#x0117 . "StripByteCounts") (#x011A . "XResolution") (#x011B . "YResolution")
    (#x011C . "PlanarConfiguration") (#x011D . "PageName") (#x0128 . "ResolutionUnit") (#x0129 . "PageNumber")
    (#x0131 . "Software") (#x0132 . "DateTime") (#x013B . "Artist") (#x013C . "HostComputer") (#x013D . "Predictor")
    (#x0140 . "ColorMap") (#x0142 . "TileWidth") (#x0143 . "TileLength") (#x0144 . "TileOffsets")
    (#x0145 . "TileByteCounts") (#x014A . "SubIFDs") (#x0152 . "ExtraSamples") (#x0153 . "SampleFormat")
    (#x015B . "JPEGTables") (#x0201 . "ThumbnailOffset") (#x0202 . "ThumbnailLength") (#x0213 . "YCbCrPositioning")
    (#x02BC . "XMP") (#x8298 . "Copyright") (#x83BB . "IPTC") (#x8649 . "Photoshop's resources")
    (#x8773 . "its colour profile (ICC)") (#x829A . "ExposureTime") (#x829D . "FNumber")
    (#x8822 . "ExposureProgram") (#x8827 . "ISOSpeedRatings") (#x8830 . "SensitivityType") (#x9000 . "ExifVersion")
    (#x9003 . "DateTimeOriginal") (#x9004 . "DateTimeDigitized") (#x9010 . "OffsetTime")
    (#x9011 . "OffsetTimeOriginal") (#x9012 . "OffsetTimeDigitized") (#x9101 . "ComponentsConfiguration")
    (#x9201 . "ShutterSpeedValue") (#x9202 . "ApertureValue") (#x9203 . "BrightnessValue")
    (#x9204 . "ExposureBiasValue") (#x9205 . "MaxApertureValue") (#x9206 . "SubjectDistance")
    (#x9207 . "MeteringMode") (#x9208 . "LightSource") (#x9209 . "Flash") (#x920A . "FocalLength")
    (#x9214 . "SubjectArea") (#x927C . "MakerNote") (#x9286 . "UserComment") (#x9290 . "SubSecTime")
    (#x9291 . "SubSecTimeOriginal") (#x9292 . "SubSecTimeDigitized") (#x9C9B . "XPTitle") (#x9C9C . "XPComment")
    (#x9C9D . "XPAuthor") (#x9C9E . "XPKeywords") (#x9C9F . "XPSubject") (#xA000 . "FlashpixVersion")
    (#xA001 . "ColorSpace") (#xA002 . "PixelXDimension") (#xA003 . "PixelYDimension") (#xA217 . "SensingMethod")
    (#xA300 . "FileSource") (#xA301 . "SceneType") (#xA401 . "CustomRendered") (#xA402 . "ExposureMode")
    (#xA403 . "WhiteBalance") (#xA404 . "DigitalZoomRatio") (#xA405 . "FocalLengthIn35mmFilm")
    (#xA406 . "SceneCaptureType") (#xA420 . "ImageUniqueID") (#xA430 . "CameraOwnerName")
    (#xA431 . "BodySerialNumber") (#xA432 . "LensSpecification") (#xA433 . "LensMake") (#xA434 . "LensModel")
    (#xA435 . "LensSerialNumber") (#x935C . "Photoshop's layers") (#xA436 . "ImageTitle") (#xA437 . "Photographer")
    (#xA438 . "ImageEditor") (#xA439 . "CameraFirmware") (#xA43A . "RAWDevelopingSoftware")
    (#xA43B . "ImageEditingSoftware") (#xA43C . "MetadataEditingSoftware") (#xB000 . "MPFVersion")
    (#xB001 . "NumberOfImages") (#xB002 . "MPEntry") (#xB003 . "ImageUIDList") (#xB004 . "TotalFrames")
    (#xC4A5 . "PrintImageMatching"))
  "The names of the EXIF tags of a picture's main and EXIF parts, by number.")

(defparameter *exif-table-tags* '(#x0111 #x0117 #x0120 #x0121 #x012D #x0140 #x0144 #x0145 #x014A #xB002)
  "The EXIF (TIFF) tags whose values are lists of places and sizes or tables of
colours, which hold no words.")

(defparameter *exif-gps-tags*
  '((0 . "GPSVersionID") (1 . "GPSLatitudeRef") (2 . "GPSLatitude") (3 . "GPSLongitudeRef") (4 . "GPSLongitude")
    (5 . "GPSAltitudeRef") (6 . "GPSAltitude") (7 . "GPSTimeStamp") (8 . "GPSSatellites") (9 . "GPSStatus")
    (10 . "GPSMeasureMode") (11 . "GPSDOP") (12 . "GPSSpeedRef") (13 . "GPSSpeed") (14 . "GPSTrackRef")
    (15 . "GPSTrack") (16 . "GPSImgDirectionRef") (17 . "GPSImgDirection") (18 . "GPSMapDatum")
    (27 . "GPSProcessingMethod") (29 . "GPSDateStamp") (31 . "GPSHPositioningError"))
  "The names of the EXIF tags of a picture's GPS part, by number.")

;; 129 is EXIF 3.0's text in UTF-8, 16 to 18 the wide numbers of BigTIFF
(defun exif-type-size (type)
  "The octets one item of an EXIF (TIFF) field of TYPE takes, or NIL for a type not known."
  (case type ((1 2 6 7 129) 1) ((3 8) 2) ((4 9 11 13) 4) ((5 10 12 16 17 18) 8) (t nil)))

(defun account-for-exif-tables (octets fields)
  "Account for those of FIELDS, one directory's as EXIF-READ gives them, that are
tables of numbers (*EXIF-TABLE-TAGS*) in OCTETS, each as long as the size of the
picture and the way it is kept make it."
  (labels ((number (tag &optional default)
             (let ((value (third (find tag fields :key #'second))))
               (if (and (consp value) (integerp (first value)) (plusp (first value))) (first value) default)))
           (pieces (size piece) (if (and size piece) (ceiling size piece) nil))
           (items (tag)
             (let ((planes (if (= 2 (number 284 1)) (number 277 1) 1)) (colours (ash 1 (min 16 (number 258 1)))))
               (case tag
                 ((273 279) (let ((rows (number 257))) (and rows (* planes (pieces rows (number 278 rows))))))
                 ((324 325) (let ((across (pieces (number 256) (number 322))) (down (pieces (number 257) (number 323))))
                              (and across down (* planes across down))))
                 (320 (* 3 colours))
                 (301 (* (if (eql colours (sixth (find 301 fields :key #'second))) 1 3) colours))))))
    (tuatara.runtime:job-check-stop)
    (loop for (part tag nil size at count) in fields
          when (and size count (plusp size) (plusp count) (member tag *exif-table-tags*))
            do (let ((items (items tag)))
                 (account-for-table octets at (+ at size) (and items (* items (floor size count)))
                                    (exif-tag-name part tag) :colours (member tag '(320 301)))))))

(defun exif-tag-name (part tag)
  "The name of TAG, its number, in PART of an EXIF (EXIF-READ), or its number in words."
  (or (cdr (assoc tag (case part
                        (:gps *exif-gps-tags*)
                        (:interop '((1 . "InteroperabilityIndex") (2 . "InteroperabilityVersion")))
                        (t *exif-tags*))))
      (format nil "Tag 0x~4,'0x" tag)))

(defun account-for-octet-value (part tag at total shown)
  "Account for the TOTAL octets from AT that are the value of TAG of PART of an
EXIF, kept as octets, of which the report shows the first SHOWN, or none."
  (let ((name (if (= tag #x927C) "MakerNote, the maker's own notes" (exif-tag-name part tag))))
    (cond ((member tag *exif-table-tags*) nil) ; once its directory is read (ACCOUNT-FOR-EXIF-TABLES)
          ;; these have readers of their own (TIFF-DATA-SECTIONS)
          ((and (eq part :image) (member tag '(#x02BC #x83BB #x8649))) (account-for at (+ at total) :within name))
          ((plusp shown)
           (account-for at (+ at total) :within name)
           (account-for at (+ at (min shown total)) :read))
          (t (account-for at (+ at total) :not-read name)))))

(defun exif-comment-words (octets at end name big)
  "A user's comment kept in OCTETS from AT below END, NAME in words, as the value
of a field: its first eight octets name its characters, BIG when the EXIF has the
most significant octet first. One without such a name is read from its first octet."
  (flet ((marked-p (mark) (and (<= (+ at 8) end) (tuatara.text:octets-at-p octets mark at))))
    (let ((encoding (cond ((marked-p '(85 78 73 67 79 68 69 0)) (if big :utf-16be :utf-16le))
                          ((marked-p '(74 73 83 0 0 0 0 0)) :jis)
                          ((marked-p '(65 83 67 73 73 0 0 0)) :unsaid)
                          ((and (<= (+ at 8) end) (every #'zerop (subseq octets at (+ at 8)))) :unsaid))))
      (when encoding (account-for at (+ at 8) :read))
      (kept-words octets (if encoding (+ at 8) at) end name :encoding (or encoding :unsaid)))))

(defun exif-numbers (int at type count)
  "COUNT numbers of the EXIF TYPE from AT, read by INT as TIFF-ENTRIES' second value reads, a fraction as a pair."
  (loop with size = (exif-type-size type)
        for p from at by size
        repeat count
        collect (flet ((int (at n) (funcall int at n)))
                  (ecase type
                    (3 (int p 2)) (8 (octets-signed (int p 2) 16))
                    ((4 13) (int p 4)) (9 (octets-signed (int p 4) 32))
                    ((16 18) (int p 8)) (17 (octets-signed (int p 8) 64))
                    (5 (cons (int p 4) (int (+ p 4) 4)))
                    (10 (cons (octets-signed (int p 4) 32) (octets-signed (int (+ p 4) 4) 32)))))))

(defun exif-value (octets start int part entry big)
  "The value ENTRY, one TIFF-ENTRIES gives of PART of the EXIF in OCTETS from
START, INT reading a number as TIFF-ENTRIES' second value does, BIG when the most
significant octet comes first: four values, the value, how many octets it has as
the file keeps it, where they begin, and how many items it is of. Text
and octets to their first 4 KB, and 64 numbers. NIL when
it cannot be read, or the report has no room for it, which is said (PART-ENDED)."
  (destructuring-bind (tag type number value inline) entry
    (declare (ignore value))
    (let* ((size (exif-type-size type))
           (total (and size (* size number)))
           (at (cond ((null total) nil) ((<= total 4) inline) (t (funcall int inline 4))))
           (from (and at (+ start at)))
           (name (exif-tag-name part tag)))
      (cond ((null size)
             (part-ended :limit (+ start inline) "names ~a of a type not known here, ~d, so that it is not read" name
                         type))
            ((> (+ from total) (length octets))
             (part-ended :outside from "names a value past the end, ~a's, of ~:d octets" name total))
            ((zerop number) (values (and (member type '(2 129)) "(blank)") 0 from))
            ((member type '(2 129)) (values (kept-words octets from (+ from total) name) total from))
            ;; Windows' titles, in UTF-16
            ((and (member type '(1 7)) (<= #x9C9B tag #x9C9F))
             (values (kept-words octets from (+ from total) name :encoding :utf-16le) total from))
            ((and (member type '(1 7)) (= tag #x9286))
             (values (exif-comment-words octets from (+ from total) name big) total from))
            ((not (report-room-p (+ 512 (min total 4096)))) (account-for from (+ from total) :not-read name))
            ((member type '(1 6 7 11 12))
             (account-for-octet-value part tag from total (if (<= total 32) total 0))
             (values (subseq octets from (+ from (min total 4096))) total from number))
            (t (account-for-octet-value part tag from total (* 64 size))
               (values (exif-numbers int at type (min number 64)) total from number))))))

(defun exif-read (octets start &key pages (named "its EXIF") directory (seen (list nil)))
  "The tags of the TIFF structure (EXIF) in OCTETS from START, as a list of
\(PART TAG VALUE SIZE AT COUNT) in order, TAG its number, PART one of :IMAGE,
:EXIF, :GPS, :INTEROP and :THUMBNAIL, SIZE the octets the value has in the file
and COUNT its items, of which VALUE may be only the first, and AT where in
OCTETS they are, those three NIL for one not read; and as a second value
where the directory after the picture's is, 0 when it is the last. With
PAGES, for a file whose directories after the first are its further pages, that
one is left to the caller, else it is read as a thumbnail's. The picture's is the
one at DIRECTORY, an offset from START, or else the first. Each offset is
checked, each directory read once, those of SEEN, a list whose first is NIL, not
again, no more than one past *METADATA-MOST-FIELDS* tags of each. Values are read
as their type says (EXIF-VALUE). How the reading ended is said of the part NAMED
\(READING-PART)."
  (let ((big (tuatara.text:octets-at-p octets "MM" start)) (fields '()) (most (1+ *metadata-most-fields*)) (after 0))
    (labels ((walk (at part)
               (when (report-spent-p) (return-from walk nil))
               (when (or (null at) (<= (length octets) (+ start at 1)))
                 (return-from walk (part-ended :outside at "names a place for its ~(~a~) tags past the end" part)))
               (when (or (zerop at) (member at (cdr seen)))
                 (return-from walk (part-ended :damaged (+ start at) "names no place of its own for its ~(~a~) tags"
                                               part)))
               (push at (cdr seen))
               (multiple-value-bind (entries int next count)
                   (tuatara.io:tiff-entries octets :start start :ifd at :most most :little (not big))
                 (let ((end (+ start at 2 (* 12 count))))
                   (account-for (+ start at) (if (> count most) (+ start at 2 (* 12 most)) (+ end (if next 4 0)))
                                :read)
                   (cond ((< (length entries) (min count most))
                          (part-ended :outside (+ start at) "names ~:d ~(~a~) tags, of which ~:d are there" count part
                                      (length entries)))
                         ((> count most)
                          (part-ended :limit (+ start at) "names ~:d ~(~a~) tags, of which ~:d were read ~
                                                           (*metadata-most-fields*)" count part most))
                         ;; a program may leave out the place of the next directory, or write half of it
                         ((and (null next) (> (- (length octets) end) 2))
                          (part-ended :outside (+ start at) "is cut short after its ~(~a~) tags" part)))
                   (read-entries entries int part)
                   ;; the part after the picture's own: its thumbnail
                   (when (eq part :image)
                     (setf after (or next 0))
                     (unless (or pages (zerop after)) (walk after :thumbnail))))))
             (read-entries (entries int part)
               (let ((before fields))
                 (dolist (entry entries) (read-entry entry int part))
                 (account-for-exif-tables octets (remove-if-not (lambda (of) (eq of part)) (ldiff fields before)
                                                        :key #'first))))
             (read-entry (entry int part)
               (multiple-value-bind (value size from count) (exif-value octets start int part entry big)
                 (let ((below (cond ((eq part :image) (case (first entry) (#x8769 :exif) (#x8825 :gps)))
                                    ((and (eq part :exif) (= (first entry) #xA005)) :interop))))
                   (if below
                       (when value (walk (and (consp value) (first value)) below))
                       (push (list part (first entry) value size from count) fields))))))
      (reading-part (named)
        (let ((mark (tuatara.text:octets-integer octets (+ start 2) 2 :big-endian big)))
          ;; 42, or what a camera's raw writes in its place (Panasonic's, Olympus's)
          (if (and (or big (tuatara.text:octets-at-p octets "II" start)) (member mark '(42 #x55 #x4F52 #x5352)))
              (progn (account-for start (+ start 8) :read)
                     (walk (or directory (tuatara.text:octets-integer octets (+ start 4) 4 :big-endian big)) :image)
                     (part-ended :whole))
              (part-ended :damaged start "does not begin as EXIF does")))))
    (values (nreverse fields) after)))

(defun exif-tags (octets &key (start 0) (end (length octets)))
  "The tags of the EXIF whose TIFF structure lies in OCTETS from START to END
\(in a JPEG, its APP1 segment after \"Exif\" and two zero octets; a TIFF file
from 0), as a list of (PART TAG VALUE SIZE) in order. PART is :IMAGE, :EXIF,
:GPS, :INTEROP or :THUMBNAIL, TAG the tag's number (#x010F the maker of the
device). VALUE is a string for text, Windows' titles and a user's comment among
it, with what must be said when its characters are not certain, a vector of octets
for octets, else a list
of the numbers the tag holds, each fraction a pair (NUMERATOR . DENOMINATOR),
NIL for none; SIZE is how many octets it takes in the file. Every offset is
checked against END, each part read once, and at most one past
*METADATA-MOST-FIELDS* tags of each kept; text and octets to their first 4 KB,
and 64 numbers. More may stand in each list after these. Nothing outside START
to END is read. NIL when there is no TIFF structure."
  (cond ((not (<= 0 start end (length octets))) '())
        ((= end (length octets)) (values (exif-read octets start)))
        (t (values (exif-read (subseq octets start end) 0)))))

(defun exif-tag (tags part tag)
  "The value of TAG, its number, of PART in TAGS, as EXIF-TAGS gives them;
NIL when there is none."
  (third (find-if (lambda (f) (and (eq (first f) part) (eql (second f) tag))) tags)))

(defun exif-thumbnail-place (tags)
  "Where the thumbnail TAGS, as EXIF-TAGS gives them, name lies, as three
values: its offset from the start of the TIFF structure, its length in octets,
and its compression (6 a JPEG, 1 none); NIL when they name none."
  (let ((offset (first (exif-tag tags :thumbnail #x0201)))
        (length (first (exif-tag tags :thumbnail #x0202)))
        (compression (first (exif-tag tags :thumbnail #x0103))))
    (cond ((and (integerp offset) (integerp length))
           (values offset length (and (integerp compression) compression)))
          ((or offset length)
           (part-ended :unusual nil "names ~:[the length of a thumbnail and not its place~;~
                                     the place of a thumbnail and not its length~]" offset)))))

(defun exif-resolution (tags)
  "The resolution TAGS, as EXIF-TAGS gives them, give the picture, as
\(ACROSS DOWN) in pixels to the inch; NIL when they give none, or in no unit."
  (flet ((number (tag)
           (let ((r (first (exif-tag tags :image tag))))
             (and (consp r) (integerp (car r)) (integerp (cdr r)) (plusp (car r)) (plusp (cdr r))
                  (/ (car r) (cdr r))))))
    (let ((across (number #x011a)) (down (number #x011b))
          (unit (or (first (exif-tag tags :image #x0128)) 2)))
      (when (and across down (member unit '(2 3)))
        (if (= unit 2) (list across down) (list (* across 254/100) (* down 254/100)))))))

(defun exif-rational-words (r)
  "R, a fraction (NUMERATOR . DENOMINATOR) as EXIF keeps it, in words: 1/125 below 1, else a decimal."
  (destructuring-bind (n . d) r
    (cond ((or (null n) (null d) (zerop d)) (format nil "~a/~a" n d))
          ((integerp (/ n d)) (format nil "~d" (/ n d)))
          ((and (< (abs n) d) (= 1 (abs n))) (format nil "~d/~d" n d))
          (t (string-right-trim "." (string-right-trim "0" (format nil "~,4f" (/ n d))))))))

(defun exif-value-words (field)
  "The value of FIELD, one EXIF-READ gives, as words, with its size in the file when it was not read whole."
  (destructuring-bind (tag value size at count) (rest field)
    (declare (ignore at))
    (cond ((null value) (if (eql size 0) "(blank)" ""))
          ((stringp value) value)
          ((and (vectorp value) (member tag '(#x9000 #xA000 #xB000 0 2)) (<= (length value) 8))
           (if (or (= tag 0) (find 0 value))
               (format nil "~{~d~^.~}" (coerce value 'list))
               (octets-text value 0 (length value))))
          ;; data of other formats, given in sections of their own
          ((and (listp value) (member tag '(#x83BB #x8649 #x8773))) (format nil "~:d octets" size))
          ((and (vectorp value) (= tag #x927C)) (format nil "~:d octets of the maker's own notes (not read)" size))
          ((vectorp value) (if (<= size 32)
                               (format nil "~a~@[ (as text: ~s)~]" (tuatara.text:octets-hex value :upper-case t)
                                       (and (text-p value 0 size) (likely-words value 0 size)))
                               (format nil "~:d octets" size)))
          ((listp value)
           (format nil "~{~a~^ ~}~@[ (the first ~:d of ~:d numbers)~]"
                   (mapcar (lambda (v) (if (consp v) (exif-rational-words v) v)) value)
                   (and (> count (length value)) (length value)) count))
          (t (princ-to-string value)))))

(defun exif-degrees (value reference)
  "The degrees, minutes and seconds VALUE (three fractions) of a GPS position,
south or west by REFERENCE (S, W), as a signed decimal, or NIL."
  (when (and (listp value)
             (= (length value) 3)
             (every (lambda (r) (and (consp r) (car r) (cdr r) (plusp (cdr r)))) value))
    (let ((degrees (+ (/ (car (first value)) (cdr (first value)))
                      (/ (/ (car (second value)) (cdr (second value))) 60)
                      (/ (/ (car (third value)) (cdr (third value))) 3600))))
      (* (if (member reference '("S" "W") :test #'equal) -1 1) degrees))))

(defun exif-position (tags)
  "The place TAGS (EXIF-READ) give, in words, its degrees as decimals and its height; NIL when they give none."
  (flet ((tag (number) (exif-tag tags :gps number)))
    (let ((latitude (exif-degrees (tag 2) (tag 1))) (longitude (exif-degrees (tag 4) (tag 3)))
          (altitude (let ((a (first (tag 6)))) (and (consp a) (cdr a) (plusp (cdr a)) (/ (car a) (cdr a)))))
          (below (let ((r (tag 5))) (and (vectorp r) (plusp (length r)) (= 1 (aref r 0))))))
      (and latitude longitude
           (format nil "~,6f, ~,6f~@[ (~a m ~:[above~;below~] sea level)~]"
                   (float latitude 1d0) (float longitude 1d0)
                   (and altitude (string-right-trim "." (string-right-trim "0" (format nil "~,1f" (float altitude)))))
                   below)))))

(defun exif-section (tags where)
  "The section of the note giving TAGS, an EXIF's (EXIF-READ), found WHERE (in its
APP1 segment): its position as decimal degrees first when it has one, then each
tag, the thumbnail's size; an empty string when there are none."
  (let ((thumbnail (first (exif-tag tags :thumbnail #x0202))))
    (metadata-section
     (format nil "EXIF (~a)" where)
     (append
      (list (cons "Position" (exif-position tags))
            (cons "Thumbnail" (and (integerp thumbnail)
                                   (if (zerop thumbnail)
                                       "none, but a place for one, of 0 octets"
                                       (format nil "~:d octets, a picture of its own kept inside it (it may show ~
                                                    it as it was before a change)" thumbnail)))))
      (fields-kept
       (loop for field in tags
             for (part number) = field
             unless (and (eq part :thumbnail) (member number '(#x0201 #x0202)))
               collect (cons (format nil "~a~@[ (~a)~]" (exif-tag-name part number)
                                     (and (eq part :thumbnail) "thumbnail"))
                             (let ((words (exif-value-words field)))
                               ;; one with nothing in it is listed too; one not read has been told of
                               (if (and (third field) (zerop (length words))) "(blank)" words)))))))))

;;; PDF

(defun pdf-metadata (octets &key tail)
  "The sections of the note for the PDF in OCTETS: its version, how many times
it was saved, its document information (title, author, the programs that
made it, its dates), whether it is encrypted, and what in it could act
\(JavaScript, actions, files kept inside it), none of it run. With TAIL, the
end of a file of which OCTETS is the start, what could act is looked for
in TAIL too. Its objects are found once for all (WITH-PDF-OBJECTS-FOUND),
so that a file naming a great many it does not have is read in a bounded
time."
  (with-pdf-objects-found
    (pdf-metadata-sections octets tail)))

(defparameter *pdf-acting-names*
  '(("/JavaScript" . "JavaScript") ("/JS" . "JavaScript") ("/OpenAction" . "an action on opening")
    ("/AA" . "actions on events") ("/Launch" . "an action starting a program")
    ("/EmbeddedFile" . "files kept inside it")
    ("/RichMedia" . "media") ("/XFA" . "an XFA form") ("/SubmitForm" . "a form sent somewhere"))
  "The names whose presence in a PDF the note tells of under Holds, each with
what it says of them: what in the file could act, none of it run.")

(defun pdf-information-fields (octets reference)
  "The fields of the document information of the PDF in OCTETS, REFERENCE a
dictionary or a reference to one, each (NAME . WORDS): the values it names
followed there, dates in words, a text that names no encoding as the likeliest
reading of it (LIKELY-WORDS). One that could not be read, or may not be the
last the file has, is said to be so on its own line (PDF-DOUBT-WORDS); what the
file still writes of one that could not be read follows it, as \"Older
information\", with where it stands (PDF-OLDER-OBJECT). NIL when REFERENCE names
no dictionary there."
  (labels ((value-words (key v)
             (cond ((not (stringp v)) (princ-to-string v))
                   ((member key '("/CreationDate" "/ModDate") :test #'string=) (pdf-date-words v))
                   (t (octet-characters-words v))))
           (older (reference fields)
             "What REFERENCE named before, by FIELDS, a function of that value giving (NAME . WORDS) for each."
             (multiple-value-bind (object where) (pdf-older-object octets reference)
               (loop for (name . words) in (and object (funcall fields (pdf-indirect-value object)))
                     collect (cons "Older information" (format nil "~a ~a (~a)" name words where)))))
           (fields (info doubt)
             (loop for (key . value) in (and (pdf-dictionary-p info) info)
                   for name = (subseq key 1)
                   for v = (pdf-resolve octets value)
                   for own = (or (pdf-doubt-words value) doubt)
                   for text = (if (and own (null v)) own (value-words key v))
                   ;; many fields may name one long value: the words of each count
                   while (pdf-spend :kept (* 4 (length text)))
                   collect (cons name (format nil "~a~@[ (~a)~]" text (and v own)))
                   when (and own (null v))
                     append (older value (lambda (old) (and old (list (cons name (value-words key old)))))))))
    (let* ((info (pdf-resolve octets reference)) (doubt (pdf-doubt-words reference)))
      (if (and doubt (null info))
          (cons (cons "Information" doubt) (older reference (lambda (old) (fields old nil))))
          (fields info doubt)))))

(defun pdf-scanned-information (octets)
  "The document information the last /Info written in OCTETS, part of a PDF,
names: a dictionary, or a reference to one; NIL when there is none."
  (let ((at (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "/Info")) octets :from-end t)))
    (and at (pdf-object-at octets (+ at 5)))))

(defun pdf-information (octets tail)
  "The fields of the document information of the PDF in OCTETS
\(PDF-INFORMATION-FIELDS), TAIL its end when OCTETS is only its start. That
of its last trailer, read by its cross-reference; for a file read in part,
that the last trailer in TAIL names, its objects found by scanning TAIL,
else OCTETS. Else that of the last /Info written in OCTETS, found by
scanning. A second value is true when any of it was found by scanning."
  (let ((trailer (and (not tail) (pdf-trailer octets))))
    (note-pdf :scanned nil)
    (if trailer
        (let ((fields (pdf-information-fields octets (pdf-get trailer "/Info"))))
          (values fields (getf (pdf-read-notes) :scanned)))
        (let ((info (and tail (pdf-scanned-information tail))))
          (values (or (and info (with-pdf-objects-found (pdf-information-fields tail info)))
                      (and info (pdf-ref-p info) (pdf-information-fields octets info))
                      (pdf-information-fields octets (pdf-scanned-information octets)))
                  t)))))

(defun pdf-metadata-sections (octets tail)
  "The sections of PDF-METADATA's note for the PDF in OCTETS, TAIL its end
when OCTETS is only its start: its saves then counted in both parts, at
least so many, the middle not read."
  (let* ((version (let ((header (tuatara.io:pdf-header-at octets)))
                    (and header (octets-text octets (+ header 5) (min (length octets) (+ header 8))))))
         ;; first, while nothing else in the file has used up what may be read of it
         (information (multiple-value-list (pdf-information octets tail)))
         (fields (progn (unless tail (note-pdf-lost octets))
                        (first information)))
         (saves (+ (length (pdf-eof-lines octets))
                   (if tail (length (with-pdf-objects-found (pdf-eof-lines tail))) 0)))
         (wanted (cons "/Encrypt" (mapcar #'car *pdf-acting-names*)))
         (names '())
         (unread (multiple-value-bind (found unread) (pdf-names-found octets wanted)
                   (setf names found)
                   (if tail
                       (multiple-value-bind (found more) (with-pdf-objects-found (pdf-names-found tail wanted))
                         (setf names (union names found :test #'string=))
                         (append unread more))
                       unread)))
         (encrypted (member "/Encrypt" names :test #'string=))
         (acts (loop for (name . words) in *pdf-acting-names*
                     when (member name names :test #'string=) collect words))
         (editing (pdf-editing-data-fields octets)))
    (list (metadata-section
           "What the PDF says of itself"
           (append (list (cons "PDF version" version)
                         (cons "Saved" (and (plusp saves)
                                            (format nil "~:[~;at least ~]~d time~:p~:[~; (changed after it was made: ~
                                                         each later save is kept beside the first)~]"
                                                    tail saves (> saves 1))))
                         (cons "Encrypted" (and encrypted "yes: what it says of itself may be scrambled")))
                   fields
                   (list (cons "Information found" (and fields (second information)
                                                        "by scanning the file, not from the cross-reference"))
                         (cons "Cross-reference" (and (getf (pdf-read-notes) :too-many)
                                                      (format nil "lists more than ~:d objects: the rest were not read"
                                                              *pdf-most-entries*)))
                         ;; said once all else is read, of the start and the end of the file alike
                         (cons "Read in part" (pdf-read-in-part-words encrypted)))
                   (list (cons "Holds"
                               (and acts
                                    (format nil
                                            "~{~a~^, ~} (none run here)"
                                            (remove-duplicates acts :test #'string= :from-end t))))
                         (cons "Not searched"
                               (and unread
                                    (format nil "~:d object stream~:p, so it may hold more than is said here, ~
                                                 encryption and what could act too: ~{~{~a (~:d)~}~^; ~}"
                                            (reduce #'+ unread :key #'cdr)
                                            (mapcar (lambda (u) (list (car u) (cdr u))) unread)))))))
          (metadata-section "Editing data kept inside it" editing))))

;;; Office and OpenDocument files: their text view's own account

(defun office-about (note)
  "The section of NOTE, the Org note an Office or OpenDocument reader made,
whose heading begins * About this; NIL when it has none."
  (let* ((start (search (format nil "~%* About this") note))
         (start (if start (1+ start) (and (uiop:string-prefix-p "* About this" note) 0)))
         (end (and start (search (format nil "~%* ") note :start2 (1+ start)))))
    (and start (subseq note start (if end (1+ end) (length note))))))

(defun office-about-shut-in (inputs directory kind)
  "Run shut in by OFFICE-METADATA (TUATARA:SANDBOX-CALL), never in the editor:
what the Office or OpenDocument file, the first of INPUTS, of KIND (the :KIND
of an entry of *OFFICE-FORMATS*), says of itself (OFFICE-ABOUT), read by its
kind's reader. DIRECTORY is not written in."
  (declare (ignore directory))
  (let ((path (first inputs))
        (office (find kind *office-formats* :key (lambda (f) (getf f :kind)))))
    (office-about (funcall (getf office :read) path
                           :octets (tuatara.io:file-octets path :limit *office-largest-file*)))))

(defun office-metadata (path kind &key fd size safe &allow-other-keys)
  "The section of the note giving what the Office or OpenDocument file at PATH,
of KIND, open as file descriptor (FD), of SIZE octets, says of itself: the
first section of the note its reader makes (OFFICE-ABOUT). The reader runs
shut in by the sandbox on that very file (OFFICE-ABOUT-SHUT-IN), whatever is
at PATH by then. With no sandbox here it runs in the editor, on the octets
read through FD, for a file it may read there (READ-HERE-P), and not at all
with SAFE or for any other, the section saying why."
  (let* ((office (office-preview-format kind (tuatara.io:native-file-name path)))
         (read (getf office :read)))
    (when read
      (flet ((unread (why) (format nil "* About this file~%It could not be read: ~a~%" why)))
        (let ((directory (new-private-directory (private-cache-directory "sandbox-copies/"))))
          (list
           (unwind-protect
                (multiple-value-bind (about failure outcome)
                    (tuatara.packages:sandbox-call 'office-about-shut-in (list fd) directory
                                                   :arguments (list (getf office :kind))
                                                   :label (format nil "The reader of the ~a" (getf office :words)))
                  (cond ((eq outcome :done) (if (stringp about) about ""))
                        ((and (eq outcome :unavailable) (not safe) (read-here-p path))
                         (handling-errors-reported ("reading what ~a says of itself" path)
                             (or (office-about (funcall read path
                                                        :octets (fd-octets fd path size *office-largest-file*)))
                                 "")
                           (error (e) (unread e))))
                        (t (unread failure))))
             (delete-private-directory directory))))))))

;;; The note

(defun mode-words (mode)
  "The permissions of MODE as ls shows them: -rw-r--r--, with the octal number after."
  (format nil "~a (~4,'0o)" (first (mode-field mode)) (logand mode #o7777)))

(defun file-facts-section (path stamp kind words sum)
  "The section of the note giving what the system knows of the file at PATH:
its STAMP, KIND and WORDS (by its contents) and its SHA-256 SUM."
  (let* ((name (tuatara.io:native-file-name path))
         (link (handler-case (sb-posix:readlink (tuatara.io:native path)) (sb-posix:syscall-error () nil)))
         (times (tuatara.io:path-times path))
         (owner (tuatara.io:owner-name (tuatara.io:stamp-uid stamp)))
         (group (tuatara.io:owner-group-name (tuatara.io:stamp-gid stamp))))
    (flet ((time-of (key) (let ((n (getf times key))) (and n (time-words (mtime-universal-time n))))))
      (metadata-section
       "The file"
       (list (cons "Path" (escape-controls (tuatara.io:native path)))
             (cons "Link to" (and link (escape-controls link)))
             (cons "Kind"
                   (format nil
                           "~a~:[~; (its name says otherwise: ~a)~]"
                           (or words "text, or a kind not told by its contents")
                           (and kind (tuatara.io:kind-name-disagrees-p kind name)) name))
             (cons "MIME type" (and kind (file-mime-type kind name)))
             (cons "Size"
                   (format nil
                           "~:d octets (~a)"
                           (tuatara.io:stamp-size stamp)
                           (octets-words (tuatara.io:stamp-size stamp))))
             (cons "Permissions" (mode-words (tuatara.io:stamp-mode stamp)))
             (cons "Owner" (format nil "~a (~d), group ~a (~d)" (or owner "unknown") (tuatara.io:stamp-uid stamp)
                                   (or group "unknown") (tuatara.io:stamp-gid stamp)))
             (cons "Modified" (time-of :modified))
             (cons "Changed" (let ((w (time-of :changed)))
                               (and w (format nil "~a (its contents, name, owner or permissions)" w))))
             (cons "Accessed"
                   (let ((w (time-of :accessed)))
                     (and w (format nil "~a (as it was before this look, which leaves it alone)" w))))
             (cons "Born" (or (time-of :born) "not kept by its file system"))
             (cons "Inode"
                   (format nil
                           "~d on device ~d, ~d name~:p"
                           (tuatara.io:stamp-ino stamp)
                           (tuatara.io:stamp-dev stamp)
                           (tuatara.io:stamp-nlink stamp)))
             (cons "SHA-256" (or sum "not summed")))))))

(defun xattr-section (fd)
  "The section of the note giving the extended attributes of the file open as
file descriptor (FD) (where a browser keeps the address it was downloaded
from, the SELinux label, ACLs)."
  (metadata-section
   "Extended attributes"
   (loop for name in (tuatara.io:fd-xattr-names fd)
         for value = (tuatara.io:fd-xattr-value fd name)
         for text = (and value (every (lambda (o) (or (>= o 32) (member o '(0 9 10 13)))) value)
                         (handler-case (sb-ext:octets-to-string value :external-format :utf-8)
                           (sb-int:character-decoding-error () nil)))
         collect (cons name (cond ((null value) "(cannot be read)")
                                  (text (string-right-trim (string (code-char 0)) text))
                                  (t (format nil
                                             "~a (~:d octets)"
                                             (tuatara.text:octets-hex value :end (min 64 (length value)) :upper-case t)
                                             (length value))))))))

;;; OpenPGP: who an encrypted file is for, read from its packets

(define-setting *metadata-look-up-key-owners* :ask
  "Whether M-x show-file-metadata looks up, in your own GnuPG keyring, whose the
keys an encrypted file is for are.
It runs gpg --list-keys; the file itself is never given to gpg.
- t: it looks them up.
- :ask: it asks each time.
- nil: it never does, the keys then shown by their IDs alone."
  :values (member t :ask nil))

(defvar *metadata-looking-up-keys* nil
  "True while the note being made looks up the owners of the keys an
encrypted file is for (*METADATA-LOOK-UP-KEY-OWNERS*).")

(defparameter *openpgp-key-algorithms*
  '((1 . "RSA") (2 . "RSA") (3 . "RSA") (16 . "ElGamal") (17 . "DSA") (18 . "ECDH") (19 . "ECDSA") (22 . "EdDSA")
    (25 . "X25519") (26 . "X448") (27 . "Ed25519") (28 . "Ed448") (35 . "ML-KEM-768 with X25519")
    (36 . "ML-KEM-1024 with X448"))
  "The names of OpenPGP's public-key algorithms, by number.")

(defparameter *openpgp-ciphers*
  '((1 . "IDEA") (2 . "TripleDES") (3 . "CAST5") (4 . "Blowfish") (7 . "AES-128") (8 . "AES-192") (9 . "AES-256")
    (10 . "Twofish") (11 . "Camellia-128") (12 . "Camellia-192") (13 . "Camellia-256"))
  "The names of OpenPGP's ciphers, by number.")

(defparameter *openpgp-hashes*
  '((1 . "MD5") (2 . "SHA-1") (3 . "RIPEMD-160") (8 . "SHA-256") (9 . "SHA-384") (10 . "SHA-512") (11 . "SHA-224")
    (12 . "SHA3-256") (14 . "SHA3-512"))
  "The names of OpenPGP's hashes, by number.")

(defparameter *openpgp-aead-modes* '((1 . "EAX") (2 . "OCB") (3 . "GCM"))
  "The names of OpenPGP's modes of authenticated encryption, by number.")

(defun openpgp-name (table number)
  "NUMBER's name in TABLE, an alist, or words saying it is unknown."
  (or (cdr (assoc number table)) (format nil "unknown (~a)" number)))

(defun openpgp-armour-octets (octets)
  "The packets armoured in OCTETS (-----BEGIN PGP MESSAGE-----), decoded from
its first 256 KB, and its headers (Version, Comment) as (NAME . VALUE); NIL
when OCTETS are not armoured."
  (when (tuatara.text:octets-at-p octets "-----BEGIN PGP MESSAGE-----")
    (let ((rope (tuatara.text:octets->rope (coerce octets 'tuatara.text:octets)
                                           :end (min (length octets) (* 256 1024)))))
      (multiple-value-bind (at headers) (openpgp-after-headers rope (nth-value 1 (openpgp-armour-line rope 0)))
        (values (and at
                     (tuatara.text:base64-octets
                      octets :start at
                             :end (or (tuatara.text:octets-search
                                       (load-time-value (tuatara.text:string-octets "-----END")) octets
                                       :start at :end (tuatara.text:rope-octet-length rope))
                                      (tuatara.text:rope-octet-length rope))))
                (loop for line in headers
                      for colon = (position #\: line)
                      collect (cons (subseq line 0 colon) (string-left-trim " " (subseq line (1+ colon))))))))))

(defun openpgp-octets-hex (octets start end)
  "OCTETS from START below END in hexadecimal capitals; NIL when they are cut short."
  (and (<= end (length octets)) (tuatara.text:octets-hex octets :start start :end end :upper-case t)))

(defun openpgp-recipient (octets body)
  "The key the session key packet in OCTETS at BODY is for, as a plist: :ID
\(its 16 hexadecimal digits, NIL when the sender left it out),
:FINGERPRINT (a version 6 packet's) and :ALGORITHM; NIL for a packet not read."
  (case (aref octets body)
    (3 (let ((id (openpgp-octets-hex octets (+ body 1) (+ body 9)))
             (algorithm (tuatara.text:octet-at octets (+ body 9))))
         (and id algorithm
              (list :id (and (find-if (lambda (c) (char/= c #\0)) id) id)
                    :algorithm (openpgp-name *openpgp-key-algorithms* algorithm)))))
    (6 (let ((n (tuatara.text:octet-at octets (+ body 1))))
         (cond ((null n) nil)
               ((zerop n) (let ((algorithm (tuatara.text:octet-at octets (+ body 2))))
                            (and algorithm
                                 (list :id nil :algorithm (openpgp-name *openpgp-key-algorithms* algorithm)))))
               (t (let ((version (tuatara.text:octet-at octets (+ body 2)))
                        (fingerprint (openpgp-octets-hex octets (+ body 3) (+ body 2 n)))
                        (algorithm (tuatara.text:octet-at octets (+ body 2 n))))
                    (and version fingerprint algorithm (>= (length fingerprint) 16)
                         (list :id (if (= version 4)
                                       (subseq fingerprint (- (length fingerprint) 16))
                                       (subseq fingerprint 0 16))
                               :fingerprint fingerprint
                               :algorithm (openpgp-name *openpgp-key-algorithms* algorithm))))))))))

(defun openpgp-s2k-words (octets at)
  "How the passphrase is made a key by the S2K in OCTETS at AT, as words."
  (let ((type (tuatara.text:octet-at octets at))
        (hash (let ((h (tuatara.text:octet-at octets (1+ at))))
                (if h (openpgp-name *openpgp-hashes* h) "a hash not read"))))
    (case type
      (0 (format nil "~a of the passphrase alone, no salt: weak" hash))
      (1 (format nil "~a, salted, once: weak" hash))
      (3 (let ((c (tuatara.text:octet-at octets (+ at 10))))
           (format nil "~a, salted and repeated~@[, ~:d octets hashed~]" hash
                   (and c (ash (+ 16 (logand c 15)) (+ (ash c -4) 6))))))
      (4 (let ((passes (tuatara.text:octet-at octets (+ at 17))) (lanes (tuatara.text:octet-at octets (+ at 18)))
               (memory (tuatara.text:octet-at octets (+ at 19))))
           (if (and passes lanes memory (< memory 64))
               (format nil "Argon2, ~d pass~:*~[es~;~:;es~], ~d lane~:p, ~d ~a of memory" passes lanes
                       (ash 1 (mod memory 10)) (nth (floor memory 10) '("KiB" "MiB" "GiB" "TiB" "PiB" "EiB" "ZiB")))
               "Argon2")))
      (101 "GnuPG's own (the key kept elsewhere, on a card)")
      ((nil) "not read: cut short")
      (t (format nil "unknown (~d)" type)))))

(defun openpgp-passphrase-words (octets body)
  "What the passphrase packet in OCTETS at BODY says of how it is made a key, as words."
  (let ((version (aref octets body)))
    (flet ((words (cipher at) (format nil "~a, the passphrase made a key by ~a"
                                     (if cipher (openpgp-name *openpgp-ciphers* cipher) "a cipher not read")
                                     (openpgp-s2k-words octets at))))
      (case version
        (4 (words (tuatara.text:octet-at octets (+ body 1)) (+ body 2)))
        (5 (words (tuatara.text:octet-at octets (+ body 1)) (+ body 3)))
        (6 (words (tuatara.text:octet-at octets (+ body 2)) (+ body 5)))
        (t (format nil "a passphrase packet of version ~d, not read" version))))))

(defun openpgp-protection-words (tag octets body)
  "How the data of the packet of TAG in OCTETS at BODY is kept from being changed, as words."
  (flet ((aead-words ()
           ;; the cipher and the mode, after the version
           (let ((c (tuatara.text:octet-at octets (+ body 1))) (m (tuatara.text:octet-at octets (+ body 2))))
             (format nil
                     "~a, ~a"
                     (if c (openpgp-name *openpgp-ciphers* c) "?")
                     (if m (openpgp-name *openpgp-aead-modes* m) "?")))))
    (case tag
      (9 "none: an old form without a modification check; what it holds could have been changed unnoticed")
      (18 (case (tuatara.text:octet-at octets body)
            (1 "a modification check (SHA-1), as gpg writes it")
            (2 (format nil "authenticated encryption: ~a" (aead-words)))
            (t "an encrypted data packet of a version not known")))
      (20 (format nil "authenticated encryption, GnuPG's own packet: ~a" (aead-words))))))

(defun openpgp-packets (octets)
  "What the packets before an OpenPGP message's encrypted data say, from
OCTETS (armoured or not), as a plist: :RECIPIENTS (OPENPGP-RECIPIENT's),
:PASSPHRASES (words for each passphrase that opens it), :PROTECTION (words, NIL
when the data was not reached), :HEADERS (the armour's) and :CUT (true when
the packets end before the data)."
  (multiple-value-bind (decoded headers) (openpgp-armour-octets octets)
    (let ((octets (or decoded octets)) (recipients '()) (passphrases '()) (protection nil) (at 0))
      (loop repeat 1000
            do (multiple-value-bind (tag body length) (tuatara.io:openpgp-packet-header octets at)
                 (when (or (null tag) (>= body (length octets))) (return))
                 (case tag
                   (1 (let ((r (openpgp-recipient octets body))) (when r (push r recipients))))
                   (3 (push (openpgp-passphrase-words octets body) passphrases))
                   ((9 18 20) (setf protection (openpgp-protection-words tag octets body)) (return))
                   (10)
                   (t (return)))
                 (if length (setf at (+ body length)) (return))))
      (list :recipients (nreverse recipients) :passphrases (nreverse passphrases) :protection protection
            :headers headers :cut (null protection)))))

(defun openpgp-recipient-ids (recipients)
  "The IDs of the keys of RECIPIENTS (OPENPGP-RECIPIENT's), those their sender left out not among them."
  (remove nil (mapcar (lambda (r) (getf r :id)) recipients)))

(defun openpgp-key-ids (octets)
  "The IDs of the keys the OpenPGP message in OCTETS is for, those its sender left out not among them."
  (openpgp-recipient-ids (getf (openpgp-packets octets) :recipients)))

(defun openpgp-metadata (octets)
  "The section of the note saying who the OpenPGP message in OCTETS is for:
the keys it is encrypted to (their owners as your keyring has them, when
*METADATA-LOOKING-UP-KEYS*), whether a passphrase opens it and how that is
made a key, and how its data is kept from being changed; read from its
packets, nothing decrypted."
  (let* ((packets (openpgp-packets octets))
         (recipients (getf packets :recipients))
         (ids (openpgp-recipient-ids recipients))
         (owners (cond ((null ids) nil)
                       ((not *metadata-looking-up-keys*) :not-asked)
                       ((null (gpg-path)) :no-gpg)
                       (t (key-owners ids)))))
    (list (metadata-section
           "Encryption (OpenPGP)"
           (append
            (list (cons "Encrypted to" (format nil "~[no key~;1 key~:;~:*~d keys~]" (length recipients)))
                  (cons "Passphrase" (if (getf packets :passphrases)
                                         (format nil "yes~[~;~:;~:*, any of ~d~]" (length (getf packets :passphrases)))
                                         "no")))
            (loop for r in recipients
                  for k from 1
                  collect (cons (format nil "Key ~d" k)
                                (format nil "~:[hidden: the sender left its ID out~;~:*~a~]~@[ (fingerprint ~a)~], ~
                                             ~a~@[: ~a~]"
                                        (getf r :id) (getf r :fingerprint) (getf r :algorithm)
                                        (and (getf r :id)
                                             (case owners
                                               (:not-asked "owner not looked up (*metadata-look-up-key-owners*)")
                                               (:no-gpg "owner not looked up: gpg is not installed")
                                               (t (or (cdr (assoc (getf r :id) owners :test #'string-equal))
                                                      "not in your keyring")))))))
            (loop for words in (getf packets :passphrases)
                  for k from 1
                  collect (cons (format nil "Passphrase ~d" k) words))
            (list (cons "Modification check"
                        (or (getf packets :protection) "not reached: the file is cut short or not read")))
            (loop for (name . value) in (getf packets :headers)
                  collect (cons (format nil "Armour header ~a" name) value)))))))

(defmacro metadata-part (&body body)
  "The sections BODY gives, or, when it fails (a file made to break what reads
it, say, or one that runs it out of memory), one saying what could not be
read, so that the rest is still shown."
  `(handling-errors-reported ("reading what a file says of itself")
       ,@body
     ((or error storage-condition) (e)
      (list (format nil "* Not read~%Some of what it says of itself could not be read: ~a~%~%"
                    (metadata-value (tuatara.runtime:condition-words e)))))))

(defparameter *metadata-kinds-read*
  '(:jpeg :tiff :raw :png :gif :bmp :webp :heif :avif :svg :pdf :mp3 :flac :openpgp :mp4)
  "The kinds of file (TUATARA.IO:OCTETS-KIND's keywords) OCTETS-METADATA has a reader for.")

(defun metadata-of-kind (octets kind tail tail-at)
  "The sections of the note that the reader of files of KIND makes of OCTETS, a
file or its start, TAIL being its end, from TAIL-AT on, when it is only its
start; NIL for a kind without a reader."
  (case kind
    (:jpeg (jpeg-metadata octets))
    ((:tiff :raw) (tiff-metadata octets kind))
    (:png (reading-part ("its chunks") (png-metadata octets)))
    (:gif (reading-part ("its blocks") (gif-metadata octets)))
    (:bmp (reading-part ("the picture") (bmp-metadata octets)))
    (:webp (reading-part ("its chunks") (webp-metadata octets)))
    ((:heif :avif) (heif-metadata octets))
    (:svg (reading-part ("the SVG") (svg-metadata octets)))
    (:pdf (account-for-pdf octets tail tail-at)
     (pdf-metadata octets :tail tail))
    ((:mp3 :flac) (sound-metadata octets tail tail-at))
    (:openpgp (account-for 0 (length octets) :within "its packets: whom it is for is told above, what is encrypted")
     (openpgp-metadata octets))
    (:mp4 (reading-part ("its boxes")
            (part-ended :whole)
            (if (and tail *metadata-file*)
                (mp4-metadata-of-large octets (first *metadata-file*) (second *metadata-file*))
                (mp4-metadata octets))))))

(defun octets-metadata (octets kind &key tail (tail-at 0) (size (length octets)))
  "The sections of a note giving what a file of KIND (TUATARA.IO:OCTETS-KIND's
keyword) whose contents are OCTETS says of itself. For a picture these are
its EXIF, IPTC, comments and text (JPEG, PNG, GIF, TIFF, a camera's raw, WebP,
HEIF), or the colour profile it names (BMP); for a PDF, sound or video its own fields; and XMP wherever it is kept, its
edit history too. Each section is Org text: a heading, then a line
- LABEL :: VALUE for each field. All of it is read as data, nothing in the
file run, every offset checked. Every octet of the file is accounted for: what
was not read, and what is damaged, is said in a section of its own, and the rest
still given. A kind that is not read is said not to be. For a file read only in
part, OCTETS is its start, SIZE its octets and TAIL its end, from its octet
TAIL-AT on: places the file points to are looked up in OCTETS alone, and XMP, the
tags at the end of a sound and the names a PDF writes are looked for in TAIL as
well, each part on its own."
  (let* ((kind (if (and (or (eq kind :utf-16) (tuatara.io:text-kind-p kind)) (svg-octets-p octets)) :svg kind))
         (reader (and (member kind *metadata-kinds-read*)
                      (or (not (eq kind :raw)) (tuatara.io:tiff-octets-p octets)))))
    (flet ((sections ()
             (append (metadata-part (and reader (metadata-of-kind octets kind tail tail-at)))
                     (metadata-part (xmp-sections octets :tail tail :kind kind)))))
      (with-report-room
        ;; of several files that share the room, each says itself what was refused it
        (setf (report-room-refused *report-room*) '())
        (append
         (unless reader (kind-not-read-section octets kind))
         (call-with-endings-said
          (lambda ()
            (reading-part ("the file" :read-of (and tail (format nil "its first ~a" (octets-words (length octets)))))
              (part-ended :whole)
              (if reader
                  (call-with-file-accounted #'sections octets size tail tail-at)
                  (sections))))))))))

(defun kind-not-read-section (octets kind)
  "The section of the note saying that what a file of KIND, which begins with
OCTETS, says of itself is not read, but for XMP; NIL for text, which says nothing
of itself, and for the Office files read elsewhere (OFFICE-METADATA)."
  (let ((head (subseq octets 0 (min (length octets) tuatara.io:+binary-sample+))))
    (unless (or (and kind (tuatara.io:text-kind-p kind))
                (find kind *office-formats* :test (lambda (kind format) (member kind (getf format :kinds))))
                (and (null kind) (not (tuatara.io:binary-head-p head))))
      (list (metadata-section
             "What it says of itself"
             (list (cons "Not read" (format nil "Tuatara does not read this kind of file's metadata (~a); ~
                                                 only XMP was looked for in it"
                                            (or (tuatara.io:octets-kind head) "a kind not told by its contents")))))))))

(defun account-for-pdf (octets tail tail-at)
  "Account for the PDF in OCTETS, TAIL its end from TAIL-AT on when that is only
its start: its objects are searched for what the note tells, and what else they
and their streams hold is not read; what comes before its header, or after its
last end mark, is told of apart."
  (let* ((start (or (tuatara.io:pdf-header-at octets) 0)) (last (or tail octets)) (base (if tail tail-at 0))
         (mark (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "%%EOF")) last :from-end t))
         (end (and mark (+ base mark 5))) (size (+ base (length last))))
    (account-for 0 start :within "what comes before the PDF begins")
    (account-for start (or end size) :not-read
                 "its pages, pictures, forms and notes, but for what is told here")
    (when end
      ;; the line ends there
      (loop for octet in '(13 10)
            when (eql octet (tuatara.text:octet-at last (- end base)))
              do (account-for end (1+ end) :read)
                 (incf end))
      (account-for end size :within "what follows the last end mark of the PDF"))))

(defparameter *picture-telling-labels*
  (loop for (what . labels) in
        '(("camera" "make$|model|lens|serial|makernote|exposure|fnumber|iso|aperture|shutter|brightness|metering"
           "|lightsource|flash(?!pix)|focal|subject(?:distance|area)|sensing|filesource|scene|customrendered"
           "|whitebalance|digitalzoom|sensitivity|printimage")
          ("date" "date|(?<!exposure)time(?!code)|when$|last changed|subsec")
          ("place (GPS)" "^position$|gps|city|country|location|province|^place|latitude|longitude")
          ("author" "artist|author|creator(?!tool)|copyright|owner|rights|credit|by-?line|writer|contributor|publisher"
           "|^source$|contact|user's name")
          ("comment" "comment|description|title|subject(?!distance|area)|keyword|caption|headline|instruction"
           "|label|abstract")
          ("program" "software|creatortool|hostcomputer|program|producer|history")
          ("a small picture within it" "^thumbnail$|xmp:thumbnails|^preview"))
        collect (cons what (cl-ppcre:create-scanner (format nil "~{~a~}" labels) :case-insensitive-mode t)))
  "The kinds of data in a picture that can tell of a person, a place or a time,
each (WORDS . SCANNER): what matches the label the report of its metadata gives one.")

(defparameter *picture-plain-labels*
  (cl-ppcre:create-scanner
   (concatenate 'string "^(?:(?:tiff|exif|photoshop|dc):)?(?:image(?:width|length|height)|orientation|[xy]resolution|"
                "resolutionunit|ycbcr\\w*|bitspersample|samplesperpixel|compression|photometric\\w*|"
                "planarconfiguration|stripoffsets|stripbytecounts|rowsperstrip|predictor|exifversion|"
                "flashpixversion|componentsconfiguration|compressedbitsperpixel|colorspace|colormode|"
                "iccprofile|pixel[xy]dimension|nativedigest|format|"
                "gamma|interoperability\\w*)(?: \\(thumbnail\\))?$")
   :case-insensitive-mode t)
  "Matches the labels of a picture's size, resolution, colours and how it is kept, which tell of nobody.")

(defparameter *picture-plain-parts*
  (cl-ppcre:create-scanner
   (concatenate 'string "^- Not read :: (?:(?:, )?(?:its colour profile(?: \\([A-Za-z0-9 ,]+\\))?"
                "|the blanks that fill up its XMP) \\([0-9,]+ octets? from octet [0-9,]+\\))+$"))
  "Matches the line of the report naming parts not read that tell of nobody.")

(defun picture-label-kinds (label line)
  "The kinds of data that can tell of a person, a place or a time (camera, date) a
field of a picture is, from its LABEL in the report and, for XMP, the names of the
fields within its LINE, NIL for any other; other data for one of no kind known here."
  (let ((names (cons label (and line (cl-ppcre:all-matches-as-strings "\\w+:[A-Za-z]\\w*(?= )" line)))))
    (or (loop for (what . scanner) in *picture-telling-labels*
              when (some (lambda (name) (cl-ppcre:scan scanner name)) names) collect what)
        '("other data"))))

(defun picture-telling-data (octets kind)
  "The kinds of data that can tell of a person, a place or a time in the picture of
KIND whose contents are OCTETS, in words (camera, date, place (GPS)), and as a second
value true when some of what it says of itself could not be read. They are told from
the report of its metadata (OCTETS-METADATA), within that report's limits, and hold
none of its values."
  (let ((kinds '()) (unread (> (length octets) *metadata-largest-read*)))
    (dolist (section (and (not unread) (octets-metadata octets kind)))
      (let* ((lines (tuatara.text:text-lines section)) (heading (or (first lines) "")))
        (when (search "further pictures" heading) (push "a small picture within it" kinds))
        (dolist (line (rest lines))
          (let ((end (and (uiop:string-prefix-p "- " line) (search " :: " line))))
            (when end
              (let ((label (subseq line 2 end)) (xmp (and (uiop:string-prefix-p "* XMP" heading) line)))
                (cond ((cl-ppcre:scan *picture-plain-parts* line))
                      ((cl-ppcre:scan "^(?:Not read|Not listed|Not known|Damaged.*)$" label) (setf unread t))
                      ((or (string= label "Unusual") (cl-ppcre:scan *picture-plain-labels* label)))
                      (t (setf kinds (union kinds (picture-label-kinds label xmp) :test #'string=))))))))))
    (values (remove-if-not (lambda (what) (member what kinds :test #'string=))
                           (append (mapcar #'car *picture-telling-labels*) '("other data")))
            unread)))

(defun picture-kept (name octets kind)
  "What is told of the picture NAME, of KIND, whose contents OCTETS go into a file
as they are: :PICTURES when it carries data that can tell of a person, a place or a
time (PICTURE-TELLING-DATA), :UNREAD-PICTURES when that could not be read, NIL when
there is nothing to tell; and NAME with the kinds of data, and none of the data
itself, as a second value."
  (multiple-value-bind (kinds unread) (with-report-room (picture-telling-data octets kind))
    (when (or kinds unread)
      (values (if kinds :pictures :unread-pictures)
              (format nil "~a~@[ (~{~a~^, ~}~:[~;; not all of it could be read~])~]" (escape-controls name) kinds
                      unread)))))

(defun built-in-metadata (path kind &key fd size &allow-other-keys)
  "The sections of the note giving what the file at PATH, of KIND, open as
file descriptor (FD), of SIZE octets, says of itself (OCTETS-METADATA). A
file larger than *METADATA-LARGEST-READ* is read at its start and end, and
the note says so; of a video so large the box that says what it is is read
wherever it stands."
  (declare (ignore path))
  (multiple-value-bind (octets tail) (file-octets-for-metadata fd size)
    (let* ((tail-at (if tail (- size (length tail)) 0)) (*metadata-file* (and tail (list fd size tail-at)))
           (half (octets-words (floor *metadata-largest-read* 2))))
      (append (octets-metadata octets kind :size size :tail tail :tail-at tail-at)
              (when tail
                (list (metadata-section
                       "How it was read"
                       (list (cons "Read" (format nil "its first and last ~a of ~a (*metadata-largest-read*)~
                                                       ~:[~; and the box moov~]: what it points to past its first ~a ~
                                                       is not read, and what is counted or looked for covers those ~
                                                       parts only"
                                                  half (octets-words size) (eq kind :mp4) half))))))))))

(defun file-metadata-note
    (path &key (cancel (list nil)) (done (list 0)) (look-up-keys (eq *metadata-look-up-key-owners* t)) safe)
  "The Org note of what the file at PATH is and says of itself, as
\\[show-file-metadata] shows it, what it holds read from one opening of the
file, its link and its times by its path; its SHA-256 summed with CANCEL and DONE as FD-SHA256 takes them; with
LOOK-UP-KEYS, the owners of the keys an encrypted file is for looked up in
your keyring; with SAFE, nothing of it read by a reader that would run in the
editor (*FILE-METADATA-FUNCTIONS*' SAFE). Signals an error when it cannot be
read."
  (let ((*metadata-looking-up-keys* look-up-keys) (*report-room* (make-report-room)))
    (tuatara.io:call-with-file
     path
     (lambda (fd native size)
       (let* ((stamp (tuatara.io:fd-stamp fd native))
              (head (tuatara.io:read-fd-start fd native size tuatara.io:+binary-sample+)))
         (multiple-value-bind (words kind) (tuatara.io:octets-kind head)
           (let ((sections (loop for function in *file-metadata-functions*
                                 append (metadata-part (funcall function native kind :fd fd :size size :head head
                                                                                     :safe safe)))))
             (concatenate 'string
                          (format nil "#+title: Metadata of ~a~%~%"
                                  (metadata-line (tuatara.io:native-file-name native)))
                          (file-facts-section native stamp kind words (fd-sha256 fd native :cancel cancel :done done))
                          (xattr-section fd)
                          (format nil "~{~a~}" (remove "" sections :test #'string=))))))))))

;;; The command

(define-record (metadata-job (:include tuatara.runtime:job)
                            (:constructor make-metadata-job (buffer path size))
                            (:copier nil))
  "The metadata of the file at PATH, of SIZE octets, being read for BUFFER, a
job; DONE, the octets summed so far; TEXT, the note made."
  (path nil :documentation "The path of the file METADATA-JOB reads the metadata of.")
  (size nil :documentation "The size in octets of the file of METADATA-JOB.")
  (done (list 0) :documentation "A list whose car counts the octets METADATA-JOB has summed so far.")
  (text nil :documentation "The note METADATA-JOB made, NIL until it is done."))

(tuatara.runtime:define-job-words metadata-job
  :doing "Reading the file's metadata"
  :description (format nil "Reading the metadata of ~a" (tuatara.io:native-file-name (metadata-job-path job)))
  :verb "read the metadata"
  :left-words "nothing read")

(defmethod tuatara.runtime:job-percent ((job metadata-job))
  "How far summing the file has got."
  (tuatara.runtime:running-percent (car (metadata-job-done job)) (max 1 (metadata-job-size job))))

(defmethod tuatara.runtime:job-take-in ((job metadata-job))
  "Show the metadata read, or say why it could not be."
  (show-reading-result job (metadata-job-path job) (metadata-job-text job)
                       "The metadata of ~a could not be read: ~a~%"))

(defun look-up-key-owners-p (path)
  "True when M-x show-file-metadata is to look up in your keyring whose the keys the
file at PATH is encrypted to are (*METADATA-LOOK-UP-KEY-OWNERS*): asked, when
it says :ask, only of a file encrypted to keys it names."
  (case *metadata-look-up-key-owners*
    ((nil) nil)
    (:ask (let ((head (tuatara.io:file-head path)))
            (and head
                 (eq (nth-value 1 (tuatara.io:octets-kind head)) :openpgp)
                 (openpgp-key-ids head)
                 (y-or-n-p* "Look up whose keys it is encrypted to?"
                            :details (concatenate 'string "It is encrypted to keys; their owners are looked up "
                                                  "in your keyring by gpg --list-keys.")))))
    (t t)))

(define-command show-file-metadata (:cursors :once)
  "Show what the file shown is and what it says of itself, in a buffer of its
own, which \\`q' closes: the file the buffer visits, the entry on the line in
a list of a directory, the PDF or picture in its view; with
\\[universal-argument], or where there is none, asked for. It shows what the
system knows of it (its kind by its contents, size, permissions, owner, when
it was modified, changed, accessed and born, its SHA-256 sum, its extended
attributes). It shows what it keeps of itself too: a photograph's EXIF
(camera, times, settings, GPS position, its thumbnail), XMP and its edit
history, a PNG's text, a PDF's document information and saves, an MP3's tags,
a video's times and place, an Office document's account of itself, and the
pictures a picture file keeps besides the one shown (a TIFF's pages), each
compared with it and shown by \\`RET' on its link. It shows an encrypted
file's keys and passphrases as well (whose the keys are looked up in your
keyring as *metadata-look-up-key-owners* says). Read by Tuatara alone in the
background, nothing run and its access time left alone. gpg, when it looks up
keys, is given your keyring alone, not the file."
  (let* ((path (shown-file-argument "Metadata of file: "))
         (stamp (tuatara.io:path-stamp path)))
    (cond ((null stamp) (message "~a is not there" (abbreviated-path path)))
          ((not (eq (tuatara.io:stamp-kind stamp) :regular)) (message "~a is not a regular file: no metadata read"
                                                                      (abbreviated-path path)))
          (t (let ((look-up-keys (look-up-key-owners-p path))
                   (safe (not (read-here-p path (current-buffer))))
                   (buffer (buffer-in-mode (format nil "*Metadata: ~a*" (tuatara.io:native-file-name path)) 'org-mode)))
               (setf (buffer-read-only-p buffer) t
                     (tuatara.buffer:buffer-local buffer :text-of-file) path
                     (buffer-given-directory buffer) (tuatara.io:parent-path path))
               (view-made-text buffer)
               (set-made-text buffer (format nil "Reading the metadata of ~a...~%" (abbreviated-path path)))
               (show-buffer buffer)
               (let ((job (make-metadata-job buffer path (tuatara.io:stamp-size stamp))))
                 (tuatara.runtime:start-job-thread
                  job (lambda (job) (setf (metadata-job-text job)
                                          (file-metadata-note (metadata-job-path job)
                                                              :cancel (tuatara.runtime:job-cancel job)
                                                              :done (metadata-job-done job)
                                                              :look-up-keys look-up-keys :safe safe)))
                  :name "tuatara metadata")))))))

;; the keys of the lists of directories, defined in a file loaded after this one
(declaim (special *rimu-keymap*))

(defun install-metadata ()
  "Have M-x show-file-metadata read pictures, PDFs, sound and video, and Office and
OpenDocument files, and the pictures a picture file keeps inside it, and
bind \\`g i' to it in lists of directories."
  (define-key *rimu-keymap* "g i" 'show-file-metadata)
  (pushnew 'inner-pictures-metadata *file-metadata-functions*)
  (pushnew 'office-metadata *file-metadata-functions*)
  (pushnew 'built-in-metadata *file-metadata-functions*))
