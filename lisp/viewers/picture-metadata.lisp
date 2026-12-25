;;;; lisp/viewers/picture-metadata.lisp --- What a picture file says of itself: JPEG, TIFF, PNG, GIF, WebP and HEIF.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; One reader for each kind, given the file's octets. Each walks the file from
;;;; its first octet to its last and says of every stretch whether it was read,
;;;; holds no words or was not read (ACCOUNT-FOR), and returns the sections of
;;;; the note it made. XMP is only pointed out here (ACCOUNT-FOR-XMP):
;;;; XMP-SECTIONS reads it in every kind of file.

(in-package #:tuatara.defaults)

;;; IPTC: what press programs and Photoshop keep of a picture

(defparameter *iptc-names*
  '((5 . "Title") (7 . "Edit status") (10 . "Urgency") (15 . "Category") (20 . "Other category") (22 . "Fixture")
    (25 . "Keyword") (26 . "Place code") (27 . "Place") (30 . "Release date") (35 . "Release time")
    (37 . "Expiry date") (38 . "Expiry time") (40 . "Instructions") (55 . "Date created") (60 . "Time created")
    (62 . "Digital creation date") (63 . "Digital creation time") (65 . "Program") (70 . "Program version")
    (75 . "Object cycle") (80 . "By-line") (85 . "By-line title") (90 . "City") (92 . "Sublocation")
    (95 . "Province or state") (100 . "Country code") (101 . "Country") (103 . "Transmission reference")
    (105 . "Headline") (110 . "Credit") (115 . "Source") (116 . "Copyright notice") (118 . "Contact")
    (120 . "Caption") (122 . "Caption writer") (130 . "Image type") (131 . "Orientation") (135 . "Language"))
  "The names of the data sets of IPTC's application record, by number.")

(defun iptc-fields (octets start end)
  "The fields of the IPTC records in OCTETS from START below END, each (LABEL .
WORDS): one for each data set, its text, or how large it is when it is none. What
is left where no record begins is accounted for by the caller."
  (let ((fields '()) (at start))
    (flet ((int (at n) (if (<= (+ at n) end) (tuatara.text:octets-integer octets at n :big-endian t) 0)))
      (loop repeat (1+ *metadata-most-fields*)
            while (and (<= (+ at 5) end) (= #x1C (aref octets at)) (not (report-spent-p)))
            do (let* ((record (aref octets (+ at 1))) (set (aref octets (+ at 2))) (size (int (+ at 3) 2))
                      ;; a long one gives in how many octets its length is written
                      (wide (and (logbitp 15 size) (min 8 (logand size #x7FFF))))
                      (data (+ at 5 (or wide 0))) (size (if wide (int (+ at 5) wide) size)) (to (+ data size))
                      (label (or (and (= record 2) (cdr (assoc set *iptc-names*)))
                                 (format nil "Set ~d:~d" record set))))
                 (when (> to end)
                   (part-ended :outside at "has a record that runs past its end, ~a" label)
                   (return))
                 (account-for at data :read)
                 (cond ((and (= set 0) (= size 2)) ; the version of the record
                        (account-for data to :read))
                       ((and (find-if (lambda (octet) (and (< octet 32) (not (member octet '(0 9 10 13))))) octets
                                      :start data :end (min to (+ data *metadata-text-most*)))
                             (not (text-p octets data to)))
                        ;; no text: the sets of the envelope that name characters, and small pictures
                        (if (<= size 32)
                            (progn (account-for data to :read)
                                   (push (cons label (tuatara.text:octets-hex octets :start data :end to :upper-case t))
                                         fields))
                            (progn (account-for data to :not-read (format nil "IPTC's ~a" label))
                                   (push (cons label (format nil "~:d octets (not read)" size)) fields))))
                       (t (push (text-field label octets data to :name (format nil "IPTC's ~a" label)) fields)))
                 (setf at to))))
    (fields-kept (remove nil (nreverse fields)))))

(defun iptc-sections (octets start end where)
  "The section of the note giving the IPTC records in OCTETS from START below END, found WHERE."
  (account-for start end :within (format nil "IPTC ~a" where))
  (reading-part ((format nil "the IPTC ~a" where))
    (part-ended :whole)
    (list (metadata-section (format nil "IPTC (~a)" where) (iptc-fields octets start end)))))

;;; Photoshop's image resources

(defparameter *photoshop-tables*
  '((1000 . 10) (1001) (1002) (1003 . 768) (1005 . 16) (1007) (1009 . 6) (1010 . 10) (1011) (1012) (1013) (1014)
    (1015) (1016) (1017) (1018) (1019) (1020) (1022) (1024 . 2) (1026) (1032 . (16 12 5)) (1034 . 1) (1037 . 4)
    (1041 . 1) (1044 . 4) (1049 . 4) (1061 . 16) (1062 . 14) (1064 . 12) (1069) (1072) (10000 . 10))
  "The numbers of Photoshop's image resources that hold numbers alone
\(resolution, how it is printed, its guides, the angle of its light, a checksum of
its caption), each with how long it is as TABLE-END takes it, NIL when that is
not told. So are those from 2000 to 2997, its paths.")

(defparameter *photoshop-resources*
  '((1006 . "names of its channels") (1035 . "address (URL)") (1039 . "colour profile (ICC)") (1050 . "slices")
    (1054 . "list of addresses") (1057 . "version, with the programs' names") (1058 . "EXIF") (1060 . "XMP")
    (1065 . "layer comps") (1086 . "user's name") (1088 . "print settings"))
  "What some of Photoshop's image resources hold, by number.")

(defun photoshop-sections (octets segments where)
  "The sections of the note for the image resources of Photoshop in SEGMENTS,
places in OCTETS (PHOTOSHOP-RESOURCES), found WHERE: the IPTC among them read;
every other told by its number as not read, but for those that hold no words and
its thumbnails."
  (multiple-value-bind (resources all place) (photoshop-resources octets segments)
    (let ((sections '()))
      (flet ((resource (id data end)
               (let ((name (format nil "Photoshop's resource ~d~@[, its ~a~]" id
                                   (cdr (assoc id *photoshop-resources*))))
                     (table (assoc id *photoshop-tables*)))
                 (cond ((member id '(1033 1036))
                        (account-for-table all data (min end (+ data 28)) 28 name)
                        (account-for-jpeg all (min end (+ data 28)) end "Photoshop's thumbnail"))
                       ((= id 1028) (setf sections (append sections (iptc-sections all data end where))))
                       ((= id 1060) (account-for-xmp data end name))
                       ((or table (<= 2000 id 2997)) (account-for-table all data end (cdr table) name))
                       (t (account-for data end :not-read name))))))
        (reading-part ((first *part-read*) :base (if (eq all octets) (second *part-read*) place))
          (part-ended :whole)
          (loop for (id at data size) in resources
                until (report-spent-p)
                ;; its mark, number, name and length
                do (account-for at data :read)
                   (when (plusp (aref all (+ at 6)))
                     (account-for (+ at 7) (+ at 7 (aref all (+ at 6))) :not-read
                                  (format nil "the name of Photoshop's resource ~d" id)))
                   (resource id data (+ data size)))))
      sections)))

;;; JPEG

(defparameter *jpeg-scans-most* 2000
  "The most stretches of picture data of one JPEG gone through, each followed by further segments.")

(defun map-jpeg-pieces (function octets start end)
  "Call FUNCTION with each piece of the JPEG in OCTETS from START below END, in
order: its marker, where it begins, where its data does and where it ends, the
piece of an SOS (#xDA) holding the picture data after it and the last being its
end mark (#xD9). The values say how the walk ended and where, as those of
TUATARA.IO:JPEG-SEGMENTS after the first do, :WHOLE after the end mark, :OUTSIDE
in picture data that does not end, :SPENT when the report may cost no more
\(REPORT-SPENT-P). O(END - START)."
  (let ((at (+ start 2)) (reached (+ start 2)) (count 0))
    (loop for scans from 0
          do (when (report-spent-p) (return (values :spent at)))
             (multiple-value-bind (found how stop)
                 (tuatara.io:jpeg-segments
                  octets (lambda (marker data to)
                           (funcall function marker reached data to)
                           (setf reached to)
                           (and (zerop (mod (incf count) 1024)) (report-spent-p 1024)))
                  :start at :end end)
               (cond (found (return (values :spent reached)))
                     ((not (eq how :whole)) (return (values how stop)))
                     ((= #xD9 (aref octets (1+ stop)))
                      (funcall function #xD9 reached (+ stop 2) (+ stop 2))
                      (return (values :whole (+ stop 2))))
                     ((= scans *jpeg-scans-most*) (return (values :limit stop))))
               (setf at (tuatara.io:jpeg-scan-end octets (+ stop 2) end))
               (funcall function #xDA reached (+ stop 2) (or at end))
               (unless at (return (values :outside stop)))
               (setf reached at)))))

(defun jpeg-table-end (octets marker start end)
  "Where the tables of the JPEG segment of MARKER whose data lies in OCTETS from
START below END end, by their own form: before END when something else stands
after them. That of an SOS (#xDA) lies from its length on. NIL for a segment that
is no table."
  (flet ((octet (at) (if (< at end) (aref octets at) 0))
         (tables (kind-p size)
           ;; one after the other, each begun by an octet of its kind and number
           (loop with at = start
                 while (and (< at end) (funcall kind-p (ash (aref octets at) -4)) (< (logand 15 (aref octets at)) 4))
                 do (incf at (funcall size at))
                 finally (return at))))
    (let ((at (case marker
                (#xDB (tables (lambda (kind) (< kind 2)) (lambda (at) (if (plusp (ash (octet at) -4)) 129 65))))
                (#xC4 (tables (lambda (kind) (< kind 2))
                              (lambda (at) (+ 17 (loop for k from 1 to 16 sum (octet (+ at k)))))))
                (#xCC (tables (lambda (kind) (< kind 2)) (constantly 2)))
                (#xDD (+ start 2))
                (#xDC (+ start 2))
                (#xDA (+ start 6 (* 2 (octet (+ start 2)))))
                (#xDE (+ start 6 (* 3 (octet (+ start 5)))))
                (#xDF (+ start 1))
                (t (and (tuatara.io:jpeg-frame-marker-p marker) (+ start 6 (* 3 (octet (+ start 5)))))))))
      (and at (min at end)))))

(defun jpeg-segment-name (octets marker start end)
  "What the segment of MARKER of the JPEG in OCTETS, its data from START below
END, is, in words: its number among those kept for programs, and the mark it
begins with (APP11, JP)."
  (if (<= #xE0 marker #xEF)
      (let ((mark (loop for at from start below (min end (+ start 32))
                        while (<= 32 (aref octets at) 126) collect (code-char (aref octets at)))))
        (format nil "the segment APP~d~@[ (~a)~]" (- marker #xE0) (and mark (coerce mark 'string))))
      (format nil "a segment of marker ~2,'0X" marker)))

(defun jpeg-picture-piece-p (octets marker from data end)
  "Account for the piece of a JPEG in OCTETS from FROM below END, its data at
DATA, when it is one of those that make the picture: picture data, tables, the
end mark, the marks of JFIF and Adobe, which hold numbers alone. True when it was."
  (flet ((marked (mark) (tuatara.text:octets-at-p octets mark data)))
    (let ((to (cond ((= marker #xD9) end)
                    ;; what says how the picture data after it is kept, then the picture data
                    ((= marker #xDA)
                     (let ((head (min end (+ data (or (octets-integer octets data 2 :big-endian t) 0)))))
                       (account-for (jpeg-table-end octets marker data head) head :not-read
                                    "what stands after a table in its own segment")
                       end))
                    ((and (= marker #xE0) (marked (format nil "JFIF~c" #\Nul)) (<= (+ data 14) end))
                     (min end (+ data 14 (* 3 (aref octets (+ data 12)) (aref octets (+ data 13))))))
                    ((and (= marker #xEE) (marked "Adobe")) (min end (+ data 12)))
                    (t (jpeg-table-end octets marker data end)))))
      (when to
        (account-for from to :wordless "picture data and tables")
        (account-for to end :not-read (format nil "what stands after ~a in its own segment"
                                              (if (<= #xE0 marker) (jpeg-segment-name octets marker data end)
                                                  "a table")))
        t))))

(defun account-for-jpeg (octets start end name)
  "Account for the octets from START below END of OCTETS, NAME, a picture kept as
a JPEG inside a file: its picture data and tables hold no words, and what it says
of itself, or what follows it, is said not to be read."
  (when (and *file-account* (< start end))
    (account-for start end :within name)
    (when (and (<= end (length octets)) (tuatara.text:octets-at-p octets '(#xFF #xD8) start)
               (report-room-p (- end start) :walked t))
      (account-for start (+ start 2) :wordless "picture data and tables")
      (map-jpeg-pieces
       (lambda (marker from data to)
         (unless (jpeg-picture-piece-p octets marker from data to)
           (account-for from to :not-read
                        (format nil "~a of ~a"
                                (if (= marker #xFE) "a comment" (jpeg-segment-name octets marker data to))
                                name))))
       octets start end))))

(defun mpf-sections (octets start end)
  "The section of the note for the index of further pictures (MPF) of the JPEG in
OCTETS from START below END, its pictures accounted for."
  (reading-part ("its MPF index" :base start :read-of nil)
    (let* ((index (subseq octets start end)) (fields (exif-read index 0 :pages t :named "its MPF index")))
      (part-ended :whole)
      (loop for (number nil offset length) in (mpf-entries index)
            for name = (format nil "the picture ~d of its MPF index" number)
            for at = (+ start offset)
            do (reading-part (name :base 0)
                 (part-ended :whole)
                 (if (<= (+ at length) (length octets))
                     (account-for-jpeg octets at (+ at length) name)
                     (account-for at (+ at length) :not-read name))))
      (list (metadata-section "Index of further pictures (MPF)"
                              (loop for field in fields
                                    collect (cons (exif-tag-name :image (second field)) (exif-value-words field))))))))

(defun exif-within-section (octets start end where)
  "EXIF-SECTION of the EXIF in OCTETS from START below END, found WHERE, the
thumbnail in it accounted for. It is there whole when END is before the end of
OCTETS."
  (let ((name (format nil "the EXIF ~a" where)))
    (reading-part (name :base start :read-of (and (>= end (length octets)) (part-read-of)))
      (part-ended :whole)
      (let* ((exif (subseq octets (min start end) end)) (tags (exif-read exif 0 :named name)))
        (multiple-value-bind (offset length) (exif-thumbnail-place tags)
          (when offset (account-for-jpeg exif offset (min (length exif) (+ offset length)) "the EXIF thumbnail")))
        (exif-section tags where)))))

(defun jpeg-program-segment (octets marker start end)
  "Read the segment of MARKER of the JPEG in OCTETS, one kept for programs, its
data from START below END: the sections it gives, or :PHOTOSHOP for one of
Photoshop's image resources, which are read together. What is not read is
accounted for."
  (flet ((marked (number mark)
           (and (= marker (+ #xE0 number)) (tuatara.text:octets-at-p octets mark start) (+ start (length mark)))))
    (let ((name (jpeg-segment-name octets marker start end)) (at nil) (nul (string #\Nul)))
      (account-for start end :within name)
      (flet ((marked (number &rest mark) (setf at (marked number (apply #'concatenate 'string mark)))))
        (cond ((marked 1 "Exif" nul nul)
               (account-for start at :read)
               (account-for at end :within "the EXIF in its APP1 segment")
               (list (exif-within-section octets (min at end) end "in its APP1 segment")))
              ((marked 1 "http://ns.adobe.com/xap/1.0/" nul)
               (account-for start at :read)
               (account-for-xmp at end "the XMP in its APP1 segment")
               '())
              ((marked 2 "MPF" nul)
               (account-for start at :read)
               (mpf-sections octets (min at end) end))
              ((marked 13 "Photoshop 3.0" nul)
               (account-for start at :read)
               :photoshop)
              ((and (marked 0 "JFXX" nul) (< at end))
               (account-for start (1+ at) :read)
               (when (= #x10 (aref octets at)) (account-for-jpeg octets (1+ at) end "the JFXX thumbnail"))
               '())
              ((marked 2 "ICC_PROFILE" nul)
               (account-for start end :not-read "its colour profile (ICC, in APP2)")
               '()))))))

(defun jpeg-sections (octets)
  "The sections of the note for the JPEG in OCTETS: its EXIF, its index of
further pictures, its IPTC and its comments. Its pieces are walked to its end
mark, those after its picture data has begun too."
  (reading-part ("its segments")
    (let ((sections '()) (comments '()) (count 0) (photoshop '()))
      (account-for 0 2 :wordless "picture data and tables")
      (multiple-value-bind (how at)
          (map-jpeg-pieces
           (lambda (marker from data end)
             (unless (jpeg-picture-piece-p octets marker from data end)
               (account-for from data :read)
               (cond ((and (= marker #xFE) (< (incf count) *metadata-most-fields*))
                      (let ((field (text-field "Comment" octets data end :name "a comment")))
                        (when field (push field comments))))
                     ((= marker #xFE) (account-for data end :not-read "a comment"))
                     ((<= #xE0 marker #xEF)
                      (let ((read (jpeg-program-segment octets marker data end)))
                        (if (eq read :photoshop)
                            (push (cons (min end (+ data 14)) end) photoshop)
                            (setf sections (append sections read)))))
                     (t (account-for data end :not-read (jpeg-segment-name octets marker data end))))))
           octets 0 (length octets))
        (cond ((eq how :spent))
              ((eq how :whole)
               (part-ended :whole)
               (account-for at (length octets) :within "what follows the end mark of the picture"))
              (t (walk-ended how at "segment"))))
      (append sections
              (when photoshop
                (reading-part ("Photoshop's resources")
                  (photoshop-sections octets (reverse photoshop) "in its APP13 segment")))
              (list (metadata-section "JPEG comments" (nreverse comments)))))))

(defun jpeg-metadata (octets)
  "The sections of the note for the JPEG picture in OCTETS: its EXIF, IPTC and
comments, and what of the file was not read, or is damaged, when any is."
  (call-with-endings-said
   (lambda ()
     (with-report-room
       (if *file-account*
           (jpeg-sections octets)
           (call-with-file-accounted (lambda () (jpeg-sections octets)) octets (length octets)))))))

;;; TIFF, and a camera's raw of its shape

(defparameter *tiff-pages-read* 256
  "The most directories of a TIFF, its pages and the pictures kept under them, whose tags are read for the note.")

(defun tiff-strip-sizes (tags)
  "For the picture of TAGS, a directory's as EXIF-READ gives them, when its pixels
are not packed: a function of a strip's number, from 0, and whether it is a tile,
giving how many octets its pixels take, or NIL when that is not told; else NIL."
  (flet ((number (tag &optional default)
           (let ((value (exif-tag tags :image tag)))
             (if (and (consp value) (integerp (first value))) (first value) default))))
    (let* ((width (number 256)) (height (number 257)) (samples (number 277 1)) (apart (= 2 (number 284 1)))
           (bits (alexandria:ensure-list (exif-tag tags :image 258))) (each (if (integerp (first bits)) (first bits) 1))
           (deep (cond (apart each) ((= (length bits) samples) (reduce #'+ bits)) (t (* each samples)))))
      ;; grey, colours and a palette's; what a camera's sensor gives is kept in ways of the makers' own
      (when (and (eql 1 (number 259 1)) (member (number 262) '(0 1 2 3 5)) (every #'integerp bits)
                 width height (plusp width) (plusp height) (plusp deep))
        (lambda (k tile)
          (if tile
              (let ((across (number 322)) (down (number 323)))
                (and across down (* down (ceiling (* across deep) 8))))
              (let* ((rows (let ((rows (number 278 height))) (if (plusp rows) (min rows height) height)))
                     (row (* rows (mod k (ceiling height rows)))))
                (* (min rows (- height row)) (ceiling (* width deep) 8)))))))))

(defun account-for-tiff-pixels (octets tags big)
  "Account for the pixels of the picture of TAGS, a directory's as EXIF-READ
gives them, in the TIFF in OCTETS, BIG-endian or not: every strip and tile."
  (flet ((field (tag) (find-if (lambda (field) (and (eq (first field) :image) (eql (second field) tag))) tags))
         (numbers (field)
           ;; a function giving the number at an index of the value of FIELD, and how many there are
           (destructuring-bind (&optional part tag value size at count &rest order) field
             (declare (ignore part tag value order))
             (if (and count (plusp count))
                 (let ((unit (floor size count)))
                   (values (lambda (k) (tuatara.text:octets-integer octets (+ at (* k unit)) unit :big-endian big))
                           count))
                 (values nil 0)))))
    (let ((packed (member (first (third (field 259))) '(6 7))) (whole (tiff-strip-sizes tags)))
      (loop for (place-tag length-tag) in '((273 279) (324 325) (513 514))
            do (multiple-value-bind (place places) (numbers (field place-tag))
                 (multiple-value-bind (length lengths) (numbers (field length-tag))
                   (when (and place length (report-room-p (* 8 places) :walked t))
                     (loop for k below (min places lengths)
                           for start = (funcall place k)
                           for end = (min (length octets) (+ start (funcall length k)))
                           until (and (zerop (mod k 4096)) (report-spent-p 4096))
                           do (if (and (or packed (= place-tag 513)) (< (+ start 2) end)
                                       (tuatara.text:octets-at-p octets '(#xFF #xD8) start))
                                  (account-for-jpeg octets start end "a picture kept as a JPEG")
                                  (let ((reach (+ start (funcall length k)))
                                        (size (and whole (< place-tag 513) (funcall whole k (= place-tag 324)))))
                                    (account-for start (if size (min reach (+ start size)) reach) :wordless
                                                 "picture data")
                                    (when size
                                      (account-for (+ start size) reach :within
                                                   "what stands after a strip's pixels"))))))))))))

(defun tiff-data-sections (octets tags where)
  "The sections of the note for what the directory of TAGS (EXIF-READ), found
WHERE, of the TIFF in OCTETS keeps besides its tags: IPTC and Photoshop's image
resources. Its XMP is pointed out (ACCOUNT-FOR-XMP)."
  (loop for (part tag nil size at) in tags
        when (and (eq part :image) size (plusp size))
          append (case tag
                   (#x02BC (account-for-xmp at (+ at size) (format nil "the XMP of ~a" where)))
                   (#x83BB (iptc-sections octets at (+ at size) (format nil "in ~a" where)))
                   (#x8649 (reading-part ((format nil "Photoshop's resources in ~a" where))
                             (photoshop-sections octets (list (cons at (+ at size)))
                                                 (format nil "in ~a" where)))))))

(defun tiff-metadata (octets kind)
  "The sections of the note for the TIFF, or the camera's raw of its shape, in
OCTETS, KIND being :TIFF or :RAW: the tags of each of its directories, its pages
or a raw's smaller pictures, and of the pictures kept under them, to
*TIFF-PAGES-READ* of them, with their EXIF, GPS and IPTC."
  (let ((big (tuatara.text:octets-at-p octets "MM")) (seen (list nil)) (count 0) (sections '()))
    (labels ((directory-at (at where thumbnail)
               ;; its sections, and those of the pictures under it; the place of the next directory
               (incf count)
               (multiple-value-bind (tags next)
                   (exif-read octets 0 :directory at :pages (not thumbnail) :seen seen
                                       :named (if (= count 1) "its first directory" where))
                 (account-for-tiff-pixels octets tags big)
                 (setf sections (append (reverse (tiff-data-sections octets tags where))
                                        (list (exif-section tags where))
                                        sections))
                 (dolist (under (third (find-if (lambda (f) (and (eq (first f) :image) (eql (second f) 330))) tags)))
                   (when (and (integerp under) (plusp under) (not (member under (cdr seen))))
                     (if (room-p under)
                         (directory-at under (format nil "a picture kept under ~a" where) nil)
                         (return))))
                 next))
             (room-p (at)
               (or (< count *tiff-pages-read*)
                   (part-ended :limit at "leads to more pictures than the first ~:d, whose tags alone are read ~
                                          (*tiff-pages-read*)" *tiff-pages-read*))))
      (reading-part ("the chain of its directories")
        (let ((next (directory-at nil "its own tags" (eq kind :raw))))
          ;; the thumbnail of a raw was read with its first directory: on from there
          (when (and (eq kind :raw) (plusp next))
            (setf next (or (nth-value 2 (tuatara.io:tiff-entries octets :ifd next :most 0 :little (not big))) 0)))
          (loop for number from (if (eq kind :raw) 3 2)
                while (and (plusp next) (not (member next (cdr seen))) (room-p next))
                do (setf next (directory-at next (format nil "its ~:[directory~;page~] ~d" (eq kind :tiff) number)
                                              nil)))
          (when (and (plusp next) (member next (cdr seen)))
            (part-ended :damaged next "leads back to a directory that was read"))
          (part-ended :whole))))
    (nreverse sections)))

;;; PNG

(defparameter *png-text-inflated* (* 64 1024)
  "The most octets one packed text of a PNG (zTXt, iTXt) is inflated to for
the note: a longer one is left out.")

(defun png-time-words (octets data)
  "When the tIME chunk of the PNG in OCTETS whose data begins at DATA says the
picture was last changed, in words."
  (destructuring-bind (year month day hour minute second)
      (cons (octets-integer octets data 2 :big-endian t) (coerce (subseq octets (+ data 2) (+ data 7)) 'list))
    (if (and (valid-date-p year month day) (< hour 24) (< minute 60) (< second 61))
        (utc-time-words (utc-universal-time year month day hour minute second))
        (format nil "no such time: year ~d, month ~d, day ~d, ~d:~d:~d" year month day hour minute second))))

(defun png-text-start (octets start end)
  "Where the text of a PNG's iTXt chunk in OCTETS begins, START being past its
name and END its end: after whether it is packed and how, its language and its
name in that language, which are accounted for. NIL when they have no end."
  (dotimes (k 2 start)
    (let* ((from (if (zerop k) (+ start 2) start))
           (zero (and (< from end) (position 0 octets :start from :end end))))
      (unless zero (return (part-ended :damaged start "keep a text with no end to its language")))
      (account-for start (min from zero) :read)
      (account-for from zero :not-read "the language of a text")
      (account-for zero (1+ zero) :read)
      (setf start (1+ zero)))))

(defun png-text-field (octets type data end)
  "The field (KEY . TEXT) of the PNG text chunk of TYPE (tEXt, zTXt, iTXt) in
OCTETS from DATA below END, packed text inflated to *PNG-TEXT-INFLATED* octets
at most; NIL when it cannot be read. What is cut, and what cannot be read, is
said."
  (let* ((nul (position 0 octets :start data :end (min end (+ data 80)))) ; a key is 79 octets at most
         (key (and nul (likely-words octets data nul :latin-1))) (start (and nul (1+ nul)))
         (packed (string= type "zTXt")) (international (string= type "iTXt")))
    (cond ((null nul) (part-ended :damaged data "keep a text with no name"))
          (t
           (account-for data start :read)
           (when international
             (setf packed (and (< start end) (= 1 (aref octets start)))
                   start (png-text-start octets start end)))
           (cond ((null start) nil)
                 ;; as ImageMagick keeps EXIF, IPTC and the like in a PNG
                 ((uiop:string-prefix-p "Raw profile type " key)
                  (account-for start end :not-read (format nil "the text ~a, a profile in hexadecimal digits" key))
                  (cons key "a profile written in hexadecimal digits (not read)"))
                 ((not packed)
                  (text-field key octets start end :name (format nil "the text ~a" key)
                                                   :encoding (if international :utf-8 :latin-1)))
                 (t (png-packed-text key octets (if international start (1+ start)) end
                                     (if international :utf-8 :latin-1))))))))

(defun png-packed-text (key octets start end encoding)
  "The field (KEY . TEXT) of the packed text of a PNG in OCTETS from START below
END, unpacked, its format saying that it is in ENCODING (KEPT-TEXT); NIL when it
cannot be. What stands after the end of the packed data is no part of it."
  (tuatara.runtime:job-check-stop)
  ;; what packs best packs 1,032 octets in one
  (let* ((most (min *png-text-inflated* (* 1032 (max 1 (- end start))))) (room (report-room-p most))
         (unpacked (and room (< start end) (multiple-value-list (zlib-octets octets start end :limit most :prefix t))))
         (text (first unpacked)))
    (when room (give-report-room-back (- most (length text))))
    (cond ((null room) (account-for start end :not-read (format nil "the packed text ~a" key)))
          ((null text) (part-ended :damaged start "keep a packed text that cannot be unpacked"))
          (t (account-for start end :within (format nil "what follows the packed text ~a" key))
             (account-for start (or (second unpacked) end) :read)
             (when (= (length text) *png-text-inflated*)
               (part-ended :limit start "keep a packed text, ~a, of ~:d octets or more, of which the start is shown" key
                           (length text)))
             (let ((packed (file-stretches start end)))
               (reading-part ((first *part-read*) :base (lambda (from to)
                                                          (declare (ignore from to))
                                                          (values packed t)))
                 (part-ended :whole)
                 (text-field key text 0 (length text) :encoding encoding)))))))

(defun png-colours (octets)
  "The most colours a palette of the PNG in OCTETS may have, by its first chunk: 256, or what its bits can tell apart."
  (let ((bits (or (tuatara.text:octet-at octets 24) 8)))
    (if (eql 3 (tuatara.text:octet-at octets 25)) (ash 1 (min bits 8)) 256)))

(defun png-table-end (octets start end)
  "Where the chunk of the PNG in OCTETS whose data lies from START below END ends
by its format, one whose length goes by how the picture's colours are kept: its
palette, what it shows through, its background and the bits that count."
  (let ((type (latin-1-text octets (- start 4) start)) (colour (or (tuatara.text:octet-at octets 25) 0)))
    (flet ((by-colour (&rest sizes) (+ start (or (getf sizes colour) 0))))
      (cond ((string= type "PLTE") (+ start (* 3 (min (png-colours octets) (floor (- end start) 3)))))
            ((string= type "bKGD") (by-colour 0 2 4 2 2 6 6 6 3 1))
            ((string= type "sBIT") (by-colour 0 1 2 3 3 3 4 2 6 4))
            ((= colour 3) (+ start (min (png-colours octets) (- end start))))
            (t (by-colour 0 2 2 6))))))

(defparameter *png-tables*
  '(("IHDR" . 13) ("PLTE" . png-table-end) ("tRNS" . png-table-end) ("cHRM" . 32) ("gAMA" . 4) ("sBIT" . png-table-end)
    ("sRGB" . 1) ("cICP" . 4) ("mDCV" . 24) ("mDCv" . 24) ("cLLI" . 8) ("cLLi" . 8) ("bKGD" . png-table-end)
    ("pHYs" . 9) ("acTL" . 8) ("fcTL" . 26) ("oFFs" . 9) ("sTER" . 1) ("gIFg" . 4) ("IEND" . 0))
  "The chunks of a PNG that hold numbers about the picture, and no words, each
with how long it is as TABLE-END takes it.")

(defparameter *png-other-chunks* '("iCCP" "sPLT" "pCAL" "sCAL" "gIFx" "gIFt" "dSIG" "fRAc" "hIST" "tIME")
  "The chunks the PNG standard and its registered extensions name that may hold
words, or numbers without a fixed length, and are not read as they stand.")

(defun png-own-chunk-words (type)
  "What a PNG chunk of TYPE, one no standard names, is known to hold, in words, or NIL."
  (cond ((uiop:string-prefix-p "mk" type) "Adobe Fireworks' own data (its layers, pages and objects), not read")
        ((string= type "prVW") "Adobe Fireworks' preview of the picture, not read")
        ((string= type "iDOT") "Apple's note of where the picture data is split, for reading it in parts")
        ((string= type "CgBI") "Apple's changed PNG for iPhones (its pixels stored otherwise)")))

(defun png-own-chunks-section (own order)
  "The section of the note listing the chunks of a PNG no standard names: OWN, a
hash table of how many and how large, (COUNT SIZE), by type, ORDER the types."
  (metadata-section
   "Chunks no standard names"
   (append (loop for type in order
                 repeat *metadata-most-fields*
                 collect (destructuring-bind (count size) (gethash type own)
                           (cons type (format nil "~d chunk~:p, ~a~@[: ~a~]" count (octets-words size)
                                              (png-own-chunk-words type)))))
           (let ((more (- (hash-table-count own) *metadata-most-fields*)))
             (and (plusp more)
                  (list (cons "Not listed" (format nil "~:d kind~:p more (*metadata-most-fields*)" more))))))))

(defun png-metadata (octets)
  "The sections of the note for the PNG picture in OCTETS: its EXIF, its texts,
no more than *METADATA-MOST-FIELDS* of them, when it says it was last changed,
and the chunks no standard names (a program's own data, Adobe Fireworks' layers
among them), each with how many and how large. In a job, asking it to stop ends
the reading between two chunks."
  (let ((sections '()) (texts '()) (count 0) (left 0) (end-at (length octets))
        (own (make-hash-table :test 'equal)) (own-order '()))
    (labels ((text (type data end)
               (cond ((tuatara.text:octets-at-p octets (format nil "XML:com.adobe.xmp~c" #\Nul) data)
                      ;; XMP: read where it stands, or once unpacked (PNG-PACKED-XMP)
                      (account-for-xmp data end "the XMP in its iTXt chunk")
                      (account-for data (+ data 18) :read)
                      (png-text-start octets (+ data 18) end))
                     (t (account-for data end :within "a text (tEXt, zTXt, iTXt)")
                        (if (>= count *metadata-most-fields*)
                            (incf left)
                            (let ((field (png-text-field octets type data end)))
                              (incf count)
                              (when field (push field texts)))))))
             (chunk (type data end)
               (tuatara.runtime:job-check-stop)
               ;; its length and type before it, its checksum after
               (account-for (- data 8) data :wordless "picture data and tables")
               (account-for end (+ end 4) :wordless "picture data and tables")
               (unless (= (tuatara.io:crc32 octets (- data 4) end) (octets-integer octets end 4 :big-endian t))
                 (part-ended :damaged (- data 8) "keep a chunk that does not agree with its checksum, ~a" type))
               (cond ((member type '("IDAT" "fdAT") :test #'string=)
                      (account-for data end :wordless "picture data and tables"))
                     ((assoc type *png-tables* :test #'string=)
                      (account-for-table octets data end (cdr (assoc type *png-tables* :test #'string=))
                                         (format nil "the chunk ~a" type)
                                         :colours (member type '("PLTE" "tRNS") :test #'string=))
                      (when (string= type "IEND") (setf end-at (+ end 4))))
                     ((string= type "eXIf")
                      (account-for data end :within "the EXIF in its eXIf chunk")
                      (push (exif-within-section octets data end "in its eXIf chunk") sections))
                     ((and (string= type "tIME") (= (- end data) 7))
                      (account-for data end :read)
                      (push (cons "Last changed (tIME)" (png-time-words octets data)) texts))
                     ((member type '("tEXt" "zTXt" "iTXt") :test #'string=) (text type data end))
                     ((member type *png-other-chunks* :test #'string=)
                      (account-for data end :not-read (if (string= type "iCCP") "its colour profile (iCCP)"
                                                          (format nil "the chunk ~a" type))))
                     (t (account-for data end :not-read (format nil "the chunk ~a, which no standard names" type))
                        (let ((kept (gethash type own)))
                          (unless kept (push type own-order))
                          (setf (gethash type own) (list (1+ (or (first kept) 0))
                                                         (+ (or (second kept) 0) (- end data)))))))))
      (account-for 0 8 :wordless "picture data and tables")
      (multiple-value-bind (stopped how) (map-png-chunks #'chunk octets)
        (walk-ended (or how :whole) stopped "chunk")
        (unless how (account-for end-at (length octets) :within "what follows the end of the picture (IEND)"))))
    (append (nreverse sections)
            (list (metadata-section "PNG text"
                                    (append (nreverse texts)
                                            (and (plusp left)
                                                 (list (cons "Not read"
                                                             (format nil "~:d text~:p more, past the most read ~
                                                                          (*metadata-most-fields*)" left))))))
                  (png-own-chunks-section own (reverse own-order))))))

;;; BMP

(defun bmp-pixels-size (width height depth compression said)
  "How many octets the pixels of a BMP take, WIDTH and HEIGHT in pixels, DEPTH bits each: each row filled to four
octets, or packed (COMPRESSION 1 and 2) as many as its header has SAID."
  (if (member compression '(0 3 6)) (* 4 (ceiling (* width depth) 32) height) said))

(defun bmp-metadata (octets)
  "The sections of the note for the BMP picture in OCTETS: the file of the colour
profile it names. Such a picture keeps nothing else in words; its header, its
colours and its pixels are accounted for as far as its header says they go, and
what else the file holds is told of as not read. O(the header)."
  (let* ((n (length octets)) (fields '()))
    (labels ((int (at size) (if (<= (+ at size) n) (octets-integer octets at size) 0))
             (within (at) (max 0 (min at n)))
             (signed (at) (let ((value (int at 4))) (if (logbitp 31 value) (- (ash 1 32) value) value))))
      (let* ((header (int 14 4)) (old (= header 12)) (depth (int (if old 24 28) 2)) (compression (if old 0 (int 30 4)))
             (width (if old (int 18 2) (signed 18))) (height (if old (int 20 2) (signed 22)))
             (used (if (or old (< header 36)) 0 (int 46 4)))
             (masks (if (= header 40) (case compression (3 12) (6 16) (t 0)) 0))
             ;; a palette has a colour for each value of a pixel, or is a hint of 256 at most, whatever is said
             (colours (let ((most (if (<= 1 depth 8) (ash 1 depth) 256)))
                        (cond ((plusp used) (min used most)) ((<= 1 depth 8) most) (t 0))))
             (table (+ 14 header masks)) (pixels (int 10 4))
             (past (+ pixels (bmp-pixels-size width height depth compression (int 34 4)))))
        (cond ((or (< n 26) (< header 12) (> (+ 14 header) n))
               (part-ended :damaged 14 "has no whole header"))
              (t (account-for 0 2 :read)
                 (account-for 2 6 (if (member (int 2 4) (list 0 n past)) :read :not-read)
                              "the size it says the file has, which is another")
                 (account-for 6 10 (if (zerop (int 6 4)) :read :not-read) "the part of its header that is to be zero")
                 (account-for 10 18 :read)
                 (account-for-table octets 18 (+ 14 header) (- (min header 124) 4) "its header")
                 (account-for-table octets (+ 14 header) (within table) masks "its masks")
                 (account-for (within table) (within (min (+ table (* (if old 3 4) colours)) (max table pixels)))
                              :wordless "picture data and tables")
                 (cond ((member compression '(4 5))
                        (account-for (within pixels) (within past) :not-read
                                     "the picture of another kind kept as its pixels"))
                       ((> past n)
                        (part-ended :outside (within pixels) "ends before its pixels do")
                        (account-for (within pixels) n :wordless "picture data and tables"))
                       (t (part-ended :whole)
                          (account-for (within pixels) past :wordless "picture data and tables")))
                 (when (>= header 124)
                   (let* ((from (within (+ 14 (int 126 4)))) (to (within (+ from (int 130 4)))))
                     (cond ((tuatara.text:octets-at-p octets "KNIL" 70)
                            (push (text-field "Colour profile" octets from to :encoding :latin-1) fields))
                           ((tuatara.text:octets-at-p octets "DEBM" 70)
                            (account-for from to :not-read "its colour profile")))))))))
    (list (metadata-section "BMP" (remove nil fields)))))

;;; GIF

(defun gif-pieces-end (octets at take)
  "The octet past the pieces of a block of the GIF in OCTETS from AT, each after
its length, to the empty one; TAKE, a function or NIL, is given each one's start
and end."
  (let ((n (length octets)))
    (loop (when (>= at n) (return at))
          (let ((length (aref octets at)))
            (when (zerop length) (return (1+ at)))
            (when take (funcall take (1+ at) (min n (+ at 1 length))))
            (incf at (1+ length))))))

(defun gif-text-block (octets at end label)
  "The field LABEL of the text whose pieces lie in OCTETS from AT below END, read
to its first *METADATA-TEXT-MOST* octets; NIL when the report has no room for it."
  (account-for at end :within (format nil "the rest of ~a" label))
  (when (report-room-p *metadata-text-most*)
    (let ((text (make-array *metadata-text-most* :element-type '(unsigned-byte 8))) (all 0) (pieces '()))
      (gif-pieces-end octets at (lambda (start to)
                                  (when (< all *metadata-text-most*)
                                    (replace text octets :start1 all :start2 start :end2 to)
                                    (account-for (1- start) start :read)
                                    (push (cons all start) pieces))
                                  (incf all (- to start))))
      (flet ((place (at)
               ;; where the octet AT of TEXT stands
               (let ((piece (or (find at pieces :key #'car :test #'>=) '(0 . 0))))
                 (+ (cdr piece) (- at (car piece))))))
        (let ((base (or (second *part-read*) 0)) (most (min all *metadata-text-most*)))
          (reading-part ((first *part-read*) :base (lambda (start end)
                                                     (list (cons (+ base (place start)) (+ base 1 (place (1- end)))))))
            (part-ended :whole)
            (let ((field (text-field "" text 0 most :name label)))
              (and field (cons label (if (> all most) (text-words (cdr field) all) (cdr field)))))))))))

(defun gif-application (octets at end)
  "Account for the application block of the GIF in OCTETS whose first piece begins
at AT and which ends at END: how often an animation runs holds no words, XMP is
pointed out, and of any other the program's name is told, and that it is not
read."
  (flet ((marked (mark) (tuatara.text:octets-at-p octets mark (1+ at))))
    (cond ((or (marked "NETSCAPE2.0") (marked "ANIMEXTS1.0"))
           (let ((to (+ at 12)))
             (account-for (- at 2) to :wordless "picture data and tables")
             ;; its one piece: 1 and how often
             (if (and (< to end) (= end (+ to 5)))
                 (account-for to end :wordless "picture data and tables")
                 (account-for to end :not-read "what stands after how often the animation runs"))))
          ((marked "XMP DataXMP")
           (account-for (- at 2) (+ at 12) :read)
           ;; 258 octets lead a reader of blocks from anywhere in the packet to its end
           (let ((trailer (- end 258)))
             (if (and (> trailer (+ at 12)) (= 1 (aref octets trailer))
                      (loop for k from 255 downto 0
                            for i from (1+ trailer)
                            always (= k (aref octets i))))
                 (account-for trailer end :wordless "picture data and tables")
                 (setf trailer end))
             (account-for-xmp (+ at 12) trailer "the XMP of its application block")))
          (t (account-for (- at 2) end :not-read
                          (format nil "the application block ~a"
                                  (if (marked "ICCRGBG1012") "of its colour profile (ICC)"
                                      (latin-1-text octets (min end (1+ at)) (min end (+ at 12))))))))))

(defun gif-metadata (octets)
  "The sections of the note for the GIF picture in OCTETS: its comments, and the
text it has drawn. Its blocks are walked from the first to its end mark (3B), and
one that is no block, or not all there, is said (PART-ENDED). O(the octets)."
  (let ((fields '()) (count 0) (blocks 0) (n (length octets)))
    (flet ((text (at end label)
             (let ((field (if (< (incf count) *metadata-most-fields*)
                              (gif-text-block octets at end label)
                              (account-for at end :not-read (format nil "a further ~(~a~)" label)))))
               (when field (push field fields))))
           (table (at) (let ((flags (if (< at n) (aref octets at) 0)))
                         (if (logbitp 7 flags) (* 3 (ash 2 (logand flags 7))) 0)))
           (wordless (from to) (account-for from to :wordless "picture data and tables")))
      (loop with at = (+ 13 (table 10))
              initially (wordless 0 at)
            until (and (zerop (mod (incf blocks) 1024)) (report-spent-p 1024))
            do (cond ((>= at n) (part-ended :outside (min at n) "have no end mark (3B)") (return))
                     ((= (aref octets at) #x3B)
                      (part-ended :whole)
                      (wordless at (1+ at))
                      (account-for (1+ at) n :within "what follows the end mark of the picture")
                      (return))
                     ((= (aref octets at) #x2C)
                      (let ((end (gif-pieces-end octets (+ at 11 (table (+ at 9))) nil)))
                        (wordless at end)
                        (setf at end)))
                     ((and (= (aref octets at) #x21) (< (1+ at) n))
                      (let* ((label (aref octets (1+ at))) (from (+ at 2))
                             (end (min n (gif-pieces-end octets from nil))))
                        (case label
                          (#xFE (account-for at from :read)
                           (text from end "Comment"))
                          (#x01 ; text to be drawn: its place and colours, 13 octets, then the text
                           (let ((text (min end (if (< from n) (+ from 1 (aref octets from)) end))))
                             (wordless at (min text (+ at 15)))
                             (account-for (+ at 15) text :not-read "what stands after the place of a text to be drawn")
                             (text text end "Text drawn")))
                          (#xF9 (wordless at (min end (+ at 8)))
                           (account-for (+ at 8) end :not-read "what stands after how long a picture is shown"))
                          (#xFF (gif-application octets from end))
                          (t (account-for at end :not-read (format nil "a block of a kind not known, ~2,'0X" label))))
                        (setf at end)))
                     (t (part-ended :damaged at "are damaged: no block stands where one should") (return)))))
    (list (metadata-section "GIF comments" (nreverse fields)))))

;;; WebP

(defparameter *webp-tables* '(("VP8X" . 10) ("ANIM" . 6))
  "The chunks of a WebP that hold numbers about the picture, and no words, each with its octets.")

(defun account-for-webp-chunk (octets type data end)
  "Account for the chunk of TYPE of the WebP in OCTETS, its data from DATA below
END, when it holds the picture or numbers about it. True when it does."
  (let ((table (assoc type *webp-tables* :test #'string=)))
    (cond (table (account-for-table octets data end (cdr table) (format nil "the chunk ~a" type)) t)
          ((member type '("VP8 " "VP8L" "ALPH") :test #'string=)
           (account-for data end :wordless "picture data and tables")
           t))))

(defun webp-frame-chunks (octets start end)
  "Account for the chunks of a frame of the animated WebP in OCTETS, whose data lies from START below END."
  (account-for-table octets start (min end (+ start 16)) 16 "the head of a frame of its animation")
  (loop with at = (+ start 16)
        while (<= (+ at 8) end)
        do (let* ((type (latin-1-text octets at (+ at 4))) (size (octets-integer octets (+ at 4) 4))
                  (to (+ at 8 size)))
             (unless (and (<= to end) (account-for-webp-chunk octets type (+ at 8) to)) (return))
             (account-for at (+ at 8) :wordless "picture data and tables")
             (setf at (+ to (mod size 2))))
        finally (return nil)))

(defun webp-metadata (octets)
  "The sections of the note for the WebP picture in OCTETS: its EXIF."
  (let ((sections '()) (flags 0) (n (length octets)))
    (account-for 0 12 :wordless "picture data and tables")
    (map-webp-chunks
     (lambda (type data end)
       (account-for (- data 8) data :wordless "picture data and tables")
       (when (and (oddp (- end data)) (< end n) (zerop (aref octets end)))
         (account-for end (1+ end) :wordless "picture data and tables"))
       (cond ((string= type "EXIF")
              (account-for data end :within "the EXIF in its EXIF chunk")
              (let ((from (if (tuatara.text:octets-at-p octets "Exif" data) (min end (+ data 6)) data)))
                (account-for data from :read)
                (push (exif-within-section octets from end "in its EXIF chunk") sections)))
             ((string= type "XMP ") (account-for-xmp data end "the XMP in its XMP chunk"))
             ((string= type "ANMF")
              (account-for data end :within "a frame of its animation")
              (webp-frame-chunks octets data end))
             ((account-for-webp-chunk octets type data end)
              (when (and (string= type "VP8X") (< data end)) (setf flags (aref octets data))))
             ((string= type "ICCP") (account-for data end :not-read "its colour profile (ICCP)"))
             (t (account-for data end :not-read (format nil "the chunk ~a, of a kind the format does not name" type)))))
     (lambda (start end) (and (<= end n) (subseq octets start end)))
     n)
    (when (and (logtest flags 8) (null sections))
      (part-ended (if (part-read-of) :limit :unusual) nil "are said to keep EXIF, and none was found"))
    (nreverse sections)))

;;; HEIF

(defun heif-list-end (octets start end)
  "Where the box of the HEIF in OCTETS whose data lies from START below END ends
by its format, one that lists items: their places (iloc), their properties
\(ipma), or the octets of each part of a picture (pixi, a1lx); NIL when it is cut
short."
  (let ((type (latin-1-text octets (- start 4) start)) (version (tuatara.text:octet-at octets start)))
    (flet ((int (at n) (or (and (<= (+ at n) end) (heif-int octets at n end)) (return-from heif-list-end nil))))
      (cond ((null version) nil)
            ((string= type "pixi") (+ start 5 (int (+ start 4) 1)))
            ((string= type "a1lx") (+ start 1 (if (logbitp 0 (int start 1)) 12 6)))
            ((string= type "ipma")
             (let ((at (+ start 8)) (id (if (< version 1) 2 4)) (each (if (logtest 1 (int (+ start 3) 1)) 2 1)))
               (loop repeat (int (+ start 4) 4)
                     do (incf at (+ id 1 (* each (int (+ at id) 1)))))
               at))
            ((string= type "iloc")
             (let* ((sizes (int (+ start 4) 2)) (id (if (< version 2) 2 4)) (at (+ start 6 id))
                    (each (+ (ldb (byte 4 12) sizes) (ldb (byte 4 8) sizes) (if (>= version 1) (logand 15 sizes) 0)))
                    ;; its number, how it is kept, where the file is and the base of its places
                    (head (+ id (if (>= version 1) 2 0) 2 (ldb (byte 4 4) sizes))))
               (loop repeat (int (+ start 6) id)
                     do (incf at (+ head 2 (* each (int (+ at head) 2)))))
               at))))))

(defparameter *heif-tables*
  '(("ispe" . 12) ("pixi" . heif-list-end) ("iloc" . heif-list-end) ("ipma" . heif-list-end) ("a1lx" . heif-list-end)
    ("irot" . 1) ("imir" . 1) ("clap" . 32) ("pasp" . 8) ("clli" . 4) ("mdcv" . 24) ("rloc" . 12) ("a1op" . 1)
    ("lsel" . 2) ("rrtp" . 2) ("amve" . 8) ("iref") ("hvcC") ("av1C") ("vvcC") ("lhvC") ("avcC") ("j2kH") ("cclv"))
  "The boxes of a HEIF that hold numbers, places and how its pictures are coded,
and no words, each with how long it is as TABLE-END takes it, NIL when that is
not told.")

(defparameter *heif-uses*
  '("urn:mpeg:hevc:2015:auxid:1" "urn:mpeg:hevc:2015:auxid:2" "urn:mpeg:mpegB:cicp:systems:auxiliary:alpha"
    "urn:mpeg:mpegB:cicp:systems:auxiliary:depth" "urn:com:apple:photo:2020:aux:hdrgainmap"
    "urn:com:apple:photo:2018:aux:portraiteffectsmatte")
  "The names a HEIF gives, in an auxC box, to what a picture beside its own is for: those standards and phones use.")

(defun file-brand-fields (octets start end)
  "The fields of the brands of the film or HEIF in OCTETS whose box ftyp holds
START below END: its own, and those it goes by as well. Past 100 they are not
read."
  (let ((to (min (- end (mod (- end start) 4)) (+ start 408))))
    (when (<= (+ start 8) end)
      (account-for start to :read)
      (account-for to end :not-read "the brands of its box ftyp")
      (list (cons "Brand" (latin-1-text octets start (+ start 4)))
            (cons "Goes by as well" (format nil "~{~a~^, ~}"
                                            (loop for at from (+ start 8) below to by 4
                                                  collect (latin-1-text octets at (+ at 4)))))
            ;; the number of the brand, which may be written as anything
            (cons "Brand's version" (let ((version (octets-integer octets (+ start 4) 4 :big-endian t)))
                                      (and (plusp version) (princ-to-string version))))))))

(defun account-for-heif-boxes (octets)
  "Account for the boxes of the HEIF in OCTETS that say what its items are and
where: the numbers and tables hold no words, and any other is told by its type.
What lies in its picture data (mdat) is accounted for item by item."
  (labels ((walk (box skip)
             (destructuring-bind (type start end) box
               (account-for start end :within (format nil "the box ~a" type))
               (dolist (child (tuatara.io:box-children octets (+ start skip) end))
                 (account child))))
           (account (box)
             (destructuring-bind (type start end) box
               (flet ((is (&rest types) (member type types :test #'string=))
                      (table (from size) (account-for-table octets from end size (format nil "the box ~a" type))))
                 (account-for (- start 8) start :wordless "tables")
                 (cond ((is "meta") (account-for start (+ start 4) :wordless "tables") (walk box 4))
                       ((is "iprp" "ipco") (walk box 0))
                       ((is "ftyp") nil) ; HEIF-METADATA lists its brands
                       ((is "pitm") (table start (if (eql 0 (tuatara.text:octet-at octets start)) 6 8)))
                       ((is "auxC")
                        (let ((words (min end (+ start 4))))
                          (account-for start words :wordless "tables")
                          (let ((stop (text-end octets words end nil)))
                            (account-for words end :within "what a picture beside its own is for (auxC)")
                            (when (member (latin-1-text octets words stop) *heif-uses* :test #'string=)
                              (account-for words (min end (1+ stop)) :wordless "tables")
                              (table (min end (1+ stop)) nil)))))
                       ((is "iinf")
                        (let ((skip (if (and (< start end) (plusp (aref octets start))) 8 6)))
                          (account-for start (+ start skip) :wordless "tables")
                          (walk box skip)))
                       ;; an item's number and kind, then its name and what else it says in words
                       ((is "infe")
                        (let ((words (min end (+ start (if (eql 3 (tuatara.text:octet-at octets start)) 14 12)))))
                          (account-for start words :wordless "tables")
                          (account-for words end :within "the names of its items")))
                       ((is "hdlr") (account-for start (min end (+ start 12)) :wordless "tables")
                        (account-for-spare (+ start 12) (min end (+ start 24)) "the box hdlr")
                        (account-for (+ start 24) end :within "the name of what wrote its list of items (hdlr)"))
                       ((is "mdat" "idat") (account-for start end :within "its picture data"))
                       ((and (is "colr") (tuatara.text:octets-at-p octets "nclx" start))
                        (table start 11))
                       ((is "colr") (account-for start end :not-read "its colour profile (colr)"))
                       ((is "free" "skip") (account-for start end :within "the unused box free"))
                       ((assoc type *heif-tables* :test #'string=)
                        (table start (cdr (assoc type *heif-tables* :test #'string=))))
                       (t (account-for start end :not-read (format nil "the box ~a" type))))))))
    (dolist (box (tuatara.io:box-children octets 0 (length octets))) (account box))))

(defun heif-metadata (octets)
  "The sections of the note for the HEIF picture (HEIC, AVIF) in OCTETS: the
EXIF its items of that kind hold (HEIF-STRUCTURE). Every item is accounted for:
those that are pictures hold no words, XMP is pointed out, and any other is not
read."
  (reading-part ("its items")
    (account-for-heif-boxes octets)
    (loop with sections = 0
          with first = (find "ftyp" (tuatara.io:box-children octets 0 (length octets)) :key #'first :test #'string=)
          with brands = (and first (list (metadata-section "What the HEIF says of itself"
                                                           (file-brand-fields octets (second first) (third first)))))
          for (id . plist) in (heif-structure octets)
          append (destructuring-bind (&key kind at places name &allow-other-keys) plist
                   (let ((end (and at (min (length octets) (+ at (or (cdr (first places)) 0)))))
                         (words (format nil "the item ~d (~a~@[, ~a~])" id kind (and name (plusp (length name)) name))))
                     (cond ((null at) (when (equal kind "Exif")
                                        (part-ended :limit nil "keep EXIF in a way that is not read")))
                           ((and (equal kind "Exif") (null (rest places)) (< sections 16))
                            (incf sections)
                            (heif-exif-sections octets at end))
                           ((and (equal kind "mime") (null (rest places)))
                            (account-for-xmp at end (format nil "~a, XMP or another text" words))
                            '())
                           ((equal kind "jpeg") (account-for-jpeg octets at end words) '())
                           (t (loop with how = (if (member kind *heif-picture-kinds* :test #'equal) :wordless :not-read)
                                    for (from . length) in places
                                    do (account-for from (+ from length) how
                                                    (if (eq how :wordless) "picture data" words)))
                              '()))))
            into items
          finally (return (append brands items)))))

(defun heif-exif-sections (octets start end)
  "The section of the note for the EXIF item of the HEIF in OCTETS from START
below END, which begins with the offset of the TIFF structure within it."
  (account-for start end :within "the EXIF in its Exif item")
  (let* ((skip (octets-integer octets start 4 :big-endian t)) (from (and skip (+ start 4 skip))))
    (cond ((not (report-room-p (- end start))) nil)
          ((or (null from) (>= from (length octets)))
           (part-ended :outside start "name EXIF that lies past the end"))
          ((>= from end) (part-ended :damaged start "keep EXIF with nothing in it"))
          (t (account-for start (+ start 4) :read)
             (list (exif-within-section octets from end "in its Exif item"))))))
