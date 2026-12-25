;;;; src/io/kinds.lisp --- What a file is, told by its first octets.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file is recognised by what it holds, as the file program recognises it,
;;;; never by its name: the octets its kind of file starts with (its magic),
;;;; and for some a few fields after them, such as an image's width and
;;;; height. Nothing is decoded beyond those fields; the octets are only read.
;;;; A name whose extension is not one its kind has is told apart
;;;; (KIND-NAME-DISAGREES-P): a picture named .txt, a program named .jpg.

(in-package #:tuatara.io)

(defun pdf-header-at (octets)
  "Where %PDF- followed by a digit begins among the first 1,024 octets of
OCTETS, as a PDF reader looks for it (a PDF may have other octets before its
header); NIL when it is not there."
  (loop for at = (octets-find octets "%PDF-" :end 1024) then (octets-find octets "%PDF-" :start (1+ at) :end 1024)
        while at
        when (let ((digit (octet-at octets (+ at 5)))) (and digit (<= 48 digit 57)))
          return at))

(defparameter *compound-file-signature* '(#xD0 #xCF #x11 #xE0 #xA1 #xB1 #x1A #xE1)
  "The eight octets a compound file starts with: an Office document of before
2007, an Outlook item, an installer.")

(defun size-words (width height)
  "WIDTH and HEIGHT as a description writes them: 640 × 480; NIL when either is not known."
  (and width height (format nil "~d × ~d" width height)))

(defun joined-words (&rest parts)
  "PARTS that are not NIL, joined with commas."
  (format nil "~{~a~^, ~}" (remove nil parts)))

(defun png-size (o)
  "The width and height of the PNG image whose first octets are O, as two
values, from the image header that comes straight after the signature; NIL
when that header is not there, is cut short or holds values no PNG has."
  (let ((width (octets-integer o 16 4 :big-endian t)) (height (octets-integer o 20 4 :big-endian t)))
    (if (and (eql (octets-integer o 8 4 :big-endian t) 13) (octets-at-p o "IHDR" 12)
             width height (plusp width) (plusp height)
             (member (octet-at o 24) '(1 2 4 8 16)) (member (octet-at o 25) '(0 2 3 4 6)))
        (values width height)
        (values nil nil))))

(defun png-words (o)
  "A PNG image described: its size, depth and colours, from its image header
\(PNG-SIZE); a damaged PNG when that header is not there, is cut short or
holds values no PNG has."
  (multiple-value-bind (width height) (png-size o)
    (if width
        (joined-words "PNG image" (size-words width height)
                      (format nil "~d-bit ~a" (octet-at o 24)
                              (case (octet-at o 25)
                                (0 "grey")
                                (2 "RGB")
                                (3 "with a palette")
                                (4 "grey and alpha")
                                (t "RGBA"))))
        "damaged PNG image: its image header is missing or wrong")))

(defparameter *jpeg-segments-most* 2000
  "The most segments of a JPEG looked at before its picture data
\(JPEG-SEGMENTS).")

(defun jpeg-segments (octets function &key (start 2) (end (length octets)))
  "Call FUNCTION with the marker, where the data begins and where it ends of
each segment of the JPEG in OCTETS before its picture data (its SOS or EOI
marker), passing over fill octets and the markers that stand alone (RSTn,
TEM); return the first true value FUNCTION returns, or NIL. The walk begins at
START, after the picture's mark, or where picture data ends to go on after it
\(JPEG-SCAN-END), and nothing from END on is read. FUNCTION is
called for *JPEG-SEGMENTS-MOST* segments at most, 2,000. A second value says
how the walk ended: :WHOLE at the picture data, :FOUND at FUNCTION's true
value, :LIMIT with more segments than the most, :OUTSIDE when a segment, or
the segments, run past the end of OCTETS, :DAMAGED where no segment begins; a
third the index in OCTETS where it ended. O(length of OCTETS)."
  (let ((at start) (called 0))
    (loop
      (cond ((>= (1+ at) end) (return (values nil :outside at)))
            ((/= (aref octets at) #xFF) (return (values nil :damaged at)))
            (t (let ((marker (aref octets (1+ at))))
                 (cond ((= marker #xFF) (incf at))
                       ((or (<= #xD0 marker #xD7) (= marker #x01)) (incf at 2))
                       ((member marker '(#xDA #xD9)) (return (values nil :whole at)))
                       ((= called *jpeg-segments-most*) (return (values nil :limit at)))
                       ((> (+ at 4) end) (return (values nil :outside at)))
                       (t (let ((length (octets-integer octets (+ at 2) 2 :big-endian t)))
                            (when (< length 2) (return (values nil :damaged at)))
                            (incf called)
                            (let ((result (funcall function marker (+ at 4) (min end (+ at 2 length)))))
                              (when result (return (values result :found at))))
                            (when (> (+ at 2 length) end) (return (values nil :outside at)))
                            (incf at (+ 2 length)))))))))))

(defun jpeg-scan-end (octets start &optional (end (length octets)))
  "Where the picture data of a JPEG that begins at START in OCTETS ends, before
END: at the first marker that is none of its own (RSTn, and FF 00, which stands
for FF); NIL when it runs to END. O(the octets walked)."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (optimize speed))
  (let ((at start))
    (declare (type fixnum at))
    (loop
      (let ((next (position #xFF octets :start (min at end) :end end)))
        (when (or (null next) (>= (1+ (the fixnum next)) end)) (return nil))
        (let ((marker (aref octets (1+ (the fixnum next)))))
          (cond ((= marker #xFF) (setf at (1+ (the fixnum next))))
                ((or (zerop marker) (<= #xD0 marker #xD7)) (setf at (+ 2 (the fixnum next))))
                (t (return next))))))))

(defun jpeg-frame-marker-p (marker)
  "True when MARKER, the octet after #xFF that names a JPEG segment, begins a
frame (start of frame, SOF0 to SOF15: #xC0 to #xCF), whose header gives the
picture's size and how it is coded; NIL for DHT (#xC4), JPG (#xC8) and DAC
\(#xCC), which share that range, and for any other marker."
  (and (<= #xC0 marker #xCF) (not (member marker '(#xC4 #xC8 #xCC)))))

(defun jpeg-size (o)
  "The width and height of the JPEG image whose first octets are O, as two
values, from its first frame header; NIL when that is not among O, or gives
a width or height of 0 (a height told only later in the file)."
  (let ((size (jpeg-segments o (lambda (marker start end)
                                 (and (jpeg-frame-marker-p marker)
                                      (<= (+ start 5) end)
                                      (list (octets-integer o (+ start 3) 2 :big-endian t)
                                            (octets-integer o (+ start 1) 2 :big-endian t)))))))
    (if (and size (plusp (first size)) (plusp (second size)))
        (values (first size) (second size))
        (values nil nil))))

(defun jpeg-words (o)
  "A JPEG image described: its size, from its first frame header."
  (joined-words "JPEG image" (multiple-value-call #'size-words (jpeg-size o))
                (and (octets-find o "Exif" :end 64) "with EXIF data")))

(defun gif-size (o)
  "The width and height of the GIF image whose first octets are O, as two values."
  (values (octets-integer o 6 2) (octets-integer o 8 2)))

(defun bmp-size (o)
  "The width and height of the BMP image whose first octets are O, as two
values (a height written negative, for rows kept top first, made positive).
The old OS/2 header of 12 octets holds them in two octets each."
  (if (eql (octets-integer o 14 4) 12)
      (values (octets-integer o 18 2) (octets-integer o 20 2))
      (values (octets-integer o 18 4) (let ((h (octets-signed (octets-integer o 22 4) 32))) (and h (abs h))))))

(defun psd-size (o)
  "The width and height of the Photoshop image whose first octets are O, as two values."
  (values (octets-integer o 18 4 :big-endian t) (octets-integer o 14 4 :big-endian t)))

(defparameter *jp2-signature* '(0 0 0 12 #x6A #x50 #x20 #x20 13 10 #x87 10)
  "The twelve octets a JPEG 2000 file (JP2, JPX, JPM or Motion JPEG 2000) starts
with, its signature box.")

(defparameter *jxl-signature* '(0 0 0 12 #x4A #x58 #x4C #x20 13 10 #x87 10)
  "The twelve octets a JPEG XL file kept in boxes starts with, its signature
box; a bare JPEG XL codestream starts with FF 0A instead.")

(defun octets-reader (octets)
  "A function of where and how many octets giving that many of OCTETS from
there, fewer at their end, NIL past it: how the readers of files kept in
boxes read octets in hand (BOX-CONTENTS-START)."
  (lambda (at count)
    (let ((end (min (length octets) (+ at count))))
      (and (<= 0 at) (< at end) (subseq octets at end)))))

(defun box-header-at (read at)
  "The box of a file kept in boxes (JPEG 2000, JPEG XL) whose header is at AT,
read with READ (OCTETS-READER), as three values. They are its type, where its
contents begin and where it ends (NIL for one running to the end of the
file), and its size read in the long form too. The result is NIL when no
header is there or its size is shorter than its header."
  (let ((header (funcall read at 16)))
    (when (and header (>= (length header) 8))
      (let ((size (octets-integer header 0 4 :big-endian t))
            (type (octets-ascii header 4 8)))
        (case size
          (0 (values type (+ at 8) nil))
          (1 (let ((large (octets-integer header 8 8 :big-endian t)))
               (and large (>= large 16) (values type (+ at 16) (+ at large)))))
          (t (and (>= size 8) (values type (+ at 8) (+ at size)))))))))

(defun box-contents-start (octets types &key (read (octets-reader octets)))
  "Where the contents of the first box at the top level of a file kept in
boxes (JPEG 2000, JPEG XL) whose type is one of TYPES begin, and as second
and third values its type and where it ends (NIL: the end of the file); NIL
when none is found among its first 1,000 boxes. The boxes are read with
READ, a function of where in the file and how many octets giving them,
fewer at its end (OCTETS-READER), from OCTETS, the file's first octets,
unless given: the box found may begin past them."
  (let ((at 0))
    (loop repeat 1000
          do (multiple-value-bind (type start end) (box-header-at read at)
               (cond ((null type) (return nil))
                     ((member type types :test #'equal) (return (values start type end)))
                     ((null end) (return nil))
                     (t (setf at end)))))))

(defun j2k-header (o &optional (at 0))
  "What the JPEG 2000 codestream at AT in O says of its picture in its main
header, as a list. It holds :WIDTH and :HEIGHT, :COMPONENTS (colours and the
like, alpha too), :PRECISION (the most bits of any one, NIL when not all are
among O) and :TILES (how many pieces the picture is cut in). The result is NIL
when its size marker is not there or holds values no codestream has."
  (flet ((n (offset count) (octets-integer o (+ at offset) count :big-endian t)))
    (let ((x (n 8 4)) (y (n 12 4)) (xo (n 16 4)) (yo (n 20 4))
          (xt (n 24 4)) (yt (n 28 4)) (xto (n 32 4)) (yto (n 36 4))
          (count (n 40 2)))
      (when (and (octets-at-p o '(#xFF #x4F #xFF #x51) at) count
                 (< xo x) (< yo y) (plusp xt) (plusp yt) (<= xto xo) (<= yto yo)
                 (< xo (+ xto xt)) (< yo (+ yto yt)) (<= 1 count 16384)
                 (eql (n 4 2) (+ 38 (* 3 count))))
        (list :width (- x xo) :height (- y yo) :components count
              :precision (and (<= (+ at 42 (* 3 count)) (length o))
                              (loop for i below count maximize (1+ (logand (aref o (+ at 42 (* 3 i))) #x7F))))
              :tiles (* (ceiling (- x xto) xt) (ceiling (- y yto) yt)))))))

(defun j2k-size (o)
  "The width and height of the picture of the JPEG 2000 codestream whose
first octets are O, as two values (J2K-HEADER); NIL when they are not there."
  (let ((header (j2k-header o)))
    (values (getf header :width) (getf header :height))))

(defun jp2-header (o)
  "What the codestream of the JPEG 2000 file whose first octets are O says of
its picture (J2K-HEADER), when its codestream box begins among them; NIL
otherwise."
  (let ((start (box-contents-start o '("jp2c"))))
    (and start (j2k-header o start))))

(defun jp2-size (o)
  "The width and height of the picture of the JPEG 2000 file whose first
octets are O, as two values, as its codestream says (JP2-HEADER); NIL when
that is not among O."
  (let ((header (jp2-header o)))
    (values (getf header :width) (getf header :height))))

(defun jp2-words (o)
  "A file starting with the JPEG 2000 signature box described by the brand
its file type box names, and its keyword: a JPEG 2000 image (JP2, or JPX read
as one) with its size, a compound document (JPM), a Motion JPEG 2000 video."
  (let ((brand (and (octets-at-p o "ftyp" 16) (octets-ascii o 20 24))))
    (cond ((equal brand "jpm ") (values "JPEG 2000 compound document (JPM)" :jpm))
          ((equal brand "mjp2") (values "Motion JPEG 2000 video" :mj2))
          (t (values (joined-words (if (equal brand "jpx ") "JPEG 2000 image (JPX)" "JPEG 2000 image")
                                   (multiple-value-call #'size-words (jp2-size o)))
                     :jp2)))))

(defun jxl-header (o &optional (at 0))
  "What the JPEG XL codestream at AT in O (starting FF 0A) says of its
picture in its first fields, as a list of :WIDTH and :HEIGHT,
:EXTRA-CHANNELS (alpha and the like, beside the colours), :BITS (a sample's
bits), :FLOAT (true when samples are floating point) and :ANIMATED; NIL when
those fields are not all among O."
  (when (octets-at-p o '(#xFF #x0A) at)
    (let ((bit (* 8 (+ at 2))))
      (labels ((bits (count)
                 (let ((value 0))
                   (dotimes (k count value)
                     (let ((octet (octet-at o (floor bit 8))))
                       (unless octet (return-from jxl-header nil))
                       (setf value (logior value (ash (ldb (byte 1 (mod bit 8)) octet) k)))
                       (incf bit)))))
               (flag () (= 1 (bits 1)))
               (choice (&rest choices)
                 ;; two bits choose among CHOICES: a number, or (BITS . OFFSET), so many bits more and that added
                 (let ((choice (nth (bits 2) choices)))
                   (if (consp choice) (+ (bits (car choice)) (cdr choice)) choice)))
               (size ()
                 (let* ((small (flag))
                        (height (if small (* 8 (1+ (bits 5))) (choice '(9 . 1) '(13 . 1) '(18 . 1) '(30 . 1))))
                        (ratio (bits 3)))
                   (values (if (zerop ratio)
                               (if small (* 8 (1+ (bits 5))) (choice '(9 . 1) '(13 . 1) '(18 . 1) '(30 . 1)))
                               (destructuring-bind (across down) (nth (1- ratio)
                                                                      '((1 1) (12 10) (4 3) (3 2) (16 9) (5 4) (2 1)))
                                 (floor (* height across) down)))
                           height)))
               (preview-size ()
                 (let ((eighths (flag)))
                   (flet ((side () (if eighths
                                       (choice 16 32 '(5 . 1) '(9 . 33))
                                       (choice '(6 . 1) '(8 . 65) '(10 . 321) '(12 . 1345)))))
                     (side)
                     (when (zerop (bits 3)) (side))))))
        (multiple-value-bind (width height) (size)
          (let ((depth 8) (float nil) (extra 0) (animated nil))
            (unless (flag)
              (when (flag)
                (bits 3)
                (when (flag) (size))
                (when (flag) (preview-size))
                (when (flag)
                  (setf animated t)
                  (choice 100 1000 '(10 . 1) '(30 . 1))
                  (choice 1 1001 '(8 . 1) '(10 . 1))
                  (choice 0 '(3 . 0) '(16 . 0) '(32 . 0))
                  (flag)))
              (setf float (flag)
                    depth (if float (prog1 (choice 32 16 24 '(6 . 1)) (bits 4)) (choice 8 10 12 '(6 . 1))))
              (flag)
              (setf extra (choice 0 1 '(4 . 2) '(12 . 1))))
            (list :width width :height height :extra-channels extra :bits depth :float float :animated animated)))))))

(defun jxl-file-header (o &key (read (octets-reader o)))
  "What the JPEG XL file whose first octets are O says of its picture
\(JXL-HEADER), a bare codestream or one kept in boxes, in a jxlc box or in
jxlp parts, joined; NIL when its first fields cannot be read. A file kept in
boxes is read with READ (BOX-CONTENTS-START), its codestream perhaps past O."
  (if (octets-at-p o *jxl-signature*)
      (multiple-value-bind (start type end) (box-contents-start o '("jxlc" "jxlp") :read read)
        (cond ((null start) nil)
              ((equal type "jxlc")
               (let ((codestream (funcall read start (if end (min 1024 (- end start)) 1024))))
                 (and codestream (jxl-header codestream))))
              ;; a codestream in parts, each after an index of four octets: its first fields may span two
              (t (let ((joined (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
                   (loop repeat 64
                         while (and (equal type "jxlp") (< (length joined) 1024))
                         do (let ((part (and (or (null end) (< (+ start 4) end))
                                             (funcall read (+ start 4) (if end (min 1024 (- end start 4)) 1024)))))
                              (loop for octet across (or part #()) do (vector-push-extend octet joined))
                              ;; one with no end goes on to the end of the file
                              (if end
                                  (multiple-value-setq (type start end) (box-header-at read end))
                                  (setf type nil))))
                   (jxl-header joined)))))
      (jxl-header o)))

(defun jxl-size (o)
  "The width and height of the JPEG XL picture whose file's first octets are
O, as two values (JXL-FILE-HEADER); NIL when they are not among O."
  (let ((header (jxl-file-header o)))
    (values (getf header :width) (getf header :height))))

(defun jxl-words (o)
  "A JPEG XL image described: its size, and whether it moves."
  (let ((header (jxl-file-header o)))
    (joined-words "JPEG XL image" (size-words (getf header :width) (getf header :height))
                  (and (getf header :animated) "animated"))))

(defun tiff-octets-p (octets)
  "True when OCTETS begin as a TIFF-shaped file does: II*0, its numbers least
significant first, or MM0*, most significant first."
  (or (octets-at-p octets '(73 73 42 0)) (octets-at-p octets '(77 77 0 42))))

(defun tiff-entries (octets &key (start 0) ifd (most 65535) tags (little (eql (octet-at octets start) 73)))
  "The entries of a directory of the TIFF structure in OCTETS from START (a
TIFF-shaped file, or a picture's EXIF): the one at IFD, an offset from START,
or else the first. Each is (TAG TYPE COUNT VALUE WHERE): VALUE the number a
SHORT or LONG holds, or the offset of what does not fit in four octets, and
WHERE the offset of those four octets. At most MOST entries, all a directory
can have unless given, and with TAGS, a list of numbers, those of these tags
alone; numbers read LITTLE-endian (as standard, when the structure begins II)
or not. As a second value a function of an offset from START and a length
reading a number that way, as a third the offset of the next directory, and as
a fourth how many entries the directory says it has, more than are among
OCTETS when it is cut short. NIL when the directory is not among OCTETS."
  (let* ((int (lambda (at n) (octets-integer octets (+ start at) n :big-endian (not little))))
         (ifd (or ifd (funcall int 4 4)))
         (count (and ifd (funcall int ifd 2))))
    (values (and count
                 (loop for i below (min count most)
                       for entry = (+ ifd 2 (* 12 i))
                       for tag = (funcall int entry 2)
                       while (and tag (<= (+ start entry 12) (length octets)))
                       when (or (null tags) (member tag tags))
                         collect (let ((type (funcall int (+ entry 2) 2)))
                                   (list tag type (funcall int (+ entry 4) 4)
                                         (funcall int (+ entry 8) (if (= type 3) 2 4)) (+ entry 8)))))
            int
            (and count (funcall int (+ ifd 2 (* 12 count)) 4))
            count)))

(defun tiff-kind-entries (octets)
  "The entries, as TIFF-ENTRIES gives them, that tell what the TIFF whose first
octets are OCTETS is (TIFF-SIZE, TIFF-RAW-WORDS), the directory walked once."
  (tiff-entries octets :tags '(256 257 271 34665 50706)))

(defun tiff-size (o &optional (entries (tiff-kind-entries o)))
  "The width and height of the first image of the TIFF (or TIFF-shaped raw)
file whose first octets are O, as two values: its first directory's tags 256
and 257, looked for among ENTRIES (TIFF-KIND-ENTRIES); NIL when they are not
among O."
  (values (fourth (assoc 256 entries)) (fourth (assoc 257 entries))))

(defparameter *raw-camera-makers*
  '(("NIKON" . "Nikon NEF") ("SONY" . "Sony ARW") ("PENTAX" . "Pentax PEF") ("RICOH" . "Pentax PEF")
    ("SAMSUNG" . "Samsung SRW") ("Hasselblad" . "Hasselblad") ("Phase One" . "Phase One IIQ") ("Leaf" . "Leaf MOS")
    ("Mamiya" . "Mamiya MEF") ("KODAK" . "Kodak") ("EASTMAN KODAK" . "Kodak") ("SEIKO EPSON" . "Epson ERF")
    ("LEICA" . "Leica") ("SIGMA" . "Sigma"))
  "The makers of cameras whose raw files are TIFF-shaped, each with what their
raw is called, as a TIFF file's Make tag begins: a TIFF from such a maker,
not one of its scanners (whose files have no camera's maker note), is its raw.")

(defun tiff-raw-words (o &optional (entries (tiff-kind-entries o)))
  "What the TIFF-shaped file whose first octets are O is when it is a
camera's raw rather than a TIFF image: Canon CR2 (CR at 8), a DNG (its
DNGVersion tag), or the raw of a maker of *RAW-CAMERA-MAKERS* (its Make tag,
with an EXIF directory), looked for among ENTRIES (TIFF-KIND-ENTRIES); NIL for
a TIFF image."
  (cond ((octets-at-p o "CR" 8) "Canon CR2")
        ((assoc 50706 entries) "DNG")
        (t (let* ((make (assoc 271 entries))
                  (count (and make (third make)))
                  (at (and make (if (<= count 4) nil (fourth make))))
                  (name (and at (<= (+ at count) (length o)) (octets-ascii o at (+ at (min count 64)))))
                  (maker (and name
                              (find-if (lambda (m) (uiop:string-prefix-p (car m) (string-trim '(#\Nul #\Space) name)))
                                       *raw-camera-makers*))))
             (and maker (assoc 34665 entries) (cdr maker))))))

(defun raw-words (o)
  "What camera's raw the file whose first octets are O is, when it is one of
a shape of its own (not TIFF's): Fujifilm RAF, Canon CR3 and CRW, Olympus
ORF, Panasonic or Leica RW2, Minolta MRW; NIL otherwise."
  (flet ((is (prefix &optional (at 0)) (octets-at-p o prefix at)))
    (cond ((is "FUJIFILMCCD-RAW") "Fujifilm RAF")
          ((and (is "ftyp" 4) (is "crx " 8)) "Canon CR3")
          ((and (or (is '(73 73)) (is '(77 77))) (is "HEAPCCDR" 6)) "Canon CRW")
          ((or (is '(73 73 82 79)) (is '(73 73 82 83)) (is '(77 77 79 82))) "Olympus ORF")
          ((is '(73 73 85 0)) "Panasonic or Leica RW2")
          ((is '(0 77 82 77)) "Minolta MRW"))))

(defun webp-size (o)
  "The width and height of the WebP image whose first octets are O, as two
values, from whichever of its three headers it has; NIL when none is among O."
  (cond ((and (octets-at-p o "VP8X" 12) (octets-integer o 27 3))
         (values (1+ (octets-integer o 24 3)) (1+ (octets-integer o 27 3))))
        ((and (octets-at-p o "VP8L" 12) (octets-integer o 21 4))
         (let ((bits (octets-integer o 21 4)))
           (values (1+ (logand bits #x3FFF)) (1+ (logand (ash bits -14) #x3FFF)))))
        ((and (octets-at-p o "VP8 " 12) (octets-integer o 28 2))
         (values (logand (octets-integer o 26 2) #x3FFF) (logand (octets-integer o 28 2) #x3FFF)))
        (t (values nil nil))))

(defun webp-words (o)
  "A WebP image described: its size, from whichever of its three headers it has."
  (joined-words "WebP image" (multiple-value-call #'size-words (webp-size o))))

(defun elf-words (o)
  "An executable and linkable format (ELF) file described: its width, what it
is, the processor it is for."
  (let ((class (octet-at o 4)) (le (eql (octet-at o 5) 1)))
    (flet ((field (start count) (octets-integer o start count :big-endian (not le))))
      (joined-words (format nil "ELF ~a-bit ~a" (case class (1 32) (2 64) (t "?"))
                     (case (field 16 2) (1 "relocatable object") (2 "executable") (3 "shared object or executable")
                       (4 "core dump") (t "file")))
             (case (field 18 2)
               (3 "x86") (62 "x86-64") (40 "ARM") (183 "AArch64") (243 "RISC-V") (8 "MIPS") (20 "PowerPC")
               (21 "PowerPC 64") (22 "IBM Z") (t nil))))))

(defun pe-words (o)
  "A Windows program described: executable or DLL, its format and processor."
  (let ((pe (octets-integer o #x3C 4)))
    (if (and pe (octets-at-p o '(80 69 0 0) pe))
        (let ((machine (octets-integer o (+ pe 4) 2))
              (characteristics (octets-integer o (+ pe 22) 2))
              (magic (octets-integer o (+ pe 24) 2)))
          (joined-words (format nil "Windows ~:[program~;DLL~]~@[ (~a)~]"
                         (and characteristics (logtest characteristics #x2000))
                         (case magic (#x10B "PE32") (#x20B "PE32+") (t nil)))
                 (case machine (#x14C "x86") (#x8664 "x86-64") (#xAA64 "ARM64") (#x1C0 "ARM") (t nil))))
        "DOS program")))

(defun box-children (octets start end)
  "The boxes (atoms) in OCTETS from START below END, each (TYPE DATA-START
DATA-END), as MP4, QuickTime and HEIF files keep their parts; at most 10,000,
one whose size does not fit ending the list. A second value says how the list
ended: :WHOLE at END (zeros too few for a box may come before it), :LIMIT with
more boxes than the most, :OUTSIDE at a box that runs past END, :DAMAGED at
one smaller than its own header or with zeros for its type; a third the index where it ended. O(boxes)."
  (let ((boxes '()) (count 0) (at start) (how nil))
    (declare (type fixnum count))
    (loop (cond ((< (- end at) 8)
                 (setf how (if (loop for i from at below end always (zerop (aref octets i))) :whole :outside))
                 (return))
                ((= count 10000) (setf how :limit) (return)))
          (let ((size (octets-integer octets at 4 :big-endian t))
                (type (octets-ascii octets (+ at 4) (+ at 8)))
                (header 8))
            (case size
              (1 (setf size (octets-integer octets (+ at 8) 8 :big-endian t) header 16))
              (0 (setf size (- end at))))
            (when (or (null size) (< size header) (eql 0 (octets-integer octets (+ at 4) 4)))
              (setf how :damaged)
              (return))
            (when (> (+ at size) end) (setf how :outside) (return))
            (push (list type (+ at header) (+ at size)) boxes)
            (incf count)
            (incf at size)))
    (values (nreverse boxes) how at)))

(defun box-find (octets start end &rest path)
  "The box at PATH (types, the first among those from START below END, then
within it) in OCTETS, as (TYPE DATA-START DATA-END), or NIL. A meta box's
version and flags are passed over when it has them."
  (let ((box (list nil start end)))
    (dolist (type path box)
      (let* ((inner (second box))
             ;; meta is a full box in MP4 and HEIF (four octets of version and flags), not in QuickTime
             (inner (if (and (equal (first box) "meta")
                             (not (octets-at-p octets "hdlr" (+ inner 4)))) (+ inner 4) inner)))
        (setf box (find type (box-children octets inner (third box)) :key #'first :test #'equal))
        (unless box (return nil))))))

(defun ispe-size (o)
  "The width and height of the largest image a HEIF or AVIF file whose first
octets are O says it holds, as two values: the ispe boxes among its item
properties (meta, iprp, ipco), the picture's and a thumbnail's smaller; NIL
when none is among O."
  (let ((ipco (box-find o 0 (length o) "meta" "iprp" "ipco"))
        (best nil))
    (when ipco
      (loop for (type start end) in (box-children o (second ipco) (third ipco))
            when (and (equal type "ispe") (<= (+ start 12) end))
              do (let ((width (octets-integer o (+ start 4) 4 :big-endian t))
                       (height (octets-integer o (+ start 8) 4 :big-endian t)))
                   (when (or (null best) (> (* width height) (* (first best) (second best))))
                     (setf best (list width height))))))
    (values (first best) (second best))))

(defun ftyp-words (o)
  "An ISO media file described by its brand: MP4 video, a QuickTime movie,
MPEG-4 audio, 3GP, or a HEIF or AVIF image, with its size; and its kind as a
second value, :HEIF, :AVIF or :MP4."
  (let ((brand (octets-ascii o 8 12)))
    (flet ((brand-p (&rest brands) (member brand brands :test #'equal)))
      (cond ((brand-p "heic" "heix" "heim" "heis" "mif1" "msf1")
             (values (joined-words "HEIF image" (multiple-value-call #'size-words (ispe-size o))) :heif))
            ((brand-p "avif" "avis")
             (values (joined-words "AVIF image" (multiple-value-call #'size-words (ispe-size o))) :avif))
            ((brand-p "qt  ") (values "QuickTime movie" :mp4))
            ((brand-p "M4A " "M4B " "M4P ") (values "MPEG-4 audio" :mp4))
            ((and brand (uiop:string-prefix-p "3g" brand)) (values "3GP video" :mp4))
            (t (values "MP4 video" :mp4))))))

(sb-ext:defglobal **ebml-doc-type-id** (coerce #(#x42 #x82) 'tuatara.text:octets)
  "The two octets that begin the document type in a Matroska or WebM header.")

(sb-ext:defglobal **zip-entry-mark** (coerce #(80 75 3 4) 'tuatara.text:octets)
  "The four octets each entry of a zip archive begins with: P, K, 3 and 4.")

(defun ebml-doc-type (o)
  "The document type a Matroska or WebM file names in its header, or NIL."
  (let ((at (octets-search **ebml-doc-type-id** o :end 64)))
    (and at (octet-at o (+ at 2))
         (let ((size (logand (aref o (+ at 2)) #x7F)))
           (octets-ascii o (+ at 3) (+ at 3 size))))))

(defun zip-local-names (o &key (most 256))
  "The names of the entries of a zip archive whose first octets are O, read
from the header before each entry's data, as far as the octets go, no more
than MOST of them; an entry with no name gives the empty string."
  (let ((names '()) (at 0) (n (length o)))
    (loop repeat most
          while (and (<= (+ at 30) n) (octets-search **zip-entry-mark** o :start at :end (+ at 4)))
          do (let* ((flags (octets-integer o (+ at 6) 2))
                    (packed (octets-integer o (+ at 18) 4))
                    (name-length (octets-integer o (+ at 26) 2))
                    (data (+ at 30 name-length (octets-integer o (+ at 28) 2))))
               (when (> (+ at 30 name-length) n) (return))
               (push (or (octets-ascii o (+ at 30) (+ at 30 name-length)) "") names)
               ;; sizes written after the data: the next entry is the next header found
               (setf at (if (and (logbitp 3 flags) (zerop packed))
                            (or (octets-search **zip-entry-mark** o :start data) n)
                            (+ data packed)))))
    (nreverse names)))

(defun zip-words (o)
  "A ZIP archive described by what it holds: a document of Office or
OpenDocument, an EPUB book, a Java or Android package, or else plain. Each
is told by the names of the entries in it, not by words in their contents."
  (let* ((mimetype (and (octets-at-p o "mimetype" 30)
                        (octets-ascii o 38 (min (length o) 120))))
         (names (zip-local-names o))
         (types (member "[Content_Types].xml" names :test #'string=)))
    (flet ((has (name) (member name names :test #'string=))
           (office (main directory)
             (find-if (lambda (name) (or (string= name main) (and types (eql 0 (search directory name))))) names)))
      (cond ((and mimetype (search "application/epub+zip" mimetype)) (values "EPUB book" :epub))
            ((and mimetype (search "opendocument.text" mimetype)) (values "OpenDocument text" :odt))
            ((and mimetype (search "opendocument.spreadsheet" mimetype)) (values "OpenDocument spreadsheet" :ods))
            ((and mimetype (search "opendocument.presentation" mimetype)) (values "OpenDocument presentation" :odp))
            ((and mimetype (search "opendocument.graphics" mimetype)) (values "OpenDocument drawing" :odg))
            ((and mimetype (search "opendocument.formula" mimetype)) (values "OpenDocument formula" :odf))
            ((office "word/document.xml" "word/") (values "Word document (OOXML)" :docx))
            ((office "xl/workbook.xml" "xl/") (values "Excel workbook (OOXML)" :xlsx))
            ((office "ppt/presentation.xml" "ppt/") (values "PowerPoint presentation (OOXML)" :pptx))
            ((has "AndroidManifest.xml") (values "Android package" :apk))
            ((has "META-INF/MANIFEST.MF") (values "Java archive" :jar))
            (t (values "ZIP archive" :zip))))))

(defun desktop-entry-p (head)
  "True when HEAD, the start of a file as text, is a desktop launcher's: its
first line that is neither blank nor a # comment, a byte order mark (BOM)
before it allowed, is [Desktop Entry], as programs that start launchers read
them. HEAD has a character for each octet (Latin-1). Makes nothing."
  (let ((at (tuatara.text:utf-8-mark-length (lambda (i) (char-code (char head i))) (length head)))
        (end (length head)))
    (loop
      (setf at (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline))) head :start at)
                   end))
      (cond ((>= at end) (return nil))
            ((char= (char head at) #\#)
             (setf at (or (position #\Newline head :start at) end)))
            (t (let ((line-end (or (position #\Newline head :start at) end)))
                 (return (string= "[Desktop Entry]"
                                  (string-right-trim '(#\Space #\Tab #\Return) (subseq head at line-end))))))))))

(defun text-words (o)
  "What a file of text is when its first octets tell: a script, a desktop
launcher, a key or certificate, SVG, HTML or XML (after a byte order mark
too), PostScript or RTF; NIL for plain text, and as a second value its kind."
  (let* ((head (octets-ascii o 0 (min (length o) 1024)))
         (mark (tuatara.text:utf-8-mark-length (lambda (i) (aref o i)) (length o)))
         (start (and head (string-left-trim '(#\Space #\Tab #\Return #\Newline #\Page)
                                            (if (plusp mark) (subseq head mark) head)))))
    (cond ((null head) nil)
          ((octets-at-p o "#!")
           (values (format nil "script, run by ~a"
                           (string-trim " " (subseq head 2 (or (position #\Newline head) (length head)))))
                   :script))
          ((desktop-entry-p head) (values "desktop launcher (a program to start)" :desktop))
          ((octets-at-p o "-----BEGIN ")
           ;; the kind closed on its first line, as -----BEGIN CERTIFICATE-----; else plain text
           (let* ((line-end (or (position-if (lambda (c) (member c '(#\Return #\Newline))) head) (length head)))
                  (end (search "-----" head :start2 11 :end2 (max 11 line-end))))
             (and end (values (format nil "PEM ~(~a~)" (subseq head 11 end)) :pem))))
          ((octets-at-p o "%!PS") (values "PostScript document" :postscript))
          ((octets-at-p o "{\\rtf") (values "RTF document" :rtf))
          ((or (and (>= (length start) 4) (string-equal "<svg" start :end2 4))
               (and (>= (length start) 5) (string-equal "<?xml" start :end2 5) (search "<svg" head)))
           (values "SVG image" :svg))
          ((or (and (>= (length start) 9)
                    (string-equal "<!doctype" start :end2 9)
                    (search "html" head :test #'char-equal))
               (and (>= (length start) 5) (string-equal "<html" start :end2 5)))
           (values "HTML document" :html))
          ((and (>= (length start) 5) (string-equal "<?xml" start :end2 5)) (values "XML document" :xml)))))

(defun text-kind-p (kind)
  "True when KIND, the keyword OCTETS-KIND gives, is a kind of text: plain
text (NIL), UTF-8 with a byte order mark, or one TEXT-WORDS tells (a script,
a desktop launcher, a key or certificate, SVG, HTML, XML, PostScript, RTF).
A search through files reads those and leaves out the rest."
  (and (member kind '(nil :utf-8 :script :desktop :pem :postscript :rtf :svg :html :xml)) t))

(defparameter *kind-extensions*
  '((:png "png") (:jpeg "jpg" "jpeg" "jpe" "jfif") (:gif "gif") (:webp "webp") (:bmp "bmp" "dib")
    (:tiff "tif" "tiff") (:bigtiff "tif" "tiff" "btf" "tf8" "dng")
    (:raw "dng" "nef" "nrw" "cr2" "cr3" "crw" "arw" "orf" "rw2" "rwl" "pef" "srw" "raf" "mrw" "3fr" "fff"
          "iiq" "mos" "mef" "erf" "kdc" "dcr" "x3f")
    (:ico "ico" "cur") (:heif "heic" "heif")
    (:avif "avif") (:jp2 "jp2" "jpx" "jpf" "jph") (:j2k "j2k" "j2c" "jpc" "jhc") (:jxl "jxl")
    (:psd "psd" "psb") (:xcf "xcf") (:svg "svg") (:pdf "pdf") (:postscript "ps" "eps" "ai")
    (:rtf "rtf") (:ole "doc" "xls" "ppt" "msg" "msi" "vsd" "pub" "dot" "xlt" "pot" "pps" "db")
    (:docx "docx" "docm" "dotx" "dotm") (:xlsx "xlsx" "xlsm" "xltx" "xltm")
    (:pptx "pptx" "pptm" "potx" "potm" "ppsx" "ppsm")
    (:odt "odt" "ott") (:ods "ods" "ots") (:odp "odp" "otp") (:odg "odg" "otg") (:odf "odf")
    (:epub "epub") (:apk "apk") (:jar "jar" "war" "ear")
    (:zip "zip" "whl" "xpi" "crx" "nupkg" "cbz" "kmz" "ipa" "kra" "ora" "xmind" "3mf" "vsix" "appx" "msix" "aar")
    (:gzip "gz" "tgz" "svgz" "emz" "wmz") (:bzip2 "bz2" "tbz" "tbz2") (:xz "xz" "txz") (:zstd "zst" "zstd" "tzst")
    (:lz4 "lz4")
    (:7z "7z") (:rar "rar" "cbr") (:tar "tar") (:cpio "cpio") (:ar "a" "deb" "lib") (:rpm "rpm")
    (:iso "iso") (:squashfs "squashfs" "sqsh" "sqfs" "snap") (:qcow "qcow" "qcow2") (:vmdk "vmdk") (:vhdx "vhdx")
    (:pe "exe" "dll" "sys" "efi" "scr" "ocx" "cpl" "drv" "com") (:java-class "class") (:wasm "wasm") (:fasl "fasl")
    (:mp4 "mp4" "m4v" "m4a" "m4b" "mov" "3gp" "3g2" "f4v" "qt") (:matroska "mkv" "mka" "mks" "mk3d" "webm")
    (:avi "avi") (:wav "wav") (:mp3 "mp3") (:ogg "ogg" "oga" "ogv" "opus" "spx") (:flac "flac") (:midi "mid" "midi")
    (:mpeg "mpg" "mpeg" "vob" "m2v") (:aiff "aif" "aiff" "aifc")
    (:sqlite "sqlite" "sqlite3" "db" "db3" "s3db" "sl3" "mbtiles" "gpkg") (:pcap "pcap" "cap" "dmp") (:pcapng "pcapng")
    (:lnk "lnk") (:evtx "evtx") (:pst "pst" "ost") (:minidump "dmp" "mdmp")
    (:font "ttf" "otf" "ttc" "woff" "woff2") (:desktop "desktop") (:pem "pem" "crt" "cer" "key" "pub" "csr")
    (:html "html" "htm" "xhtml")
    (:xml "xml" "xsd" "xsl" "xslt" "rss" "atom" "plist" "svg" "kml" "gpx" "xhtml" "html" "htm" "xaml" "csproj"
          "vcxproj" "resx" "config" "manifest" "nuspec" "wsdl" "ui" "glade" "xul"))
  "For each kind of file OCTETS-KIND tells, the extensions its names usually
have; a kind not here, or a script or an executable, has no rule. A kind many
formats are made of (a zip, a compound file, SQLite, XML) lists the extensions
of those formats OCTETS-KIND tells no further: a drawing of Krita is a zip, a
Windows thumbnail cache a compound file.")

(defun openpgp-packet-header (octets at)
  "The OpenPGP packet whose header is in OCTETS at AT: three values, its tag,
where its body begins and its length (NIL for one whose length is given in
parts, as data packets have it); NIL when no packet header is there."
  (let ((b (octet-at octets at)))
    (when (and b (logbitp 7 b))
      (if (logbitp 6 b)
          (let ((l (octet-at octets (+ at 1))))
            (cond ((null l) nil)
                  ((< l 192) (values (logand b #x3F) (+ at 2) l))
                  ((< l 224) (let ((l2 (octet-at octets (+ at 2))))
                               (and l2 (values (logand b #x3F) (+ at 3) (+ (ash (- l 192) 8) l2 192)))))
                  ((= l 255) (let ((n (octets-integer octets (+ at 2) 4 :big-endian t)))
                               (and n (values (logand b #x3F) (+ at 6) n))))
                  (t (values (logand b #x3F) (+ at 2) nil))))
          (let ((tag (ldb (byte 4 2) b)))
            (case (logand b 3)
              (0 (let ((n (octet-at octets (+ at 1)))) (and n (values tag (+ at 2) n))))
              (1 (let ((n (octets-integer octets (+ at 1) 2 :big-endian t))) (and n (values tag (+ at 3) n))))
              (2 (let ((n (octets-integer octets (+ at 1) 4 :big-endian t))) (and n (values tag (+ at 5) n))))
              (t (values tag (+ at 1) nil))))))))

(defparameter *openpgp-packet-versions* '((1 3 6) (3 4 5 6) (18 1 2) (20 1))
  "The packets an OpenPGP message encrypted by gpg begins with, by tag, each with
the versions it may have: a session key encrypted to a public key (1) or with a
passphrase (3), or the encrypted data itself (18, 20).")

(defun openpgp-packet-p (octets &optional (tags '(1 3 18 20)))
  "True when OCTETS begin with an OpenPGP packet of one of TAGS (as standard,
any an encrypted message may begin with) of a version gpg writes
\(*OPENPGP-PACKET-VERSIONS*)."
  (multiple-value-bind (tag body) (openpgp-packet-header octets 0)
    (and (member tag tags)
         (member (octet-at octets body) (rest (assoc tag *openpgp-packet-versions*)))
         t)))

(defun openpgp-encrypted-p (octets)
  "True when OCTETS begin an OpenPGP encrypted message: armoured (-----BEGIN
PGP MESSAGE-----), or a session key's packet, to a key or a passphrase, as
gpg writes them first."
  (or (octets-at-p octets "-----BEGIN PGP MESSAGE-----")
      (openpgp-packet-p octets '(1 3))))

(defun pdf-words (octets header)
  "What the PDF whose first octets are OCTETS is, in words, its %PDF- header
at HEADER: PDF document, version 1.7."
  (joined-words "PDF document"
                (let ((v (octets-ascii octets (+ header 5) (+ header 8)))) (and v (format nil "version ~a" v)))))

(defun id3-words (o)
  "What the sound whose first octets, O, are an ID3 tag is, told by what comes
after the tag, as OCTETS-KIND tells it: MP3, as a rule, or a FLAC some program
gave such a tag."
  (let* ((size (and (loop for at from 6 to 9 always (< (or (octet-at o at) 255) 128))
                    (loop for at from 6 to 9 sum (ash (aref o at) (* 7 (- 9 at))))))
         ;; a tag of version 2.4 may have a footer as long as its header
         (sound (and size (+ 10 size (if (logtest #x10 (aref o 5)) 10 0)))))
    (cond ((and sound (octets-at-p o "fLaC" sound)) (values "FLAC audio behind an ID3 tag" :flac))
          ((and sound (eql (octet-at o sound) #xFF) (<= #xE0 (or (octet-at o (1+ sound)) 0))) (values "MP3 audio" :mp3))
          (t (values "MP3 audio, by its ID3 tag alone" :mp3)))))

(defun letter-mark-kind (o)
  "What the file whose first octets are O is when they hold a mark made of
letters and digits alone (MZ, ID3, GIF89a, 070701, ustar, ftyp and the like),
as OCTETS-KIND tells it: a description and a keyword, or NIL. Such a mark
counts only when O holds a null (BINARY-HEAD-P), since a text can hold the
same letters in the same place."
  (let ((raw nil))
    (flet ((is (prefix &optional (at 0)) (octets-at-p o prefix at)))
      (when (binary-head-p o)
        (cond
          ;; the marks further in first: a tar archive begins with a file's name, which may be any letters
          ((is "ustar" 257) (values "tar archive" :tar))
          ((is "CD001" 32769) (values "ISO 9660 disc image" :iso))
          ((or (is "GIF87a") (is "GIF89a"))
           (values (joined-words "GIF image" (multiple-value-call #'size-words (gif-size o))) :gif))
          ((and (is "RIFF") (is "WEBP" 8)) (values (webp-words o) :webp))
          ((setf raw (raw-words o)) (values (format nil "Camera raw, ~a" raw) :raw))
          ((is "ftyp" 4) (ftyp-words o))
          ((and (is "RIFF") (is "AVI " 8)) (values "AVI video" :avi))
          ((and (is "RIFF") (is "WAVE" 8)) (values "WAV audio" :wav))
          ((and (is "FORM") (or (is "AIFF" 8) (is "AIFC" 8))) (values "AIFF audio" :aiff))
          ((or (is "070701") (is "070702") (is "070707")) (values "cpio archive" :cpio))
          ((is "8BPS") (values (joined-words "Photoshop image" (multiple-value-call #'size-words (psd-size o))) :psd))
          ((is "gimp xcf") (values "GIMP image" :xcf))
          ((and (is "BZh") (octet-at o 3) (<= 49 (octet-at o 3) 57)) (values "bzip2 compressed data" :bzip2))
          ((is "hsqs") (values "SquashFS file system" :squashfs))
          ((is "KDMV") (values "VMware disk image" :vmdk))
          ((is "vhdxfile") (values "Hyper-V disk image" :vhdx))
          ((is "MZ") (values (pe-words o) :pe))
          ((is "# FASL") (values "compiled Lisp (SBCL)" :fasl))
          ((is "ID3") (id3-words o))
          ((is "OggS")
           (values (cond ((octets-find o "OpusHead" :end 64) "Opus audio")
                         ((octets-find o "vorbis" :end 64) "Ogg Vorbis audio")
                         ((octets-find o "theora" :end 64) "Ogg Theora video")
                         (t "Ogg data"))
                   :ogg))
          ((is "fLaC") (values "FLAC audio" :flac))
          ((is "MThd") (values "MIDI music" :midi))
          ((is "regf") (values "Windows registry hive" :registry))
          ((is "!BDN") (values (case (octet-at o 10)
                                 ((14 15) "Outlook mailbox (ANSI, before 2003)")
                                 (23 "Outlook mailbox (Unicode)")
                                 (36 "Outlook mailbox (Unicode, 4 KB pages)") (t "Outlook mailbox"))
                               :pst))
          ((is "MDMP") (values "Windows memory dump" :minidump))
          ((or (is "OTTO") (is "true") (is "ttcf") (is "wOFF") (is "wOF2")) (values "font" :font)))))))

(defun octets-kind (octets)
  "What the file whose first octets are OCTETS is, told by them alone: two
values, a description in words (\"PNG image, 640 × 480, 8-bit RGBA\") and a
keyword (:PNG); NIL for a file of plain text or of a kind not told. The more
octets, up to 64 KB, the more kinds are told (a disc image's mark is 32 KB in).
A mark made of letters and digits alone (MZ, ID3, GIF89a, 070701, ustar and
the like) tells its kind only when the octets hold a null (BINARY-HEAD-P), so
that a text with those letters there stays text (TEXT-KIND-P). The words may
quote the file (what runs a script, the name a gzip file had), no character
of it hidden (TUATARA.RUNTIME:ESCAPE-CONTROLS)."
  (multiple-value-bind (words kind) (%octets-kind octets)
    (values (and words (tuatara.runtime:escape-controls words)) kind)))

(defun %octets-kind (octets)
  "OCTETS-KIND's two values for OCTETS, the words as the file has them."
  (let ((o octets) (pdf-at nil) (words nil) (kind nil))
    (flet ((is (prefix &optional (at 0)) (octets-at-p o prefix at)))
      (cond
        ;; images
        ((is '(#x89 80 78 71 13 10 26 10)) (values (png-words o) :png))
        ((is '(#xFF #xD8 #xFF)) (values (jpeg-words o) :jpeg))
        ((is *jp2-signature*) (jp2-words o))
        ((is '(#xFF #x4F #xFF #x51))
         (values (joined-words "JPEG 2000 codestream" (multiple-value-call #'size-words (j2k-size o))) :j2k))
        ((or (is *jxl-signature*) (and (is '(#xFF #x0A)) (jxl-header o))) (values (jxl-words o) :jxl))
        ((and (is "BM") (member (octets-integer o 14 4) '(12 40 52 56 64 108 124)))
         (values (joined-words "BMP image" (multiple-value-call #'size-words (bmp-size o))) :bmp))
        ((tiff-octets-p o)
         (let* ((entries (tiff-kind-entries o))
                (camera (tiff-raw-words o entries)))
           (if camera
               (values (format nil "Camera raw, ~a" camera) :raw)
               (values (joined-words "TIFF image" (multiple-value-call #'size-words (tiff-size o entries))) :tiff))))
        ((or (is '(73 73 43 0 8 0 0 0)) (is '(77 77 0 43 0 8 0 0)))
         (values "BigTIFF image" :bigtiff))
        ((and (is '(0 0 1 0)) (octets-integer o 4 2) (< 0 (octets-integer o 4 2) 256))
         (values (format nil "Windows icon, ~d image~:p" (octets-integer o 4 2)) :ico))
        ;; documents
        ((is "%PDF-") (values (pdf-words o 0) :pdf))
        ((is *compound-file-signature*)
         (values "Microsoft compound file (an Office document of before 2007, a mail, an installer)" :ole))
        ((or (is '(80 75 3 4)) (is '(80 75 5 6)) (is '(80 75 7 8)))
         (zip-words o))
        ;; compressed data and archives
        ((is '(#x1F #x8B))
         (values (joined-words "gzip compressed data"
                        (let* ((flags (or (octet-at o 3) 0))
                               ;; the name comes after the extra field, when there is one
                               (start (if (logtest flags 4)
                                          (let ((extra (octets-integer o 10 2))) (and extra (+ 12 extra)))
                                          10))
                               (end (and (logtest flags 8) start (> (length o) start) (position 0 o :start start)))
                               ;; the name to its first line end, and no longer than gzip makes one
                               (name (and end (octets-ascii o start (min end (+ start 255)))))
                               (name (and name (subseq name 0 (position-if (lambda (c) (member c '(#\Return #\Newline)))
                                                                           name)))))
                          (and name (format nil "was ~a" name))))
                 :gzip))
        ((is '(#xFD 55 122 88 90 0)) (values "xz compressed data" :xz))
        ((is '(#x28 #xB5 #x2F #xFD)) (values "Zstandard compressed data" :zstd))
        ((is '(4 34 77 24)) (values "LZ4 compressed data" :lz4))
        ((is '(55 122 #xBC #xAF 39 28)) (values "7-Zip archive" :7z))
        ((is '(82 97 114 33 26 7)) (values (if (eql (octet-at o 6) 1) "RAR archive, version 5" "RAR archive") :rar))
        ((is #.(format nil "!<arch>~%")) (values (if (is "debian-binary" 8) "Debian package" "ar archive") :ar))
        ((is '(#xED #xAB #xEE #xDB)) (values "RPM package" :rpm))
        ((is '(81 70 73 #xFB)) (values "QEMU disk image (qcow)" :qcow))
        ;; programs
        ((is '(#x7F 69 76 70)) (values (elf-words o) :elf))
        ((or (is '(#xFE #xED #xFA #xCE)) (is '(#xFE #xED #xFA #xCF))
             (is '(#xCE #xFA #xED #xFE)) (is '(#xCF #xFA #xED #xFE)))
         (values "Mach-O program (macOS)" :mach-o))
        ((is '(#xCA #xFE #xBA #xBE))
         (let ((major (octets-integer o 6 2 :big-endian t)))
           (if (and major (<= 45 major 99))
               (values (format nil "Java class, version ~d" major) :java-class)
               (values "Mach-O universal program (macOS)" :mach-o))))
        ((is '(0 97 115 109)) (values "WebAssembly module" :wasm))
        ;; sound and video
        ((is '(#x1A #x45 #xDF #xA3))
         (let ((type (ebml-doc-type o)))
           (values (if (equal type "webm") "WebM video" "Matroska video") :matroska)))
        ((and (eql (octet-at o 0) #xFF) (member (octet-at o 1) '(#xFB #xF3 #xF2 #xFA)))
         (values "MP3 audio" :mp3))
        ((or (is '(0 0 1 #xBA)) (is '(0 0 1 #xB3))) (values "MPEG video" :mpeg))
        ;; data kept by programs and systems
        ((is '(83 81 76 105 116 101 32 102 111 114 109 97 116 32 51 0)) (values "SQLite database" :sqlite))
        ((or (is '(#xD4 #xC3 #xB2 #xA1)) (is '(#xA1 #xB2 #xC3 #xD4))) (values "network capture (pcap)" :pcap))
        ((is '(10 13 13 10)) (values "network capture (pcapng)" :pcapng))
        ((is '(76 0 0 0 1 20 2 0)) (values "Windows shortcut" :lnk))
        ((is '(69 108 102 70 105 108 101 0)) (values "Windows event log" :evtx))
        ((multiple-value-setq (words kind) (letter-mark-kind o)) (values words kind))
        ((is '(0 1 0 0 0)) (values "font" :font))
        ((openpgp-encrypted-p o) (values (if (is "-----")
                                             "OpenPGP encrypted message, armoured"
                                             "OpenPGP encrypted message") :openpgp))
        ;; a PDF with other octets before its header, and binary data after it
        ((and (setf pdf-at (pdf-header-at o)) (binary-head-p o)) (values (pdf-words o pdf-at) :pdf))
        ;; text in another encoding, then kinds of text
        ((is '(#xFF #xFE)) (values "UTF-16 text, little-endian" :utf-16))
        ((is '(#xFE #xFF)) (values "UTF-16 text, big-endian" :utf-16))
        (t (multiple-value-bind (words kind) (text-words o)
             (if words
                 (values words kind)
                 (and (is '(#xEF #xBB #xBF)) (values "UTF-8 text, with a byte order mark" :utf-8)))))))))

(defparameter *picture-size-functions*
  '((:png . png-size) (:jpeg . jpeg-size) (:gif . gif-size) (:webp . webp-size) (:bmp . bmp-size)
    (:tiff . tiff-size) (:heif . ispe-size) (:avif . ispe-size) (:psd . psd-size)
    (:jp2 . jp2-size) (:j2k . j2k-size) (:jxl . jxl-size))
  "For each kind of picture OCTETS-KIND gives the size of, the function of its
first octets giving its width and height.")

(defun %picture-size-and-kind (octets)
  "The width and height of the picture whose file's first octets are OCTETS
and its kind, as three values (OCTETS-PICTURE-SIZE, OCTETS-KIND's keyword);
NIL when they give no size."
  (let* ((kind (nth-value 1 (octets-kind octets)))
         (function (cdr (assoc kind *picture-size-functions*))))
    (multiple-value-bind (width height) (and function (funcall function octets))
      (if (and width height) (values width height kind) (values nil nil nil)))))

(defun octets-picture-size (octets)
  "The width and height of the picture whose file's first octets are OCTETS,
as two values, as OCTETS-KIND's words give them (640 × 480); NIL when they
give none: no picture, a camera's raw, or its size not among OCTETS."
  (multiple-value-bind (width height) (%picture-size-and-kind octets)
    (values width height)))

(defun file-picture-size (path)
  "The width and height in pixels of the picture at PATH as its file's first
octets give them (OCTETS-PICTURE-SIZE), and its kind (OCTETS-KIND's keyword),
as three values; NIL when it is no picture, cannot be read, or gives no size."
  (let ((head (file-head path)))
    (when head
      (%picture-size-and-kind head))))

(defun name-kinds (name)
  "The kinds of file (OCTETS-KIND's keywords) whose names usually end as
NAME, a file's name, does (*KIND-EXTENSIONS*): (:png) for diagram.png, none
for a name with no extension."
  (let ((extension (native-file-type name)))
    (and extension
         (loop for (kind . extensions) in *kind-extensions*
               when (member extension extensions :test #'string-equal) collect kind))))

(defun kind-name-disagrees-p (kind name)
  "True when NAME, a file's name, has an extension its KIND (OCTETS-KIND's
keyword) is not known by (*KIND-EXTENSIONS*): a picture named .txt, a zip
archive named .txt or .jpg, though not one named .kra. A name with no
extension, a name starting with its only dot, and a kind without a rule never
disagree."
  (and (native-file-type name) (assoc kind *kind-extensions*) (not (member kind (name-kinds name))) t))
