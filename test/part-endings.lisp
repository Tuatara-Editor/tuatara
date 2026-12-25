;;;; test/part-endings.lisp --- How the reading of each part of a file ended, and that it is said.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun inside-of (octets kind)
  "The labels of the pictures inside OCTETS, a file of KIND, and the words on what of them was not read, or NIL."
  (multiple-value-bind (pictures failure left)
      (tuatara.io:call-with-memory-file
       "tuatara-test" (coerce octets 'tuatara.text:octets)
       (lambda (fd) (tuatara.defaults::inner-pictures fd nil kind :size (length octets))))
    (false failure)
    (values (mapcar #'tuatara.defaults::inner-picture-label pictures) left)))

(defun said-of (octets)
  "What is said of a picture or sound of OCTETS: the note's sections as one text, what its pictures inside left
unsaid otherwise (words or NIL), and the places read to their end, as a list."
  (let* ((octets (coerce octets 'tuatara.text:octets))
         (kind (nth-value 1 (tuatara.io:octets-kind (subseq octets 0 (min 65536 (length octets))))))
         (tuatara.defaults::*part-endings* (tuatara.defaults::make-part-endings))
         (sections (tuatara.defaults::octets-metadata octets kind))
         (endings tuatara.defaults::*part-endings*) (left (nth-value 1 (inside-of octets kind))))
    (values (format nil "~{~a~}~@[~a~]" sections (tuatara.defaults::part-ending-words endings))
            left
            (tuatara.defaults::part-endings-whole endings)
            (some (lambda (told) (eq (car told) :unsaid)) (tuatara.defaults::part-endings-told endings)))))

(defun jpeg-segment (marker &rest contents)
  "A JPEG's segment of MARKER holding CONTENTS (OCTETS-OF)."
  (let ((data (apply #'octets-of contents)))
    (octets-of #xFF marker (be-octets (+ 2 (length data)) 2) data)))

(defun jpeg-of (&rest segments)
  "A JPEG of SEGMENTS, each octets, then picture data."
  (octets-of #xFF #xD8 (apply #'octets-of segments) #xFF #xDA 0 2 1 2 3 #xFF #xD9))

(defun mpf-segment (pictures &key (count (length pictures)))
  "The segment holding a JPEG's index of further PICTURES, each (TYPE LENGTH OFFSET), said to list COUNT."
  (jpeg-segment #xE2 "MPF" 0 "II" 42 0 (le-octets 8 4) (le-octets 1 2) (le-octets #xB002 2) (le-octets 7 2)
                (le-octets (* 16 count) 4) (le-octets 26 4) (le-octets 0 4)
                (apply #'octets-of (loop for (type length offset) in pictures
                                         collect (octets-of (le-octets type 4) (le-octets length 4)
                                                            (le-octets offset 4) (le-octets 0 4))))))

(defun exif-segment (tags &key (thumbnail-size 40))
  "A JPEG's EXIF segment of TAGS tags, its thumbnail, of THUMBNAIL-SIZE octets, in the directory after them."
  (let* ((next (+ 8 2 (* 12 tags) 4)) (thumbnail (+ next 2 24 4)))
    (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4) (le-octets tags 2)
                  (apply #'octets-of (loop for i below tags
                                           collect (octets-of (le-octets (+ 1000 i) 2) (le-octets 3 2)
                                                              (le-octets 1 4) (le-octets 1 4))))
                  (le-octets next 4)
                  (le-octets 2 2) (le-octets #x201 2) (le-octets 4 2) (le-octets 1 4) (le-octets thumbnail 4)
                  (le-octets #x202 2) (le-octets 4 2) (le-octets 1 4) (le-octets thumbnail-size 4) (le-octets 0 4)
                  #xFF #xD8 #xFF #xC0 0 17 8 0 9 0 9 3 (make-array 28 :initial-element 0))))

(defun tiff-directory (tags &optional (next 0))
  "A TIFF's directory of TAGS, each (TAG TYPE COUNT VALUE), and the place of the NEXT."
  (octets-of (le-octets (length tags) 2)
             (apply #'octets-of (loop for (tag type count value) in tags
                                      collect (octets-of (le-octets tag 2) (le-octets type 2)
                                                         (le-octets count 4) (le-octets value 4))))
             (le-octets next 4)))

(defun tiff-of (tags &rest after)
  "A TIFF of one directory: a picture of 10 by 10 whose pixels are its first octets, and TAGS; then AFTER. What
comes after begins at octet 62 with no TAGS, 12 further for each."
  (octets-of "II" 42 0 (le-octets 8 4)
             (tiff-directory (append '((256 3 1 10) (257 3 1 10) (273 4 1 0) (279 4 1 8)) tags))
             (apply #'octets-of after)))

(defun webp-of (frames)
  "A WebP animation of FRAMES frames."
  (flet ((chunk (type &rest contents)
           (let ((data (apply #'octets-of contents))) (octets-of type (le-octets (length data) 4) data))))
    (let ((data (octets-of "WEBP" (chunk "VP8X" 2 0 0 0 3 0 0 3 0 0) (chunk "ANIM" 0 0 0 0 0 0)
                           (apply #'octets-of (loop repeat frames
                                                    collect (chunk "ANMF" (make-array 40 :initial-element 0)))))))
      (octets-of "RIFF" (le-octets (length data) 4) data))))

(defun png-of (&rest chunks)
  "A PNG of 4 by 4 with CHUNKS after its header, each octets, and its end."
  (octets-of 137 "PNG" 13 10 26 10 (png-chunk "IHDR" (octets-of (be-octets 4 4) (be-octets 4 4) 8 2 0 0 0))
             (apply #'octets-of chunks) (png-chunk "IEND" (octets-of))))

(defun animated-png (frames said)
  "A PNG animation of FRAMES frames, SAID to have so many."
  (apply #'png-of (png-chunk "acTL" (octets-of (be-octets said 4) (be-octets 0 4)))
         (loop for i below frames
               collect (png-chunk "fcTL" (octets-of (be-octets (max 0 (1- (* 2 i))) 4) (be-octets 4 4) (be-octets 4 4)
                                                    (be-octets 0 4) (be-octets 0 4) (be-octets 1 2) (be-octets 10 2)
                                                    0 0))
               collect (if (zerop i)
                           (png-chunk "IDAT" (octets-of 1 2 3))
                           (png-chunk "fdAT" (octets-of (be-octets (* 2 i) 4) 1 2 3))))))

(defun heif-of (count primary kind &rest more)
  "A HEIF of COUNT items, item 1 of KIND and the others hvc1, PRIMARY the picture itself, with MORE boxes in its
meta box."
  (octets-of (box "ftyp" "heic" 0 0 0 0 "mif1heic")
             (box "meta" 0 0 0 0 (box "pitm" 0 0 0 0 (be-octets primary 2)) (heif-places count)
                  (apply #'box "iinf" 0 0 0 0 (be-octets count 2)
                         (loop for id from 1 to count
                               collect (box "infe" 2 0 0 0 (be-octets id 2) 0 0 (if (= id 1) kind "hvc1") 0)))
                  (apply #'octets-of more))))

(defun gif-of (&rest blocks)
  "A GIF of 1 by 1 with BLOCKS before its picture, each octets, and its end."
  (octets-of "GIF89a" 1 0 1 0 0 0 0 (apply #'octets-of blocks) #x2C 0 0 0 0 1 0 1 0 0 2 2 #x4C 1 0 #x3B))

(defun gif-xmp (packet)
  "The block of a GIF holding PACKET, with the octets after it that lead a reader of blocks to its end."
  (octets-of #x21 #xFF 11 "XMP DataXMP" packet 1 (coerce (loop for i from 255 downto 0 collect i) 'vector) 0))

(defun whole-samples ()
  "Whole files, each (NAME OCTETS PART...), PARTS being what is read of it, in words."
  (list (list "JPEG" (jpeg-of (exif-segment 3) (jpeg-segment #xE1 "http://ns.adobe.com/xap/1.0/" 0 *xmp-test-packet*))
              "its segments" "the EXIF in its APP1 segment" "its XMP")
        (list "TIFF" (tiff-of '()) "its first directory")
        (list "PNG" (png-of (png-chunk "tEXt" (octets-of "Author" 0 "Ana Timaru")) (png-chunk "IDAT" (octets-of 1)))
              "its chunks")
        (list "animated PNG" (animated-png 3 3) "its chunks")
        (list "WebP" (webp-of 3) "its chunks")
        (list "HEIF" (heif-of 3 1 "hvc1"))
        (list "GIF" (gif-of (octets-of #x21 #xFE 7 "Ana was" 5 " here" 0) (gif-xmp *xmp-test-packet*))
              "its blocks" "its XMP")))

(define-test (metadata exif-thumbnail-read-alike-in-every-picture)
  ;; the thumbnail an EXIF holds is a picture's data, whatever file the EXIF is in
  (let ((note (said-of (png-of (png-chunk "eXIf" (subseq (exif-segment 3) 10)) (png-chunk "IDAT" (octets-of 1))))))
    (true (search "- Thumbnail :: 40 octets" note) "~a" note)
    (false (search "not read" note) "~a" note)))

(define-test (metadata every-part-says-how-its-reading-ended)
  ;; whole files: nothing said to be wrong, and each part known to be read to its end
  (loop for (name octets . parts) in (whole-samples)
        do (multiple-value-bind (note left whole unsaid) (said-of octets)
             (false (cl-ppcre:scan "(?i)damaged|not read|not known" note) "~a: ~a" name note)
             (false left "~a: ~a" name left)
             (false unsaid "~a" name)
             (dolist (part parts)
               (true (find part whole :test #'string=) "~a: ~a not among ~s" name part whole))))
  ;; a reader that gives no ending is told of
  (let ((tuatara.defaults::*part-endings* (tuatara.defaults::make-part-endings)))
    (tuatara.defaults::reading-part ("its index") nil)
    (true (search "how far is not known" (tuatara.defaults::part-ending-words tuatara.defaults::*part-endings*)))))

(define-test (metadata every-cut-file-said-to-be-cut)
  ;; each whole file ended at every octet past those its kind is told by: never read as if whole, never an error
  (loop for (name octets) in (whole-samples)
        for kind = (nth-value 1 (tuatara.io:octets-kind (coerce octets 'tuatara.text:octets)))
        do (loop for end from 16 below (length octets) by 3
                 for cut = (subseq octets 0 end)
                 when (eq kind (nth-value 1 (tuatara.io:octets-kind (coerce cut 'tuatara.text:octets))))
                   do (multiple-value-bind (note left whole unsaid) (said-of cut)
                        (declare (ignore whole))
                        (when (or unsaid (not (or left (cl-ppcre:scan "damaged|not read" note))))
                          (true nil "~a cut at ~d read as if whole: ~a" name end note)
                          (return))))))

(define-test (metadata pictures-inside-never-passed-over-unsaid)
  (flet ((left (words octets &optional (kind :jpeg))
           (let ((left (nth-value 1 (inside-of octets kind))))
             (true (and left (search words left)) "~s in ~s" words left)))
         (none (octets) (is eq nil (nth-value 1 (inside-of octets :jpeg)))))
    ;; a JPEG's index: a picture past the end, one that is no JPEG, more named than are there
    (left "past the end" (jpeg-of (mpf-segment '((#x030000 100 0) (#x020002 5000 90000)))))
    (left "damaged" (octets-of (jpeg-of (mpf-segment '((#x030000 100 0) (#x020002 50 100))))
                               (make-array 400 :initial-element 7)))
    (left "its MPF index" (jpeg-of (mpf-segment '((#x030000 100 0) (#x020002 5000 90000)) :count 500)))
    ;; as many segments as are read, and the picture after them: read whole; one more is not
    (let ((tuatara.io::*jpeg-segments-most* 50))
      (flet ((of (count) (apply #'jpeg-of (loop repeat count collect (jpeg-segment #xFE "a")))))
        (none (of 49))
        (left "past the most" (of 60))))
    ;; filling octets past what is read of a JPEG
    (left "all that is read" (octets-of #xFF #xD8 (jpeg-segment #xFE "a")
                                        (make-array 1100000 :initial-element #xFF)
                                        (make-array 4000 :initial-element 0)))
    ;; Photoshop's layers past the end of their data, and data that is not in the file
    (left "Photoshop" (tiff-of '((37724 7 100 74)) "Adobe Photoshop Document Data Block" 0
                               "MIB8ttaP" (le-octets 4000000000 4) "MIB8ryaL" (le-octets 40 4) (le-octets 3 2)
                               (make-array 60 :initial-element 0))
          :tiff)
    (left "Photoshop" (tiff-of '((37724 7 5000 900000))) :tiff)
    ;; a value of a directory that is cut off
    (left "past the end" (tiff-of '((305 2 40 74)) "Kea") :tiff)
    ;; frames that are not there
    (left "3" (animated-png 2 3) :png)
    (left "cut short" (let ((w (webp-of 3))) (subseq w 0 (- (length w) 60))) :webp)
    ;; a HEIF's items: no primary one, one of a kind not drawn, one cut short
    (left "number 9" (heif-of 3 9 "hvc1") :heif)
    (left "" (let ((h (heif-of 3 1 "hvc1"))) (subseq h 0 (- (length h) 10))) :heif)))

(define-test (metadata mpf-index-read-whole)
  ;; every picture a JPEG's MPF index lists, not the first 64 alone: 70, beside the picture itself
  (let* ((preview (jpeg-of (jpeg-segment #xC0 8 0 9 0 9 3 1 #x22 0 2 #x11 1 3 #x11 1)))
         (picture (flet ((naming (at) (jpeg-of (mpf-segment (loop repeat 70 collect (list #x010001 (length preview)
                                                                                          at))))))
                    ;; places count from the index's own start, 10 octets into the file
                    (naming (- (length (naming 0)) 10))))
         (labels (inside-of (octets-of picture preview) :jpeg)))
    (is = 71 (length labels))))

(define-test (metadata pictures-kept-aside-are-listed)
  ;; a thumbnail after more tags than are read, a picture kept under a TIFF's directory, and a HEIF's items with none
  ;; that is the picture itself, which is listed as missing
  (flet ((labels-of (kind octets) (values (inside-of octets kind))))
    (is equal '("the picture itself" "its EXIF thumbnail") (labels-of :jpeg (jpeg-of (exif-segment 2100))))
    (true (find "a picture kept under another" (labels-of :tiff (tiff-of '((330 4 1 74))
                                                                          (tiff-directory '((254 4 1 1) (256 3 1 4)
                                                                                            (257 3 1 4) (273 4 1 0)
                                                                                            (279 4 1 8)))))
                :test (lambda (words label) (search words label))))
    (is = 4 (length (labels-of :heif (heif-of 3 9 "hvc1"))))))

(define-test (metadata damaged-xmp-said-and-read)
  (flet ((sections (&rest parts) (format nil "~{~a~}" (apply #'xmp-test-sections parts)))
         (utf (format) (sb-ext:string-to-octets *xmp-test-packet* :external-format format)))
    ;; its creator's tag written over: what is left is given, and that it is damaged
    (let* ((packet (copy-seq *xmp-test-packet*)) (at (search "<dc:creator>" packet)))
      (fill packet #\Nul :start at :end (+ at 40))
      (note-has (sections packet) "xmp:CreatorTool :: Kea Hamilton 3")
      (note-has (sections packet) "Damaged"))
    ;; one with no end, then a whole one: each on its own
    (let ((said (sections (subseq *xmp-test-packet* 0 (search "<xmpMM:History>" *xmp-test-packet*))
                          *xmp-test-packet*)))
      (note-has said "Damaged")
      (note-has said "xmpMM:History")
      (false (search "x:xmpmeta" said)))
    ;; as the standard also allows it to be written, and as older and other programs do
    (dolist (format '(:utf-16le :utf-16be :utf-32le :utf-32be))
      (note-has (sections (utf format)) "dc:creator :: Ana Timaru"))
    (loop for (from . to) in '(("x:xmpmeta" . "x:xapmeta") ("</?x:xmpmeta[^>]*>" . "") ("x:xmpmeta" . "y:xmpmeta"))
          do (note-has (sections (cl-ppcre:regex-replace-all from *xmp-test-packet* to)) "dc:creator :: Ana Timaru"))
    ;; its start gone
    (note-has (sections (subseq *xmp-test-packet* (+ 20 (search "<x:xmpmeta" *xmp-test-packet*)))) "Damaged")))

(define-test (metadata xmp-over-the-edge-read-on)
  ;; a packet over the end of what is read of a large file is whole, and read so
  (with-test-directory (dir)
    (let ((tuatara.defaults::*metadata-largest-read* 4000))
      (let ((note (metadata-of (write-test-octets-file
                                (merge-pathnames "large.gif" dir)
                                (octets-of "GIF89a" 0 0 (make-array 1500 :initial-element 1) *xmp-test-packet*
                                           (make-array 9000 :initial-element 1))))))
        (note-has note "dc:creator :: Ana Timaru")
        (false (search "its XMP" note) "~a" note)))))
