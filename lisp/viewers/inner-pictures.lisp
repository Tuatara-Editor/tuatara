;;;; lisp/viewers/inner-pictures.lisp --- The pictures a picture file keeps besides the one shown.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A picture file may keep more pictures than the one a viewer shows: a
;;;; TIFF's further pages (a scanner's other sheets, GIMP's layers, a smaller
;;;; copy, a mask) and the layers Photoshop keeps in it; a JPEG's thumbnails
;;;; (EXIF's, Photoshop's) and the pictures its MPF index lists (larger
;;;; previews, a phone's gain and depth maps); an animated PNG's or WebP's
;;;; frames; a HEIF's items (thumbnails, depth and gain maps, tiles). Their
;;;; structure is read here, by Tuatara alone, as the metadata is: small
;;;; reads, every offset checked against the file, every structure held to a
;;;; count. Their pixels are drawn in the sandbox (decode.lisp). M-x
;;;; show-file-metadata lists them in a section "Pictures inside", each
;;;; compared with the picture shown; in an image's view n and p step through
;;;; them. It lists the editing data a PDF keeps (Illustrator's own file,
;;;; Photoshop's and others' private data) as well.

(in-package #:tuatara.defaults)

(defparameter *inner-pictures-most* 256
  "The most pictures read of one file's structure: past them the rest are left
out, and how many is said (LEAVE-OUT-PICTURES).")

(defvar *inner-pictures-left-out* nil
  "While INNER-PICTURES reads a file, how many of its pictures were left out: a
list (COUNT MORE), COUNT pictures counted, MORE true when there may be others
not even counted. Where and why the reading stopped is told by its parts
\(PART-ENDED).")

(defun leave-out-pictures (count &optional more)
  "Count COUNT pictures of a file as left out, and with MORE say that there may
be others not counted, while INNER-PICTURES reads it
\(*INNER-PICTURES-LEFT-OUT*); elsewhere, nothing."
  (let ((left *inner-pictures-left-out*))
    (when left
      (incf (first left) count)
      (when more (setf (second left) t))))
  nil)

(defun pictures-left-out-words (left endings)
  "What LEFT, as *INNER-PICTURES-LEFT-OUT* holds it, says was left out, and how
the parts read ended that did not end whole (ENDINGS, a PART-ENDINGS), in words
\(12 more not listed; at least 12 more not listed; not read: its segments go on
past the most looked at); NIL when nothing was and all did."
  (destructuring-bind (count more) left
    (let ((words (part-ending-words endings)))
      (and (or more words (plusp count))
           (format nil "~{~a~^; ~}"
                   (remove nil (list (cond ((plusp count) (format nil "~:[~;at least ~]~:d more not listed" more count))
                                           ((and more (null words)) "more not listed, not counted"))
                                     words)))))))

(defparameter *inner-pictures-compared* 16
  "The most pictures inside one file that M-x show-file-metadata compares with
the picture shown: the rest are listed, not compared.")

(defparameter *inner-picture-compared-size* 256
  "The pixels across and down, at most, both pictures are drawn at to be
compared: enough to see a change, little to draw.")

(defparameter *inner-picture-difference-step* 24
  "How far, of 255, a colour of a pixel may stray between two pictures before
the pixel counts as differing: less is taken for the loss of saving or
drawing them small.")

(define-record (inner-picture (:constructor make-inner-picture (label place width height source &optional region))
                              (:copier nil))
  "One picture a file keeps: LABEL, what it is in words (page 2 of 3, a
smaller copy, its name); PLACE, where it lies in the file in words; its WIDTH
and HEIGHT in pixels (NIL when not said); SOURCE, how it is drawn, \(:FRAME
N), the file's own picture N, from 0, (:LAYER N), a Photoshop layer a TIFF
keeps, its picture N counted among its pages and layers, (:OCTETS START LENGTH
KIND), a picture of KIND kept in the file's octets from START, \(:APNG-FRAME
PARTS), a frame of an animated PNG, or its picture data, made a PNG of its own
of PARTS, where they lie (APNG-FRAME-PARTS), or NIL when it has no pixels; REGION, (X Y), where it lies on
the picture shown, for a layer."
  (label nil :documentation "What INNER-PICTURE is, in words.")
  (place nil :documentation "Where INNER-PICTURE lies in its file, in words.")
  (width nil :documentation "The width of INNER-PICTURE in pixels, or NIL.")
  (height nil :documentation "The height of INNER-PICTURE in pixels, or NIL.")
  (source nil :documentation "How INNER-PICTURE is drawn: (:FRAME N), its file's picture N from 0, (:LAYER N), a
Photoshop layer a TIFF keeps, (:OCTETS START LENGTH KIND), a picture kept in its file's octets, (:APNG-FRAME PARTS),
an animated PNG's frame made of PARTS (APNG-FRAME-PARTS), or NIL when it is not drawn.")
  (region nil :documentation "Where INNER-PICTURE lies on the picture shown, (X Y) in pixels, or NIL."))

;;; Photoshop's layers, kept in a TIFF (tag 37724)

(defparameter *photoshop-layers-read* (* 4 1024 1024)
  "The most octets of the Photoshop data a TIFF keeps read for its layers'
records: their pixels, which follow, are drawn in the sandbox, not read.")

(defparameter *photoshop-blend-modes*
  '(("norm" . "normal") ("diss" . "dissolve") ("dark" . "darken") ("mul " . "multiply") ("idiv" . "colour burn")
    ("lbrn" . "linear burn") ("dkCl" . "darker colour") ("lite" . "lighten") ("scrn" . "screen")
    ("div " . "colour dodge") ("lddg" . "linear dodge") ("lgCl" . "lighter colour") ("over" . "overlay")
    ("sLit" . "soft light") ("hLit" . "hard light") ("vLit" . "vivid light") ("lLit" . "linear light")
    ("pLit" . "pin light") ("hMix" . "hard mix") ("diff" . "difference") ("smud" . "exclusion")
    ("fsub" . "subtract") ("fdiv" . "divide") ("hue " . "hue") ("sat " . "saturation") ("colr" . "colour")
    ("lum " . "luminosity") ("pass" . "pass through"))
  "Photoshop's blend modes by the four letters a layer record names them with.")

(defun photoshop-key (octets at big)
  "The four letters at AT of the Photoshop data in OCTETS, written backwards
there unless BIG; NIL past its end."
  (when (<= (+ at 4) (length octets))
    (let ((key (tuatara.text:octets-latin-1 octets :start at :end (+ at 4))))
      (if big key (reverse key)))))

(defun photoshop-layer-block (octets big)
  "Where in the Photoshop data in OCTETS (PHOTOSHOP-LAYERS) the block of its
layers begins, or NIL when it holds none; how the walk over its blocks ended
said (PART-ENDED) when it came to none."
  (let* ((header "Adobe Photoshop Document Data Block") (length (length octets)) (at (1+ (length header))))
    (unless (tuatara.text:octets-at-p octets header)
      (return-from photoshop-layer-block (part-ended :damaged 0 "does not begin as Photoshop's data does")))
    (loop
      (let ((size (and (<= (+ at 12) length)
                       (tuatara.text:octets-integer octets (+ at 8) 4 :big-endian big))))
        (cond ((>= at length) (return (part-ended :whole)))
              ((null size) (return (part-ended :outside at "has a block that runs past the end")))
              ((not (member (photoshop-key octets at big) '("8BIM" "8B64") :test #'string=))
               (return (part-ended :damaged at "has no block where one should stand")))
              ((member (photoshop-key octets (+ at 4) big) '("Layr" "Lr16" "Lr32") :test #'string=) (return at))
              ((> (+ at 12 size) length) (return (part-ended :outside at "has a block that runs past the end")))
              ;; the last block may go without the octets that fill it up
              (t (setf at (min length (+ at 12 size (mod (- size) 4))))))))))

(defun photoshop-layers (octets big)
  "The layers of the Photoshop data in OCTETS, as a TIFF keeps it (tag 37724,
\"Adobe Photoshop Document Data Block\"), numbers read BIG-endian or not as
the TIFF's are: a list, bottom layer first, of plists with :NAME, :TOP,
:LEFT, :BOTTOM, :RIGHT (pixels on the picture), :BLEND (words), :OPACITY
\(0 to 255), :HIDDEN, :GROUP (true for a group's own record) and :AT (the
record's offset in OCTETS). A group's closing record is left out. At most
*INNER-PICTURES-MOST* layers; reading stops where a record does not fit in
OCTETS, those not read counted as left out (LEAVE-OUT-PICTURES), and how it
ended is said of the part being read (PART-ENDED)."
  (let ((length (length octets)) (layers '()))
    (labels ((int (at n) (and (<= (+ at n) length) (tuatara.text:octets-integer octets at n :big-endian big)))
             (signed (at n) (octets-signed (int at n) (* 8 n)))
             (key (at) (photoshop-key octets at big))
             (extra (at end)
               ;; the keyed blocks after a layer's name: its Unicode name and whether it opens a group
               (let ((name nil) (section nil))
                 (loop for size = (and (<= (+ at 12) end) (int (+ at 8) 4))
                       for data = (+ at 12)
                       while (and size (<= (+ data size) end) (member (key at) '("8BIM" "8B64") :test #'string=))
                       do (let ((k (key (+ at 4))))
                            (cond ((and (string= k "luni") (>= size 4))
                                   (let ((count (int data 4)))
                                     (when (and count (<= (+ data 4 (* 2 count)) (+ data size)))
                                       (setf name (utf-16-text octets :start (+ data 4) :end (+ data 4 (* 2 count))
                                                                      :big-endian big)))))
                                  ((and (member k '("lsct" "lsdk") :test #'string=) (>= size 4))
                                   (setf section (int data 4)))))
                          (setf at (+ data size (mod size 2))))
                 (values name section))))
      (let ((at (photoshop-layer-block octets big)))
        (when (and at (> (+ at 14) length))
          (part-ended :outside at "has a block of layers that runs past the end"))
        (when (and at (<= (+ at 14) length))
          (part-ended :whole)
          (let* ((all (abs (or (signed (+ at 12) 2) 0)))
                 (count (min all *inner-pictures-most*))
                 (record (+ at 14)))
            (leave-out-pictures (- all count))
            (loop for read from 0 below count
                  do (let* ((channels (int (+ record 16) 2))
                            (blend-at (and channels (+ record 18 (* 6 channels))))
                            (extra-length (and blend-at (int (+ blend-at 12) 4)))
                            (extra-at (and extra-length (+ blend-at 16)))
                            (end (and extra-at (+ extra-at extra-length))))
                       (unless (and end (<= end length) (member (key blend-at) '("8BIM" "8B64") :test #'string=))
                         (leave-out-pictures (- count read))
                         (part-ended (if (or (null end) (> end length)) :outside :damaged) record
                                     "names ~:d layers, of which ~:d were read, the record of the next being no ~
                                      whole one" all read)
                         (return))
                       (let* ((mask (int extra-at 4))
                              (ranges-at (and mask (+ extra-at 4 mask)))
                              (ranges (and ranges-at (int ranges-at 4)))
                              (name-at (and ranges (+ ranges-at 4 ranges)))
                              (name-length (and name-at (< name-at end) (aref octets name-at)))
                              (name (and name-length (<= (+ name-at 1 name-length) end)
                                         (octets-text octets (1+ name-at) (+ name-at 1 name-length)))))
                         (multiple-value-bind (unicode section)
                             (if name-length
                                 (extra (+ name-at (* 4 (ceiling (1+ name-length) 4))) end)
                                 (values nil nil))
                           (unless (eql section 3)
                             (push (list :name (let ((text (or unicode name "")))
                                                 (escape-controls (subseq text 0 (min 200 (length text)))))
                                         :top (signed record 4) :left (signed (+ record 4) 4)
                                         :bottom (signed (+ record 8) 4) :right (signed (+ record 12) 4)
                                         :blend (let ((k (key (+ blend-at 4))))
                                                  ;; ImageMagick writes it forwards in a little-endian TIFF
                                                  (or (cdr (assoc k *photoshop-blend-modes* :test #'string=))
                                                      (cdr (assoc (reverse k) *photoshop-blend-modes*
                                                                  :test #'string=))
                                                      (escape-controls k)))
                                         :opacity (aref octets (+ blend-at 8))
                                         :hidden (logtest 2 (aref octets (+ blend-at 10)))
                                         :group (member section '(1 2))
                                         :at record)
                                   layers))))
                       (setf record end)))))))
    (nreverse layers)))

(defun photoshop-layer-pictures (layers base frame)
  "INNER-PICTURE records of LAYERS (PHOTOSHOP-LAYERS), the first that has
pixels its file's picture FRAME (:LAYER), as two values: the records and the
frame after the last; BASE, the octet of the file the layers' offsets count
from. Each says where it lies on the picture, how it is blended, whether it is
hidden, and the layers under it that it covers. A layer of no pixels (a
group's record, one left empty) is listed, not drawn."
  (let ((pictures '()) (below '()))
    (dolist (layer layers)
      (destructuring-bind (&key name top left bottom right blend opacity hidden group at) layer
        (let* ((width (and left right (max 0 (- right left))))
               (height (and top bottom (max 0 (- bottom top))))
               (empty (or (null width) (null height) (zerop width) (zerop height)))
               (under (loop for (other-name o-top o-left o-bottom o-right) in below
                            when (and (not empty) (< left o-right) (< o-left right) (< top o-bottom) (< o-top bottom))
                              collect other-name)))
          (push (make-inner-picture
                 (format nil "~:[Photoshop layer~;Photoshop group~]~@[ \"~a\"~]" group (and (plusp (length name)) name))
                 (format nil "~{~a~^; ~}"
                         (remove nil (list (and (not empty) (format nil "at ~d, ~d on the picture" left top))
                                           (format nil "~a, ~d% opaque" blend (round (* 100 opacity) 255))
                                           (and hidden "hidden")
                                           (and under (format nil "over ~{\"~a\"~^, ~}"
                                                              (subseq under 0 (min 5 (length under)))))
                                           (format nil "its record at octet ~:d" (+ base at)))))
                 (and (not empty) width) (and (not empty) height)
                 (and (not empty) (list :layer (prog1 frame (incf frame))))
                 (and (not empty) (list left top)))
                pictures)
          (unless (or empty hidden)
            (push (list (if (plusp (length name)) name "unnamed") top left bottom right) below)))))
    (values (nreverse pictures) frame)))

;;; TIFF: a chain of directories, one a picture

(defparameter *tiff-directories-counted* 4096
  "How many directories of a TIFF past *INNER-PICTURES-MOST* are read only to
be counted as left out: past them, more are only said to be there.")

(defparameter *tiff-directories-read* (* 16 1024 1024)
  "The most octets of the directories of one TIFF read, all together: each is
read whole, one of 65,535 entries taking 786 KB, and those past the most are
said not to be.")

(defun tiff-directory-label (entries name page index big)
  "What the TIFF directory of ENTRIES (its tags as TIFF-ENTRIES gives them) is,
in words: a smaller copy, a transparency mask, or a page, its INDEX from 0
said when PAGE, the octets of its page tag (big-endian when BIG), gives no
number; with its name from NAME, the octets of its name tag, when it has one."
  (let* ((name (and name (escape-controls (string-trim '(#\Nul #\Space)
                                                       (octets-text name 0 (min (length name) 200))))))
         (subfile (let ((e (assoc 254 entries))) (if e (fourth e) 0)))
         (old (fourth (assoc 255 entries)))
         (what (flet ((int (at) (tuatara.text:octets-integer page at 2 :big-endian big)))
                 (cond ((or (logtest subfile 1) (eql old 2)) "a smaller copy")
                       ((logtest subfile 4) "a transparency mask")
                       ((and page (= (length page) 4) (plusp (int 2)))
                        (format nil "page ~d of ~d" (1+ (int 0)) (int 2)))
                       (t (format nil "page ~d" (1+ index)))))))
    (if (plusp (length name)) (format nil "~a \"~a\"" what name) what)))

(defun tiff-directory-octets (fd at size big budget)
  "The octets of the directory at octet AT of the TIFF open as file descriptor
\(FD), of SIZE octets, its numbers BIG-endian or not: its count, all its entries
and where the next is. NIL when it cannot be read, or takes more than BUDGET,
what is left of *TIFF-DIRECTORIES-READ*, which is said (PART-ENDED)."
  (let* ((count-octets (and (< 7 at size) (tuatara.io:read-fd-exactly fd 2 at)))
         (count (if count-octets (tuatara.text:octets-integer count-octets 0 2 :big-endian big) 0))
         (length (+ 6 (* 12 count))))
    (cond ((null count-octets) (part-ended :outside at "lead past the end, to where there is none"))
          ((zerop count) (part-ended :damaged at "lead to one with nothing in it"))
          ((> (+ at length) size) (part-ended :outside at "lead to one of ~:d entries that runs past the end" count))
          ((> length budget)
           (part-ended :limit at "are read as far as this one, more than ~a in all"
                       (octets-words *tiff-directories-read*)))
          (t (or (tuatara.io:read-fd-exactly fd length at)
                 (part-ended :outside at "lead to one that cannot be read"))))))

(defun tiff-value-octets (fd size octets big entry)
  "The octets of the value of ENTRY, one TIFF-ENTRIES gives of the directory
OCTETS of the TIFF open as file descriptor (FD), of SIZE octets, BIG-endian or
not: in the entry, or where it points, at most 4 KB. NIL when it cannot be read;
one that runs past the end is said (PART-ENDED)."
  (destructuring-bind (tag type count value where) entry
    (declare (ignore value))
    (let* ((unit (exif-type-size type))
           (total (and unit (* unit count))))
      (cond ((null total) (part-ended :damaged nil "name ~a of a type there is none of, ~d" (exif-tag-name :image tag)
                                      type))
            ((<= total 4) (subseq octets where (+ where total)))
            (t (let ((at (tuatara.text:octets-integer octets where 4 :big-endian big)))
                 (if (and (< 7 at) (<= (+ at total) size))
                     (tuatara.io:read-fd-exactly fd (min total 4096) at)
                     (part-ended :outside at "name a value past the end, ~a's, of ~:d octets"
                                 (exif-tag-name :image tag) total))))))))

(defun tiff-value-numbers (fd size octets big entry)
  "The whole numbers of the value of ENTRY (TIFF-VALUE-OCTETS), its first 4 KB, as a list."
  (let ((value (and entry (tiff-value-octets fd size octets big entry)))
        (unit (case (second entry) (3 2) ((4 13) 4))))
    (and value unit (loop for at from 0 to (- (length value) unit) by unit
                          collect (tuatara.text:octets-integer value at unit :big-endian big)))))

(defun tiff-number-reader (fd size octets big entry)
  "A function of an index giving that number of the value of ENTRY, a list of
whole numbers in the directory OCTETS of the TIFF open as file descriptor (FD),
of SIZE octets, BIG-endian or not, and how many there are; NIL when ENTRY is NIL,
holds no such numbers or points past the end. The file is read 64 KB at a time,
as the numbers are asked for in order."
  (destructuring-bind (&optional tag type (count 0) value inline) entry
    (declare (ignore tag value))
    (let* ((unit (case type (3 2) ((4 13) 4))) (total (if unit (* unit count) 0))
           (at (cond ((<= total 4) nil) (t (tuatara.text:octets-integer octets inline 4 :big-endian big))))
           (held nil) (from 0))
      (when (and unit (plusp count) (or (null at) (<= (+ at total) size)))
        (values (lambda (index)
                  (let ((place (* unit index)))
                    (cond ((null at) (tuatara.text:octets-integer octets (+ inline place) unit :big-endian big))
                          (t (unless (and held (<= from place (+ from (length held) (- unit))))
                               (setf from place
                                     held (or (tuatara.io:read-fd-exactly fd (min 65536 (- total place)) (+ at place))
                                              (make-array unit :element-type '(unsigned-byte 8) :initial-element 0))))
                             (tuatara.text:octets-integer held (- place from) unit :big-endian big)))))
                count)))))

(defun check-tiff-pixels (fd size octets big entries at)
  "Say (PART-ENDED) when the pixels of the picture of ENTRIES, the entries of the
directory OCTETS at octet AT of the TIFF open as file descriptor (FD), of SIZE
octets, BIG-endian or not, are not there, or they or the value of an entry are
not all within the file. O(the pieces the pixels are in)."
  (loop for (tag type number nil inline) in entries
        for length = (* number (or (exif-type-size type) 0))
        when (and (> length 4)
                  (> (+ length (tuatara.text:octets-integer octets inline 4 :big-endian big)) size))
          do (part-ended :outside at "name a value past the end, ~a's" (exif-tag-name :image tag)))
  (flet ((entry (tag other) (or (assoc tag entries) (assoc other entries))))
    (multiple-value-bind (place count) (tiff-number-reader fd size octets big (entry 273 324))
      (multiple-value-bind (length lengths) (tiff-number-reader fd size octets big (entry 279 325))
        (cond ((and place length (report-room-p (* 8 count) :walked t))
               (when (loop for k below (min count lengths)
                           do (when (zerop (mod k 65536)) (tuatara.runtime:job-check-stop))
                           thereis (> (+ (funcall place k) (funcall length k)) size))
                 (part-ended :outside at "name pixels that run past the end")))
              ((and place length))
              (place (part-ended :limit at "name where the pixels lie and not how many octets they take"))
              ;; one kept as a JPEG in the older way names it by a tag of its own
              ((not (or (assoc 513 entries) (assoc 330 entries)))
               (part-ended :damaged at "name no place for the pixels")))))))

(defun tiff-layer-pictures (fd size octets big entries frame)
  "The Photoshop layers of the directory OCTETS of ENTRIES of the TIFF open as
file descriptor (FD), of SIZE octets, BIG-endian or not, as pictures from FRAME
on: PHOTOSHOP-LAYER-PICTURES' two values; NIL and FRAME when it keeps none."
  (destructuring-bind (&optional tag type (count 0) value where) (assoc 37724 entries)
    (declare (ignore value))
    (if (null tag)
        (values '() frame)
        (let* ((at (if (> count 4) (tuatara.text:octets-integer octets where 4 :big-endian big) 0))
               (read (min count *photoshop-layers-read*)))
          (reading-part ("the Photoshop data in it" :base at
                         :read-of (and (< read count) (format nil "its first ~a" (octets-words read))))
            (let ((data (and (member type '(1 7)) (> count 4) (<= (+ at count) size)
                             (tuatara.io:read-fd-exactly fd read at))))
              (cond (data (photoshop-layer-pictures (photoshop-layers data big) at frame))
                    ((zerop count) (part-ended :whole) (values '() frame))
                    (t (part-ended (if (> (+ at count) size) :outside :damaged) 0
                                   "is not where the directory says it is, or not all there")
                       (values '() frame)))))))))

(defun tiff-picture (fd size octets big entries index at source)
  "The INNER-PICTURE of the directory OCTETS of ENTRIES at octet AT of the TIFF
open as file descriptor (FD), of SIZE octets, BIG-endian or not: the INDEXth of
its chain from 0, or NIL for one kept under another, drawn as SOURCE says."
  (labels ((value (tag) (let ((entry (assoc tag entries))) (and entry (tiff-value-octets fd size octets big entry))))
           (int (v at n) (tuatara.text:octets-integer v at n :big-endian big))
           (fraction (tag)
             (let ((v (value tag))) (and v (= (length v) 8) (plusp (int v 4 4)) (/ (int v 0 4) (int v 4 4)))))
           (placed ()
             ;; where its pixels go on the page, when it says (GIMP's layers do), in pixels
             (let ((x (fraction 286)) (y (fraction 287)) (x-dots (fraction 282)) (y-dots (fraction 283)))
               (and x y (if (and x-dots y-dots)
                            (list (round (* x x-dots)) (round (* y y-dots)))
                            (list (round x) (round y)))))))
    (check-tiff-pixels fd size octets big entries at)
    (let ((label (tiff-directory-label entries (value 285) (value 297) (or index 0) big)))
      (make-inner-picture (if index
                              label
                              (format nil "a picture kept under another~@[ (~a)~]"
                                      (and (not (uiop:string-prefix-p "page" label)) label)))
                          (format nil "its directory at octet ~:d~@[, placed at ~{~d, ~d~}~]" at (placed))
                          (fourth (assoc 256 entries)) (fourth (assoc 257 entries)) source))))

(defun tiff-inner-pictures (fd head size)
  "The pictures of the TIFF open as file descriptor (FD), whose first octets
are HEAD, of SIZE octets: one for each directory of its chain, in order, each
followed by the Photoshop layers it keeps and by the pictures kept under it
\(tag 330), at most *INNER-PICTURES-MOST* pictures in all, each directory read
whole where it stands and visited once, *TIFF-DIRECTORIES-READ* octets of them
at most; the directories past them counted as left out, up to
*TIFF-DIRECTORIES-COUNTED* more, their layers not read. A directory that cannot
be read ends the chain, which is said. Frames are counted as ImageMagick draws
them: a directory's layers of pixels right after it."
  (let ((big (= (aref head 0) 77)) (seen (make-hash-table)) (pictures '()) (count 0) (frame 0) (visited 0)
        (budget *tiff-directories-read*))
    (labels ((entries-at (at)
               ;; the octets, the entries and the next place of the directory at AT, or NIL
               (tuatara.runtime:job-check-stop)
               (setf (gethash at seen) t)
               (incf visited)
               (let ((octets (tiff-directory-octets fd at size big budget)))
                 (when octets
                   (decf budget (length octets))
                   (multiple-value-bind (entries reader next) (tuatara.io:tiff-entries octets :ifd 0 :little (not big))
                     (declare (ignore reader))
                     (values octets entries next)))))
             (room-p () (< count *inner-pictures-most*))
             (keep (picture) (push picture pictures) (incf count))
             (under (octets entries)
               ;; the pictures kept under the directory of ENTRIES, and under those
               (dolist (at (tiff-value-numbers fd size octets big (assoc 330 entries)))
                 (cond ((gethash at seen))
                       ((>= visited (+ *inner-pictures-most* *tiff-directories-counted*)) (leave-out-pictures 0 t))
                       (t (multiple-value-bind (octets entries) (entries-at at)
                            (cond ((null octets))
                                  ((room-p)
                                   (keep (tiff-picture fd size octets big entries nil at nil))
                                   (under octets entries))
                                  (t (leave-out-pictures 1)))))))))
      (loop with at = (tuatara.text:octets-integer head 4 4 :big-endian big)
            for index from 0
            do (cond ((null at) (part-ended :outside nil "are cut short") (return))
                     ((zerop at)
                      (if (zerop index) (part-ended :damaged nil "are named nowhere") (part-ended :whole))
                      (return))
                     ((gethash at seen) (part-ended :damaged at "lead back to one that was read") (return))
                     ;; past the most, the directories are counted a while longer, then only said to be there
                     ((>= visited (+ *inner-pictures-most* *tiff-directories-counted*))
                      (leave-out-pictures 0 t)
                      (part-ended :limit at "past the first ~:d are not read" visited)
                      (return)))
               (multiple-value-bind (octets entries next) (entries-at at)
                 (unless octets (leave-out-pictures 0 t) (return))
                 (cond ((not (room-p)) (leave-out-pictures 1 (and (assoc 37724 entries) t)))
                       (t (keep (tiff-picture fd size octets big entries index at
                                              (progn (incf frame) (list :frame index))))
                          (if (room-p)
                              (multiple-value-bind (layers next) (tiff-layer-pictures fd size octets big entries frame)
                                (setf frame next)
                                (dolist (layer layers)
                                  (if (room-p) (keep layer) (leave-out-pictures 1))))
                              (leave-out-pictures 0 (and (assoc 37724 entries) t)))
                          (under octets entries)))
                 (setf at next))))
    (nreverse pictures)))

;;; JPEG: thumbnails and the MPF index

(defparameter *jpeg-segments-read* (* 1024 1024)
  "The most octets at the start of a JPEG read for the segments before its
picture, where its thumbnails and its MPF index are kept.")

(defparameter *inner-picture-largest* (* 64 1024 1024)
  "The most octets one picture kept inside a JPEG or a HEIF, read whole to
draw it, may take to be drawn (INNER-OCTETS-SOURCE): one claiming more is
listed but not drawn.")

(defun inner-octets-source (at length size kind)
  "How a picture of KIND (:JPEG) kept whole from octet AT, LENGTH octets, of
a file of SIZE octets is drawn, as INNER-PICTURE's SOURCE: read there and
drawn on its own, when it lies within the file and takes no more than
*INNER-PICTURE-LARGEST*; else NIL, not drawn."
  (and at length (< 1 length *inner-picture-largest*) (<= 0 at) (<= (+ at length) size)
       (list :octets at length kind)))

(defparameter *mpf-types*
  '((#x010001 . "a larger preview (VGA)") (#x010002 . "a larger preview (full HD)")
    (#x020001 . "a frame of a panorama") (#x020002 . "a view for 3-D (disparity)")
    (#x020003 . "a view from another angle") (#x030000 . "a picture of its own")
    (#x000000 . "a picture of no stated kind (phones keep gain and depth maps so)"))
  "What a picture of a JPEG's MPF index is, by its type, as the Multi-Picture
Format standard (CIPA DC-007) names them.")

(defun mpf-entries (index)
  "The pictures INDEX, the octets of a JPEG's MPF index after its name, lists
beside the picture itself: each (NUMBER TYPE OFFSET LENGTH), its number from 1,
its MPF type and where it is, counted from the start of INDEX. As many as the
index says and its segment, of 64 KB at most, holds; that they are fewer is said
\(PART-ENDED), and that there is no index."
  (let* ((big (tuatara.text:octets-at-p index "MM"))
         (entries (and (or big (tuatara.text:octets-at-p index "II"))
                       (tuatara.io:tiff-entries index :little (not big))))
         (entry (assoc #xB002 entries)) (found '()) (here 0))
    (flet ((int (at) (tuatara.text:octets-integer index at 4 :big-endian big)))
      (let ((at (and entry (> (third entry) 4) (int (fifth entry))))
            (named (max (floor (or (third entry) 0) 16) (or (fourth (assoc #xB001 entries)) 0))))
        (cond ((and (null entry) (find-if (lambda (e) (<= #xB101 (first e) #xB20D)) entries))
               ;; a picture taken out of such a file keeps the notes on itself, with no list
               (part-ended :whole))
              ((null at) (part-ended :damaged 0 "is no list of pictures"))
              (t (loop for number from 1 to (floor (third entry) 16)
                       for e from at by 16
                       for attribute = (int e)
                       for length = (int (+ e 4))
                       for offset = (int (+ e 8))
                       while (and attribute length offset)
                       do (incf here)
                          ;; the first, at 0, is the picture itself
                          (cond ((plusp offset) (push (list number (logand attribute #xFFFFFF) offset length) found))
                                ((and (> number 1) (plusp length))
                                 (part-ended :damaged e "names no place for its picture ~d" number))))
                 (if (< here named)
                     (part-ended :outside at "names ~:d pictures, of which ~:d are there" named here)
                     (part-ended :whole))))))
    (nreverse found)))

(defparameter *photoshop-resources-most* 10000
  "The most of Photoshop's image resources of one picture that are gone through.")

(defun photoshop-resources (octets segments)
  "The image resources Photoshop keeps in SEGMENTS, the places (START . END) of
them in OCTETS (in a JPEG, what follows \"Photoshop 3.0\" in each of its APP13
segments): a list, each (ID AT DATA SIZE), its number, where its header begins,
and where its data begins and how long that is, as places in a second value, a
vector of octets: OCTETS, or the segments joined when there are several, as a
resource may go on from one to the next. The third value is a function of a start
and an end in that vector, giving where in OCTETS what is between them stands, as
FILE-STRETCHES does. *PHOTOSHOP-RESOURCES-MOST* are read. How the list ended is
said (PART-ENDED)."
  (let* ((several (rest segments))
         (all (cond ((not several) octets)
                    ((report-room-p (loop for (start . end) in segments sum (- end start)))
                     (apply #'concatenate 'tuatara.text:octets
                            (loop for (start . end) in segments collect (subseq octets start end))))
                    (t (return-from photoshop-resources
                         (values '() octets (lambda (start end) (list (cons start end))))))))
         ;; where in ALL each segment begins, and where in OCTETS
         (pieces (coerce (loop with at = 0 for (start . end) in segments
                               collect (cons (if several at start) start) do (incf at (- end start)))
                         'simple-vector))
         (at (if several 0 (car (first segments)))) (end (if several (length all) (cdr (first segments)))) (found '()))
    (labels ((int (at n) (tuatara.text:octets-integer all at n :big-endian t))
             (piece (at)
               ;; the number of the segment that AT lies in
               (loop with low = 0 and high = (length pieces)
                     while (< 1 (- high low))
                     do (let ((middle (floor (+ low high) 2)))
                          (if (<= (car (svref pieces middle)) at) (setf low middle) (setf high middle)))
                     finally (return low)))
             (stretches (start end)
               (loop for k from (piece start) below (length pieces)
                     for (from . place) = (svref pieces k)
                     for to = (if (< (1+ k) (length pieces)) (min end (car (svref pieces (1+ k)))) end)
                     while (< from end)
                     collect (cons (+ place (- start from)) (+ place (- to from)))
                     do (setf start to)))
             (place (at) (car (first (stretches at (1+ at))))))
      (loop for count from 0
            do (when (zerop (mod count 1024)) (tuatara.runtime:job-check-stop))
               (cond ((>= at end) (part-ended :whole) (return))
                     ((not (tuatara.text:octets-at-p all "8BIM" at))
                      ;; zeros may fill up the last segment
                      (if (find 0 all :start at :end end :test #'/=)
                          (part-ended (if (< (- end at) 4) :outside :damaged) (place at)
                                      "have none where one should stand")
                          (part-ended :whole))
                      (return))
                     ((= count *photoshop-resources-most*)
                      (part-ended :limit (place at) "are more than ~:d, and those after them were not read ~
                                                     (*photoshop-resources-most*)" count)
                      (return))
                     (t (let* ((id (and (<= (+ at 7) end) (int (+ at 4) 2)))
                               (size-at (and id (+ at 6 (* 2 (ceiling (1+ (aref all (+ at 6))) 2)))))
                               (size (and size-at (<= (+ size-at 4) end) (int size-at 4)))
                               (data (and size (+ size-at 4))))
                          (when (or (null size) (> (+ data size) end))
                            (part-ended :outside (place at) "have one that runs past their end~@[, number ~d~]" id)
                            (return))
                          (push (list id at data size) found)
                          (setf at (+ data size (mod size 2)))))))
      (values (nreverse found) all #'stretches))))

(defun photoshop-thumbnails (octets segments)
  "The thumbnails Photoshop keeps in SEGMENTS, places in the JPEG in OCTETS as
PHOTOSHOP-RESOURCES takes them: each (ID START LENGTH), its resource's number and
where its JPEG lies."
  (multiple-value-bind (resources all place) (photoshop-resources octets segments)
    (loop for (id at data size) in resources
          for lies = (funcall place at (+ data (max size 1)))
          when (member id '(1033 1036))
            append (cond ((or (<= size 28) (not (eql (tuatara.text:octets-integer all data 4 :big-endian t) 1)))
                          (part-ended :limit (car (first lies)) "have a thumbnail that is no JPEG, not listed"))
                         ((rest (funcall place (+ data 28) (+ data size)))
                          (part-ended :limit (car (first lies)) "have a thumbnail split over segments, not listed"))
                         (t (list (list id (car (first (funcall place (+ data 28) (+ data size)))) (- size 28))))))))

(defun jpeg-kept-picture (fd size label place at length)
  "The INNER-PICTURE LABEL, a JPEG kept at octet AT of the file open as file
descriptor (FD), of SIZE octets, LENGTH octets, found at PLACE; NIL when none is
there, which is said (PART-ENDED)."
  (let ((start (and (< 1 length) (<= 0 at) (<= (+ at length) size)
                    (tuatara.io:read-fd-exactly fd (min length 65536) at))))
    (cond ((zerop length) (part-ended :limit at "gave a place for ~a, of no octets" label))
          ((null start)
           (part-ended :outside at "gave a place for ~a, of ~:d octets, that runs past the end of the file" label
                       length))
          ((not (tuatara.text:octets-at-p start '(#xFF #xD8 #xFF)))
           (part-ended :damaged at "gave a place for ~a where no JPEG begins" label))
          (t (multiple-value-bind (width height) (tuatara.io:octets-picture-size start)
               (make-inner-picture label (format nil "~a, from octet ~:d, ~a" place at (octets-words length))
                                   width height (inner-octets-source at length size :jpeg)))))))

(defun jpeg-inner-pictures (fd head size)
  "The pictures of the JPEG open as file descriptor (FD), whose first octets
are HEAD, of SIZE octets: the picture itself, then its EXIF thumbnail,
Photoshop's thumbnail (resource 1036, or 1033) and the pictures its MPF
index lists, each found in the segments before its picture data
\(*JPEG-SEGMENTS-READ* octets at most, those past them said not to be read),
checked to lie within the file and to begin as a JPEG does, at most
*INNER-PICTURES-MOST* of them. One too large to be drawn is listed alone."
  (let* ((read (min size *jpeg-segments-read*))
         (octets (or (tuatara.io:read-fd-exactly fd read 0) (error "The file could not be read")))
         (pictures (list (multiple-value-bind (width height) (tuatara.io:octets-picture-size head)
                           (make-inner-picture "the picture itself" "from octet 0" width height (list :frame 0)))))
         (resources '()) (indexes '()))
    (labels ((kept (label place at length)
               (if (>= (length pictures) *inner-pictures-most*)
                   (leave-out-pictures 1)
                   (let ((picture (jpeg-kept-picture fd size label place at length)))
                     (when picture (push picture pictures)))))
             (exif (start end)
               (let ((fields (exif-read (subseq octets (min start end) end) 0 :named "its EXIF")))
                 (multiple-value-bind (offset length) (exif-thumbnail-place fields)
                   (when offset (kept "its EXIF thumbnail" "in its APP1 segment" (+ start offset) length)))))
             (mpf (start end)
               ;; the MP index: a TIFF structure after "MPF", its offsets from that structure's start
               (loop for (number type offset length) in (mpf-entries (subseq octets (min start end) end))
                     do (kept (or (cdr (assoc type *mpf-types*)) (format nil "a picture of MPF type 0x~6,'0x" type))
                              (format nil "listed in its MPF index (APP2), number ~d" number)
                              (+ start offset) length))))
      (reading-part ("its segments" :base 0
                                    :read-of (and (< read size) (format nil "its first ~a" (octets-words read))))
        (multiple-value-bind (found how at)
            (tuatara.io:jpeg-segments
             octets (lambda (marker start end)
                      (flet ((named (name) (tuatara.text:octets-at-p octets (format nil name #\Nul #\Nul) start))
                             (cut () (and (>= end (length octets)) (part-read-of))))
                        (cond ((and (= marker #xE1) (named "Exif~c~c"))
                               (reading-part ("its EXIF" :base (+ start 6) :read-of (cut)) (exif (+ start 6) end)))
                              ((and (= marker #xED) (named "Photoshop 3.0~c"))
                               (push (cons (min (+ start 14) end) end) resources))
                              ((and (= marker #xE2) (named "MPF~c"))
                               (push (list (+ start 4) end (cut)) indexes))))
                      nil))
          (declare (ignore found))
          (walk-ended how at "segment"))
        (when resources
          (reading-part ("Photoshop's resources")
            (loop for (id at length) in (photoshop-thumbnails octets (reverse resources))
                  do (kept "Photoshop's thumbnail" (format nil "in its APP13 segment (resource ~d)" id) at length))))
        (loop for (start end cut) in (reverse indexes)
              do (reading-part ("its MPF index" :base start :read-of cut) (mpf start end)))))
    (nreverse pictures)))

;;; Animated PNG: frames in fcTL and fdAT chunks

(defparameter *apng-largest* (* 64 1024 1024)
  "The most octets an animated PNG may have for its frames to be read: a
larger one is shown and listed as its first picture alone, and that is said.")

(defparameter *png-chunks-kept-for-frames* '("PLTE" "tRNS" "gAMA" "cHRM" "sRGB" "iCCP" "sBIT" "cICP")
  "The chunks of an animated PNG before its picture data that a frame made a
PNG of its own keeps: those that say how its pixels are read.")

(defparameter *png-chunks-most* 100000
  "The most chunks of a PNG, or of a WebP, looked at.")

(defun map-png-chunks (function octets)
  "Call FUNCTION with three arguments for each chunk of the PNG (Portable
Network Graphics) file held in OCTETS, a vector of octets (type OCTETS): the
chunk's type, a string of four letters such as \"IHDR\", the index in OCTETS
where its data begins and the index where its data ends. The chunks come in
order, to the one named IEND; at most 100,000 are visited, and one that does
not lie wholly within OCTETS ends the walk. Returns NIL when it came to IEND;
else the index of the first chunk not visited, and as a second value :LIMIT when
there are more than are visited, :SPENT when the report being made may cost no
more (REPORT-SPENT-P), or :OUTSIDE when that one runs past the end of
OCTETS, or none is there. The signature (the first eight octets) is not
checked."
  (let ((at 8))
    (loop for visited from 0
          do (when (and (zerop (mod visited 64)) (report-spent-p 64)) (return (values at :spent)))
             (when (> (+ at 12) (length octets)) (return (values at :outside)))
             (when (= visited *png-chunks-most*) (return (values at :limit)))
             (let* ((length (tuatara.text:octets-integer octets at 4 :big-endian t))
                    (data (+ at 8))
                    (end (+ data length)))
               (when (> (+ end 4) (length octets)) (return (values at :outside)))
               (let ((type (tuatara.text:octets-latin-1 octets :start (+ at 4) :end data)))
                 (funcall function type data end)
                 (when (string= type "IEND") (return nil)))
               (setf at (+ end 4))))))

(defun apng-frames (octets)
  "The frames of the animated PNG in OCTETS, in order, as plists of :WIDTH,
:HEIGHT, :X, :Y, :DELAY (seconds, a ratio), :DISPOSE and :BLEND (their
numbers), :AT (the octet of the frame's fcTL chunk), :DEFAULT (true for the
frame that is the picture data, IDAT, itself) and :DATA (a list of (START .
END) of its compressed pixels); as a second value true when the picture
data (IDAT) is no frame, a picture that programs showing the animation leave
out; and as a third where the parts are that every frame made a PNG of its
own takes (APNG-FRAME-PARTS): a plist of :HEADER, the IHDR chunk's data as
\(START . END), :KEPT, each chunk of *PNG-CHUNKS-KEPT-FOR-FRAMES* before the
picture data as (TYPE START . END), and :PICTURE, the picture data's (START
. END), in order. At most *INNER-PICTURES-MOST* frames; the data of a frame
past them, or of an fcTL chunk of the wrong size, is no frame's. The chunks
are walked once, *PNG-CHUNKS-MOST* of them. Where that stopped short is said
\(PART-ENDED), and when the frames are not as many as the animation says it has
\(acTL), which the third value gives too, as :NAMED."
  (let ((frames '()) (idat-seen nil) (idat-framed nil) (taken nil)
        (header nil) (kept '()) (picture '()) (data-seen nil) (named nil) (met 0))
    (multiple-value-bind (stopped how)
          (map-png-chunks
           (lambda (type data end)
             (flet ((int (at n) (tuatara.text:octets-integer octets at n :big-endian t)))
               (cond ((string= type "IHDR") (unless header (setf header (cons data end))))
                     ((string= type "acTL") (setf named (or (int data 4) 0)))
                     ((string= type "fcTL")
                      (incf met)
                      (setf taken (and (= (- end data) 26) (< (length frames) *inner-pictures-most*)))
                      (when (and (= (- end data) 26) (not taken)) (leave-out-pictures 1))
                      (when taken
                        (let ((denominator (int (+ data 22) 2)))
                          (push (list :width (int (+ data 4) 4) :height (int (+ data 8) 4)
                                      :x (int (+ data 12) 4) :y (int (+ data 16) 4)
                                      :delay (/ (int (+ data 20) 2) (if (zerop denominator) 100 denominator))
                                      :dispose (aref octets (+ data 24)) :blend (aref octets (+ data 25))
                                      :at (- data 8) :default (not idat-seen) :data '())
                                frames))))
                     ((string= type "IDAT")
                      (setf data-seen t)
                      (push (cons data end) picture)
                      (unless idat-seen
                        (setf idat-seen t idat-framed (and frames t)))
                      (when (and taken (getf (first frames) :default))
                        (push (cons data end) (getf (first frames) :data))))
                     ((string= type "fdAT")
                      (setf data-seen t)
                      (when (and taken (> (- end data) 4))
                        (push (cons (+ data 4) end) (getf (first frames) :data))))
                     ((and (not data-seen) (member type *png-chunks-kept-for-frames* :test #'string=))
                      (push (list* type data end) kept)))))
           octets)
      (walk-ended (or how :whole) stopped "chunk")
      (when stopped (leave-out-pictures 0 t)))
    (unless (eql named met)
      (part-ended :damaged nil "name an animation of ~:[no~;~:*~:d~] frames, and ~:d were found" named met))
    (values (mapcar (lambda (f) (setf (getf f :data) (reverse (getf f :data))) f) (nreverse frames))
            (and idat-seen (not idat-framed))
            (list :named named :header header :kept (nreverse kept) :picture (nreverse picture)))))

(defun png-chunk-octets (type data)
  "The octets of a PNG chunk of TYPE holding DATA: its length, type, data and CRC."
  (let ((out (make-array (+ 12 (length data)) :element-type '(unsigned-byte 8))))
    (tuatara.text:octets-put-integer out (length data) 4 :at 0 :big-endian t)
    (loop for c across type for i from 4 do (setf (aref out i) (char-code c)))
    (replace out data :start1 8)
    (tuatara.text:octets-put-integer out (tuatara.io:crc32 out 4 (+ 8 (length data))) 4 :at (+ 8 (length data))
                                   :big-endian t)
    out))

(defun apng-frame-parts (layout frame)
  "Where the parts are in the file that make FRAME of an animated PNG (a plist
of APNG-FRAMES, or :PICTURE for its picture data, IDAT) a PNG of its own,
LAYOUT being the third value of APNG-FRAMES: a plist of :HEADER, :KEPT and
:DATA, the frame's compressed pixels as (START . END), and :WIDTH and
:HEIGHT, the frame's size, NIL for the picture's own. NIL when it has no
pixels or the PNG no header."
  (let ((data (if (eq frame :picture) (getf layout :picture) (getf frame :data))))
    (and (getf layout :header) data
         (list :header (getf layout :header) :kept (getf layout :kept) :data data
               :width (and (listp frame) (getf frame :width)) :height (and (listp frame) (getf frame :height))))))

(defun apng-frame-png (parts read)
  "The PNG of its own that PARTS (APNG-FRAME-PARTS) make, as a program shut in
can draw it without reading animations: the PNG's header with the frame's
size, the chunks that say how its pixels are read, its compressed pixels as
picture data, and the end. READ, a function of START and END, gives the
file's octets there, or NIL; only those parts are read. NIL when one cannot
be read or the header is not of 13 octets."
  (destructuring-bind (&key header kept data width height) parts
    (flet ((part (start end) (or (funcall read start end) (return-from apng-frame-png nil))))
      (let ((head (copy-seq (part (car header) (cdr header)))))
        (when (= (length head) 13)
          (when width
            (tuatara.text:octets-put-integer head width 4 :at 0 :big-endian t)
            (tuatara.text:octets-put-integer head height 4 :at 4 :big-endian t))
          (let ((pieces (tuatara.io:make-octet-pieces)))
            (flet ((add (octets) (tuatara.io:add-octet-piece pieces octets)))
              (add (coerce #(137 80 78 71 13 10 26 10) '(simple-array (unsigned-byte 8) (*))))
              (add (png-chunk-octets "IHDR" head))
              (loop for (type start . end) in kept do (add (png-chunk-octets type (part start end))))
              (loop for (start . end) in data do (add (png-chunk-octets "IDAT" (part start end))))
              (add (png-chunk-octets "IEND" #())))
            (tuatara.io:joined-octets pieces)))))))

(defun png-animated-p (fd size)
  "True when the PNG open as file descriptor (FD), of SIZE octets, is animated:
its acTL chunk comes before its picture data, as the format puts it. Only the
headers of the chunks before that data are read, however long those chunks
are; that they were not all looked at is said (PART-ENDED)."
  (loop with at = 8
        for visited from 0
        for header = (and (<= (+ at 12) size) (tuatara.io:read-fd-exactly fd 8 at))
        do (unless header (return (walk-ended :outside at "chunk")))
           (let ((type (tuatara.text:octets-latin-1 header :start 4 :end 8)))
             (cond ((string= type "acTL") (return t))
                   ((member type '("IDAT" "IEND") :test #'string=) (return (part-ended :whole)))
                   ((= visited *png-chunks-most*)
                    (leave-out-pictures 0 t)
                    (return (walk-ended :limit at "chunk"))))
             (when (zerop (mod visited 1024)) (tuatara.runtime:job-check-stop))
             (incf at (+ 12 (tuatara.text:octets-integer header 0 4 :big-endian t))))))

(defun apng-inner-pictures (fd head size)
  "The pictures of the animated PNG open as file descriptor (FD), whose first
octets are HEAD, of SIZE octets: the picture itself, then each frame of the
animation that is not it, with where it lies on the picture, how long it is
shown and how it is laid over the frame before. Read only when it is
animated (PNG-ANIMATED-P) and no larger than *APNG-LARGEST*; of a larger one it
is said that its frames are not read."
  (when (png-animated-p fd size)
    (let ((octets (if (<= size *apng-largest*)
                      (tuatara.io:read-fd-exactly fd size 0)
                      (progn (leave-out-pictures 0 t)
                             (part-ended :limit nil "hold an animation whose frames are not read, the file being ~
                                                     larger than ~a (*apng-largest*)"
                                         (octets-words *apng-largest*))))))
      (when octets
        (multiple-value-bind (frames hidden layout) (apng-frames octets)
          (multiple-value-bind (width height) (tuatara.io:octets-picture-size head)
            (cons (make-inner-picture (if hidden
                                          "the picture itself, which programs showing the animation leave out"
                                          "the picture itself, the animation's first frame")
                                      "its picture data (IDAT)" width height
                                      (list :apng-frame (apng-frame-parts layout :picture)))
                  (loop for frame in frames
                        for n from 0
                        unless (getf frame :default)
                          collect (destructuring-bind (&key width height x y delay dispose blend at &allow-other-keys)
                                      frame
                                    (make-inner-picture
                                     (format nil "frame ~d of ~d" (1+ n)
                                             (max (length frames) (or (getf layout :named) 0)))
                                     (format nil "at ~d, ~d on the picture; shown ~,2f s; ~a; then ~a; its fcTL ~
                                                  chunk at octet ~:d"
                                             x y (float delay)
                                             (if (eql blend 1)
                                                 "laid over the frame before"
                                                 "replacing what is under it")
                                             (case dispose (1 "cleared") (2 "the frame before put back")
                                                   (t "left as it is"))
                                             at)
                                     width height (list :apng-frame (apng-frame-parts layout frame))
                                     (list x y)))))))))))

;;; WebP: an animation's frames in ANMF chunks

(defun map-webp-chunks (function read size)
  "Call FUNCTION with the type of each chunk of a WebP of SIZE octets, a string
of four letters such as \"EXIF\", where its data begins and where it ends, in
order, *PNG-CHUNKS-MOST* of them at most, READ being a function of a start and an
end giving the octets there, or NIL. How the walk ended is said of the part being
read (PART-ENDED)."
  (let* ((head (funcall read 0 12)) (named (and head (+ 8 (tuatara.text:octets-integer head 4 4)))) (at 12)
         (end (min size (or named 0))))
    (loop for chunks from 0
          do (when (and (zerop (mod chunks 64)) (report-spent-p 64)) (return))
             (when (>= at end)
               (cond ((or (null named) (> named size))
                      (part-ended :outside size "are cut short: ~:d octets are named, and ~:d are there" named size))
                     ((< (1+ named) size)
                      (part-ended :limit at "end before the file does, whose last ~:d octets are none of theirs"
                                  (- size named)))
                     (t (part-ended :whole)))
               (return))
             (when (= chunks *png-chunks-most*) (return (walk-ended :limit at "chunk")))
             (let* ((header (and (<= (+ at 8) end) (funcall read at (+ at 8))))
                    (data (+ at 8))
                    (length (and header (tuatara.text:octets-integer header 4 4))))
               (when (or (null header) (> (+ data length) end))
                 (return (walk-ended :outside at "chunk")))
               (funcall function (tuatara.text:octets-latin-1 header :end 4) data (+ data length))
               (setf at (+ data length (mod length 2)))))))

(defun webp-inner-pictures (fd head size)
  "The pictures of the animated WebP open as file descriptor (FD), whose
first octets are HEAD, of SIZE octets: the picture itself (its first
frame), then each frame after it, with where it lies on the picture, how
long it is shown and how it is laid over the frame before. Each chunk's
header is read where it stands (MAP-WEBP-CHUNKS), and *INNER-PICTURES-MOST*
frames, those past them counted as left out; NIL for a WebP that is no
animation."
  (reading-part ("its chunks")
    (let ((frames '()) (count 0) (animated nil))
      (map-webp-chunks
       (lambda (type data end)
         (cond ((and (string= type "VP8X") (< data end))
                (setf animated (logtest 2 (aref (or (tuatara.io:read-fd-exactly fd 1 data) #(0)) 0))))
               ((string/= type "ANMF"))
               ((< (- end data) 16) (part-ended :damaged data "hold a frame too short to be one"))
               ((>= count *inner-pictures-most*) (leave-out-pictures 1))
               (t (incf count)
                  (let ((frame (tuatara.io:read-fd-exactly fd 16 data)))
                    (flet ((int (from) (tuatara.text:octets-integer frame from 3)))
                      (push (list :x (* 2 (int 0)) :y (* 2 (int 3)) :width (1+ (int 6)) :height (1+ (int 9))
                                  :duration (int 12) :blend (not (logtest 2 (aref frame 15)))
                                  :dispose (logtest 1 (aref frame 15)) :at (- data 8))
                            frames))))))
       (lambda (start end) (tuatara.io:read-fd-exactly fd (- end start) start))
       size)
      (when (and animated (null frames)) (part-ended :damaged nil "are said to be an animation, and hold no frame"))
      (setf frames (nreverse frames))
      (when (rest frames)
        (multiple-value-bind (width height) (tuatara.io:octets-picture-size head)
          (cons (make-inner-picture "the picture itself, the animation's first frame"
                                    (format nil "its first frame at octet ~:d" (getf (first frames) :at))
                                    width height (list :frame 0))
                (loop for frame in (rest frames)
                      for n from 1
                      collect (destructuring-bind (&key x y width height duration blend dispose at) frame
                                (make-inner-picture
                                 (format nil "frame ~d of ~d" (1+ n) (length frames))
                                 (format nil "at ~d, ~d on the picture; shown ~,2f s; ~a; then ~a; its ANMF chunk at ~
                                              octet ~:d"
                                         x y (/ duration 1000.0)
                                         (if blend "laid over the frame before" "replacing what is under it")
                                         (if dispose "cleared" "left as it is") at)
                                 width height (list :frame n) (list x y))))))))))

;;; HEIF (HEIC, AVIF): the items of its meta box

(defparameter *heif-read* (* 4 1024 1024)
  "The most octets at the start of a HEIF read for its meta box, where its
items, their places and their roles are kept.")

(defparameter *heif-items-most* 10000
  "The most items of a HEIF read, as many as TUATARA.IO:BOX-CHILDREN gives.")

(defun leave-out-heif-items ()
  "Say that a HEIF has more items than are read (PART-ENDED)."
  (leave-out-pictures 0 t)
  (part-ended :limit nil "past the first ~:d are not read" *heif-items-most*))

(defparameter *heif-picture-kinds* '("hvc1" "av01" "jpeg" "grid" "iden" "iovl" "avc1" "j2k1" "unci" "tmap" "vvc1")
  "The kinds of HEIF item that are pictures.")

(defparameter *heif-other-kinds* '("Exif" "mime" "uri ")
  "The kinds of HEIF item that hold what the file says of itself: those neither
here nor among *HEIF-PICTURE-KINDS* are said not to be known.")

(defun heif-int (octets at size end)
  "The big-endian whole number of SIZE octets at AT in OCTETS, as a HEIF
writes one; NIL when it would run past END."
  (and (<= (+ at size) end) (octets-integer octets at size :big-endian t)))

(defun heif-read-item-info (octets start end item)
  "Reads the item info entries (infe) of the HEIF in OCTETS whose iinf box
holds the data from START below END: each item's :KIND (four letters),
:NAME and :HIDDEN, set in the entry the function ITEM gives for its id. An
entry too short for its id and kind is passed over."
  (when (< start end)
    (loop with wide = (not (zerop (aref octets start)))
          with boxes = (boxes-of octets (list "iinf" start end) (if wide 8 6))
          with named = (or (heif-int octets (+ start 4) (if wide 4 2) end) 0)
            initially (cond ((>= (length boxes) *heif-items-most*) (leave-out-heif-items))
                            ((/= named (length boxes))
                             (part-ended :damaged start "are ~:d by their list, which describes ~:d" named
                                         (length boxes))))
          for (type from to) in boxes
          if (not (and (string= type "infe") (< from to) (>= (aref octets from) 2)))
            do (part-ended :limit from "hold a description of a kind not read, ~a" type)
          else
            do (let* ((wide (>= (aref octets from) 3))
                      (id (heif-int octets (+ from 4) (if wide 4 2) to))
                      (kind-at (+ from (if wide 10 8))))
                 (if (or (null id) (> (+ kind-at 4) to))
                     (part-ended :damaged from "hold a description cut short")
                     (let ((name-end (or (position 0 octets :start (+ kind-at 4) :end to) to))
                           (entry (funcall item id)))
                       (setf (cdr entry)
                             (list* :kind (octets-text octets kind-at (+ kind-at 4))
                                    :name (escape-controls
                                           (octets-text octets (+ kind-at 4) (min name-end (+ kind-at 4 200))))
                                    :hidden (logtest 1 (heif-int octets (+ from 1) 3 to))
                                    (cdr entry)))))))))

(defun heif-read-item-locations (octets start end idat item)
  "Reads the item locations of the HEIF in OCTETS whose iloc box holds the
data from START below END: each item's :EXTENTS, :AT and :LENGTH (where its
data lies, the first extent, and the length of all) and :PLACES, every extent that
is not empty as (AT . LENGTH), set in the entry the
function ITEM gives for its id. IDAT, the idat box (TYPE START END) or NIL,
holds the data of an item kept there. At most 10,000 items and 1000
extents of each; the items after one the box cuts short are not read."
  (let* ((version (and (< start end) (aref octets start)))
         (sizes (heif-int octets (+ start 4) 2 end)))
    (if (null sizes)
        (part-ended :damaged start "have a list of places cut short")
      (let* ((offset-size (ldb (byte 4 12) sizes)) (length-size (ldb (byte 4 8) sizes))
             (base-size (ldb (byte 4 4) sizes))
             (index-size (if (>= version 1) (ldb (byte 4 0) sizes) 0))
             (id-size (if (< version 2) 2 4))
             (count (heif-int octets (+ start 6) id-size end))
             (p (+ start 6 id-size)) (kept 0))
        (when (> (or count 0) *heif-items-most*) (leave-out-heif-items))
        (dotimes (i (min (or count 0) *heif-items-most*))
          ;; a box cut short ends the items: what follows would be read from the wrong place
          (let* ((id (heif-int octets p id-size end))
                 (method (progn (incf p id-size)
                                (if (>= version 1) (prog1 (logand 15 (or (heif-int octets p 2 end) 0)) (incf p 2)) 0)))
                 (base (progn (incf p 2) (if (zerop base-size) 0 (heif-int octets p base-size end))))
                 (extents (progn (incf p base-size) (heif-int octets p 2 end)))
                 (first nil) (total 0) (all '()))
            (incf p 2)
            (unless (and id base extents)
              (part-ended :damaged start "have ~:d places by their list, of which ~:d are there" count i)
              (return))
            (dotimes (e (min extents 1000))
              (incf p index-size)
              (let ((offset (if (zerop offset-size) 0 (heif-int octets p offset-size end)))
                    (length (if (zerop length-size) 0 (heif-int octets (+ p offset-size) length-size end))))
                (unless (and offset length)
                  (return-from heif-read-item-locations
                    (part-ended :damaged start "have ~:d places by their list, of which ~:d are there" count i)))
                (when (zerop e) (setf first offset))
                (incf total length)
                (when (and (plusp length) (< (incf kept) *file-claims-most*)) (push (cons offset length) all)))
              (incf p (+ offset-size length-size)))
            ;; the extents past the first 1000 passed over, for the next item to be read where it is
            (incf p (* (max 0 (- extents 1000)) (+ index-size offset-size length-size)))
            (when first
              (let* ((entry (funcall item id))
                     ;; construction method 1: within the idat box; 2 (from other items): not followed
                     (from (case method (0 base) (1 (and idat (+ (second idat) base))))))
                (setf (getf (cdr entry) :extents) extents
                      (getf (cdr entry) :at) (and from (+ from first))
                      (getf (cdr entry) :places) (and from (loop for (at . length) in (nreverse all)
                                                                 collect (cons (+ from at) length)))
                      (getf (cdr entry) :length) (and (plusp total) total))))))))))

(defun heif-read-item-refs (octets start end item)
  "Reads the item references of the HEIF in OCTETS whose iref box holds the
data from START below END: each (TYPE . TO-IDS) pushed onto :REFS of the
entry the function ITEM gives for the id it is from."
  (when (< start end)
    (let* ((wide (plusp (aref octets start))) (size (if wide 4 2)))
      (loop for (type from to) in (boxes-of octets (list "iref" start end) 4)
            do (let* ((id (heif-int octets from size to))
                      (count (heif-int octets (+ from size) 2 to))
                      (refs (loop for k below (or count 0)
                                  for at = (+ from size 2 (* k size))
                                  while (<= (+ at size) to)
                                  collect (heif-int octets at size to))))
                 (unless (and id count (= (length refs) count))
                   (part-ended :damaged from "name ~:[no~;~:*~:d~] others as ~a, of which ~:d are there" count type
                               (length refs)))
                 (when id
                   (push (cons type refs) (getf (cdr (funcall item id)) :refs))))))))

(defun heif-read-item-properties (octets ipco ipma item)
  "Reads the properties of the items of the HEIF in OCTETS: the ipma box
IPMA, (TYPE START END), ties items to the properties of the ipco box IPCO,
and each item's :WIDTH and :HEIGHT (its ispe property) and :AUX (its auxC
property's name) are set in the entry the function ITEM gives for its id.
At most 10,000 items."
  (let ((properties (coerce (boxes-of octets ipco) 'vector))
        (start (second ipma)) (end (third ipma)))
    (when (and (plusp (length properties)) (<= (+ start 8) end))
      (let* ((version (aref octets start)) (big-index (logtest 1 (aref octets (+ start 3))))
             (id-size (if (< version 1) 2 4)) (index-size (if big-index 2 1))
             (count (heif-int octets (+ start 4) 4 end)) (p (+ start 8)))
        (when (> (or count 0) *heif-items-most*) (leave-out-heif-items))
        (dotimes (i (min (or count 0) *heif-items-most*))
          ;; a box cut short ends the items: what follows would be read from the wrong place
          (let* ((id (heif-int octets p id-size end))
                 (associations (heif-int octets (+ p id-size) 1 end)))
            (incf p (1+ id-size))
            (unless (and id associations)
              (part-ended :damaged start "have properties tied to ~:d by their list, of which ~:d are there" count i)
              (return))
            (dotimes (k associations)
              (let* ((raw (heif-int octets p index-size end))
                     (index (and raw (logand raw (if big-index #x7FFF #x7F))))
                     (property (and index (plusp index) (<= index (length properties)) (aref properties (1- index)))))
                (incf p index-size)
                (when (and (null property) (or (null index) (plusp index)))
                  (part-ended :damaged start "tie one, number ~d, to a property there is none of" id))
                (when property
                  (destructuring-bind (type from to) property
                    (let ((entry (funcall item id)))
                      (cond ((and (string= type "ispe") (<= (+ from 12) to))
                             (setf (getf (cdr entry) :width) (heif-int octets (+ from 4) 4 to)
                                   (getf (cdr entry) :height) (heif-int octets (+ from 8) 4 to)))
                            ((and (string= type "auxC") (< (+ from 4) to))
                             (setf (getf (cdr entry) :aux)
                                   (escape-controls
                                    (octets-text octets (+ from 4) (or (position 0 octets :start (+ from 4) :end to)
                                                                       to)))))))))))))))))

(defun heif-structure (octets)
  "The items of the HEIF in OCTETS, from its meta box, as two values: a list
of (ID . PLIST), one an item, PLIST of :ID, :KIND (four letters), :NAME,
:HIDDEN, :AT and :LENGTH (where its data lies in OCTETS' file, the first
extent, NIL when not said or kept otherwise), :WIDTH and :HEIGHT (its ispe
property), :AUX \(its auxC property's name), :REFS (a list of (TYPE . TO-IDS)
from its iref entries); and the primary item's id. At most *HEIF-ITEMS-MOST*
items, each structure checked to lie within its box; NIL when there is no meta
box. What was not read or is damaged is said of the part being read
\(PART-ENDED)."
  (multiple-value-bind (file how at) (tuatara.io:box-children octets 0 (length octets))
    (let ((meta (find "meta" file :key #'first :test #'equal))
          (items (make-hash-table)) (order '()) (primary nil))
      ;; with all of the file in hand, or no list of items found, how its outermost boxes end matters
      (unless (or (eq how :whole) (and meta (part-read-of)))
        (part-ended how at "stand in a box that is not whole"))
      (cond ((and (null meta) (eq how :whole)) (part-ended :damaged nil "have no list (the file has no meta box)"))
            (meta (part-ended :whole)))
      (let ((children (boxes-of octets meta 4)))
        (flet ((box (type) (find type children :key #'first :test #'string=))
               (item (id)
                 ;; past 10,000 items, what a box says of another is read into an entry not kept
                 (or (gethash id items)
                     (if (>= (hash-table-count items) *heif-items-most*)
                         (progn (leave-out-heif-items) (cons id (list :id id)))
                         (progn (push id order) (setf (gethash id items) (cons id (list :id id))))))))
          (let ((pitm (box "pitm")) (iinf (box "iinf")) (iloc (box "iloc")) (iref (box "iref")) (iprp (box "iprp")))
            (when (and pitm (< (second pitm) (third pitm)))
              (setf primary (heif-int octets (+ (second pitm) 4) (if (zerop (aref octets (second pitm))) 2 4)
                                      (third pitm))))
            (when (and meta (null iinf)) (part-ended :damaged (second meta) "have no list of what they are (iinf)"))
            (when (and meta (null iloc)) (part-ended :damaged (second meta) "have no list of their places (iloc)"))
            (when iinf (heif-read-item-info octets (second iinf) (third iinf) #'item))
            (when iloc (heif-read-item-locations octets (second iloc) (third iloc) (box "idat") #'item))
            (when iref (heif-read-item-refs octets (second iref) (third iref) #'item))
            (let* ((parts (boxes-of octets iprp))
                   (ipco (find "ipco" parts :key #'first :test #'string=))
                   (ipma (find "ipma" parts :key #'first :test #'string=)))
              (when (and ipco ipma) (heif-read-item-properties octets ipco ipma #'item))))
          (values (mapcar (lambda (id) (gethash id items)) (nreverse order)) primary))))))

(defun check-heif-items (items size)
  "Say (PART-ENDED) which of ITEMS, a HEIF's as HEIF-STRUCTURE gives them, are of
no kind or of one not known, or lie past SIZE, the octets of the file."
  (loop for (id . plist) in items
        do (destructuring-bind (&key kind at length extents &allow-other-keys) plist
             (cond ((null kind) (part-ended :damaged at "name one, number ~d, and not what it is" id))
                   ((not (or (member kind *heif-picture-kinds* :test #'string=)
                             (member kind *heif-other-kinds* :test #'string=)))
                    (part-ended :limit at "hold one, number ~d, of a kind not known here, ~a" id kind)))
             (when (and at (> (+ at (if (eql extents 1) (or length 0) 0)) size))
               (part-ended :outside at "hold one, number ~d, whose data runs past the end of the file" id)))))

(defun heif-tiles (pictures)
  "The ids of the items that are tiles of one of PICTURES, a HEIF's picture
items, put together from a grid of them: a hash table of them."
  (let ((tiles (make-hash-table)))
    (dolist (picture pictures tiles)
      (tuatara.runtime:job-check-stop)
      (when (string= (getf (cdr picture) :kind) "grid")
        (dolist (id (cdr (assoc "dimg" (getf (cdr picture) :refs) :test #'string=)))
          (setf (gethash id tiles) t))))))

(defun heif-aux-words (name)
  "What an auxiliary picture of a HEIF is, by the NAME its auxC property gives."
  (cond ((search "gainmap" name) "an HDR gain map")
        ((search "matte" name) "a portrait matte")
        ((or (search "depth" name) (search "auxid:2" name)) "a depth map")
        ((or (search "alpha" name) (search "auxid:1" name)) "its transparency (alpha)")
        (t (format nil "an auxiliary picture (~a)" name))))

(defun heif-item-picture (plist size &optional main)
  "The INNER-PICTURE of the HEIF item PLIST (HEIF-STRUCTURE) in a file of SIZE
octets; with MAIN, as the picture itself."
  (destructuring-bind (&key id kind at length hidden refs aux width height extents &allow-other-keys) plist
    (flet ((ref (type) (cdr (assoc type refs :test #'string=))))
      (let ((tiles (and (string= kind "grid") (length (ref "dimg"))))
            (place (format nil "item ~d (~a)~:[~;, hidden~]~@[, its data from octet ~:d~]~@[, ~a~]"
                           id kind hidden at (and length (octets-words length)))))
        (make-inner-picture
         (if main
             (format nil "the picture itself (its primary item)~@[, made of ~d tiles~]" tiles)
             (format nil "~a~@[ of item ~{~d~^, ~}~]"
                     (cond ((ref "thmb") "a thumbnail")
                           ((or aux (ref "auxl")) (heif-aux-words (or aux "")))
                           (tiles (format nil "a picture made of ~d tiles" tiles))
                           (t "another picture"))
                     (or (ref "thmb") (ref "auxl"))))
         place width height
         (cond (main (list :frame 0))
               ;; an item of several extents is not one stretch of the file
               ((and (string= kind "jpeg") (eql extents 1)) (inner-octets-source at length size :jpeg))))))))

(defun heif-inner-pictures (fd head size)
  "The pictures of the HEIF (HEIC, AVIF) open as file descriptor (FD), whose
first octets are HEAD, of SIZE octets: the picture itself (its primary item),
then each other item that is a picture, named by what it is to the others (a
thumbnail, a depth map, an HDR gain map, a picture made of so many tiles, the
tiles themselves not listed), with its size and where its data lies, at most
*INNER-PICTURES-MOST* in all, the others counted as left out. Only an item kept
as a JPEG is drawn; the others are listed. NIL when it keeps one picture only."
  (declare (ignore head))
  (let* ((read (min size *heif-read*)) (octets (tuatara.io:read-fd-exactly fd read 0)))
    (reading-part ("its items" :base 0
                               :read-of (and (< read size) (format nil "its first ~a" (octets-words read))))
      (multiple-value-bind (items primary) (and octets (heif-structure octets))
        (check-heif-items items size)
        (let* ((pictures (remove-if-not (lambda (i) (member (getf (cdr i) :kind) *heif-picture-kinds* :test #'equal))
                                        items))
               (main (find primary pictures :key #'car))
               (tiles (heif-tiles pictures))
               (others (remove-if (lambda (i) (or (eq i main) (gethash (car i) tiles))) pictures))
               (most (1- *inner-pictures-most*)))
          (when (and items (null main))
            (part-ended :damaged nil "name ~:[none~;~:*number ~d, which is no picture here,~] as the picture itself"
                        primary))
          (when (> (length others) most) (leave-out-pictures (- (length others) most)))
          (when (or main others)
            (cons (if main
                      (heif-item-picture (cdr main) size t)
                      (make-inner-picture "the picture itself" "its primary item, which is not found" nil nil
                                          (list :frame 0)))
                  (loop for (nil . plist) in others
                        repeat most
                        do (tuatara.runtime:job-check-stop)
                        collect (heif-item-picture plist size)))))))))

(defun inner-pictures (fd head kind &key (size (tuatara.io:fd-size fd)))
  "The pictures the file open as file descriptor (FD), whose first octets are
HEAD (its first TUATARA.IO:+BINARY-SAMPLE+ octets, read here when HEAD is
NIL), of KIND (TUATARA.IO:OCTETS-KIND's keyword) and SIZE octets, keeps, the
one a viewer shows first, as INNER-PICTURE records; NIL for a kind not read
so or a file keeping one picture only. Read by Tuatara alone, a few small
reads, nothing in the file run. A second value, words saying the pictures
inside could not be read, when reading them failed (a damaged or crafted
file): the first is NIL then. A third value, the words saying how many were
left out and where the reading stopped (PICTURES-LEFT-OUT-WORDS), or NIL: with
it a first value of NIL does not say that the file keeps one picture only."
  (let ((*inner-pictures-left-out* (list 0 nil)) (*part-endings* (make-part-endings))
        (*report-room* (or *report-room* (make-report-room))) (*file-account* nil))
    (multiple-value-bind (pictures failure)
        (and size (member kind '(:tiff :jpeg :png :webp :heif :avif))
             (ignoring-errors-reported ("reading the pictures inside a file")
               (setf head (or head (tuatara.io:read-fd-start fd "the picture" size tuatara.io:+binary-sample+)))
               (case kind
                 (:tiff (reading-part ("its directories") (tiff-inner-pictures fd head size)))
                 (:jpeg (jpeg-inner-pictures fd head size))
                 (:png (reading-part ("its chunks") (apng-inner-pictures fd head size)))
                 (:webp (webp-inner-pictures fd head size))
                 ((:heif :avif) (heif-inner-pictures fd head size)))))
      (if failure
          (values nil "the pictures inside it could not be read"
                  (pictures-left-out-words *inner-pictures-left-out* *part-endings*))
          (values (and (rest pictures) pictures) nil
                  (pictures-left-out-words *inner-pictures-left-out* *part-endings*))))))

;;; Drawing and comparing

(defun inner-picture-image (fd kind picture width height &key cancel enlarge)
  "PICTURE, one of the file open as file descriptor (FD), of KIND, drawn in
the sandbox no larger than WIDTH by HEIGHT pixels (with ENLARGE, as large as
fits): two values, as DECODE-IMAGE gives them. A picture of no pixels (an
empty layer), and one kept in a way that is only listed, are said not to be
drawn."
  (if (null (inner-picture-source picture))
      (values nil (list (cons (if (inner-picture-width picture)
                                  ", not drawn: a picture kept so is only listed"
                                  ", not drawn: it has no pixels")
                              :comment)))
      (destructuring-bind (how &optional n &rest more) (inner-picture-source picture)
        (declare (ignore more))
        (ecase how
          (:frame (decode-image fd kind width height :cancel cancel :enlarge enlarge :frame n))
          (:layer (decode-image fd kind width height :cancel cancel :enlarge enlarge :frame n :layer t))
          (:apng-frame (let ((frame (and n (apng-frame-png n (lambda (start end)
                                                                (tuatara.io:read-fd-exactly fd (- end start) start))))))
                         (if frame
                             (decode-picture frame :png width height :cancel cancel :enlarge enlarge)
                             (values nil (list (cons ", not drawn: the frame could not be read" :comment))))))
          (:octets (destructuring-bind (start length kind) (rest (inner-picture-source picture))
                     (let ((octets (tuatara.io:read-fd-exactly fd length start)))
                       (if octets
                           (decode-picture octets kind width height :cancel cancel :enlarge enlarge)
                           (values nil (list (cons ", not drawn: it could not be read" :comment)))))))))))

(defun images-difference (a b &optional at)
  "The share, from 0 to 1, of the pixels of the picture B whose colour
differs from A's by more than *INNER-PICTURE-DIFFERENCE-STEP* in red, green,
blue or (both having it) alpha. With AT, (X Y), B is a part of A's size laid
on it there, and only B's pixels more opaque than not are counted, those
outside A and those of B's edge left out (drawn small, A blends what lies
on both sides of it); NIL when none is left. Without, A and B are the same
picture drawn twice: NIL when their sizes differ by more than a pixel, which
comes of other proportions; a pixel more one way is a rounding, and they are
compared over the part both have."
  (let* ((wa (tuatara.frontend:image-width a)) (ha (tuatara.frontend:image-height a))
         (wb (tuatara.frontend:image-width b)) (hb (tuatara.frontend:image-height b))
         (pa (tuatara.frontend:image-pixels a)) (pb (tuatara.frontend:image-pixels b))
         (ca (tuatara.frontend:image-channels a)) (cb (tuatara.frontend:image-channels b))
         (dx (if at (first at) 0)) (dy (if at (second at) 0))
         (channels (if at 3 (min ca cb)))
         (step *inner-picture-difference-step*)
         (counted 0) (differing 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) pa pb)
             (type fixnum wa ha wb hb ca cb dx dy channels step counted differing))
    (unless (or at (and (<= (abs (- wa wb)) 1) (<= (abs (- ha hb)) 1)))
      (return-from images-difference nil))
    (dotimes (y hb)
      (dotimes (x wb)
        (let ((ax (+ x dx)) (ay (+ y dy)))
          (when (and (< -1 ax wa) (< -1 ay ha)
                     (or (null at) (< wb 3) (< hb 3) (and (< 0 x (1- wb)) (< 0 y (1- hb)))))
            (let ((ia (* ca (+ ax (* ay wa)))) (ib (* cb (+ x (* y wb)))))
              (unless (and at (= cb 4) (< (aref pb (+ ib 3)) 128))
                (incf counted)
                (when (loop for c below channels
                            thereis (> (abs (- (aref pa (+ ia c)) (aref pb (+ ib c)))) step))
                  (incf differing))))))))
    (and (plusp counted) (/ differing counted))))

(defun difference-words (share &optional part)
  "SHARE, of the pixels of a picture differing from the one shown (from 0 to
1), in words; with PART, of a layer from the part of it the layer lies on."
  (let ((shown (if part "the part of the picture shown under it" "the picture shown")))
    (cond ((zerop share) (format nil "looks the same as ~a" shown))
          ((< share 1/100) (format nil "differs from ~a in less than 1% of it" shown))
          (t (format nil "differs from ~a in ~d% of it" shown (round (* 100 share)))))))

(defun inner-pictures-compared (fd kind pictures &key cancel)
  "Each of PICTURES, of the file open as file descriptor (FD), of KIND, past
the first (the one shown), compared with the first, as words, one for each,
drawn in the sandbox: the first as large as it is, but no larger than
*INNER-PICTURE-COMPARED-SIZE*, and each other at the size the first was
drawn, so that two pictures of one size are compared pixel for pixel as the
file keeps them; a layer at the scale the first was drawn at, and only when
that is no more than four times *INNER-PICTURE-COMPARED-SIZE* each way, its
size being the file's to claim. At most *INNER-PICTURES-COMPARED* are
compared, those past them said to be not."
  (let* ((size *inner-picture-compared-size*)
         (shown (inner-picture-image fd kind (first pictures) size size :cancel cancel)))
    (loop for picture in (rest pictures)
          for n from 1
          collect (cond ((> n *inner-pictures-compared*)
                         (format nil "not compared: only the first ~d are (*inner-pictures-compared*)"
                                 *inner-pictures-compared*))
                        ((null (inner-picture-source picture))
                         (if (inner-picture-width picture)
                             "not compared: not drawn here"
                             "not compared: it has no pixels"))
                        ((null shown) "not compared: the picture shown could not be drawn")
                        ((and cancel (car cancel)) "not compared: stopped")
                        (t (let* ((region (inner-picture-region picture))
                                  ;; a layer drawn at the scale the picture shown was, to lie on it
                                  (scale (and region (inner-picture-width (first pictures))
                                              (/ (tuatara.frontend:image-width shown)
                                                 (max 1 (inner-picture-width (first pictures))))))
                                  (width (if scale
                                             (max 1 (round (* scale (inner-picture-width picture))))
                                             (tuatara.frontend:image-width shown)))
                                  (height (if scale
                                              (max 1 (round (* scale (inner-picture-height picture))))
                                              (tuatara.frontend:image-height shown))))
                             (multiple-value-bind (image notes)
                                 (if (> (max width height) (* 4 size))
                                     (values nil (list (cons (format nil ", ~d × ~d pixels as drawn here, more than ~
                                                                          four times ~d (*inner-picture-compared-size*)"
                                                                     width height size)
                                                             :comment)))
                                     (inner-picture-image fd kind picture width height :cancel cancel :enlarge t))
                               (let ((share (and image (images-difference
                                                        shown image
                                                        (and scale (mapcar (lambda (v) (round (* scale v))) region))))))
                                 (cond ((null image)
                                        (format nil "not compared: it could not be drawn~@[ (~a)~]"
                                                (and notes (string-left-trim ", " (car (first notes))))))
                                       ((and (null share) region) "not compared: it lies outside the picture shown")
                                       ((null share) "not compared: of other proportions than the picture shown")
                                       (t (difference-words share region)))))))))))

;;; M-x show-file-metadata

(defun inner-picture-words (picture)
  "What PICTURE is and its size, in words: page 2 of 3, 32 × 24."
  (format nil "~a~@[, ~a~]" (inner-picture-label picture)
          (and (inner-picture-width picture) (inner-picture-height picture)
               (tuatara.io:size-words (inner-picture-width picture) (inner-picture-height picture)))))

(defun inner-pictures-metadata (path kind &key fd size head &allow-other-keys)
  "A list of the one section \"Pictures inside\" of the note of the file at
PATH, of KIND, open as file descriptor (FD), of SIZE octets, whose first octets
are HEAD (read by INNER-PICTURES when not given), when it keeps more pictures
than the one shown: each with what it is, its size, where it lies, how it
compares with the picture shown, and a link that shows it in the image's view
\(\\`RET' on it), and how many were left out and where the reading stopped;
when they could not be read, or none were before it stopped, a section saying
so. NIL when it keeps one picture only."
  (multiple-value-bind (pictures failure left) (inner-pictures fd head kind :size size)
    (cond (failure (list (format nil "* Pictures inside~%~@(~a~): the file may be damaged.~@[ ~@(~a~).~]~%~%" failure
                                  (and left (metadata-value left)))))
          (pictures
           (let ((compared (inner-pictures-compared fd kind pictures
                                                    :cancel (tuatara.runtime:current-job-cancel))))
             (list (with-output-to-string (s)
                     (format s "* Pictures inside~%")
                     (loop for picture in pictures
                           for n from 1
                           for words in (cons "the picture a viewer shows" compared)
                           do (format s "- Picture ~d :: ~a~@[ ~a~]~%" n
                                      (metadata-value (format nil "~a; ~a; ~a" (inner-picture-words picture)
                                                              (inner-picture-place picture) words))
                                      (and (inner-picture-source picture)
                                           ;; a link holds the name as it is, and none is written that hides something
                                           (if (string= path (escape-controls path))
                                               (org-link-text (format nil "file:~a::picture ~d" path n) "show it")
                                               "(no link: the file's name holds characters that do not show)"))))
                     (when left (format s "- Left out :: ~a~%" (metadata-value left)))
                     (terpri s)))))
          (left (list (format nil "* Pictures inside~%- Left out :: ~a~%~%" (metadata-value left)))))))

(defun inner-picture-search-index (search count)
  "The index from 0 of the picture SEARCH names, the part after :: of a link
to a file (picture 2 names the second), when it is among COUNT pictures; NIL
otherwise."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "^picture (\\d{1,6})$" search)
    (let ((n (and match (parse-integer (aref groups 0)))))
      (and n (<= 1 n count) (1- n)))))

;;; The editing data a PDF keeps: Illustrator's own file, Photoshop's and others' private data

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
