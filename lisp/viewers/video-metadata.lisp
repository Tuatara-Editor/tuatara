;;;; lisp/viewers/video-metadata.lisp --- What an MP4, QuickTime or M4A file says of itself.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Such a file is boxes within boxes. Every one is walked: what it says in
;;;; words, and its dates, go into the note, the tables of where the pictures and
;;;; the sound lie are followed to account for those (ACCOUNT-FOR), and a box of
;;;; a kind not known here is told of by its type and place.

(in-package #:tuatara.defaults)

(defparameter *mp4-items*
  '(("©nam" . "Title") ("©ART" . "Artist") ("©alb" . "Album") ("©day" . "Date") ("©cmt" . "Comment")
    ("©too" . "Encoder") ("©gen" . "Genre") ("©wrt" . "Composer") ("©xyz" . "Position") ("©mak" . "Make")
    ("©mod" . "Model") ("©swr" . "Software") ("©des" . "Description") ("©inf" . "Information") ("©aut" . "Author")
    ("©cpy" . "Copyright") ("©dir" . "Director") ("©prd" . "Producer") ("©enc" . "Encoder") ("©lyr" . "Lyrics")
    ("cprt" . "Copyright") ("desc" . "Description") ("aART" . "Album artist") ("auth" . "Author") ("titl" . "Title")
    ("dscp" . "Description") ("perf" . "Performer") ("gnre" . "Genre") ("albm" . "Album"))
  "The names of an MP4 or QuickTime file's own items, by type.")

(defparameter *mp4-holders*
  '("moov" "trak" "mdia" "minf" "stbl" "dinf" "edts" "mvex" "moof" "traf" "mfra" "tapt" "gmhd" "tref" "wave" "sinf"
    "schi" "rinf")
  "The boxes that hold other boxes and nothing else.")

(defun mp4-table-end (octets start end)
  "Where the box of the film in OCTETS whose data lies from START below END ends
by its format, one whose length goes by its version, its flags or more than one
number in it; NIL when it is cut short."
  (let ((type (latin-1-text octets (- start 4) start)))
    (flet ((int (at n) (or (and (<= (+ start at n) end) (octets-integer octets (+ start at) n :big-endian t))
                           (return-from mp4-table-end nil)))
           (is (&rest types) (member type types :test #'string=)))
      (let* ((version (int 0 1)) (flags (int 1 3)) (wide (= version 1)))
        (flet ((flagged (&rest flag-sizes) (loop for (flag size) on flag-sizes by #'cddr
                                                 when (logtest flag flags) sum size)))
          (+ start
             (cond ((is "stsz") (+ 12 (if (zerop (int 4 4)) (* 4 (int 8 4)) 0)))
                   ((is "stz2") (+ 12 (ceiling (* (int 7 1) (int 8 4)) 8)))
                   ((is "cslg") (if wide 44 24))
                   ((is "elst") (+ 8 (* (if wide 20 12) (int 4 4))))
                   ((is "sbgp") (let ((at (if wide 12 8))) (+ at 4 (* 8 (int at 4)))))
                   ((is "sgpd") (let ((at (case version (0 8) (1 12) (t 16))) (each (if (zerop version) 0 (int 8 4))))
                                  (if (and (zerop each) (plusp (int at 4)))
                                      (return-from mp4-table-end nil)
                                      (+ at 4 (* each (int at 4))))))
                   ((is "saiz") (let ((at (+ 4 (flagged 1 8)))) (+ at 5 (if (zerop (int at 1)) (int (1+ at) 4) 0))))
                   ((is "saio") (let ((at (+ 4 (flagged 1 8)))) (+ at 4 (* (if wide 8 4) (int at 4)))))
                   ((is "mehd" "tfdt") (if wide 12 8))
                   ((is "tfhd") (+ 8 (flagged 1 8 2 4 8 4 #x10 4 #x20 4)))
                   ((is "trun") (+ 8 (flagged 1 4 4 4) (* (int 4 4) (flagged #x100 4 #x200 4 #x400 4 #x800 4))))
                   ((is "tfra") (let ((sizes (int 8 4)))
                                  (+ 16 (* (int 12 4) (+ (if wide 16 8) 3 (ldb (byte 2 4) sizes) (ldb (byte 2 2) sizes)
                                                         (ldb (byte 2 0) sizes))))))
                   ((is "sidx") (let ((at (if wide 30 22))) (+ at 2 (* 12 (int at 2))))))))))))

(defparameter *mp4-tables*
  '(("stts" . (8 4 8)) ("stss" . (8 4 4)) ("stps" . (8 4 4)) ("ctts" . (8 4 8)) ("stsc" . (8 4 12)) ("stco" . (8 4 4))
    ("co64" . (8 4 8)) ("stsz" . mp4-table-end) ("stz2" . mp4-table-end) ("cslg" . mp4-table-end)
    ("elst" . mp4-table-end) ("sbgp" . mp4-table-end) ("sgpd" . mp4-table-end) ("saiz" . mp4-table-end)
    ("saio" . mp4-table-end) ("mehd" . mp4-table-end) ("tfdt" . mp4-table-end) ("tfhd" . mp4-table-end)
    ("trun" . mp4-table-end) ("tfra" . mp4-table-end) ("sidx" . mp4-table-end) ("vmhd" . 12) ("smhd" . 8) ("nmhd" . 4)
    ("sthd" . 4) ("hmhd" . 20) ("gmin" . 16) ("trex" . 24) ("mfhd" . 8) ("mfro" . 8) ("clef" . 12) ("prof" . 12)
    ("enof" . 12) ("load" . 16) ("AllF" . 1) ("WLOC" . 4) ("LOOP" . 4) ("SelO" . 1) ("btrt" . 12) ("pasp" . 8)
    ("clap" . 32) ("fiel" . 2) ("gama" . 4) ("frma" . 4) ("mdcv" . 24) ("clli" . 4) ("schm" . 12)
    ;; one octet or one line for each sample, and how the sound and pictures are coded
    ("sdtp") ("subs") ("ssix") ("iods") ("pdin") ("esds") ("avcC") ("hvcC") ("av1C") ("vvcC") ("vpcC") ("dOps") ("dfLa")
    ("dac3") ("dec3") ("alac") ("damr") ("chan") ("chnl") ("SmDm") ("CoLL") ("dvcC") ("dvvC") ("tenc") ("samr")
    ("d263"))
  "The boxes that hold numbers alone, where the pictures and the sound lie, how
long each is shown and how they are coded, each with how long it is as TABLE-END
takes it, NIL when that is not told.")

(defun account-for-film-header (octets start end type)
  "Account for the header of TYPE of a film (mvhd), of a track (tkhd) or of its
medium (mdhd) in OCTETS from START below END: the numbers its format has there,
and the octets it keeps free."
  (let* ((wide (eql 1 (tuatara.text:octet-at octets start))) (dates (if wide 16 8)) (length (if wide 8 4))
         (at start) (name (format nil "the box ~a" type)))
    (flet ((numbers (size) (account-for at (min end (+ at size)) :read) (setf at (min end (+ at size))))
           (table (size)
             (account-for-table octets at (min end (+ at size)) nil name)
             (setf at (min end (+ at size))))
           (spare (size) (account-for-spare at (min end (+ at size)) name) (setf at (min end (+ at size)))))
      (cond ((string= type "mvhd")
             (numbers (+ 4 dates 4 length 6))
             (spare 10)
             (table 36)
             ;; QuickTime keeps numbers there: where its preview, its poster and what is chosen begin
             (table 24)
             (numbers 4))
            ((string= type "tkhd")
             (numbers (+ 4 dates 4))
             (spare 4)
             (numbers length)
             (spare 8)
             (numbers 6)
             (spare 2)
             (table 44))
            (t (numbers (+ 4 dates 4 length 2 2)))))
    (account-for at end :within (format nil "what stands after the numbers of ~a" name))))

(defun mp4-data-text (octets start end name)
  "The value of a data box (from START below END of OCTETS) of the MP4 item NAME:
text as its type says, a number, or its size; NIL when it is not read."
  (let* ((type (octets-integer octets start 4 :big-endian t)) (from (+ start 8)))
    (cond ((or (null type) (> from end)) nil)
          (t (account-for start from :read)
             (case type
               ((1 4) (cdr (text-field name octets from end)))
               ((2 5) (cdr (text-field name octets from end :encoding :utf-16be)))
               (t (cond ((and (member type '(0 21 22)) (<= 1 (- end from) 8))
                         (account-for from end :read)
                         (princ-to-string (octets-integer octets from (- end from) :big-endian t)))
                        (t (account-for from end :not-read (format nil "the item ~a" name))
                           (format nil "~:d octets (not read)" (- end from))))))))))

(defun boxes-of (octets box &optional (skip 0))
  "The boxes within BOX, (TYPE START END), of OCTETS from SKIP octets past its
start, as TUATARA.IO:BOX-CHILDREN gives them, how their list ended said of the
part being read (PART-ENDED); NIL for a BOX of NIL."
  (when box
    (multiple-value-bind (boxes how at) (tuatara.io:box-children octets (+ (second box) skip) (third box))
      (unless (eq how :whole)
        (part-ended how at "hold, in the box ~a, one that ~a" (first box)
                    (ecase how
                      (:limit "is past the most read") (:outside "runs past its end")
                      (:damaged "is smaller than a box can be, or has no type"))))
      boxes)))

;;; Dates, and the text of one box

(defun mp4-date-fields (octets start end words)
  "The fields of when the film, track or medium of the box in OCTETS from START
below END was made and changed, by its header, WORDS naming it: Made (its movie
header)."
  (let* ((wide (eql 1 (tuatara.text:octet-at octets start))) (size (if wide 8 4)))
    (flet ((when-words (at)
             ;; seconds since 1904, in universal time; 0 is no date
             (let ((seconds (and (<= (+ at size) end) (octets-integer octets at size :big-endian t))))
               (and seconds (plusp seconds) (time-words (+ seconds (* 1460 86400)))))))
      (list (cons (format nil "Made (~a)" words) (when-words (+ start 4)))
            (cons (format nil "Changed (~a)" words) (when-words (+ start 4 size)))))))

(defun mp4-length-field (octets start end words)
  "The field of how long the film or medium of the header in OCTETS from START below END, WORDS naming it, lasts."
  (let* ((wide (eql 1 (tuatara.text:octet-at octets start))) (at (+ start (if wide 20 12))) (size (if wide 8 4)))
    (when (<= (+ at 4 size) end)
      (let ((scale (octets-integer octets at 4 :big-endian t))
            (duration (octets-integer octets (+ at 4) size :big-endian t)))
        (and (plusp scale) (cons words (format nil "~,1f seconds" (/ duration scale))))))))

(defun mp4-language (code)
  "The language a film's CODE stands for, in words: three letters of five bits
each, or one of QuickTime's numbers; NIL when none is told."
  (cond ((or (null code) (= code #x7FFF)) nil)
        ((>= code #x400) (map 'string (lambda (shift) (code-char (+ #x60 (ldb (byte 5 shift) code)))) '(10 5 0)))
        ((plusp code) (format nil "QuickTime's number ~d" code))))

(defun mp4-place (octets start end)
  "The place a box loci in OCTETS from START below END gives, as a field: its name, its latitude, longitude and height."
  (let* ((from (min end (+ start 6))) (name (text-field "Place" octets from end :name "the name of a place"))
         (at (+ 2 (text-end octets from end nil))))
    (when (and name (<= (+ at 12) end))
      (flet ((number (at) (/ (octets-signed (octets-integer octets at 4 :big-endian t) 32) 65536d0)))
        ;; the name's end said more after it, which these are
        (account-for from (+ at 12) :read)
        (cons "Place" (format nil "~a: ~,5f, ~,5f, ~,1f m" (cdr name) (number (+ at 4)) (number at)
                              (number (+ at 8))))))))

(defun mp4-item-fields (octets box)
  "The fields of BOX, an item of a film's user data (udta) in OCTETS: QuickTime's
texts, each after its length and language, or a text as phones write it, after its
version and language; NIL for one of another form, which is accounted for."
  (destructuring-bind (type start end) box
    (let ((name (or (cdr (assoc type *mp4-items* :test #'string=)) type)))
      (cond ((char= (char type 0) #\©)
             (loop with at = start
                   while (and (<= (+ at 4) end) (< (length fields) 100))
                   for length = (octets-integer octets at 2 :big-endian t)
                   for to = (+ at 4 length)
                   for language = (mp4-language (octets-integer octets (+ at 2) 2 :big-endian t))
                   when (> to end)
                     do (part-ended :outside at "hold a text that runs past its box, ~a" type) (loop-finish)
                   do (account-for at (+ at 4) :read)
                   collect (text-field (format nil "~a~@[ (~a)~]" name (and (not (equal language "und")) language))
                                       octets (+ at 4) to :name name)
                     into fields
                   do (setf at to)
                   finally (return fields)))
            ((string= type "loci") (list (mp4-place octets start end)))
            ((and (member type '("auth" "titl" "dscp" "perf" "gnre" "albm" "cprt") :test #'string=)
                  (<= (+ start 6) end) (zerop (octets-integer octets start 4 :big-endian t)))
             (let ((wide (eql #xFE (tuatara.text:octet-at octets (+ start 6)))))
               (account-for start (+ start 6) :read)
               (list (text-field name octets (+ start 6)
                                 ;; the number of the track may come after an album's name
                                 (if (and (string= type "albm") (not wide))
                                     (min end (1+ (text-end octets (+ start 6) end nil)))
                                     end)))))
            (t '())))))

;;; The items of a list (ilst)

(defun mp4-keys (octets box)
  "The names of the keys of BOX, a film's keys box in OCTETS, a vector; NIL for a BOX of NIL."
  (when (and box (<= (+ (second box) 8) (third box)))
    (let ((count (octets-integer octets (+ (second box) 4) 4 :big-endian t)) (at (+ (second box) 8)) (names '()))
      (account-for (second box) at :read)
      (dotimes (i (min count 1000))
        (let ((size (or (octets-integer octets at 4 :big-endian t) 0)))
          (unless (and (>= size 8) (<= (+ at size) (third box)))
            (part-ended :damaged at "name ~:d keys, of which ~:d are there" count i)
            (return))
          (account-for at (+ at 8) :read)
          (push (or (kept-text octets (+ at 8) (+ at size) "the name of a key") "") names)
          (incf at size)))
      (coerce (nreverse names) 'vector))))

(defun mp4-list-fields (octets box keys)
  "The fields of the items of BOX, a film's ilst in OCTETS, those kept by number named by KEYS (MP4-KEYS)."
  (loop for item in (boxes-of octets box)
        for (type start end) = item
        for index = (octets-integer octets (- start 4) 4 :big-endian t)
        for parts = (progn (account-for (- start 8) start :read) (boxes-of octets item))
        ;; an item of a program's own (----) has its name in a box of its own
        for own = (find "name" parts :key #'first :test #'string=)
        for name = (or (cdr (assoc type *mp4-items* :test #'string=))
                       (and keys index (<= 1 index (length keys)) (aref keys (1- index)))
                       (and own (<= (+ 4 (second own)) (third own))
                            (kept-text octets (+ 4 (second own)) (third own) "the name of an item"))
                       type)
        do (account-for start end :within (format nil "the item ~a" name))
           (loop for (nil from) in parts do (account-for (- from 8) from :read))
        append (loop for (part from to) in parts
                     when (string= part "data") collect (cons name (mp4-data-text octets from to name)))))

;;; Tracks: where their samples lie

(defun mp4-track-samples (octets boxes how name)
  "Account for the samples of a track of the film in OCTETS as HOW, NAME, by the
tables among BOXES, those of its stbl: in what runs of samples they are kept
\(stsc), how large each is (stsz) and where each run begins (stco, co64)."
  (flet ((table (type) (rest (find type boxes :key #'first :test #'string=)))
         (int (at) (octets-integer octets at 4 :big-endian t)))
    (let* ((places (or (table "stco") (table "co64"))) (wide (if (table "stco") 4 8)) (runs (table "stsc"))
           (sizes (table "stsz")))
      (when (and places runs sizes (<= (+ (first places) 8) (second places)) (<= (+ (first runs) 20) (second runs))
                 (<= (+ (first sizes) 12) (second sizes))
                 (report-room-p (- (second sizes) (first sizes)) :walked t))
        (let* ((count (min (int (+ (first places) 4)) (floor (- (second places) (first places) 8) wide)))
               (same (int (+ (first sizes) 4))) (sample 0)
               (samples (if (zerop same) (floor (- (second sizes) (first sizes) 12) 4) (int (+ (first sizes) 8))))
               (run (+ (first runs) 8)) (each (int (+ run 4))))
          (loop for chunk from 1 to count
                for at = (octets-integer octets (+ (first places) 8 (* wide (1- chunk))) wide :big-endian t)
                while (< sample samples)
                until (and (zerop (mod chunk 1024)) (report-spent-p 1024))
                do (when (and (<= (+ run 24) (second runs)) (= chunk (int (+ run 12))))
                     (incf run 12)
                     (setf each (int (+ run 4))))
                   (let ((most (min each (- samples sample))))
                     ;; its places count from the start of the file, whatever part of it is in hand
                     (reading-part ("its samples" :base 0)
                       (part-ended :whole)
                       (account-for at (+ at (if (zerop same)
                                                 (loop for k from sample below (+ sample most)
                                                       sum (int (+ (first sizes) 12 (* 4 k))))
                                                 (* same most)))
                                    how name))
                     (incf sample most))))))))

(defun mp4-descriptions (octets box kind words)
  "The fields of what BOX, the stsd of a track in OCTETS, says of how its samples
are kept, the name of the program that made its pictures among them; KIND is what
handles the track (vide, soun), WORDS its name. The boxes in each description are
accounted for."
  (destructuring-bind (type start end) box
    (account-for start end :within "the descriptions of a track's samples (stsd)")
    (account-for start (min end (+ start 8)) :read)
    (loop for (coding from to) in (boxes-of octets box 8)
          for version = (or (octets-integer octets (+ from 8) 2 :big-endian t) 0)
          ;; the numbers before the boxes in it
          for head = (cond ((equal kind "vide") 78) ((not (equal kind "soun")) nil)
                           (t (case version (1 44) (2 64) (t 28))))
          for inside = (and head (min to (+ from head)))
          repeat 100
          do (tuatara.runtime:job-check-stop)
             (account-for (- from 8) from :read)
          when inside
            do (if (equal kind "vide")
                   (progn (account-for-table octets from (min to (+ from 42)) nil "a description of pictures")
                          (account-for-table octets (min to (+ from 74)) inside nil "a description of pictures"))
                   (account-for-table octets from inside nil "a description of sound"))
               (dolist (child (tuatara.io:box-children octets inside to))
                 (account-for-mp4-boxes octets child (list type coding)))
          when (and (equal kind "vide") (<= (+ from 74) to) (< 0 (aref octets (+ from 42)) 32))
            collect (let ((name (min (+ from 74) (+ from 43 (aref octets (+ from 42))))))
                      (account-for (+ from 42) (+ from 43) :read)
                      (account-for name (+ from 74) :within "what stands after the name of a compressor")
                      (text-field words octets (+ from 43) name :name "the name of a compressor")))))

(defun mp4-track-fields (octets box number)
  "The fields of the track BOX of the film in OCTETS, its NUMBERth: when it and
its medium were made, what handles it and its language; its samples and tables
accounted for."
  (let* ((parts (boxes-of octets box)) (words (format nil "track ~d" number)) (fields '())
         (mdia (find "mdia" parts :key #'first :test #'string=)) (media (boxes-of octets mdia))
         (minf (find "minf" media :key #'first :test #'string=)) (kind nil))
    (flet ((box (type boxes) (find type boxes :key #'first :test #'string=))
           (add (new) (setf fields (append fields new))))
      (let ((tkhd (box "tkhd" parts)) (mdhd (box "mdhd" media)) (hdlr (box "hdlr" media)))
        (when tkhd (add (mp4-date-fields octets (second tkhd) (third tkhd) words)))
        (when mdhd (add (mp4-date-fields octets (second mdhd) (third mdhd) (format nil "the medium of ~a" words)))
          (let* ((at (+ (second mdhd) (if (eql 1 (tuatara.text:octet-at octets (second mdhd))) 32 20)))
                 (language (and (<= (+ at 2) (third mdhd))
                                (mp4-language (octets-integer octets at 2 :big-endian t)))))
            (add (list (cons (format nil "Language (~a)" words) (and (not (equal language "und")) language))))))
        (when (and hdlr (<= (+ (second hdlr) 24) (third hdlr)))
          (setf kind (latin-1-text octets (+ (second hdlr) 8) (+ (second hdlr) 12)))
          (add (list (mp4-handler-field octets hdlr (format nil "Handler (~a)" words)))))
        ;; QuickTime names a handler of where the data is as well
        (let ((data (box "hdlr" (boxes-of octets minf))))
          (when (and data (<= (+ (second data) 24) (third data)))
            (add (list (mp4-handler-field octets data (format nil "Data handler (~a)" words)))))))
      (let* ((stbl (box "stbl" (boxes-of octets minf))) (tables (boxes-of octets stbl))
             (seen (member kind '("vide" "soun") :test #'equal)) (stsd (box "stsd" tables)))
        (when stsd (add (mp4-descriptions octets stsd kind "Compressor")))
        (mp4-track-samples octets tables (if seen :wordless :not-read)
                           (if seen "pictures and sound" (format nil "what ~a, of the kind ~a, holds" words kind)))))
    fields))

(defun mp4-handler-field (octets box label)
  "The field LABEL of what BOX, an hdlr in OCTETS, names as handling a track or a
list: its kind and its name, which QuickTime writes after its length."
  (destructuring-bind (type start end) box
    (declare (ignore type))
    (let* ((from (+ start 24)) (size (tuatara.text:octet-at octets from))
           (from (if (and size (< from end) (< 0 size 32) (<= (+ from 1 size) end) (>= (+ from 2 size) end))
                      (1+ from)
                      from))
           ;; QuickTime names the maker of the handler there
           (spare (+ start (if (tuatara.text:octets-at-p octets "appl" (+ start 12)) 16 12))))
      (account-for start spare :read)
      (account-for-spare spare (min from (+ start 24)) "the box hdlr")
      (account-for (+ start 24) from :read)
      (let ((name (and (< from end) (find-if #'plusp octets :start from :end end) (text-field label octets from end))))
        (cons label (format nil "~a~@[, ~a~]" (latin-1-text octets (+ start 8) (+ start 12)) (cdr name)))))))

;;; The file

(defun account-for-mp4-boxes (octets box where)
  "Account for BOX, (TYPE START END), of the film in OCTETS, WHERE the types of the
boxes it lies in, and for those within it, tables and headers by their types; what
is known by none is told by its type."
  (destructuring-bind (type start end) box
    (let ((words (format nil "the box ~{~a/~}~a" where type)))
      (flet ((is (&rest types) (member type types :test #'string=))
             (within (skip)
               (account-for start end :within words)
               (dolist (child (tuatara.io:box-children octets (min end (+ start skip)) end))
                 (account-for-mp4-boxes octets child (append where (list type))))))
        (account-for (- start 8) start :read)
        (cond ((and (member type *mp4-holders* :test #'string=) (< (length where) 12)) (within 0))
              ((is "udta") (within 0))
              ((is "meta") (within (mp4-meta-skip octets box)))
              ((is "mvhd" "tkhd" "mdhd") (account-for-film-header octets start end type))
              ((is "ftyp") nil) ; MP4-METADATA lists its brands
              ((equal (first (last where)) "tref") (account-for-table octets start end nil words)) ; numbers of tracks
              ((is "mdat") (account-for start end :within "the box mdat, of pictures and sound"))
              ((assoc type *mp4-tables* :test #'string=)
               (account-for-table octets start end (cdr (assoc type *mp4-tables* :test #'string=)) words))
              ((and (is "colr") (or (tuatara.text:octets-at-p octets "nclx" start)
                                    (tuatara.text:octets-at-p octets "nclc" start)))
               (account-for-table octets start end (if (tuatara.text:octets-at-p octets "nclx" start) 11 10) words))
              ;; data kept elsewhere is named by its address: the file itself has none, and one flag
              ((is "dref") (if (= (- end start) 20) (account-for start end :wordless "tables")
                               (account-for start end :not-read words)))
              ((is "XMP_") (account-for-xmp start end words))
              ((is "uuid")
               (if (equalp #(#xBE #x7A #xCF #xCB #x97 #xA9 #x42 #xE8 #x9C #x71 #x99 #x94 #x91 #xE3 #xAF #xAC)
                           (subseq octets start (min end (+ start 16))))
                   (progn (account-for start (+ start 16) :read) (account-for-xmp (+ start 16) end "its XMP (uuid)"))
                   (account-for start end :not-read
                                (format nil "~a of a program's own, ~a" words
                                        (tuatara.text:octets-hex octets :start start :end (min end (+ start 16)))))))
              ;; those that have readers, and those not known: told of where they are not read
              (t (account-for start end :within words)))))))

(defun mp4-meta-skip (octets box)
  "How many octets of BOX, a meta box in OCTETS, come before its boxes: its version, which QuickTime leaves out."
  (if (tuatara.text:octets-at-p octets "hdlr" (+ (second box) 4)) 0 4))

(defun mp4-metadata-of-large (octets fd size)
  "MP4-METADATA's sections for the film of SIZE octets open as file descriptor
\(FD) of which OCTETS are only the start: the headers of its outermost boxes are
read where they stand, and of the boxes themselves the one that says what the film
is (moov), when it is no larger than *METADATA-LARGEST-READ*."
  (let ((at 0) (moov nil) (brands '()))
    (loop repeat 10000
          while (<= (+ at 8) size)
          do (tuatara.runtime:job-check-stop)
             (let* ((header (or (tuatara.io:read-fd-exactly fd (min 16 (- size at)) at) (return)))
                    (short (octets-integer header 0 4 :big-endian t)) (type (latin-1-text header 4 8))
                    (length (case short (0 (- size at)) (1 (octets-integer header 8 8 :big-endian t)) (t short)))
                    (data (+ at (if (= short 1) 16 8))))
               (when (or (null length) (< (+ at length) data) (> (+ at length) size))
                 (part-ended :outside at "hold, in the box of the whole file, one that runs past its end")
                 (return))
               (account-for at data :read)
               (if (and (string= type "moov") (null moov))
                   (setf moov (cons at (+ at length)))
                   (if (and (string= type "ftyp") (<= (+ at length) (length octets)))
                       (setf brands (file-brand-fields octets data (+ at length)))
                       (account-for data (+ at length) :within (format nil "the box ~a" type))))
               (incf at length)))
    (cond ((null moov) (part-ended :damaged nil "have no moov box, where it says what it is"))
          ((> (- (cdr moov) (car moov)) *metadata-largest-read*)
           (account-for (car moov) (cdr moov) :not-read "the box moov, larger than is read (*metadata-largest-read*)"))
          (t (reading-part ("its boxes" :base (car moov) :read-of nil)
               (part-ended :whole)
               (mp4-metadata (tuatara.io:read-fd-exactly fd (- (cdr moov) (car moov)) (car moov))
                             :brands brands))))))

(defun mp4-metadata (octets &key brands)
  "The sections of the note for the MP4, QuickTime or M4A file in OCTETS: when it,
its tracks and their media were made and changed (as their headers say), its
length, its brands, what handles its tracks, and its own items (title, maker,
model, place, software). BRANDS are the fields of its brands when OCTETS are its
box moov alone."
  (let* ((n (length octets)) (fields brands) (tracks 0)
         (file (boxes-of octets (list "of the whole file" 0 n)))
         (moov (find "moov" file :key #'first :test #'equal)) (film (boxes-of octets moov)))
    (labels ((add (new) (setf fields (append fields new)))
             (user-data (box)
               (dolist (item (boxes-of octets box))
                 (if (string= (first item) "meta")
                     (item-list item)
                     (add (mp4-item-fields octets item)))))
             (item-list (box)
               (let* ((boxes (boxes-of octets box (mp4-meta-skip octets box)))
                      (ilst (find "ilst" boxes :key #'first :test #'string=))
                      (hdlr (find "hdlr" boxes :key #'first :test #'string=)))
                 (when (and hdlr (<= (+ (second hdlr) 24) (third hdlr)))
                   ;; the kind of a list says nothing; a name is told
                   (let ((words (cdr (mp4-handler-field octets hdlr "Handler (its items)"))))
                     (when (find #\, words) (add (list (cons "Handler (its items)" words))))))
                 (add (mp4-list-fields octets ilst (mp4-keys octets (find "keys" boxes :key #'first
                                                                               :test #'string=)))))))
      (dolist (box file)
        (account-for-mp4-boxes octets box '())
        (when (string= (first box) "ftyp") (add (file-brand-fields octets (second box) (third box)))))
      (cond ((null moov) (part-ended :damaged nil "have no moov box, where it says what it is"))
            ((not (find "mvhd" film :key #'first :test #'string=))
             (part-ended :damaged (second moov) "have no header of the film (mvhd)")))
      (dolist (box film)
        (tuatara.runtime:job-check-stop)
        (destructuring-bind (type start end) box
          (cond ((string= type "mvhd")
                 (add (mp4-date-fields octets start end "its movie header"))
                 (add (list (mp4-length-field octets start end "Length"))))
                ((string= type "udta") (user-data box))
                ((string= type "meta") (item-list box))
                ((string= type "trak")
                 (when (< (incf tracks) 100)
                   (add (mp4-track-fields octets box tracks))
                   (dolist (part (tuatara.io:box-children octets start end))
                     (when (string= (first part) "udta") (user-data part)))))))))
    (when (>= tracks 100) (part-ended :limit nil "are of ~:d tracks, of which 99 were read" tracks))
    (list (metadata-section "What the video or sound says of itself" (fields-kept (remove nil fields))))))
