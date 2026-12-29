;;;; test/file-account.lisp --- That every octet of a file is read for the report of it, or told of, at a bounded cost.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun reported (octets &optional (kind nil kind-given))
  "What the report of a file of OCTETS says, as one text, and what was done with each stretch of it
\(ACCOUNT-STRETCHES). KIND is what OCTETS-KIND tells unless given."
  (let* ((octets (coerce octets 'tuatara.text:octets)) (stretches nil)
         (kind (if kind-given kind
                   (nth-value 1 (tuatara.io:octets-kind (subseq octets 0 (min 65536 (length octets))))))))
    (sb-int:encapsulate 'tuatara.defaults::tell-stretches 'stretches
                        (lambda (function told &rest arguments)
                          (setf stretches told)
                          (apply function told arguments)))
    (unwind-protect (values (format nil "~{~a~}" (tuatara:octets-metadata octets kind)) stretches)
      (sb-int:unencapsulate 'tuatara.defaults::tell-stretches 'stretches))))

(defun whole-account-p (stretches size)
  "True when STRETCHES lie side by side from 0 to SIZE, with no hole and none over another."
  (and stretches
       (zerop (first (first stretches)))
       (= size (second (first (last stretches))))
       (loop for (one next) on stretches
             always (and (< (first one) (second one)) (or (null next) (= (second one) (first next)))))))

(defun id3-tag (version &rest frames)
  "An ID3 tag of VERSION (3 or 4) holding FRAMES, each (ID TEXT)."
  (let ((data (apply #'octets-of (loop for (id text) in frames
                                       collect (octets-of id (be-octets (1+ (length text)) 4) 0 0 0 text)))))
    (octets-of "ID3" version 0 0 (ldb (byte 7 21) (length data)) (ldb (byte 7 14) (length data))
               (ldb (byte 7 7) (length data)) (ldb (byte 7 0) (length data)) data)))

(defun id3-end-tag (title)
  "An ID3 tag of version 1, the last 128 octets of a sound, with TITLE."
  (octets-of "TAG" title (make-array (- 125 (length title)) :initial-element 0)))

(defun ape-tag (key text)
  "An APE tag of one item, KEY with TEXT, its header and its footer with it."
  (flet ((edge (flags) (octets-of "APETAGEX" (le-octets 2000 4) (le-octets (+ 41 (length key) (length text)) 4)
                                  (le-octets 1 4) (le-octets flags 4) (make-array 8 :initial-element 0))))
    (octets-of (edge #xA0000000) (le-octets (length text) 4) (le-octets 0 4) key 0 text (edge #x80000000))))

(defun mp3-sound-octets ()
  "Three frames of silent MP3 sound, of 417 octets each."
  (apply #'octets-of (loop repeat 3 collect (octets-of #xFF #xFB #x90 0 (make-array 413 :initial-element 0)))))

(defun flac-of (&rest blocks)
  "A FLAC of no samples with BLOCKS, each (TYPE OCTETS), after its first."
  (let ((all (cons (list 0 (octets-of (be-octets 4096 2) (be-octets 4096 2) (be-octets 0 6)
                                      (be-octets (logior (ash 44100 44) (ash 1 41) (ash 15 36)) 8)
                                      (make-array 16 :initial-element 0)))
                   blocks)))
    (apply #'octets-of "fLaC"
           (loop for ((type data) . more) on all
                 collect (octets-of (if more type (logior 128 type)) (be-octets (length data) 3) data)))))

(defun flac-comment (text)
  "A FLAC's block of comments, (TYPE OCTETS), holding TEXT alone."
  (list 4 (octets-of (le-octets 4 4) "Kea " (le-octets 1 4) (le-octets (length text) 4) text)))

(defun film-of (&rest boxes)
  "A film with BOXES in its box moov, after its header."
  (octets-of (box "ftyp" "isom" (be-octets 0 4) "isom")
             (box "moov" (box "mvhd" 0 0 0 0 (be-octets 0 4) (be-octets 0 4) (be-octets 600 4) (be-octets 7200 4)
                              (make-array 80 :initial-element 0))
                  (apply #'octets-of boxes))))

(defun jpeg-iptc (text)
  "A JPEG's segment of Photoshop's resources, one of which is IPTC with TEXT as its caption."
  (let ((data (octets-of #x1C 2 120 (be-octets (length text) 2) text)))
    (jpeg-segment #xED "Photoshop 3.0" 0 "8BIM" 4 4 0 0 (be-octets (length data) 4) data
                  (if (oddp (length data)) 0 #()))))

(defun pages-of (artist)
  "A TIFF of two pages of 2 by 2, the second made by ARTIST, a text of more than four characters."
  (flet ((tags (&rest more) (append '((256 3 1 2) (257 3 1 2) (273 4 1 8) (279 4 1 4)) more)))
    (let* ((first 12) (second (+ first 2 48 4)) (text (+ second 2 60 4)))
      (octets-of "II" 42 0 (le-octets first 4) 1 2 3 4 (tiff-directory (tags) second)
                 (tiff-directory (tags (list 315 2 (1+ (length artist)) text))) artist 0))))

(defun sound-samples ()
  "Whole sounds, films and documents, each (NAME OCTETS)."
  (list (list "MP3" (octets-of (id3-tag 3 '("TIT2" "Kea")) (mp3-sound-octets) (ape-tag "Title" "Weka")
                               (id3-end-tag "Tui")))
        (list "FLAC" (flac-of (flac-comment "TITLE=Kea") (list 2 (octets-of "KEA!" 1 2 3))))
        (list "MP4" (film-of (box "udta" (box "auth" 0 0 0 0 (be-octets #x15c7 2) "Ana Timaru" 0))
                             (box "trak" (box "mdia" (box "hdlr" 0 0 0 0 (be-octets 0 4) "vide" (be-octets 0 12)
                                                          "Kea" 0)))))
        (list "TIFF of two pages" (pages-of "Ana Timaru"))
        (list "JPEG with IPTC" (jpeg-of (jpeg-iptc "Shot from the ridge")))
        (list "PDF" (octets-of "%PDF-1.4" 10 "1 0 obj<</Title(Kea)>>endobj" 10 "trailer<</Info 1 0 R>>" 10
                               "%%EOF" 10))))

(define-test (metadata every-octet-accounted-for)
  ;; whole files, files cut and files changed, of each kind read: their stretches add up to the file
  (let ((random (sb-ext:seed-random-state 24)))
    (loop for (name octets) in (append (whole-samples) (sound-samples))
          for kind = (nth-value 1 (tuatara.io:octets-kind (coerce octets 'tuatara.text:octets)))
          do (flet ((whole-p (what octets)
                      (let ((stretches (nth-value 1 (reported octets kind))))
                        (or (whole-account-p stretches (length octets))
                            (true nil "~a ~a: ~s of ~d" name what stretches (length octets))))))
               (true (whole-p "whole" octets) "~a" name)
               (true (loop for end from 1 below (length octets) by 7
                           always (whole-p (format nil "cut at ~d" end) (subseq octets 0 end)))
                     "~a" name)
               (true (loop repeat 60
                           for changed = (copy-seq octets)
                           do (loop repeat 3
                                    do (setf (aref changed (random (length octets) random)) (random 256 random)))
                           always (whole-p "changed" changed))
                     "~a" name)))))

(define-test (metadata stretches-laid-side-by-side)
  ;; what was read before what was not, that before what holds no words, and the innermost name for the rest
  (flet ((laid (&rest claims)
           (let ((account (tuatara.defaults::make-file-account 100)))
             (loop for claim in claims do (push claim (tuatara.defaults::file-account-claims account)))
             (tuatara.defaults::account-stretches account (lambda (start end) (and (= start 90) (= end 100)))))))
    (is equal (list (list 0 90 :not-read tuatara.defaults::*between-parts*) '(90 100 :wordless "one octet repeated"))
        (laid '(90 100 :within "an end")))
    (is equal (list '(0 95 :read nil) (list 95 100 :not-read tuatara.defaults::*past-parts*)) (laid '(0 95 :read nil)))
    (is equal '((0 10 :read nil) (10 20 :not-read "b") (20 30 :wordless "c") (30 40 :not-read "what is left of a")
                (40 50 :not-read "d") (50 60 :read nil) (60 100 :not-read "what is left of a"))
        (laid '(0 100 :within "a") '(40 50 :within "d") '(5 30 :wordless "c") '(5 20 :not-read "b") '(0 10 :read nil)
              '(50 60 :read nil)))))

(defun told-or-shown (name octets)
  "Check that HIDDEN, a word that OCTETS, a file, holds once, is shown in its report, or in a stretch said not to be
read."
  (let ((at (tuatara.text:octets-search (tuatara.text:string-octets "HIDDEN") octets)))
    (multiple-value-bind (note stretches) (reported octets)
      (true (or (search "HIDDEN" note)
                (let ((stretch (find-if (lambda (s) (< (1- (first s)) at (second s))) stretches)))
                  (and (member (third stretch) '(:not-read :text)) (search "* Not read by Tuatara" note)
                       (search (fourth stretch) note))))
            "~a: ~a" name note))))

(define-test (metadata no-words-passed-over-in-silence)
  (let* ((word "HIDDEN words") (sound (mp3-sound-octets)) (packet *xmp-test-packet*)
         (bare (cl-ppcre:regex-replace-all "Ana Timaru" (subseq packet (search "<rdf:RDF" packet)
                                                                (+ 10 (search "</rdf:RDF>" packet)))
                                           "HIDDEN")))
    ;; words after the end of each kind of file
    (loop for (name octets) in (append (whole-samples) (sound-samples))
          do (told-or-shown (format nil "after the end: ~a" name) (octets-of octets word)))
    (loop for (name octets)
            in (list (list "IPTC in a JPEG" (jpeg-of (jpeg-iptc word)))
                     (list "another of Photoshop's resources"
                           (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0 "8BIM" 4 80 0 0 (be-octets 12 4) word)))
                     (list "a segment of no known program" (jpeg-of (jpeg-segment #xE7 word)))
                     (list "an APE tag" (octets-of sound (ape-tag "Title" word)))
                     (list "a second ID3 tag" (octets-of (id3-tag 3 '("TIT2" "Kea")) (id3-tag 3 (list "TIT2" word))
                                                         sound))
                     (list "words between two sounds" (octets-of (id3-tag 3 '("TIT2" "Kea")) sound word sound))
                     (list "ID3 after a FLAC" (octets-of (flac-of) (id3-end-tag word)))
                     (list "a FLAC after ID3" (octets-of (id3-tag 3 '("TIT2" "Kea")) (flac-of (flac-comment word))))
                     (list "a FLAC's block of a program's own" (flac-of (list 2 (octets-of "KEA!" word))))
                     (list "a FLAC's block of no known kind" (flac-of (list 77 (octets-of word))))
                     (list "udta" (film-of (box "udta" (box "©inf" (be-octets 12 2) (be-octets 0 2) word))))
                     (list "udta of 3GPP" (film-of (box "udta" (box "auth" 0 0 0 0 (be-octets #x15c7 2) word 0))))
                     (list "udta of no known item" (film-of (box "udta" (box "keaX" word))))
                     (list "a film's uuid" (octets-of (film-of) (box "uuid" (make-array 16 :initial-element 7) word)))
                     (list "a film's box of no known kind" (octets-of (film-of) (box "keaX" word)))
                     (list "a film's box free" (octets-of (film-of) (box "free" word)))
                     (list "a TIFF's second page" (pages-of word))
                     (list "RDF alone in a JPEG" (jpeg-of (jpeg-segment #xE1 "http://ns.adobe.com/xap/1.0/" 0 bare)))
                     (list "RDF alone in a PNG" (png-of (png-chunk "iTXt" (octets-of "XML:com.adobe.xmp" 0 0 0 0 0
                                                                                     bare))))
                     (list "RDF alone in a WebP"
                           (let ((data (octets-of "WEBP" "XMP " (le-octets (length bare) 4) bare
                                                  (if (oddp (length bare)) 0 #()))))
                             (octets-of "RIFF" (le-octets (length data) 4) data)))
                     (list "a GIF's block of a program's own"
                           (gif-of (octets-of #x21 #xFF 11 "KEASOFT1.0a" 12 word 0)))
                     (list "a GIF's text" (gif-of (octets-of #x21 1 12 (make-array 12 :initial-element 0) 12 word 0)))
                     (list "a PNG's text after its picture" (png-of (png-chunk "IDAT" (octets-of 1))
                                                                    (png-chunk "tEXt" (octets-of "Late" 0 word))))
                     (list "a PNG's chunk of no standard" (png-of (png-chunk "keAx" (octets-of word))))
                     (list "a PNG's language" (png-of (png-chunk "iTXt" (octets-of "Kea" 0 0 0 word 0 0 "x"))))
                     (list "a HEIF's box" (heif-of 3 1 "hvc1" (box "keaX" word))))
          do (told-or-shown name octets))))

(defparameter *mark* "HIDDEN: meet at dock 7 on Friday, bring the ledger."
  "Plain words, put where no reader looks.")

(defun mark-told-p (octets &optional (mark (octets-of *mark*)))
  "True when *MARK*, put as the octets MARK somewhere in OCTETS, a file, is shown in its report, some of it at least,
or lies in a stretch said not to be read."
  (let ((at (tuatara.text:octets-search mark octets)))
    (multiple-value-bind (note stretches) (reported octets)
      (or (search (subseq *mark* 14 30) note)
          (loop for (start end how) in stretches
                  thereis (and (member how '(:not-read :text)) (< start (+ at (length mark))) (> end at)
                               (search "* Not read by Tuatara" note)))))))

(defun mark-everywhere (name file &key (from 0) (to 112))
  "Check that *MARK* is told wherever it is put: FILE makes a file of the data given for the part NAME, zeros and
then the mark, from FROM zeros to TO of them."
  (let ((passed (loop for zeros from from to to
                      unless (mark-told-p (funcall file (octets-of (make-array zeros :initial-element 0) *mark*)))
                        collect zeros)))
    (false passed "~a: the mark after ~{~d~^, ~} octets is passed over" name passed)))

(define-test (metadata marks-in-tables-told)
  ;; every table named in the lists the readers go by, so that a new one is tried as well: words after its numbers, and
  ;; among them, at each place
  (loop for (type) in tuatara.defaults::*png-tables*
        do (mark-everywhere type (lambda (data) (png-of (png-chunk type data)))
                            ;; the numbers of colours are not looked through
                            :from (cond ((string= type "PLTE") 768) ((string= type "tRNS") 6) (t 0))
                            :to (if (string= type "PLTE") 770 40)))
  (dolist (type tuatara.defaults::*png-other-chunks*)
    (mark-everywhere type (lambda (data) (png-of (png-chunk type data))) :to 8))
  (loop for (type) in tuatara.defaults::*webp-tables*
        do (mark-everywhere type (lambda (data)
                                   (let ((data (octets-of "WEBP" type (le-octets (length data) 4) data
                                                          (if (oddp (length data)) 0 #()))))
                                     (octets-of "RIFF" (le-octets (length data) 4) data)))
                            :to 20))
  (dolist (type (append '("ftyp" "mvhd" "tkhd" "mdhd" "stsd" "hdlr" "dref" "free" "uuid")
                        tuatara.defaults::*mp4-holders* (mapcar #'first tuatara.defaults::*mp4-tables*)))
    (mark-everywhere type (lambda (data) (film-of (box type data)))))
  (dolist (type (append '("ftyp" "pitm" "auxC" "hdlr" "colr" "free") (mapcar #'first tuatara.defaults::*heif-tables*)))
    (mark-everywhere type (lambda (data) (heif-of 1 1 "hvc1" (box type data))) :to 40))
  (dolist (id (append '(1028 1033 1036 1050 1060 2000 2500 2999) (mapcar #'first tuatara.defaults::*photoshop-tables*)))
    (mark-everywhere (format nil "Photoshop's resource ~d" id)
                     (lambda (data)
                       (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0 "8BIM" (be-octets id 2) 0 0
                                              (be-octets (length data) 4) data)))
                     :to 32))
  (loop for type from 0 to 8
        do (mark-everywhere (format nil "a FLAC's block ~d" type)
                            (lambda (data) (flac-of (list type data))) :to 40))
  ;; segments of a JPEG, each after a table of its own form
  (loop for marker from #xC0 to #xFE
        ;; one table of nothing but zeros, whose numbers are not looked through
        for table = (case marker (#xDB 65) (#xC4 17) (#xCC 2))
        for zeros = (make-array 100 :element-type '(unsigned-byte 8) :initial-element 0)
        for end = (or table (tuatara.defaults::jpeg-table-end zeros marker 0 100) 0)
        unless (<= #xD0 marker #xDA)
          do (mark-everywhere (format nil "a JPEG's segment ~2,'0X" marker)
                              (lambda (data) (jpeg-of (jpeg-segment marker data)))
                              :from end :to (if table end (+ end 8))))
  ;; the tags of a picture that are tables, as octets and as wide numbers
  (dolist (tag tuatara.defaults::*exif-table-tags*)
    (loop for (type size) in '((1 1) (3 2) (4 4))
          ;; two tables of colours are not looked through as far as their colours go
          for from = (if (member tag '(320 301)) 24 0)
          do (mark-everywhere (format nil "the tag ~d of type ~d" tag type)
                              (lambda (data)
                                (let ((data (octets-of data (make-array (mod (- (length data)) 4) :initial-element 0))))
                                  (octets-of "II" 42 0 (le-octets 8 4)
                                             (tiff-directory `((256 3 1 2) (257 3 1 2)
                                                               (,tag ,type ,(floor (length data) size) 50)))
                                             data)))
                              :from from :to (+ from 8)))))

(define-test (metadata marks-after-texts-told)
  ;; a text that ends at its null and goes on after it, in every field that has a name
  (let* ((text (octets-of "Kea" 0 *mark*)) (sound (mp3-sound-octets))
         (wide-mark (apply #'octets-of (loop for c across *mark* collect 0 collect (char-code c))))
         (wide-text (octets-of 0 "K" 0 "e" 0 "a" 0 0 wide-mark)))
    (flet ((told (name octets) (true (mark-told-p octets) "~a" name))
           (exif (tag type data)
             (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                                    (tiff-directory (list (list tag type (length data) 26))) data)))
           (id3 (id data &key (version 3) (flags 0))
             (let ((tag (id3-tag version (list id (map 'string #'code-char data)))))
               (setf (aref tag 5) flags)
               (octets-of tag sound))))
      (loop for (tag . name) in tuatara.defaults::*exif-tags*
            do (dolist (type '(2 7 129))
                 (unless (and (= type 7) (<= #x9C9B tag #x9C9F)) (told name (exif tag type text))))
               (unless (<= #x9C9B tag #x9C9F) (told name (exif tag 7 (octets-of "ASCII" 0 0 0 text))))
               ;; one octet on, so that Windows' titles have them in their order
               (true (mark-told-p (exif tag 7 (subseq wide-text 1)) (subseq wide-mark 1)) "~a, wide" name))
      (loop for (id) in tuatara.defaults::*id3-frames*
            do (dolist (start (list (octets-of) (octets-of "eng" 0) (octets-of "a" 0)))
                 (if (= (length id) 3)
                     (let ((data (octets-of 0 start text)))
                       (told id (octets-of "ID3" 2 0 0 0 0 0 (+ 6 (length data)) id (be-octets (length data) 3) data
                                           sound)))
                     (loop for version in '(3 4)
                           ;; ID3-TAG writes the octet of the characters itself
                           do (told id (id3 id (octets-of start text) :version version))
                              (told id (id3 id (octets-of start text) :version version :flags #x80))))))
      (dolist (id '("TXXX" "WXXX" "WCOM" "GEOB" "UFID" "PRIV" "KEAX")) (told id (id3 id text)))
      (loop for (set) in tuatara.defaults::*iptc-names*
            for data = (octets-of #x1C 2 set (be-octets (length text) 2) text)
            do (told set (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0 "8BIM" 4 4 0 0 (be-octets (length data) 4) data
                                                (if (oddp (length data)) 0 #())))))
      (loop for (type . name) in tuatara.defaults::*mp4-items*
            do (told name (film-of (box "udta" (box type (be-octets (length text) 2) (be-octets 0 2) text))))
               (told name (film-of (box "udta" (box type 0 0 0 0 (be-octets #x15c7 2) text))))
               (loop for kind in '(0 1 2 13 21)
                     for data = (box "data" (be-octets kind 4) 0 0 0 0 (if (= kind 2) wide-text text))
                     do (true (mark-told-p (film-of (box "udta" (box "meta" 0 0 0 0 (box "ilst" (box type data)))))
                                           (octets-of (if (= kind 2) wide-mark *mark*)))
                              "~a of kind ~d" name kind)))
      (told "a comment" (jpeg-of (jpeg-segment #xFE text)))
      (told "a GIF's comment" (gif-of (octets-of #x21 #xFE (length text) text 0)))
      (dolist (type '("tEXt" "zTXt" "iTXt")) (told type (png-of (png-chunk type (octets-of "Title" 0 0 0 0 0 text)))))
      (told "a FLAC's comment" (flac-of (flac-comment (map 'string #'code-char (octets-of "TITLE=" text)))))
      (told "an APE item" (octets-of sound (ape-tag "Title" (map 'string #'code-char text)))))))

(define-test (metadata blanks-that-say-something-told)
  ;; one blank repeated is filling; two kinds may stand for the bits of a message
  (let ((bits (apply #'octets-of (loop for i below 100 collect (if (logbitp (mod i 7) 77) 9 32)))))
    (note-has (reported (octets-of (png-of) bits)) "100 octets from octet")
    (note-has (reported (octets-of (png-of) bits))
              "which are spaces, tabs and line ends mixed, which may say something")
    (dolist (octet '(0 32 255))
      (false (search "Not read" (reported (octets-of (png-of) (make-array 100 :initial-element octet))))))
    (note-has (reported (octets-of (mp3-sound-octets) "TAG" "Kea" 0 (subseq bits 0 26)
                                   (make-array 95 :initial-element 0)))
              "what follows the end of the text of Title (ID3v1)")
    ;; the line end of a document's last line
    (dolist (end '(#() #(10) #(13) #(13 10)))
      (false (search "last end mark" (reported (octets-of "%PDF-1.4" 10 "trailer<<>>" 10 "%%EOF" end)))))
    (note-has (reported (octets-of "%PDF-1.4" 10 "trailer<<>>" 10 "%%EOF" 10 bits)) "what follows the last end mark")))

(define-test (metadata places-said-are-the-files-own)
  ;; what is read from a copy, its pieces joined, put right or unpacked, is told where the file has it
  (flet ((at (octets word)
           ;; the place said of WORD, which is told of and begins at the one W in OCTETS
           (note-has (reported octets)
                     (cl-ppcre:scan-to-strings (format nil "~s, [0-9] octets? from octet ~:d" word
                                                       (position (char-code #\W) octets))
                                               (reported octets)))))
    (at (gif-of (octets-of #x21 #xFE 7 "Kea" 0 "Wek" 1 "a" 0)) "Weka")
    (at (gif-of (octets-of #x21 #xFE 2 "Ke" 6 "a" 0 "Weka" 0)) "Weka")
    ;; a tag written unsynchronised: a null after each octet of 255
    (let* ((tag (id3-tag 3 '("TIT2" "Kea") (list "TCOM" (format nil "Kiwi~c~c" (code-char 255) (code-char 1)))
                         (list "COMM" (format nil "eng~cKea~cWeka" #\Nul #\Nul))))
           (at (1+ (position 255 tag))))
      (setf (aref tag 5) #x80)
      (incf (aref tag 9))
      (at (octets-of (subseq tag 0 at) 0 (subseq tag at) (mp3-sound-octets)) "Weka"))
    ;; IPTC in two segments of a JPEG
    (let* ((data (octets-of #x1C 2 120 (be-octets 8 2) "Kea" 0 "Weka"))
           (all (octets-of "8BIM" 4 4 0 0 (be-octets 13 4) data 0)))
      (at (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0 (subseq all 0 15)) (jpeg-segment #xFE "Tui")
                   (jpeg-segment #xED "Photoshop 3.0" 0 (subseq all 15)))
          "Weka"))
    (let ((packed (tuatara.io::deflate (octets-of "Kea" 0 "Weka"))))
      (note-has (reported (png-of (png-chunk "zTXt" (octets-of "Title" 0 0 packed))))
                "\"Weka\", 4 octets, which are not read, in what is packed at octet 48"))))

(define-test (metadata encoder-named-whole)
  ;; LAME's name has nine characters and numbers after them; another's goes on to its end
  (loop for (kept said) in '(("Lavc63.1.103" "Lavc63.1.103") ("LAME3.100kkk" "LAME3.100"))
        for sound = (mp3-sound-octets)
        do (replace sound (octets-of kept) :start1 40)
           (true (cl-ppcre:scan (format nil "~a(?![\\w.])" (cl-ppcre:quote-meta-chars said)) (reported sound))
                 "~a in ~a" said (reported sound))))

(define-test (metadata lines-of-an-honest-file)
  ;; a photograph's own notes and colours are one line, under one heading; what a file begins as is not told of itself
  (let* ((note-text (make-string 200 :initial-element #\k))
         (exif (octets-of "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                          (tiff-directory '((#x9286 7 3 0) (#x927C 7 200 50) (#xC4A5 7 40 250))) note-text
                          (make-array 40 :initial-element 7)))
         (note (reported (jpeg-of (jpeg-segment #xE1 exif)
                                  ;; the lines of spaces that a program leaves to write in later
                                  (jpeg-segment #xE1 "http://ns.adobe.com/xap/1.0/" 0 *xmp-test-packet*
                                                (format nil "~20@{~99a~%~:*~}" ""))
                                  (jpeg-segment #xE2 "ICC_PROFILE" 0 1 1 (make-array 300 :initial-element 3))))))
    (is = 1 (cl-ppcre:count-matches "- Not read ::" note) "~a" note)
    (false (search "Damaged" note)))
  (let ((note (reported (octets-of "%PDF-1.4" 10 "1 0 obj<</Title(Kea)>>endobj" 10 "trailer<</Info 1 0 R>>" 10
                                   "%%EOF" 10))))
    (is = 1 (cl-ppcre:count-matches "- Not read ::" note) "~a" note)
    (false (search "begin" (subseq note (search "Not read" note))) "~a" note))
  ;; what is broken has a heading of its own
  (let ((note (reported (subseq (png-of (png-chunk "keAx" (octets-of *mark*))) 0 80))))
    (note-has note "* Damaged")
    (note-has note "* Not read by Tuatara")))

(define-test (metadata kinds-with-no-reader-said)
  (loop for (octets words) in (list (list (octets-of "RIFF" (le-octets 4 4) "WAVE") "WAV audio")
                                    (list (octets-of "OggS" 0 2 (make-array 40 :initial-element 0)) "Ogg data")
                                    (list (octets-of "II" 43 0 8 0 0 0 (make-array 40 :initial-element 0)) "BigTIFF")
                                    (list (octets-of "MM" 0 43 0 8 0 0 (make-array 40 :initial-element 0)) "BigTIFF")
                                    (list (octets-of 1 2 3 0 0 7 200 (make-array 40 :initial-element 1))
                                          "a kind not told by its contents"))
        for note = (reported octets)
        do (note-has note "Tuatara does not read this kind of file's metadata")
           (note-has note words))
  ;; text says nothing of itself
  (is string= "" (reported (octets-of "Kea and weka")))
  ;; a sound is told by what comes after its ID3 tag
  (flet ((kind (octets) (nth-value 1 (tuatara.io:octets-kind octets))))
    (is eq :flac (kind (octets-of (id3-tag 3 '("TIT2" "Kea")) (flac-of))))
    (is eq :mp3 (kind (octets-of (id3-tag 3 '("TIT2" "Kea")) (mp3-sound-octets))))))

(define-test (metadata honest-exif-not-called-damaged)
  ;; as exiftool reads them, with no warning
  (flet ((exif (tags after &key (left-out 0))
           (let ((directory (tiff-directory tags)))
             (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                                    (subseq directory 0 (- (length directory) left-out)) after))))
         (honest (octets text)
           (let ((note (said-of octets)))
             (note-has note text)
             (false (cl-ppcre:scan "(?i)damaged:? ?:|damaged or cut|unusual" note) "~a" note))))
    ;; a program that writes one directory and leaves out the place of the next, or writes half of it
    (dolist (left-out '(4 2))
      (honest (exif '((#x112 3 1 6) (#x128 3 1 2)) #() :left-out left-out) "- Orientation :: 6"))
    ;; text in UTF-8 as EXIF 3.0 has it
    (honest (exif '((#x10E 129 5 26)) (octets-of "K" #xC4 #x93 "a" 0)) (format nil "- ImageDescription :: Kēa"))
    ;; a thumbnail taken out by giving it no octets
    (honest (jpeg-of (exif-segment 1 :thumbnail-size 0)) "- Thumbnail :: none")
    ;; a value of no numbers
    (dolist (type '(3 5 10))
      (honest (exif `((#x112 3 1 6) (#x9201 ,type 0 0)) #()) "- ShutterSpeedValue :: (blank)"))))

(define-test (metadata user-comment-in-the-files-order)
  ;; a comment in UTF-16 is in the order of the EXIF it stands in, or in that its mark tells
  (flet ((note (big order &key (mark #()) (text "Kea, 3 weka"))
           (let* ((words (loop for c across text for code = (char-code c)
                               collect (if (eq order :big) (be-octets code 2) (le-octets code 2))))
                  (data (octets-of "UNICODE" 0 mark (apply #'octets-of words))))
             (flet ((int (n size) (if big (be-octets n size) (le-octets n size))))
               (reported (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 (if big "MM" "II") (int 42 2) (int 8 4)
                                                (int 1 2) (int #x8769 2) (int 4 2) (int 1 4) (int 26 4) (int 0 4)
                                                (int 1 2) (int #x9286 2) (int 7 2) (int (length data) 4) (int 44 4)
                                                (int 0 4) data)))))))
    (dolist (text (list "Kea, 3 weka" (map 'string #'code-char '(#x4E2D #x6587 #x5B57 #x3002 #x4E00))
                        (map 'string #'code-char '(#x43A #x435 #x430 #x20 #x448))))
      (loop for (big order) in '((t :big) (nil :little))
            for said = (note big order :text text)
            do (note-has said (format nil "- UserComment :: ~a~%" text))))
    (note-has (note t :little :mark #(#xFF #xFE)) (format nil "- UserComment :: Kea, 3 weka~%"))
    (note-has (note nil :big :mark #(#xFE #xFF)) (format nil "- UserComment :: Kea, 3 weka~%"))
    ;; a program that wrote the other order
    (loop for (big order) in '((t :little) (nil :big))
          do (note-has (note big order)
                       (format nil "- UserComment :: Kea, 3 weka (taken as UTF-16, ~
                                    the ~:[most~;least~] significant octet first"
                               big))))
  ;; Windows' own titles are in one order whatever the EXIF's
  (note-has (reported (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "MM" 0 42 (be-octets 8 4) (be-octets 1 2)
                                             (be-octets #x9C9B 2) (be-octets 1 2) (be-octets 8 4) (be-octets 26 4)
                                             (be-octets 0 4) "K" 0 "e" 0 "a" 0 0 0)))
            (format nil "- XPTitle :: Kea~%")))

(define-test (metadata tables-as-long-as-their-picture)
  ;; honest ones, of the length their format and their picture give them: nothing is said
  (flet ((quiet (name octets)
           (let ((note (reported octets))) (false (cl-ppcre:scan "Not read|Damaged|Unusual" note) "~a: ~a" name note))))
    (loop for (type size) in '(("PLTE" 768) ("tRNS" 6) ("bKGD" 6) ("sBIT" 3) ("cHRM" 32) ("gAMA" 4) ("pHYs" 9)
                               ("sRGB" 1))
          do (quiet type (png-of (png-chunk type (make-array size :initial-element 1)))))
    (quiet "strips" (octets-of "II" 42 0 (le-octets 12 4) 1 2 3 4
                               (tiff-directory '((256 3 1 2) (257 3 1 2) (258 3 1 8) (262 3 1 1) (273 4 1 8)
                                                 (279 4 1 4)))))
    ;; a strip longer than its picture
    (note-has (reported (octets-of "II" 42 0 (le-octets 16 4) 1 2 3 4 "kiwi"
                                   (tiff-directory '((256 3 1 2) (257 3 1 2) (258 3 1 8) (262 3 1 1) (273 4 1 8)
                                                     (279 4 1 8)))))
              "what stands after a strip's pixels, 4 octets from octet 12")
    (loop for (type . data) in (list (list "stts" (be-octets 1 4) (be-octets 3 4) (be-octets 9 4))
                                     (list "stsz" (be-octets 0 4) (be-octets 1 4) (be-octets 9 4))
                                     (list "stco" (be-octets 1 4) (be-octets 9 4))
                                     (list "elst" (be-octets 1 4) (be-octets 3 4) (be-octets 0 4) 0 1 0 0))
          do (quiet type (film-of (apply #'box type 0 0 0 0 data))))))

(define-test (metadata sizes-said-are-the-files-own)
  (flet ((exif (tag type count &rest data)
           (reported (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                                            (tiff-directory (list (list tag type count 26)))
                                            (apply #'octets-of data)))))
         (a (count) (make-string count :initial-element #\a)))
    (note-has (exif #x927C 7 20000 (a 20000)) "- MakerNote :: 20,000 octets")
    (note-has (exif #x10E 2 4507 (a 4506) 0) "characters of a text of 4,507 octets")
    (note-has (exif #x10E 2 4507 (a 4506) 0) "- Not read :: the rest of ImageDescription")
    (note-has (exif #x9999 3 100 (make-array 200 :initial-element 1)) "(the first 64 of 100 numbers)"))
  (let ((note (reported (octets-of (id3-tag 3 (list "TIT2" (make-string 6000 :initial-element #\l)))
                                   (mp3-sound-octets)))))
    (note-has note "- Not read :: the rest of the frame TIT2")
    (note-has (reported (gif-of (gif-xmp (cl-ppcre:regex-replace "Ana Timaru" *xmp-test-packet*
                                                                 (make-string 3000 :initial-element #\x)))))
              "(the start of a text of more than 2,000 characters)")
    (false (search "of 4,09" note))))

;;; What a report costs

(defun extended-xmp-segment (number claimed)
  "A JPEG's segment holding one octet of a split XMP packet, named NUMBER, that is CLAIMED to have so many."
  (jpeg-segment #xE1 "http://ns.adobe.com/xmp/extension/" 0 (format nil "~32,'0d" number) (be-octets claimed 4)
                (be-octets 0 4) "x"))

(define-test (metadata report-costs-no-more-than-its-room)
  (flet ((cost (octets &optional (kind nil given))
           (let* ((octets (coerce octets 'tuatara.text:octets)) (before (bytes-consed)))
             (if given (tuatara:octets-metadata octets kind) (reported octets))
             (- (bytes-consed) before))))
    ;; pieces of split packets that claim 4 MB each, and packed ones of 4 MB: the first few, whatever is claimed
    (true (< (cost (apply #'jpeg-of (loop for i below 300 collect (extended-xmp-segment i (* 4 1024 1024)))))
             (* 40 1024 1024)))
    (let* ((packed (tuatara.io::deflate (make-array (* 4 1024 1024) :element-type '(unsigned-byte 8)
                                                                    :initial-element 32)))
           (chunk (png-chunk "iTXt" (octets-of "XML:com.adobe.xmp" 0 1 0 0 0 packed))))
      (true (< (cost (apply #'png-of (loop repeat 100 collect chunk)))
               ;; four of them are unpacked and read as text
               (* 200 1024 1024))))
    ;; many small parts, each of which might have more: a file of 2 to 3 MB costs no more than some times its size
    (flet ((times (count &rest part)
             (loop with one = (apply #'octets-of part) with size = (length one)
                   with all = (make-array (* count size) :element-type '(unsigned-byte 8))
                   for at from 0 below (length all) by size
                   do (replace all one :start1 at)
                   finally (return all)))
           (cheap (name most octets) (let ((made (cost octets))) (true (< made most) "~a: ~:d octets made" name made))))
      (cheap "GIF comments" (* 500 1024 1024) (gif-of (times 700000 #x21 #xFE 0)))
      (cheap "Photoshop's resources" (* 60 1024 1024)
             (apply #'jpeg-of (make-list 40 :initial-element
                                         (jpeg-segment #xED "Photoshop 3.0" 0
                                                       (times 5400 "8BIM" (be-octets 1050 2) 0 0 (be-octets 0 4))))))
      (cheap "a film's samples" (* 90 1024 1024)
             (film-of (box "trak" (box "mdia" (box "hdlr" 0 0 0 0 (be-octets 0 4) "vide" (be-octets 0 12) "k" 0)
                                       (box "minf"
                                            (box "stbl"
                                                 (box "stsc" 0 0 0 0 (be-octets 1 4) (be-octets 1 4) (be-octets 1 4)
                                                      (be-octets 1 4))
                                                 (box "stsz" (be-octets 0 8) (be-octets 300000 4)
                                                             (times 300000 0 0 0 1))
                                                 (box "stco" 0 0 0 0 (be-octets 300000 4)
                                                      (times 300000 0 0 0 5)))))))))
    ;; sizes far larger than the file, in every place of four octets of each file: none is made room for
    (loop for (name octets) in (append (whole-samples) (sound-samples))
          for kind = (nth-value 1 (tuatara.io:octets-kind (coerce octets 'tuatara.text:octets)))
          for most = (loop for claimed in '(#x7FFFFFFF #x7F000000 #x0000007F #x00FFFFFF)
                           maximize (loop for at from 0 to (- (length octets) 4) by 2
                                          maximize (let ((changed (copy-seq octets)))
                                                     (replace changed (be-octets claimed 4) :start1 at)
                                                     (cost changed kind))))
          do (true (< most (* 24 1024 1024)) "~a: ~:d octets made" name most))))

(define-test (metadata report-stops-when-its-room-is-spent)
  ;; the rest of the file is then said not to be read
  (let* ((tuatara.defaults::*report-most-octets* 20000)
         (words (make-string 900 :initial-element #\a))
         (note (reported (apply #'png-of
                                (loop for i below 60
                                      collect (png-chunk "tEXt" (octets-of (format nil "Text ~d" i) 0 words)))))))
    (note-has note "- Text 1 ::")
    (note-has note "stopped there")
    (note-has note "- Not read :: the text Text "))
  ;; Photoshop's resources past the most gone through
  (let ((tuatara.defaults::*photoshop-resources-most* 5))
    (note-has (reported (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0
                                               (apply #'octets-of
                                                      (loop repeat 9 collect (octets-of "8BIM" 4 4 0 0 0 0 0 0))))))
              "are more than 5"))
  (let ((tuatara.defaults::*report-most-steps* 3))
    (note-has (reported (jpeg-of (jpeg-segment #xFE "Kea") (jpeg-segment #xFE "Tui"))) "made of more parts than"))
  ;; what the clock cuts says so
  (let ((tuatara.defaults::*report-most-seconds* -1))
    (note-has (reported (png-of (png-chunk "tEXt" (octets-of "Kea" 0 "words")))) "was cut by time")))

(define-test (metadata report-the-same-on-a-slower-machine)
  ;; a file that takes about a second, read again with a clock ten times as fast, and one cut for its many parts
  (let ((octets (gif-of (loop with all = (make-array 12000000 :element-type '(unsigned-byte 8) :initial-element 0)
                              for at from 0 below (length all) by 3
                              do (setf (aref all at) #x21 (aref all (1+ at)) #x55)
                              finally (return all)))))
    (flet ((slower ()
             (sb-int:encapsulate 'get-internal-real-time 'fast (lambda (function) (* 10 (funcall function))))
             (unwind-protect (reported octets) (sb-int:unencapsulate 'get-internal-real-time 'fast))))
      (let ((note (reported octets)))
        (is equal note (slower))
        (false (search "stopped there" note)))
      (let ((tuatara.defaults::*report-most-steps* 1000000))
        (let ((note (reported octets)))
          (note-has note "made of more parts than")
          (is equal note (slower)))))))

(define-test (metadata xmp-marks-in-linear-time)
  ;; marks with no end to them: four times the octets take about four times as long
  (flet ((seconds (text count)
           (let* ((word (tuatara.text:string-octets text)) (size (length word))
                  (octets (make-array (+ 13 (* size count)) :element-type '(unsigned-byte 8))))
             (replace octets (octets-of "GIF89a" 1 0 1 0 0 0 0))
             (dotimes (i count) (replace octets word :start1 (+ 13 (* i size))))
             (let ((start (get-internal-real-time)))
               (tuatara:octets-metadata octets :gif)
               (/ (- (get-internal-real-time) start) 1.0 internal-time-units-per-second)))))
    (measures :time)
    (dolist (text '("<xmpmeta" "<?xpacket b" "http://www.w3.org/1999/02/22-rdf-syntax-ns#"))
      (let ((taken (seconds text (floor 4000000 (length text)))))
        (true (< taken 5) "4 MB of ~a: ~,2f s" text taken)))))

(define-test (metadata photoshop-resources-of-very-many-segments-are-read)
  ;; on a thread with a stack of the usual size: a segment for each argument of a call would not fit there
  (let ((octets (make-array 300000 :element-type '(unsigned-byte 8) :initial-element 0))
        (segments (loop for i below 300000 collect (cons i (1+ i)))))
    (is = 300000 (sb-thread:join-thread
                  (sb-thread:make-thread
                   (lambda () (length (nth-value 1 (tuatara.defaults::photoshop-resources octets segments)))))
                  :default nil))))
