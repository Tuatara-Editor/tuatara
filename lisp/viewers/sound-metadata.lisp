;;;; lisp/viewers/sound-metadata.lisp --- What a sound file says of itself: MP3's and FLAC's tags.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Tags of three kinds stand before and after the sound of an MP3 or a FLAC,
;;;; more than one of a kind at times: ID3 of version 2 and of version 1, and
;;;; APE. Those at the end are found first, from the last octet back, then those
;;;; at the start, and between them the sound is walked, frame by frame in an MP3,
;;;; so that anything put among it is told of (ACCOUNT-FOR).

(in-package #:tuatara.defaults)

;;; ID3 of version 2

(defparameter *id3-frames*
  '(("TIT2" . "Title") ("TPE1" . "Artist") ("TALB" . "Album") ("TYER" . "Year") ("TDRC" . "Recorded") ("TCON" . "Genre")
    ("TRCK" . "Track") ("TENC" . "Encoded by") ("TSSE" . "Encoder settings") ("TCOP" . "Copyright")
    ("TPE2" . "Album artist") ("TCOM" . "Composer") ("TDEN" . "Encoded") ("TDTG" . "Tagged") ("TLEN" . "Length (ms)")
    ("COMM" . "Comment") ("USLT" . "Lyrics") ("APIC" . "Picture") ("TT2" . "Title") ("TP1" . "Artist") ("TAL" . "Album")
    ("TYE" . "Year") ("COM" . "Comment") ("PIC" . "Picture") ("TEN" . "Encoded by") ("TSS" . "Encoder settings"))
  "The names of an MP3's ID3 frames, by their ids.")

(defun id3-encoding (number)
  "The encoding, as LIKELY-TEXT takes it, of the texts of an ID3 frame that say they
are of NUMBER: Latin-1, UTF-16 with its mark, UTF-16 without, UTF-8."
  (case number (1 :utf-16le) (2 :utf-16be) (3 :utf-8) (t :latin-1)))

(defun id3-split (octets start end encoding)
  "Where the first string of ENCODING in OCTETS from START below END ends,
and where the next begins, past its null (NUL) (two octets wide in UTF-16)."
  (let* ((wide (member encoding '(1 2))) (stop (text-end octets start end wide)))
    (if (= stop end) (values end end) (values stop (+ stop (if wide 2 1))))))

(defun id3-values (octets start end encoding name)
  "The values of the ID3 text frame of ENCODING, its number, in OCTETS from START
below END, joined by /: a frame of version 2.4 keeps several (two artists) apart
by a null (NUL), and one after the last ends it. When the octets are of another
encoding than that they are one text, and what follows it is told as left (LEAVE-TEXT),
NAME being the frame in words."
  (let ((named (id3-encoding encoding)))
    (multiple-value-bind (text stop found doubt) (likely-text octets start end named)
      (if (and found (not (eq (null (wide-encoding-p found)) (null (wide-encoding-p named)))))
          (let ((more (position 0 octets :start stop :end end :test #'/=)))
            (account-for start (or more end) :read)
            (when more (leave-text octets more end (format nil "what follows the end of the text of ~a" name)))
            (format nil "~a~@[~a~]" text doubt))
          (progn (account-for start end :read)
                 (format nil "~{~a~^/~}"
                         (loop with at = start
                               while (< at end)
                               collect (multiple-value-bind (stop next) (id3-split octets at end encoding)
                                         (prog1 (likely-words octets at stop named) (setf at next))))))))))

(defun id3-synchsafe (octets at)
  "The number ID3 writes synchsafe in the four octets of OCTETS from AT, seven
bits in each."
  (loop for i from 0 below 4 sum (ash (logand (aref octets (+ at i)) #x7F) (* 7 (- 3 i)))))

(defun id3-frame-words (id octets start end)
  "What the frame ID of an ID3 tag, its data in OCTETS from START below END, says
in words: its text, or how much it holds; accounted for (ACCOUNT-FOR), as is what
of it is not read. A second value gives its language when it is not English."
  (let* ((name (format nil "the frame ~a" id)) (encoding (if (< start end) (aref octets start) 0))
         ;; a text no longer than *METADATA-TEXT-MOST* octets is made into a string
         (cut (min end (+ start 4 *metadata-text-most*))) (whole (and (< cut end) (- end start))))
    (labels ((is (&rest ids) (member id ids :test #'string=))
             (words (text) (if (zerop (length text)) "(blank)" (text-words text whole)))
             (text (from)
               ;; to its end, and more after that is told
               (kept-words octets from end name :encoding (id3-encoding encoding)))
             (listed (from)
               ;; every one of the texts there, of which version 2.4 may keep several
               (account-for from cut :within name)
               (account-for cut end :not-read (format nil "the rest of ~a" name))
               (id3-values octets from cut encoding name))
             (called (from)
               ;; what a text is called, before it, and where that begins
               (multiple-value-bind (stop next) (id3-split octets from cut encoding)
                 (account-for from next :read)
                 (values (likely-words octets from stop (id3-encoding encoding)) next))))
      (cond ((= start end) "(blank)")
            ((not (report-room-p (+ 512 (min (- end start) *metadata-text-most*))))
             (account-for start end :not-read name)
             nil)
            ((is "TXXX" "WXXX" "TXX" "WXX")
             (account-for start (1+ start) :read)
             (multiple-value-bind (called next) (called (1+ start))
               (format nil "~a: ~a" called
                       (if (char= (char id 0) #\W)
                           (cdr (text-field name octets next end))
                           (words (listed next))))))
            ((char= (char id 0) #\T)
             (account-for start (1+ start) :read)
             (words (listed (1+ start))))
            ((char= (char id 0) #\W) (cdr (text-field name octets start end)))
            ((is "COMM" "USLT" "COM" "ULT")
             ;; a frame too short for its language is read as empty
             (let ((from (min (+ start 4) end))
                   (language (latin-1-text octets (min end (1+ start)) (min end (+ start 4)))))
               (account-for start from :read)
               (multiple-value-bind (called next) (called (min from cut))
                 (values (format nil "~:[~a: ~;~*~]~a" (zerop (length called)) called (text next))
                         (and (not (member (string-downcase (string-right-trim '(#\Nul #\Space) language))
                                           '("eng" "und" "xxx" "") :test #'string=))
                              language)))))
            ((is "APIC" "PIC") (account-for start end :not-read "a picture kept in its ID3 tag")
             (format nil "~:d octets of a picture kept inside it (not read)" (- end start)))
            ((is "PRIV" "UFID" "UFI")
             ;; its owner, then its data: the data's size counted from the owner's end
             (multiple-value-bind (stop next) (id3-split octets start end 0)
               (account-for start (min next cut) :read)
               (account-for (min next cut) end :not-read (format nil "the data of ~a" name))
               (format nil "~a: ~:d octets (not read)"
                       (likely-words octets start (min stop cut) :latin-1) (- end next))))
            (t (account-for start end :not-read name)
               (format nil "~:d octets (not read)" (- end start)))))))

(defun call-with-synchronised (function octets start end)
  "Call FUNCTION with the octets of the ID3 tag, or the frame of one, in OCTETS
from START below END, each FF 00 in it put back as the FF it stands for, as the
part being read (READING-PART), whose places are told as the file has them.
Returns its values, or NIL when the report has no room for the octets."
  (when (report-room-p (- end start))
    (let ((out (make-array (- end start) :element-type '(unsigned-byte 8))) (count 0)
          ;; where in OCTETS every 4,096th octet of OUT stands
          (places (make-array (1+ (ceiling (- end start) 4096)) :element-type 'fixnum :initial-element start)))
      (declare (type fixnum count start end) (type tuatara.text:octets octets))
      (flet ((left-out-p (i) (and (zerop (aref octets i)) (> i start) (= #xFF (aref octets (1- i))))))
        (loop for i of-type fixnum from start below end
              do (unless (left-out-p i)
                   (when (zerop (mod count 4096)) (setf (aref places (floor count 4096)) i))
                   (setf (aref out count) (aref octets i))
                   (incf count)))
        (flet ((place (at)
                 (multiple-value-bind (known more) (floor at 4096)
                   (loop with i of-type fixnum = (aref places known)
                         while (and (plusp more) (< (1+ i) end))
                         do (incf i)
                            (unless (left-out-p i) (decf more))
                         finally (return i)))))
          (let ((base (or (second *part-read*) 0)) (out (subseq out 0 count)))
            (reading-part ((first *part-read*)
                           :base (lambda (start end)
                                   (list (cons (+ base (place start)) (+ base 1 (place (1- end)))))))
              (part-ended :whole)
              (funcall function out))))))))

(defun id3-tag-end (octets at)
  "Where the ID3 tag of version 2 that begins at AT in OCTETS says it ends, past
what is there or not, its footer with it; NIL when none begins there."
  (when (and (tuatara.text:octets-at-p octets "ID3" at) (<= (+ at 10) (length octets)) (<= 2 (aref octets (+ at 3)) 4)
             (loop for k from 6 to 9 always (< (aref octets (+ at k)) 128)))
    (+ at 10 (id3-synchsafe octets (+ at 6)) (if (logtest #x10 (aref octets (+ at 5))) 10 0))))

(defun id3-frame-size (octets at end)
  "The size of the frame at AT of the ID3 tag of version 2.4 that ends at END in
OCTETS: four numbers of seven bits, or as version 2.3 writes it, which some
programs (iTunes) did in tags of 2.4, when only so a frame, or the filling, comes
after it."
  (flet ((fits (size)
           (let ((next (+ at 10 size)))
             (or (= next end)
                 (and (< next end)
                      (or (zerop (aref octets next))
                          (and (<= (+ next 10) end)
                               (loop for i from next below (+ next 4)
                                     always (let ((char (code-char (aref octets i))))
                                              (or (char<= #\A char #\Z) (char<= #\0 char #\9)))))))))))
    (let ((seven (id3-synchsafe octets (+ at 4))) (eight (octets-integer octets (+ at 4) 4 :big-endian t)))
      (cond ((or (= seven eight) (fits seven) (not (fits eight))) seven)
            (t (part-ended :unusual at "gives the size of a frame as version 2.3 does, not as its own, 2.4")
               eight)))))

(defun id3-frame-field (major flags id octets data end)
  "The field of the frame ID of an ID3 tag of version 2.MAJOR, FLAGS its second
octet of flags, its data in OCTETS from DATA below END; NIL when the report has no
room for it."
  (let ((label (or (cdr (assoc id *id3-frames* :test #'string=)) id))
        (packed (logtest flags (if (= major 4) #x0C #xC0))))
    (flet ((field (octets start end)
             (multiple-value-bind (words language) (id3-frame-words id octets start end)
               (and words (cons (format nil "~a~@[ (~a)~]" label language) words)))))
      (cond ((and packed (>= major 3))
             (account-for data end :not-read (format nil "the frame ~a, packed or encrypted" id))
             (cons label (format nil "~:d octets, packed or encrypted (not read)" (- end data))))
            (t
             ;; the number of a group, and how long the data is once put right, come before the data
             (let ((from (min end (+ data (case major
                                            (4 (+ (if (logtest flags #x40) 1 0) (if (logtest flags 1) 4 0)))
                                            (3 (if (logtest flags #x20) 1 0))
                                            (t 0))))))
               (account-for data from :read)
               (if (and (= major 4) (logtest flags 2))
                   (call-with-synchronised (lambda (octets) (field octets 0 (length octets))) octets from end)
                   (field octets from end))))))))

(defun id3-frames (octets p stop major synchronise)
  "The fields of the frames in OCTETS from P below STOP of an ID3 tag of version
2.MAJOR; with SYNCHRONISE, for a tag of 2.4 that says so of all its frames, each
is put right before it is read."
  (let ((fields '()) (id-size (if (= major 2) 3 4)) (header (if (= major 2) 6 10)))
    (loop for count from 0
          while (and (<= (+ p header) stop) (not (report-spent-p)))
          do (let* ((id (octets-text octets p (+ p id-size)))
                    (length (case major
                              (2 (octets-integer octets (+ p 3) 3 :big-endian t))
                              (4 (id3-frame-size octets p stop))
                              (t (octets-integer octets (+ p 4) 4 :big-endian t))))
                    (data (+ p header)) (end (+ data length)))
               (when (or (zerop (length id)) (not (alphanumericp (char id 0))))
                 ;; octets of zero after the last frame fill the tag up
                 (when (find 0 octets :start p :end stop :test #'/=)
                   (part-ended :damaged p "has no frame where one should stand"))
                 (return))
               (when (> end stop)
                 (part-ended :outside p "has a frame that runs past its end, ~a" id)
                 (return))
               (when (= count *metadata-most-fields*)
                 (push (cons "Not listed" "the frames after these (*metadata-most-fields*)") fields)
                 (return))
               (account-for p data :read)
               (let ((field (id3-frame-field major
                                             (logior (if (= major 2) 0 (aref octets (+ p 9))) (if synchronise 2 0))
                                             id octets data end)))
                 (if field (push field fields) (return)))
               (setf p end)))
    (nreverse fields)))

(defun id3-tag-section (octets at end name)
  "The section of the note for the ID3 tag of version 2 in OCTETS from AT below
END, or as much of it as is there, NAME in what is said of it. A tag written
unsynchronised, so that nothing in it looks like sound, is put right first."
  (account-for at end :within name)
  (reading-part (name)
    (part-ended :whole)
    (let* ((major (aref octets (+ at 3))) (flags (aref octets (+ at 5))) (there (min end (length octets)))
           (footer (if (and (logtest flags #x10) (= there end)) 10 0)) (unsynchronised (logtest flags #x80)))
      (when (> end (length octets))
        (part-ended :outside at "names ~:d octets, more than there are" (- end at 10)))
      (account-for at (+ at 10) :read)
      (account-for (- there footer) there :read)
      (flet ((frames (octets p stop)
               ;; an extended header: its size leaves out its own four octets in version 2.3, and is
               ;; synchsafe and takes them in from 2.4
               (when (and (logtest flags #x40) (>= major 3) (<= (+ p 4) stop))
                 (let ((from p))
                   (setf p (min stop (+ p (if (= major 3)
                                              (+ 4 (octets-integer octets p 4 :big-endian t))
                                              (id3-synchsafe octets p)))))
                   (account-for-table octets from p (if (= major 3) 14 nil) "the further header of its ID3 tag")))
               (id3-frames octets p stop major (and unsynchronised (= major 4)))))
        (list (metadata-section (if (zerop at) "ID3 tags" (format nil "ID3 tags (at octet ~:d)" at))
                                (if (and unsynchronised (< major 4))
                                    (call-with-synchronised (lambda (octets) (frames octets 0 (length octets)))
                                                            octets (+ at 10) there)
                                    (frames octets (+ at 10) (- there footer)))))))))

;;; Tags at the end: ID3 of version 1, and APE

(defun id3v1-section (octets at)
  "The section of the note for the ID3 tag of version 1, 128 octets, in OCTETS from AT."
  (account-for at (+ at 3) :read)
  (account-for (+ at 127) (+ at 128) :read)
  (list (metadata-section
         "ID3 tag of version 1"
         (append
          (loop for (label start width) in '(("Title (ID3v1)" 3 30) ("Artist (ID3v1)" 33 30) ("Album (ID3v1)" 63 30)
                                             ("Year (ID3v1)" 93 4) ("Comment (ID3v1)" 97 30))
                for from = (+ at start)
                for to = (+ from width)
                ;; a comment of 28 characters leaves room for a null and the number of the track
                for track = (and (= start 97) (zerop (aref octets (- to 2))) (plusp (aref octets (1- to)))
                                 (not (find-if #'plusp octets :end (- to 2)
                                                              :start (or (position 0 octets :start from :end to) to))))
                do (when track (account-for (- to 2) to :read))
                collect (text-field label octets from (if track (- to 2) to) :encoding :latin-1)
                when track collect (cons "Track (ID3v1)" (princ-to-string (aref octets (1- to)))))
          (unless (= 255 (aref octets (+ at 127)))
            (list (cons "Genre (ID3v1)" (format nil "number ~d" (aref octets (+ at 127))))))))))

(defun ape-tag-section (octets at end)
  "The section of the note for the APE tag in OCTETS from AT below END: its items,
each a name and a text, those of other data told by their size."
  (account-for at end :within "the APE tag")
  (reading-part ("the APE tag")
    (part-ended :whole)
    (let ((fields '()) (p at) (stop (- end 32)))
      (when (tuatara.text:octets-at-p octets "APETAGEX" at) (account-for at (+ at 32) :read) (incf p 32))
      (account-for stop end :read)
      (loop repeat (1+ *metadata-most-fields*)
            while (and (<= (+ p 9) stop) (not (report-spent-p)))
            do (let* ((size (octets-integer octets p 4)) (flags (octets-integer octets (+ p 4) 4))
                      (nul (position 0 octets :start (+ p 8) :end (min stop (+ p 8 256))))
                      (data (and nul (1+ nul))) (to (and data (+ data size))))
                 (when (or (null nul) (> to stop))
                   (part-ended :damaged p "has an item that is not all there")
                   (return))
                 (let ((key (likely-words octets (+ p 8) nul)))
                   (account-for p data :read)
                   (if (zerop (logand 3 (ash flags -1)))
                       (push (text-field key octets data to :name (format nil "the APE item ~a" key)) fields)
                       (progn (account-for data to :not-read (format nil "the APE item ~a" key))
                              (push (cons key (format nil "~:d octets (not read)" size)) fields))))
                 (setf p to)))
      (list (metadata-section "APE tag" (fields-kept (remove nil (nreverse fields))))))))

(defun ape-tag-start (octets end)
  "Where the APE tag that ends at END in OCTETS begins, its header with it; NIL when none ends there."
  (let ((footer (- end 32)))
    (when (and (>= footer 0) (tuatara.text:octets-at-p octets "APETAGEX" footer))
      (let* ((start (- end (octets-integer octets (+ footer 12) 4)))
             (before (- start 32)))
        (cond ((or (< start 0) (> start footer)) nil)
              ((and (>= before 0) (tuatara.text:octets-at-p octets "APETAGEX" before)) before)
              (t start))))))

(defun sound-end-tags (octets start)
  "The sections of the note for the tags at the end of the sound in OCTETS, from
the last back to one that is none, none before START; and where the first of them
begins, which is where the sound ends."
  (let ((end (length octets)) (sections '()))
    (loop repeat 100
          do (let ((v1 (- end 128)) (ape (ape-tag-start octets end)) (lyrics (- end 9)))
               (cond ((and (>= v1 start) (tuatara.text:octets-at-p octets "TAG" v1))
                      (setf sections (append (id3v1-section octets v1) sections) end v1)
                      (let ((more (- end 227)))
                        (when (and (>= more start) (tuatara.text:octets-at-p octets "TAG+" more))
                          (account-for more end :not-read "the longer titles of its ID3 tag of version 1 (TAG+)")
                          (setf end more))))
                     ((and ape (>= ape start))
                      (setf sections (append (ape-tag-section octets ape end) sections) end ape))
                     ;; its size, six digits, stands before its mark
                     ((and (>= (- lyrics 6) start) (tuatara.text:octets-at-p octets "LYRICS200" lyrics))
                      (let* ((size (parse-integer (latin-1-text octets (- lyrics 6) lyrics) :junk-allowed t))
                             (from (and size (- lyrics 6 size))))
                        (unless (and from (>= from start)) (return))
                        (account-for from end :not-read "its lyrics (Lyrics3)")
                        (setf end from)))
                     (t (return)))))
    (values sections end)))

(defun sound-tags-around (octets function tail tail-at)
  "The sections of the note for the sound in OCTETS: its ID3 tags of version 2 at
its start, what FUNCTION gives for the sound itself, called with where that
begins and ends, and the tags at its end, looked for in TAIL, the end of the file
from TAIL-AT on, when OCTETS are only its start."
  (let ((at 0) (before '()) (count 0))
    (loop for end = (id3-tag-end octets at)
          while (and end (< count 100))
          do (incf count)
             (setf before (append before (id3-tag-section octets at end (if (zerop at) "its ID3 tag"
                                                                            "a further ID3 tag")))
                   at (min end (length octets))))
    (if tail
        (append before (funcall function at (length octets))
                (reading-part ("the tags at its end" :base tail-at)
                  (part-ended :whole)
                  (values (sound-end-tags tail 0))))
        (multiple-value-bind (after end) (sound-end-tags octets at)
          (append before (funcall function at end) after)))))

;;; The sound of an MP3

(defun mpeg-frame-size (octets at end)
  "The octets of the frame of MPEG sound that begins at AT in OCTETS, before END,
by its header; NIL when none begins there, or it gives no rate."
  (declare (type tuatara.text:octets octets) (type fixnum at end) (optimize speed))
  (when (and (<= (+ at 4) end) (= #xFF (aref octets at)) (= #xE0 (logand #xE0 (aref octets (1+ at)))))
    (let* ((version (ldb (byte 2 3) (aref octets (1+ at)))) (layer (- 4 (ldb (byte 2 1) (aref octets (1+ at)))))
           (third (aref octets (+ at 2))) (rate (ldb (byte 4 4) third)) (frequency (ldb (byte 2 2) third))
           (padding (ldb (byte 1 1) third)) (first (= version 3)))
      (when (and (/= version 1) (< layer 4) (< 0 rate 15) (< frequency 3))
        (let ((bits (* 1000 (the (unsigned-byte 16)
                                 (svref (the simple-vector
                                             (cond ((and first (= layer 1))
                                                    #(0 32 64 96 128 160 192 224 256 288 320 352 384 416 448))
                                                   ((and first (= layer 2))
                                                    #(0 32 48 56 64 80 96 112 128 160 192 224 256 320 384))
                                                   (first #(0 32 40 48 56 64 80 96 112 128 160 192 224 256 320))
                                                   ((= layer 1) #(0 32 48 56 64 80 96 112 128 144 160 176 192 224 256))
                                                   (t #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160))))
                                        rate))))
              (hertz (ash (the (unsigned-byte 16) (svref #(44100 48000 32000) frequency))
                          (case version (3 0) (2 -1) (t -2)))))
          (declare (type (unsigned-byte 24) bits hertz))
          (if (= layer 1)
              (* 4 (+ padding (truncate (* 12 bits) hertz)))
              (+ padding (truncate (* (if (and (= layer 3) (not first)) 72 144) bits) hertz))))))))

(defun mp3-encoder (octets start end)
  "The name of the program that made the MP3 in OCTETS whose first frame lies
from START below END, as that frame keeps it (LAME3.100); NIL when it does not."
  (dolist (mark '("LAME" "Lavf" "Lavc" "GOGO"))
    (let ((at (tuatara.text:octets-search (map 'tuatara.text:octets #'char-code mark) octets :start start :end end)))
      (when at
        ;; LAME's has nine characters, and what follows them is numbers; another may have more
        (let ((stop (or (position-if-not (lambda (octet) (<= 33 octet 126)) octets
                                         :start at :end (min end (+ at (if (string= mark "LAME") 9 20))))
                        (min end (+ at (if (string= mark "LAME") 9 20))))))
          (return (latin-1-text octets at stop)))))))

(defun mp3-sound (octets start end)
  "The sections of the note for the sound of the MP3 in OCTETS from START below
END, its frames walked one by one and accounted for as holding no words; what
stands among them is left to be told of. O(END - START)."
  (let ((encoder nil) (at start) (first t) (count 0) (kind nil))
    (flet ((kind-at (at)
             ;; what one sound has the same in all its frames: version, layer and samples a second
             (and (mpeg-frame-size octets at end)
                  (logior (ash (logand #xFE (aref octets (1+ at))) 8) (logand #x0C (aref octets (+ at 2)))))))
      (loop
        (when (and (zerop (mod (incf count) 1024)) (report-spent-p 1024)) (return))
       (let ((size (mpeg-frame-size octets at end)))
         (cond ((and size (plusp size)
                     ;; a frame is one when it is as the one before it, or another like it follows, or the end does
                     (if first
                         (or (= (+ at size) end) (eql (kind-at at) (kind-at (+ at size)))
                             (and (null kind) (> (+ at size) end)))
                         (eql (kind-at at) kind)))
                (setf kind (kind-at at))
                (when first (setf encoder (mp3-encoder octets at (min end (+ at size))) first nil))
                (account-for at (min end (+ at size)) :wordless "sound")
                (incf at size)
                (when (>= at end) (return)))
               ;; no frame here: on from the next place one may begin
               (t (setf first t)
                  (let ((next (and (< (1+ at) end) (position #xFF octets :start (1+ at) :end end))))
                    (unless next (return))
                    (setf at next)))))))
    (list (metadata-section "Sound" (list (cons "Encoder" encoder))))))

(defun sound-metadata (octets &optional tail (tail-at 0))
  "The sections of the note for the MP3 or FLAC sound in OCTETS: its tags,
wherever they stand (SOUND-TAGS-AROUND), and the program the first frame of an
MP3 names, or the length and the comments of a FLAC, one behind an ID3 tag too.
TAIL and TAIL-AT as SOUND-TAGS-AROUND takes them."
  (reading-part ("its sound")
    (part-ended :whole)
    (sound-tags-around octets
                       (lambda (start end)
                         (if (tuatara.text:octets-at-p octets "fLaC" start)
                             (flac-sound octets start end)
                             (mp3-sound octets start end)))
                       tail tail-at)))

;;; FLAC

(defun flac-comments (octets at start end)
  "The fields of the comment block of the FLAC in OCTETS that begins at AT, its
data from START below END."
  (let* ((fields '()) (vendor (and (<= (+ start 8) end) (octets-integer octets start 4)))
         (p (and vendor (+ start 4 vendor))) (items (and p (<= (+ p 4) end) (octets-integer octets p 4))))
    (cond ((null items) (part-ended :damaged at "keep comments cut short"))
          (t (account-for start (+ start 4) :read)
             (push (text-field "Made by" octets (+ start 4) p) fields)
             (account-for p (+ p 4) :read)
             (incf p 4)
             (dotimes (i (min items (1+ *metadata-most-fields*)))
               (let ((size (if (<= (+ p 4) end) (octets-integer octets p 4) end)))
                 (when (> (+ p 4 size) end)
                   (part-ended :damaged p "name ~:d comments, of which ~:d are there" items i)
                   (return))
                 (account-for p (+ p 4) :read)
                 (let* ((words (cdr (text-field "" octets (+ p 4) (+ p 4 size) :name "a comment")))
                        (equals (position #\= words)))
                   (push (if equals
                             (cons (subseq words 0 equals) (subseq words (1+ equals)))
                             (cons "Comment" words))
                         fields))
                 (incf p (+ 4 size))))))
    (remove nil (nreverse fields))))

(defun flac-crc (octets start end width polynomial)
  "The checksum of OCTETS from START below END, WIDTH bits, by POLYNOMIAL, as FLAC makes them."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (type (integer 8 16) width)
           (type (unsigned-byte 16) polynomial) (optimize speed))
  (let ((crc 0) (top (ash 1 (1- width))) (mask (1- (ash 1 width))))
    (declare (type (unsigned-byte 16) crc top mask))
    (loop for i of-type fixnum from start below end
          do (setf crc (logxor crc (the (unsigned-byte 16) (ash (aref octets i) (- width 8)))))
             (loop repeat 8
                   do (setf crc (if (logtest crc top)
                                    (logand mask (logxor polynomial (ash crc 1)))
                                    (logand mask (ash crc 1))))))
    crc))

(defun flac-frame-header-p (octets at end)
  "True when a frame of FLAC sound begins at AT in OCTETS, before END: its mark, and a header its checksum agrees with."
  (when (and (<= (+ at 6) end) (= #xFF (aref octets at)) (= #xF8 (logand #xFE (aref octets (1+ at)))))
    (let* ((sizes (aref octets (+ at 2))) (first (aref octets (+ at 4)))
           ;; the frame's number, written as UTF-8 writes one, then what the size and the rate leave to be told
           (number (cond ((< first #x80) 1) ((< #xBF first #xFF) (- 8 (integer-length (logxor #xFF first)))) (t 0)))
           (check (+ at 4 number (case (ash sizes -4) (6 1) (7 2) (t 0))
                     (case (logand 15 sizes) (12 1) ((13 14) 2) (t 0)))))
      (and (plusp number) (< check end)
           (= (aref octets check) (flac-crc octets at check 8 #x07))))))

(defun account-for-flac-sound (octets start end)
  "Account for the sound of the FLAC in OCTETS from START below END. Its frames
give no length, so that the last is looked for from the end back: when its
checksum agrees at END the sound is all there is, and else the octets from the
last frame on are said not to be read, as something may follow it."
  (cond ((>= start end))
        ((not (flac-frame-header-p octets start end))
         (account-for start end :within "what stands where its sound should"))
        (t (let ((last nil) (to end))
             ;; a frame's data may hold what looks like a header: a few tries
             (loop repeat 16
                   for at = (loop for p = (position #xFF octets :start start :end to :from-end t)
                                  while p
                                  do (setf to p)
                                  when (flac-frame-header-p octets p end) return p)
                   while (and at (report-room-p (- end at) :walked t))
                   do (unless last (setf last at))
                      (when (zerop (flac-crc octets at end 16 #x8005))
                        (account-for start end :wordless "sound")
                        (return-from account-for-flac-sound nil)))
             (let ((last (or last start)))
               (account-for start last :wordless "sound")
               (account-for last end :not-read "the last of its sound, and what may follow it"))))))

(defun flac-seek-table-end (octets start end)
  "Where the places to begin at of the FLAC in OCTETS, 18 octets each from START
below END, end: each is of a later sample than the one before, and all of samples
the sound has, or a place kept free. NIL when not one is so."
  ;; its first block, of 34 octets, stands before any of these, and tells the samples
  (let* ((first (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "fLaC")) octets
                                            :end start :from-end t))
         (samples (or (and first (ldb (byte 36 0) (octets-integer octets (+ first 18) 8 :big-endian t))) 0))
         (before -1) (free (1- (ash 1 64))))
    (loop for at from start by 18
          while (<= (+ at 18) end)
          do (let ((sample (octets-integer octets at 8 :big-endian t)))
               (cond ((= sample free))
                     ((and (> sample before) (or (< sample samples) (zerop samples))) (setf before sample))
                     (t (return at))))
          finally (return at))))

(defun flac-sound (octets start end)
  "The section of the note for the FLAC in OCTETS from START below END: its
length and its comments, its other blocks accounted for."
  (reading-part ("its blocks")
    (let ((at (+ start 4)) (fields '()) (count 0))
      (account-for start at :read)
      (loop
        (when (and (zerop (mod (incf count) 256)) (report-spent-p 256)) (return))
        (when (> (+ at 4) end) (part-ended :outside at "have no last one where they end") (return))
        (let* ((header (aref octets at)) (type (logand header #x7F))
               (length (octets-integer octets (1+ at) 3 :big-endian t))
               (data (+ at 4)) (to (+ data length)))
          (when (> to end) (part-ended :outside at "hold a block that runs past the end") (return))
          (account-for at data :read)
          (case type
            ;; STREAMINFO: 18 octets at least, else it is passed over
            (0 (account-for-table octets data to 34 "how its sound is kept (STREAMINFO)")
             (when (>= length 18)
               (let* ((bits (octets-integer octets (+ data 10) 8 :big-endian t))
                      (rate (ldb (byte 20 44) bits)) (samples (ldb (byte 36 0) bits)))
                 (when (plusp rate)
                   (push (cons "Length" (format nil "~,1f seconds, ~:d samples a second" (/ samples rate) rate))
                         fields)))))
            (1 (account-for data to :within "a block of padding"))
            (2 (account-for data to :not-read
                            (format nil "the block a program named ~s keeps"
                                    (latin-1-text octets data (min to (+ data 4))))))
            (3 (account-for-table octets data to 'flac-seek-table-end "the places to begin at (SEEKTABLE)"))
            (4 (account-for data to :within "its comments")
             (setf fields (append (reverse (flac-comments octets at data to)) fields)))
            (6 (account-for data to :not-read "a picture kept inside it")
             (push (cons "Picture" (format nil "~:d octets of a picture kept inside it (not read)" length)) fields))
            (t (account-for data to :not-read (if (= type 5) "its cue sheet" (format nil "a block of type ~d" type)))))
          (setf at to)
          (when (logbitp 7 header)
            (part-ended :whole)
            (account-for-flac-sound octets at end)
            (return))
          (when (> (length fields) (* 2 *metadata-most-fields*))
            (part-ended :limit at "go on, with more fields than are read")
            (return))))
      (list (metadata-section "FLAC comments" (fields-kept (nreverse fields)))))))
