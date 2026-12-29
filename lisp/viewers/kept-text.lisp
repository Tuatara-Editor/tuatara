;;;; lisp/viewers/kept-text.lisp --- The texts a file keeps of itself, in whatever characters they are written.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file seldom proves in what characters a text of it is written: its format
;;;; may say so and the program that wrote it have done otherwise, or it says
;;;; nothing. LIKELY-TEXT is the one place where that is judged, for every such
;;;; text: it makes each reading that is possible, weighs them by how written
;;;; language looks in any script (TEXT-WEIGHT), gives the likeliest, and says
;;;; when another is possible too. KEPT-TEXT reads a text on top of that, and has
;;;; what stands after its end told. WORDS-IN looks for words where there should
;;;; be none, by the same measure.

(in-package #:tuatara.defaults)

(defparameter *metadata-text-most* 2048
  "The most octets of one text a file keeps of itself (a comment, a PNG's
text) read for the note, as EXIF's are: the rest is left out, so that a
text claiming the whole file is not made into a string whole.")

(defparameter *metadata-value-most* 500
  "The most characters of one value the note shows (METADATA-VALUE); a PNG's
text is cut to them as it is read.")

;;; How likely a reading is

(defparameter *script-letters*
  (append '((:hangul . 9000) (:ethiopic . 300))
          (loop for script in '(:greek :cyrillic :armenian :hebrew :arabic :devanagari :bengali :gurmukhi :gujarati
                                :oriya :tamil :telugu :kannada :malayalam :sinhala :thai :lao :tibetan :myanmar
                                :georgian :khmer :mongolian :syriac :thaana)
                collect (cons script 100)))
  "The scripts in everyday use other than Latin and Han, each with about how many
letters a text in it is written with. One that is not here is seldom met, and
counts as having many thousands.")

(defparameter *scripts-written-together*
  '((:hiragana . :han) (:katakana . :han) (:bopomofo . :han))
  "Scripts that stand in one text with another, each with the one it is counted as.")

(defparameter *common-ideographs*
  (let ((common (make-array #xA000 :element-type 'bit :initial-element 0)))
    (flet ((take (encoding first last second)
             (loop for lead from first to last
                   do (loop for trail from second to #xFC
                            do (let ((text (handler-case
                                               (sb-ext:octets-to-string (coerce (list lead trail) 'tuatara.text:octets)
                                                                        :external-format encoding)
                                             (error () ""))))
                                 (when (and (= 1 (length text)) (< #x4DFF (char-code (char text 0)) #xA000))
                                   (setf (aref common (char-code (char text 0))) 1)))))))
      (take :gbk #xB0 #xD7 #xA1)
      (take :shift_jis #x88 #x97 #x40))
    common)
  "The Han characters in everyday use, by their codes: 1 for one of the first level
of the Chinese or the Japanese standard set.")

(defun char-script (char)
  "The script CHAR is written in, a keyword, Kana and the like as the Han they
stand with; NIL for one that all scripts share."
  (let ((script (sb-unicode:script char)))
    (case script
      ((:common :inherited :unknown) nil)
      (t (or (cdr (assoc script *scripts-written-together*)) script)))))

(defun char-weight (char script)
  "How likely CHAR is in a text written in SCRIPT (CHAR-SCRIPT), as the logarithm of
its share of such a text."
  (let* ((code (char-code char)) (category (sb-unicode:general-category char)) (own (char-script char)))
    (cond ((or (= code #xFFFD) (member category '(:cn :cs)) (= #xFFFE (logand code #xFFFE))) -20.0)
          ((eq category :cc) (case code ((10 13) -6.0) (9 -9.0) (t -20.0)))
          ((< code 128) (if (eq script :latin) -4.6 -5.9))
          ((eq category :co) -12.0)
          ((null own)
           (cond ((<= #x300 code #x36F) -9.0) ; accents
                 ((> code #xFFFF) -8.0) ; two halves that belong together
                 ((<= #xA0 code #xBF) -9.6)
                 ((or (<= #x2010 code #x203A) (<= #x3001 code #x301F) (<= #xFF01 code #xFF5E)) -8.0)
                 (t -10.5)))
          ((not (eq own script)) -16.0)
          ((eq script :han)
           (cond ((not (eq :han (sb-unicode:script char))) (if (<= #xFF61 code #xFF9F) -9.0 -5.4))
                 ((<= #x4E00 code #x9FFF) (if (plusp (aref *common-ideographs* code)) -8.9 -11.5))
                 (t -15.7)))
          ((eq script :latin) (cond ((< code #x100) -6.0) ((< code #x180) -8.0)
                                    ((<= #x1E00 code #x1EFF) -8.5) (t -12.0)))
          (t (- 0.1 (log (float (or (cdr (assoc script *script-letters*)) 40000))))))))

(defun text-weight (text)
  "How likely TEXT is as written language, a logarithm: the likeliest of the
scripts met in it is taken as its own, each different character counts once, as a
repeated one proves no more, and two scripts within a word count against it, as
does a capital after a small letter where one of them is beyond ASCII. A
second value is how many different characters it has. Looks at the first 400."
  (let ((chars '()) (scripts (list :latin)) (mixed 0) (last nil) (before #\Space))
    (loop for char across text
          repeat 400
          do (unless (member char chars)
               (push char chars)
               (let ((script (char-script char))) (when script (pushnew script scripts))))
             (let ((script (and (alpha-char-p char) (char-script char))))
               (when (and script last (not (eq script last)))
                 ;; Han and Hangul stand beside Latin letters now and then
                 (incf mixed (if (intersection '(:han :hangul) (list script last)) 3 6)))
               (when (and (upper-case-p char) (lower-case-p before) (> (max (char-code char) (char-code before)) 127))
                 (incf mixed 3))
               (setf last script before char)))
    (values (if chars
                (- (loop for script in scripts
                         maximize (loop for char in chars sum (char-weight char script)))
                   (min mixed 120))
                0)
            (length chars))))

;;; The readings of a text

(defparameter *reading-names*
  '((:utf-8 . "UTF-8") (:utf-16le . "UTF-16, the least significant octet first")
    (:utf-16be . "UTF-16, the most significant octet first") (:latin-1 . "Latin-1") (:jis . "JIS")
    (:jis-bare . "JIS without its marks") (:cp1252 . "Windows' Western European")
    (:cp1250 . "Windows' Central European") (:cp1254 . "Windows' Turkish") (:cp1257 . "Windows' Baltic")
    (:cp1251 . "Windows' Cyrillic") (:shift_jis . "Shift JIS")
    (:euc-jp . "EUC-JP") (:gbk . "GBK"))
  "The encodings LIKELY-TEXT reads a text in, and what they are called.")

(defun wide-encoding-p (encoding)
  "True when a character of ENCODING takes two octets or more."
  (member encoding '(:utf-16le :utf-16be)))

(defun text-end (octets start end wide)
  "Where the text in OCTETS from START ends before END: at its first null, two octets from START on when WIDE."
  (or (if wide
          (loop for at from start below (1- end) by 2
                when (and (zerop (aref octets at)) (zerop (aref octets (1+ at)))) return at)
          (position 0 octets :start start :end end))
      end))

(defun latin-1-text (octets start end)
  "OCTETS from START below END as Latin-1 text."
  (tuatara.text:octets-latin-1 octets :start start :end end))

(defun jis-text (octets start end &optional wide)
  "OCTETS from START below END as text in JIS, whose sets of characters are
changed by escape sequences (ISO-2022-JP), WIDE true when they begin in the one
of two octets a character; NIL when they are none."
  (let ((out (make-array (- end start) :element-type '(unsigned-byte 8) :fill-pointer 0)) (at start))
    (loop while (< at end)
          do (cond ((and (= 27 (aref octets at)) (<= (+ at 3) end))
                    (case (aref octets (1+ at))
                      (#x24 (setf wide t))
                      (#x28 (setf wide nil))
                      (t (return-from jis-text nil)))
                    (incf at 3))
                   (t (vector-push (logior (aref octets at) (if wide #x80 0)) out) (incf at))))
    (decoded-text (coerce out 'tuatara.text:octets) 0 (length out) :euc-jp)))

(defun decoded-text (octets start end encoding)
  "OCTETS from START below END as text in ENCODING, one of *READING-NAMES*; NIL
when they are none."
  (case encoding
    (:latin-1 (latin-1-text octets start end))
    ((:cp1252 :cp1250 :cp1254 :cp1257) (page-text octets start end encoding))
    ((:utf-16le :utf-16be) (utf-16-text octets :start start :end end :big-endian (eq encoding :utf-16be)))
    (:jis (and (find 27 octets :start start :end end) (jis-text octets start end)))
    (:jis-bare (and (evenp (- end start)) (not (find 27 octets :start start :end end)) (jis-text octets start end t)))
    (t (let ((text (handler-case (sb-ext:octets-to-string octets :start start :end end :external-format encoding)
                     (error () nil))))
         (and text (not (find (code-char #xFFFD) text)) text)))))

(defun text-mark (octets start end)
  "The encoding the mark at START of the text in OCTETS proves, and how many octets
the mark takes; NIL for a text without one before END."
  (flet ((at-p (&rest mark) (and (<= (+ start (length mark)) end) (tuatara.text:octets-at-p octets mark start))))
    (cond ((at-p #xEF #xBB #xBF) (values :utf-8 3))
          ((at-p #xFF #xFE) (values :utf-16le 2))
          ((at-p #xFE #xFF) (values :utf-16be 2)))))

(define-record (reading (:constructor make-reading (text stop weight different encoding)) (:copier nil)
                        (:predicate nil))
  "One way to read a text."
  (text "" :documentation "The text, up to its null.")
  (stop 0 :documentation "Where its null stands, or where the octets given end.")
  (weight 0 :documentation "How likely it is (TEXT-WEIGHT), what of the octets it leaves unread counted against it.")
  (different 0 :documentation "How many different characters it has.")
  (encoding nil :documentation "What it is read in."))

(defun paired-octets-weight (octets start end)
  "What speaks against 8 bits a character in OCTETS from START below END, a
logarithm: that every second octet is the same one, and no letter of ASCII, as in
Mañana."
  (let ((pairs (floor (- end start) 2)))
    (flet ((same-p (from) (loop for at from from below end by 2 always (= (aref octets at) (aref octets from)))))
      (if (and (> pairs 1)
               (or (same-p start) (same-p (1+ start)))
               (notany (lambda (from) (and (same-p from) (alpha-char-p (code-char (min 127 (aref octets from))))))
                       (list start (1+ start))))
          (* 4.6 (min 40 (1- pairs)))
          0))))

(defun text-reading (octets start end encoding named &optional cut)
  "The text in OCTETS from START, before END, read in ENCODING, as a READING, the
format of the file saying NAMED; NIL when it cannot be read so. With CUT the text
may go on past END, and a character cut in two there is left out."
  (let* ((wide (wide-encoding-p encoding)) (stop (text-end octets start end wide)) (text nil))
    (loop repeat (if (and cut (= stop end)) 4 1)
          until (or (< stop start) (setf text (decoded-text octets start stop encoding)))
          do (decf stop))
    (when text
      (multiple-value-bind (weight different) (text-weight text)
        (let ((last (1+ (or (position 0 octets :start start :end end :test #'/= :from-end t) (1- start)))))
          (make-reading text stop
                        (+ (if (and (string= text "") (< start last)) -40 weight)
                           (* -5.5 (min 400 (max 0 (- last stop (if wide 1 0)))))
                           (cond ((and (eq encoding :utf-8) (find-if (lambda (c) (char<= #\A c #\z)) text)
                                       (or (eq encoding named) (find-if (lambda (c) (> (char-code c) 127)) text)))
                                  4)
                                 ((not (eq encoding named)) 0)
                                 ((eq encoding :latin-1) 12)
                                 (t 1))
                           (if (member encoding '(:utf-8 :latin-1 :cp1251))
                               (- (paired-octets-weight octets start stop)) 0)
                           ;; octets seldom fall into the pattern of UTF-8 by chance
                           (if (eq encoding :utf-8)
                               (loop for c across text repeat 20
                                     sum (cond ((< (char-code c) 128) 0) ((< (char-code c) #x800) 3) (t 5)))
                               0))
                        different encoding))))))

(defparameter *reading-judged* 256
  "How many octets of a text its readings are compared by.")

(defparameter *reading-sure* 12
  "How much likelier (TEXT-WEIGHT) one reading of a text must be than another
for that to be no reading at all.")

(defun plain-text-end (octets start end named sure)
  "Where the text in OCTETS from START ends, before END, when it can be told at
once that it is in NAMED, the encoding its format says: ASCII without control
characters, or where that is what the format says, UTF-8 with several characters
beyond ASCII. NIL when its readings must be compared: also when it makes words as
UTF-16 with what stands after its null, and for ASCII that makes
likelier words as UTF-16, by some way when there are few and it is SURE that the
format is kept to, or that has one character at every second place."
  (let* ((stop (text-end octets start end nil))
         (high (count-if (lambda (octet) (> octet 127)) octets :start start :end stop)))
    (flet ((wide-p ()
             ;; what stands past the null makes words of one script with what is before it
             (loop for encoding in '(:utf-16le :utf-16be)
                   thereis (multiple-value-bind (weight different)
                               (text-weight (decoded-text octets start (text-end octets start end t) encoding))
                             (and (> different 1) (> weight (* -10 different))))))
           (wide-likelier-p ()
             ;; the null may be half of its last character
             (let ((last (+ stop (if (and (oddp (- stop start)) (< stop end)) 1 0))))
               (and (evenp (- last start)) (< start last)
                    (let ((narrow (- (text-weight (latin-1-text octets start stop))
                                     (paired-octets-weight octets start stop))))
                      (loop for encoding in '(:utf-16le :utf-16be)
                            thereis (multiple-value-bind (weight different)
                                                            (text-weight (decoded-text octets start last encoding))
                                      (> weight (+ narrow (if (and sure (< different 4)) 3 0))))))))))
      (and (member named '(:utf-8 :latin-1))
           (or sure (and (> (- stop start) 2) (zerop (paired-octets-weight octets start stop))))
           (not (and (find-if #'plusp octets :start stop :end end) (wide-p)))
           (or (< (paired-octets-weight octets start stop) 9)
               (not (find (aref octets start) octets :start start :end stop :test #'/=)))
           (loop for i from start below stop
                 always (let ((octet (aref octets i)))
                          (or (<= 32 octet 126) (member octet '(9 10 13)) (and (eq named :utf-8) (> octet 127)))))
           (if (zerop high)
               (or (< (- stop start) 2)
                   (and sure (every (lambda (octet) (or (digit-char-p (code-char octet))
                                                        (find (code-char octet) " .:/-")))
                                    (subseq octets start stop)))
                   (> (- stop start) 200) (not (wide-likelier-p)))
               (and (> high 5) (decoded-text octets start stop :utf-8)))
           stop))))

(defun likely-text (octets start end &optional (named :utf-8) cut)
  "The text that OCTETS keep from START, ending at a null or before END, its
format saying that it is in NAMED, one of *READING-NAMES*, or :UNSAID when it
does not, or is known not to be kept to (it is UTF-8 then): the likeliest reading,
where it ends, its encoding, and what must be said with it, a string, or NIL when
no other reading is possible. A mark at its start proves its encoding. One
character alone, or one repeated, is read as the format has it and said to be
uncertain. With CUT the text may go on past END."
  (multiple-value-bind (marked size) (text-mark octets start end)
    (let* ((sure (not (eq named :unsaid))) (named (if sure named :utf-8))
           (reading (and marked (text-reading octets (+ start size) end marked marked cut)))
           (plain (and (null marked) (plain-text-end octets start end named sure))))
      (cond (reading (values (reading-text reading) (reading-stop reading) marked nil))
            (plain (let ((wide (short-wide-text octets start plain end)))
                     (values (decoded-text octets start plain named) plain named
                             (and wide (reading-doubt named wide)))))
            (t (count-steps (+ (* 10 (min *reading-judged* (- end start))) (ceiling (- end start) 8)))
               ;; judged by its first characters, and read whole in the encoding they are found to be in
               (let ((head (min end (+ start *reading-judged*))))
                 (multiple-value-bind (text stop encoding doubt other)
                     (likely-reading octets start head named (or cut (< head end)))
                   (when (< head end)
                     (let ((whole (text-reading octets start end encoding named cut)))
                       (if whole
                           (setf text (reading-text whole) stop (reading-stop whole))
                           (progn (count-steps (* 10 (- end start)))
                                  (setf (values text stop encoding doubt other)
                                        (likely-reading octets start end named cut))))))
                   (if (and (eq encoding :latin-1) (not (ascii-text-p text)))
                       (likely-page octets start stop end named other)
                       (values text stop encoding doubt)))))))))

(defun reading-doubt (encoding &rest others)
  "What is said with a text that is not certain, taken as ENCODING; OTHERS are the texts it may be too."
  (format nil " (not certain, taken as ~a~@[; it may also be ~{~s~^ or ~}~])" (cdr (assoc encoding *reading-names*))
          (loop for other in others collect (if (> (length other) 60) (format nil "~a..." (subseq other 0 60)) other))))

(defun page-reading (octets start stop)
  "The values of PAGED-TEXT for OCTETS from START below STOP; NIL when every second
octet is the same, as in a text of 16 bits a character, or one is a control
character."
  (and (not (find-if (lambda (octet) (and (or (< octet 32) (= octet 127)) (not (member octet '(9 10 13)))))
                     octets :start start :end stop))
       (< (paired-octets-weight octets start stop) 9) (paged-text octets start stop)))

(defun likely-page (octets start stop end named other)
  "The text in OCTETS from START below STOP, 8 bits a character and some of them
beyond ASCII, as the values of LIKELY-TEXT: read in the code page its words are
written in (PAGE-READING), and without a doubt only where they make words in western
Europe's alone and NAMED, what the format says, is Latin-1. OTHER, NIL or the text
it may be in other than 8 bits, counts where they make words in none; else only a
few Han characters do that are in everyday use, before END (SHORT-WIDE-TEXT)."
  (multiple-value-bind (text page others) (page-reading octets start stop)
    (let* ((latin (latin-1-text octets start stop))
           (encoding (if (and page (not (and (eq page :cp1252) (string= text latin)))) page :latin-1))
           (others (append (if (or (null page) (member page '(:cp1252))) others (adjoin latin others :test #'string=))
                           (let ((wide (if page (short-wide-text octets start stop end 40) other)))
                             (and wide (list wide))))))
      (values (or text latin) stop encoding
              (and (or (null page) others (not (eq named :latin-1))) (apply #'reading-doubt encoding others))))))

(defun short-wide-text (octets start stop end &optional (most 4))
  "The one to MOST characters in UTF-16 that the text of 8 bits a character in
OCTETS from START below STOP makes too, when each is a Han character in everyday
use, as Ng is 李, with what follows the null at STOP where that is more than nulls;
NIL when it makes none, or when one null follows it before END, which ends no text
in 16 bits."
  (let ((last (position-if #'plusp octets :start stop :end end :from-end t)))
    ;; a null is half a character there
    (when last (setf stop (min end (+ start (* 2 (ceiling (- (1+ last) start) 2)))))))
  (and (evenp (- stop start)) (<= 2 (- stop start) (* 2 most)) (/= 1 (- end stop))
       (loop with best = nil and likeliest = nil
             for encoding in '(:utf-16le :utf-16be)
             for text = (decoded-text octets start stop encoding)
             do (when (every (lambda (c) (let ((code (char-code c)))
                                           (and (<= #x4E00 code #x9FFF) (plusp (aref *common-ideographs* code)))))
                             text)
                  (let ((weight (text-weight text)))
                    (when (or (null likeliest) (> weight likeliest)) (setf best text likeliest weight))))
             finally (return best))))

(defun likely-reading (octets start end named cut)
  "The likeliest of all readings of OCTETS from START, before END, as the values of
LIKELY-TEXT, which its arguments are as given to, and the text of another that is
possible, or NIL."
  (let* ((readings (loop for (encoding) in *reading-names*
                         for reading = (and (not (member encoding *code-pages*))
                                            (or (eq named :jis) (not (eq encoding :jis-bare)))
                                            (text-reading octets start end encoding named cut))
                         when reading collect reading))
         (latin (find :latin-1 readings :key #'reading-encoding))
         (cyrillic (find :cp1251 readings :key #'reading-encoding))
         (paged (and latin (page-reading octets start (reading-stop latin)))))
    (when (and latin (not (ascii-text-p (reading-text latin))))
      (cond (paged
             (unless (find-if #'plusp octets :start (reading-stop latin) :end end)
               ;; its octets from 128 to 159 are signs and letters there
               (incf (reading-weight latin)
                     (+ 12 (max 0 (- (text-weight paged) (text-weight (reading-text latin))))))))
            ;; 8 bits that make no words in Latin letters: what is ASCII among them speaks for neither
            (t (when (eq named :latin-1) (decf (reading-weight latin) 12))
               (when cyrillic
                 (incf (reading-weight cyrillic)
                       (* 1.3 (count-if (lambda (c) (< 31 (char-code c) 128))
                                        (remove-duplicates (reading-text cyrillic)))))))))
    (readings-compared named readings)))

(defun ascii-text-p (text)
  "True when TEXT is ASCII."
  (every (lambda (c) (< (char-code c) 128)) text))

(defun unseen-text-p (text)
  "True when nothing is to be seen in TEXT."
  (every (lambda (c) (member (sb-unicode:general-category c) '(:zs :zl :zp :cc))) text))

(defun readings-compared (named readings)
  "The likeliest of READINGS, the format naming the encoding NAMED, as the values of LIKELY-READING."
  (flet ((possible-p (reading)
           ;; none of what no text holds, on the whole
           (> (reading-weight reading) (* -15 (max 1 (reading-different reading)))))
         (words-before-null-p (reading)
           ;; letters alone before a null are a text, whatever stands after it and makes another likelier
           (and (member (reading-encoding reading) '(:utf-8 :latin-1)) (> (reading-different reading) 1)
                (every (lambda (c) (or (alphanumericp c) (find c " .,:;-'"))) (reading-text reading))
                (some #'alpha-char-p (reading-text reading)) (ascii-text-p (reading-text reading))))
         (controls-p (text)
           (find-if (lambda (c)
                      (and (eq :cc (sb-unicode:general-category c)) (not (find c '(#\Tab #\Newline #\Return)))))
                    text))
         (hardly-p (reading)
           ;; another encoding than the format's, whose characters are seldom written, or that chance gives easily:
           ;; one Han character or Hangul among ASCII, or 16 bits a character without an octet of ASCII
           (let ((text (reading-text reading)))
             (if (wide-encoding-p (reading-encoding reading))
                 (or (and (not (ascii-text-p text)) (< (text-weight text) (* -9.4 (reading-different reading))))
                     (let ((latin (find :latin-1 readings :key #'reading-encoding)))
                       (and latin (string/= "" (reading-text latin))
                            (every (lambda (c) (> (char-code c) 127)) (reading-text latin)))))
                 (let ((beyond (remove-if (lambda (c) (< (char-code c) 128)) text)))
                   (and (= 1 (length beyond)) (< 1 (length text))
                        (member (char-script (char beyond 0)) '(:han :hangul)) t))))))
    (let* ((order (sort (copy-list readings) #'> :key #'reading-weight))
           (own (find named readings :key #'reading-encoding))
           (best (if (and own (or (and (<= (reading-different own) 1) (possible-p own)) (words-before-null-p own)))
                     own
                     (first order)))
           (text (reading-text best)) (encoding (reading-encoding best)) (alone (<= (reading-different best) 1))
           (other (find-if (lambda (other)
                             (and (not (uiop:string-prefix-p (reading-text other) text))
                                  (not (and (unseen-text-p (reading-text other)) (unseen-text-p text)))
                                  (if (or alone (controls-p text))
                                      (possible-p other)
                                      ;; one with control characters is no other reading of a text without
                                      (and (not (controls-p (reading-text other)))
                                           (< (- (reading-weight best) (reading-weight other)) *reading-sure*)))))
                           order)))
      (values text (reading-stop best) encoding
              (cond (other (reading-doubt encoding (reading-text other)))
                    ((unseen-text-p text) nil)
                    ;; what is in 8 bits proves nothing of itself (LIKELY-PAGE judges Latin-1)
                    ((or (controls-p text) (and (not (eq encoding named))
                                                (or (not (member encoding '(:utf-8 :utf-16le :utf-16be :jis)))
                                                    (hardly-p best))))
                     (reading-doubt encoding))
                    ((not (eq encoding named))
                     (format nil " (taken as ~a: as ~a, which its place calls for, it makes no words)"
                             (cdr (assoc encoding *reading-names*)) (cdr (assoc named *reading-names*)))))
              (and other (reading-text other))))))

(defun likely-words (octets start end &optional (named :utf-8))
  "The text LIKELY-TEXT reads, called with the same arguments, with what must be said with it."
  (multiple-value-bind (text stop encoding doubt) (likely-text octets start end named)
    (declare (ignore stop encoding))
    (format nil "~a~@[~a~]" text doubt)))

(defparameter *pdf-signs* "•†‡…—–ƒ⁄‹›−‰„“”‘’‚™ﬁﬂŁŒŠŸŽıłœšž"
  "The characters that the octets from 128 on stand for in PDF's own encoding, which is else as Latin-1.")

(defun octet-characters-words (text)
  "TEXT, whose characters are the octets of one the file gives no encoding for (a
PDF's string without a mark), as LIKELY-WORDS reads those octets, and what they are
in PDF's own encoding beside it where that differs (*PDF-SIGNS*); TEXT itself when it
is ASCII, has characters that are no octets, or goes on past a null."
  (if (or (ascii-text-p text) (find-if (lambda (c) (> (char-code c) 255)) text))
      text
      (let ((octets (map 'tuatara.text:octets #'char-code text)))
        (multiple-value-bind (read stop encoding doubt) (likely-text octets 0 (length octets) :latin-1)
          (cond ((find-if #'plusp octets :start (min stop (length octets))) text)
                (doubt (concatenate 'string read doubt))
                ((and (eq encoding :cp1252) (find-if (lambda (octet) (< 127 octet 160)) octets))
                 (concatenate 'string read
                              (reading-doubt encoding
                                             (map 'string (lambda (c)
                                                            (let ((sign (- (char-code c) 128)))
                                                              (if (< -1 sign (length *pdf-signs*))
                                                                  (char *pdf-signs* sign)
                                                                  c)))
                                                  (subseq text 0 (min stop (length text)))))))
                (t read))))))

;;; A text a file keeps

(defun plain-filling-p (text &optional (start 0) (end (length text)))
  "True when TEXT from START below END, spaces, tabs and line ends, is what
programs write to indent or to leave room: each line tabs and then spaces, and all
lines alike with what ends them, but for the first and the last. Else it may
spell something."
  (flet ((past (at &rest chars) (or (position-if-not (lambda (c) (member c chars)) text :start at :end end) end))
         (line-ends-p (from to)
           (or (loop for i from from below to always (char= (char text i) (char text from)))
               (and (evenp (- to from))
                    (loop for i from from below to by 2
                          always (and (char= #\Return (char text i)) (char= #\Newline (char text (1+ i)))))))))
    (loop with middle = nil and size = 0
          for from = start then to
          for spaces = (past from #\Tab)
          for stop = (past spaces #\Space)
          for to = (past stop #\Return #\Newline)
          until (= from end)
          ;; a tab after spaces
          always (and (or (= to end) (< stop to)) (line-ends-p stop to))
          always (or (= from start) (= to end)
                     (if middle
                         (and (= size (- to from))
                              (loop for i from from below to for k from middle
                                    always (char= (char text i) (char text k))))
                         (setf size (- to from) middle from))))))

(defun odd-blanks (text &optional (from 0) (to (length text)))
  "Where a row of 8 blanks or more in TEXT from FROM below TO stands that is no plain filling
\(PLAIN-FILLING-P), and where it ends; NIL when there is none."
  (flet ((blank-p (c) (member c '(#\Space #\Tab #\Newline #\Return))))
    (loop with at = from
          for start = (position-if #'blank-p text :start at :end to)
          while start
          do (let ((end (or (position-if-not #'blank-p text :start start :end to) to)))
               (when (and (>= (- end start) 8) (not (plain-filling-p text start end)))
                 (return (values start end)))
               (setf at end)))))

(defun kept-text (octets start end name &key (encoding :utf-8))
  "The text a file keeps in OCTETS from START below END as its field NAME, its
format saying that it is in ENCODING (LIKELY-TEXT). \"(blank)\" when nothing is
written there, so that the field is listed all the same; no spaces at its end.
The first *METADATA-TEXT-MOST* octets are read, and what is left is accounted for
as not read (ACCOUNT-FOR), a second value then giving how many octets the text
has; a third is what must be said with the text, or NIL. A text ends at its first
null: what is written after that is told on its own (LEAVE-TEXT), and so is a row
of blanks in it that may spell something. NIL when the report of the file has no
room for it (REPORT-ROOM-P)."
  (if (not (report-room-p (+ 512 (min (- end start) *metadata-text-most*))))
      (account-for start end :not-read name)
      (let ((most (min end (+ start *metadata-text-most*))))
        (multiple-value-bind (text stop encoding doubt) (likely-text octets start most encoding (< most end))
          (let* ((wide (and (wide-encoding-p encoding) t))
                 (cut (and (< most end) (or (= stop most) (and (not wide) (plusp (aref octets stop))))))
                 (after (min end (+ stop (if wide 2 1))))
                 (more (and (not cut) (after-text octets after end))))
            (account-for start (if cut stop after) :read)
            (when cut (account-for stop end :not-read (format nil "the rest of ~a" name)))
            (when more
              (if (and (= stop start) (not wide))
                  ;; the null may be half of a character of two octets
                  (leave-text octets more end (format nil "what follows the null that the text of ~a begins with" name)
                              (wide-hint octets start end))
                  (leave-text octets (if wide (- more (mod (- more stop) 2)) more) end
                              (format nil "what follows the end of the text of ~a" name))))
            (multiple-value-bind (from to) (odd-blanks text)
              (when from (say-odd-blanks name (- to from) start)))
            (let ((text (string-right-trim " " text)))
              (values (if (zerop (length text)) "(blank)" text) (and cut (- end start)) doubt)))))))

(defun after-text (octets start end)
  "Where something stands in OCTETS from START, past the null of a text, to END:
the first octet that is no null; NIL when there is none, or one blank repeated,
which fills up the room a format has for the text."
  (let ((at (position 0 octets :start start :end end :test #'/=)))
    (and at
         (not (and (= at start) (= 32 (aref octets at)) (every (lambda (octet) (= octet 32)) (subseq octets at end))))
         at)))

(defun text-p (octets start end)
  "True when what stands in OCTETS from START below END reads as a text in some
encoding (LIKELY-TEXT), no control characters in it."
  (let* ((end (min end (+ start *metadata-text-most*))) (text (likely-text octets start end)))
    (multiple-value-bind (weight different) (text-weight text)
      (and (> different 1) (> weight (* -10.5 different))
           (notany (lambda (c) (and (eq :cc (sb-unicode:general-category c))
                                    (not (member c '(#\Tab #\Newline #\Return)))))
                   text)))))

(defun say-odd-blanks (name count at)
  "Tell that NAME, a text at the octet AT of the part being read, has COUNT blanks in a row that may spell something."
  (part-ended :text at "gave ~a with ~:d blanks in a row, spaces, tabs and line ends mixed, which may say something"
              name count))

(defun leave-text (octets start end name &optional (hint (words-hint octets start end t)))
  "Tell of the text in OCTETS from START below END, called NAME in words, that the
report does not show it: its place, and HINT, how it begins."
  (account-for start end :text (format nil "~a, which may begin ~s" name hint)))

(defun wide-hint (octets start end)
  "How what stands in OCTETS from START below END begins, a null first: in UTF-16
from START when that makes likely words, else past the null, as WORDS-HINT gives it."
  (let ((end (min end (+ start 120))) (best nil) (most 0))
    (dolist (encoding '(:utf-16le :utf-16be))
      (let ((text (decoded-text octets start (text-end octets start end t) encoding)))
        (multiple-value-bind (weight different) (text-weight text)
          (when (and (plusp different) (> weight (* -10 different)) (or (null best) (> weight most)))
            (setf best text most weight)))))
    (if best (subseq best 0 (min 60 (length best))) (words-hint octets (1+ start) end t))))

(defun text-words (text &optional octets (room *metadata-value-most*))
  "TEXT as the value of a field, no longer than ROOM characters, those the note
shows, with how long it is when it is cut: its characters, or OCTETS, the octets
of the whole text when TEXT is only its start."
  (let ((start (subseq text 0 (min (- room 70) (length text)))))
    (cond (octets (format nil "~a... (the first ~:d characters of a text of ~:d octets)" start (length start) octets))
          ((> (length text) room) (format nil "~a... (~:d characters)" start (length text)))
          (t text))))

(defun kept-words (octets start end name &key (encoding :utf-8))
  "The text KEPT-TEXT reads, called with the same arguments, as the value of a
field: cut to what the note shows, what must be said of it kept whole."
  (multiple-value-bind (text whole doubt) (kept-text octets start end name :encoding encoding)
    (and text (format nil "~a~@[~a~]" (text-words text whole (- *metadata-value-most* (length doubt))) doubt))))

(defun text-field (label octets start end &key (name label) (encoding :utf-8))
  "The field (LABEL . WORDS) of the text in OCTETS from START below END, NAME in
what is said of it, ENCODING as KEPT-TEXT takes it; NIL when it was not read."
  (let ((words (kept-words octets start end name :encoding encoding)))
    (and words (cons label words))))

;;; Words where there should be none

(defparameter *words-tried-most* 2000
  "The most places of one stretch of octets tried for words in 16 bits: past
them it is taken to hold some.")

(defun rising-p (octets start end)
  "True when no octet of OCTETS from START below END is less than the one before
it, as in a table (that of a JPEG's codes has 39 letters and figures in a row)."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (optimize speed))
  (loop for at of-type fixnum from (1+ start) below end always (<= (aref octets (1- at)) (aref octets at))))

(defun words-in (octets start end)
  "Where something in OCTETS from START below END looks like words, and in which
encoding, or NIL: characters of plain text in a row, in UTF-8, or in UTF-16 of
any script (WIDE-WORDS-IN), 10 of them, or in more than 1,000 octets, where
numbers look so by chance, 24. O(END - START)."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (optimize speed))
  (let ((least (if (> (- end start) 1000) 24 10)) (narrow 0) (wide 0) (plain 0) (at start) (pair start) (from start)
        (kana nil))
    (declare (type fixnum least narrow wide plain at pair from))
    (flet ((plain-p (octet) (<= 32 (the (unsigned-byte 8) octet) 126)))
      (declare (inline plain-p))
      (loop while (< at end)
            do (let* ((octet (aref octets at))
                      (length (cond ((plain-p octet) 1) ((<= #xC3 octet #xDF) 2) ((<= #xE0 octet #xEF) 3) (t 0))))
                 (declare (type fixnum length))
                 (cond ((and (plusp length) (<= (+ at length) end)
                             (loop for i of-type fixnum from (1+ at) below (+ at length)
                                   always (= #x80 (logand #xC0 (aref octets i)))))
                        (incf at length)
                        (when (zerop narrow) (setf from (- at length)))
                        (when (= (incf narrow) least)
                          (cond ((rising-p octets from at) (setf narrow 0))
                                ;; Kana in UTF-16 has a 0 at every second place
                                ((loop for i of-type fixnum from from below (- at 2)
                                       always (or (= #x30 (aref octets i)) (= #x30 (aref octets (1+ i)))))
                                 (unless kana (setf kana from))
                                 (setf narrow 0))
                                (t (return-from words-in (values from :utf-8))))))
                       (t (incf at) (setf narrow 0)))))
      (loop while (< (1+ pair) end)
            do (cond ((and (or (plain-p (aref octets pair)) (>= (aref octets pair) #xC0))
                           (zerop (aref octets (1+ pair))))
                      (when (zerop wide) (setf from pair plain 0))
                      (when (plain-p (aref octets pair)) (incf plain))
                      (incf pair 2)
                      ;; letters beyond ASCII among them, but not many
                      (when (and (>= (incf wide) least) (>= (* 3 plain) (* 2 wide)))
                        ;; to the end of the row: in the other order a zero stands before it, and none after its last
                        (loop while (and (< (1+ pair) end) (zerop (aref octets (1+ pair)))
                                         (or (plain-p (aref octets pair)) (>= (aref octets pair) #xC0)))
                              do (incf pair 2))
                        (return-from words-in
                          (if (and (> from start) (zerop (aref octets (1- from))) (< pair end)
                                   (or (plain-p (aref octets pair)) (>= (aref octets pair) #xC0)))
                              (values (1- from) :utf-16be)
                              (values from :utf-16le)))))
                     (t (incf pair) (setf wide 0)))))
    (multiple-value-bind (from encoding) (wide-words-in octets start end least)
      (cond (from (values from encoding)) (kana (values kana :utf-8))))))

(declaim (inline wide-class))
(defun wide-class (octets at big)
  "What the character in UTF-16 at AT in OCTETS, its most significant octet first
when BIG, says of the row it stands in: its high octet, or a number for all of Han
or all of Hangul; 0 for a space, a figure or a sign, which stand in any; -1 when it
stands in none."
  (declare (type tuatara.text:octets octets) (type fixnum at) (optimize speed))
  (let ((high (aref octets (if big at (1+ at)))) (low (aref octets (if big (1+ at) at))))
    (cond ((<= #x34 high #x9F) #x100)
          ((<= #xAC high #xD7) #x101)
          ((and (zerop high) (<= 32 low 126)) 0)
          ((= high #x20) 0)
          ((<= #x30 high #x31) #x100)
          ((or (zerop high) (<= #xD8 high #xF8)) -1)
          (t high))))

(defun wide-row (octets start end from big)
  "Where the row of characters in UTF-16 begins that FROM stands in, in OCTETS from
START below END, their order BIG, and how sound it is in that order: how many
characters it has, how many of them spaces, and whether that is a letter which half
of what stands beside the row makes in the wrong order, its last or its first.
O(the row)."
  (declare (type tuatara.text:octets octets) (type fixnum start end from))
  (let ((kind 0) (first from) (last from) (spaces 0))
    (labels ((code (at) (logior (ash (aref octets (if big at (1+ at))) 8) (aref octets (if big (1+ at) at))))
             (within-p (at)
               (let ((class (wide-class octets at big)))
                 (and (>= class 0) (or (zerop class) (zerop kind) (= class kind))
                      (progn (when (plusp class) (setf kind class))
                             (when (= 32 (code at)) (incf spaces))
                             t)))))
      (loop while (and (< (1+ last) end) (within-p last)) do (incf last 2))
      (loop while (and (>= (- first 2) start) (within-p (- first 2))) do (decf first 2))
      (values first
              ;; when nothing tells them apart, the order most programs write
              (+ (* 8 spaces) (* 2 (- last first)) (if (alpha-char-p (code-char (code (if big (- last 2) first)))) 2 0)
                 (if big 0 1))))))

(defun wide-words-weight (octets from big least)
  "How likely LEAST characters from FROM in OCTETS are words in UTF-16, their order
BIG: TEXT-WEIGHT's for each different one, or NIL when they are none, too few of
them different, or numbers of a table that rise or fall."
  (let ((text (utf-16-text octets :start from :end (+ from (* 2 least)) :big-endian big)))
    (multiple-value-bind (weight different) (text-weight text)
      (let ((share (float (/ weight (max 1 different)) 1.0)))
        (and (= least (length text)) (>= different 5) (>= share -9.8)
             (loop for i from 1 below least thereis (char< (char text i) (char text (1- i))))
             (loop for i from 1 below least thereis (char> (char text i) (char text (1- i))))
             share)))))

(defun wide-words-from (octets start end big least tried)
  "Where the first LEAST characters in a row that are words begin in OCTETS below
END, every second octet from START tried, in UTF-16 of the order BIG, and how likely
they are (WIDE-WORDS-WEIGHT); NIL when none are. TRIED counts the places tried, in
a cons; past *WORDS-TRIED-MOST* the next is taken for some, with T."
  (declare (type tuatara.text:octets octets) (type fixnum start end least) (type cons tried) (optimize speed))
  (let ((row 0) (kind 0))
    (declare (type fixnum row kind))
    (loop for at of-type fixnum from start below (1- end) by 2
          do (let ((class (wide-class octets at big)))
               (declare (type fixnum class))
               (cond ((= class -1) (setf row 0 kind 0))
                     ((or (zerop class) (zerop kind) (= class kind))
                      (incf row) (when (plusp class) (setf kind class)))
                     (t (setf row 1 kind class)))
               (when (and (>= row least) (plusp kind))
                 (let* ((from (- at (* 2 (1- least)))) (weight (wide-words-weight octets from big least)))
                   (declare (type fixnum from))
                   (cond (weight (return (values from weight)))
                         ((> (the fixnum (incf (the fixnum (car tried)))) (the fixnum *words-tried-most*))
                          (return (values from t)))))
                 (setf row (floor least 2)))))))

(defun wide-words-in (octets start end least)
  "Where LEAST characters in a row in OCTETS from START below END are words in
UTF-16 of any script, and in which order of octets; NIL when none are. A row has
one high octet throughout, spaces and punctuation aside, or is all of Han or
all of Hangul, and is weighed as LIKELY-TEXT weighs one. Where the same octets make
words in more than one way the likeliest is taken, or of those as likely the
soundest (WIDE-ROW)."
  (let ((tried (list 0)))
    (loop for (big shift) in '((t 0) (t 1) (nil 0) (nil 1))
          do (multiple-value-bind (from weight) (wide-words-from octets (+ start shift) end big least tried)
               (cond ((null from))
                     ((eq weight t) (return (values from (if big :utf-16be :utf-16le))))
                     (t (return (likeliest-wide-words octets start end least from big weight))))))))

(defun likeliest-wide-words (octets start end least from big weight)
  "The values of WIDE-WORDS-IN for the words at FROM in the order BIG, WEIGHT being
how likely they are, weighed against the other ways to read the same octets."
  (let ((reach (* 4 least)) (tried (list 0)))
    (multiple-value-bind (first sound) (wide-row octets start end from big)
      (loop for (order apart) in `((,(not big) 1) (,(not big) 0) (,big 1))
            for low = (max start (- from reach))
            do (multiple-value-bind (at other)
                   (wide-words-from octets (if (= apart (mod (- low from) 2)) low (1+ low))
                                    (min end (+ from reach reach)) order least tried)
                 (when (realp other)
                   (multiple-value-bind (its-first its-sound) (wide-row octets start end at order)
                     (when (or (> other (+ weight 2)) (and (> other (- weight 2)) (> its-sound sound)))
                       (setf first its-first sound its-sound big order weight other))))))
      (values first (if big :utf-16be :utf-16le)))))

(defun words-hint (octets start end &optional text-p)
  "The first words WORDS-IN finds in OCTETS from START below END, 60 characters at
most, and where they begin, or NIL; with TEXT-P they are known to be a text, and
its start is given whatever it says."
  (multiple-value-bind (at encoding) (if text-p (values start nil) (words-in octets start end))
    (when at
      (let* ((to (min end (+ at (if (and encoding (wide-encoding-p encoding)) 120 90))))
             ;; no character cut in two
             (to (or (loop for i from to above (max at (- to 4))
                           when (or (= i end) (/= #x80 (logand (aref octets i) #xC0))) return i)
                     to))
             (text (if encoding
                       (if (wide-encoding-p encoding)
                           (decoded-text octets at to encoding)
                           (octets-text octets at to))
                       (likely-text octets at to :utf-8 (< to end))))
             (text (subseq text 0 (or (position-if (lambda (c) (< (char-code c) 32)) text
                                                   :start (if text-p (length text) (min 5 (length text))))
                                      (length text)))))
        (values (if (> (length text) 60) (subseq text 0 60) text) at)))))

;;; Lines of a note

(defun metadata-line (text)
  "TEXT, words of a file (its name, a value in it), as a line of a note shows
them: each character that hides, or turns text round, as its code
\(ESCAPE-CONTROLS), and none read as markup (ORG-SAFE-LINE). All words of a file
go into the notes on it through here."
  (org-safe-line (escape-controls text)))

(defun metadata-value (text)
  "TEXT, a value a file holds, as the note shows it: its first
*METADATA-VALUE-MOST* characters, on one line, each that hides or turns text
round shown as its code and kept from being read as markup (METADATA-LINE), and
how many characters it has when they are more. It is cut first, so that a long
value is never escaped whole and the cut never falls within what keeps a
character from markup."
  (let ((text (string-trim '(#\Space #\Tab #\Nul) (or text "")))
        (most *metadata-value-most*))
    (flet ((shown (text)
             ;; line ends become a space, which is how a value of several lines is shown
             (metadata-line (if (find-if (lambda (c) (member c '(#\Return #\Newline #\Tab))) text)
                                (cl-ppcre:regex-replace-all "[\\r\\n\\t]+" text " ")
                                text))))
      (if (> (length text) most)
          (format nil "~a... (~:d characters)" (shown (subseq text 0 most)) (length text))
          (shown text)))))

(defun metadata-lines (fields out)
  "Write to OUT a line - LABEL :: VALUE for each of FIELDS, each (LABEL .
VALUE), both as METADATA-VALUE shows them; those with no value left out.
Two colons or more in a label, which a file names itself, are written as
one, so that the line's first :: always ends its label, for Org and for a
program reading the note."
  (loop for (label . value) in fields
        when (plusp (length value))
        do (format out "- ~a :: ~a~%" (org-safe-term (metadata-value label) :escaped t) (metadata-value value))))
