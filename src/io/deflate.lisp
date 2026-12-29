;;;; src/io/deflate.lisp --- Deflated data packed and unpacked (RFC 1951); CRC-32.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What zip archives, PDF streams, PNG pictures and the frames sent to a
;;;; remote frontend are packed with. INFLATE follows Mark Adler's puff.c and
;;;; unpacks no more than its limit, so that data made to fill the memory
;;;; cannot; damaged data is refused with a ZIP-ERROR. DEFLATE packs what
;;;; INFLATE reads, for what is sent where octets cost.

(in-package #:tuatara.io)

(defvar *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c))))
  "The table of CRC-32, as zip's entries and PNG's chunks are checked by.")

(defun crc32 (octets &optional (start 0) (end (length octets)) (previous 0))
  "The CRC-32 of OCTETS from START below END; with PREVIOUS, the CRC-32 of the
octets before them, that of the two together."
  (let ((c (logxor previous #xFFFFFFFF)) (table *crc-table*))
    (declare (type (unsigned-byte 32) c) (type (simple-array (unsigned-byte 32) (256)) table))
    (sb-kernel:with-array-data ((octets octets) (start start) (end end))
      (declare (type (simple-array (unsigned-byte 8) (*)) octets) (optimize speed))
      (loop for i of-type fixnum from start below end
            do (setf c (logxor (aref table (logand (logxor c (aref octets i)) #xFF)) (ash c -8)))))
    (logxor c #xFFFFFFFF)))

(defparameter *zip-largest-entry* (* 64 1024 1024)
  "The most octets one entry of a zip archive (a part of a Word document) is
unpacked to; a larger one is refused, so that an archive made to fill the
memory when unpacked cannot.")

(define-condition zip-error (error)
  ((reason :initarg :reason :reader zip-error-reason :documentation "Why, in words."))
  (:report (lambda (c stream) (format stream "~a" (zip-error-reason c))))
  (:documentation "A zip archive that cannot be read: damaged, of a kind not read, or too large unpacked."))

(defun zip-fail (format &rest arguments)
  "Signal a ZIP-ERROR saying FORMAT with ARGUMENTS."
  (error 'zip-error :reason (apply #'format nil format arguments)))

;;; Inflating, as RFC 1951 says, after Mark Adler's puff

(deftype inflate-table () '(simple-array (unsigned-byte 16) (*)))

(declaim (type inflate-table *inflate-length-base* *inflate-length-extra* *inflate-distance-base*
               *inflate-distance-extra*))
(sb-ext:define-load-time-global *inflate-length-base*
    (coerce #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258) 'inflate-table)
  "The lengths the length codes 257 to 285 begin at.")
(sb-ext:define-load-time-global *inflate-length-extra*
    (coerce #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0) 'inflate-table)
  "The extra bits after each length code.")
(sb-ext:define-load-time-global *inflate-distance-base*
    (coerce #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289
              16385 24577)
            'inflate-table)
  "The distances the distance codes 0 to 29 begin at.")
(sb-ext:define-load-time-global *inflate-distance-extra*
    (coerce #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13) 'inflate-table)
  "The extra bits after each distance code.")
(defparameter *inflate-code-order* #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15)
  "The order the code lengths of a dynamic block's code lengths come in.")

(defconstant +inflate-fast-bits+ 9
  "How many bits of a code INFLATE looks up at once; longer codes are read a bit at a time.")

(defun inflate-huffman-table (lengths)
  "The canonical Huffman table of the code LENGTHS (a vector, a length a
symbol, 0 for a symbol not used) of deflated data, as INFLATE decodes with it:
a list of how many codes there are of each length, the symbols in code order,
and a table of the first +INFLATE-FAST-BITS+ bits of the codes no longer than
that. Signals ZIP-ERROR for lengths that hold more codes than they can."
  (let ((count (make-array 16 :element-type 'fixnum :initial-element 0))
        (offsets (make-array 16 :element-type 'fixnum :initial-element 0))
        (symbols (make-array (length lengths) :element-type 'fixnum :initial-element 0))
        (fast (make-array (ash 1 +inflate-fast-bits+) :element-type '(unsigned-byte 16)
                                                       :initial-element 0)))
    (loop for l across lengths do (incf (aref count l)))
    (setf (aref count 0) 0)
    ;; more codes of a length than the codes shorter leave room for
    (let ((left 1))
      (loop for l from 1 to 15
            do (setf left (- (* 2 left) (aref count l)))
               (when (minusp left) (zip-fail "damaged packed data: more codes than their lengths hold"))))
    (loop for l from 1 below 15 do (setf (aref offsets (1+ l)) (+ (aref offsets l) (aref count l))))
    (loop for symbol from 0 for l across lengths
          when (plusp l) do (setf (aref symbols (aref offsets l)) symbol) (incf (aref offsets l)))
    ;; each short code, its bits reversed as the data holds them, at every entry it begins
    (let ((code 0) (index 0))
      (declare (type fixnum code index))
      (loop for l of-type fixnum from 1 to +inflate-fast-bits+
            do (dotimes (k (aref count l))
                 (let ((reversed 0))
                   (declare (type fixnum reversed))
                   (dotimes (b l) (setf reversed (logior (ash reversed 1) (ldb (byte 1 b) code))))
                   (loop for entry of-type fixnum from reversed below (length fast) by (ash 1 l)
                         do (setf (aref fast entry) (logior (ash (aref symbols index) 4) l))))
                 (incf code) (incf index))
               (setf code (ash code 1))))
    (list* count symbols fast)))

(sb-ext:define-load-time-global *inflate-fixed-lengths*
    (inflate-huffman-table (let ((lengths (make-array 288)))
                             (dotimes (i 288 lengths)
                               (setf (aref lengths i) (cond ((< i 144) 8) ((< i 256) 9) ((< i 280) 7) (t 8))))))
  "The table of the literal and length codes of a block packed with the fixed codes.")
(sb-ext:define-load-time-global *inflate-fixed-distances*
    (inflate-huffman-table (make-array 30 :initial-element 5))
  "The table of the distance codes of a block packed with the fixed codes.")

(defun stored-block-length (octets at end)
  "How many octets the block stored as it is holds, of the deflated data
OCTETS up to END, whose length and check stand at AT, its octets after them.
Signals ZIP-ERROR when the two differ or the data ends first."
  (declare (type fixnum at end))
  (when (> (+ at 4) end) (zip-fail "damaged packed data: a stored block ends too soon"))
  (let ((length (octets-integer octets at 2)))
    (unless (= (octets-integer octets (+ at 2) 2) (logxor length #xFFFF))
      (zip-fail "damaged packed data: a stored block's length and its check differ"))
    (when (> (+ at 4 length) end) (zip-fail "damaged packed data: a stored block ends too soon"))
    length))

(defconstant +deflate-most-packed+ 1032
  "The most octets one octet of deflated data stands for: four matches of 258,
each written in two bits.")

(defun inflate (octets &key (start 0) (end (length octets)) (limit *zip-largest-entry*) size prefix)
  "The octets the deflated data OCTETS from START below END stand for, at most
LIMIT of them, SIZE of them when that is known, and as a second value where
the data ends in OCTETS. Signals ZIP-ERROR for data that is damaged or would
unpack to more; with PREFIX, data that would unpack to more gives its first
LIMIT octets instead, and no second value. SIZE is taken from the file, so no
more room is made for it than the data could fill."
  (let ((octets (coerce octets 'tuatara.text:octets))
        (out (tuatara.text:make-octets (min limit (if size
                                                      (min size (* +deflate-most-packed+ (1+ (- end start))))
                                                      (max 1024 (* 4 (- end start)))))))
        (fill 0) (at start) (bit-buffer 0) (bit-count 0))
    (declare (type tuatara.text:octets octets out) (type fixnum fill at end limit) (type (integer 0 31) bit-count)
             (type (unsigned-byte 32) bit-buffer) (optimize speed))
    (labels ((bits (need)
               (declare (type (integer 0 16) need))
               (loop while (< bit-count need)
                     do (when (>= at end) (zip-fail "damaged packed data: it ends too soon"))
                        (setf bit-buffer (logior bit-buffer (ash (aref octets at) bit-count)))
                        (incf at) (incf bit-count 8))
               (prog1 (ldb (byte need 0) bit-buffer)
                 (setf bit-buffer (ash bit-buffer (- need))) (decf bit-count need)))
             (put (o)
               (declare (type (unsigned-byte 8) o))
               (when (= fill (length out))
                 (when (>= fill limit)
                   (if prefix
                       (return-from inflate out)
                       (zip-fail "a part unpacks to more than ~:d octets" limit)))
                 (setf out (replace (tuatara.text:make-octets (min limit (max 1024 (* 2 (length out))))) out)))
               (setf (aref out fill) o)
               (incf fill))
             (decode (h)
               ;; a code of up to +INFLATE-FAST-BITS+ bits from the table, a longer one a bit at a time
               (loop while (and (< bit-count +inflate-fast-bits+) (< at end))
                     do (setf bit-buffer (logior bit-buffer (ash (aref octets at) bit-count)))
                        (incf at) (incf bit-count 8))
               (let* ((fast (cddr h))
                      (entry (aref (the (simple-array (unsigned-byte 16) (*)) fast)
                                   (ldb (byte +inflate-fast-bits+ 0) bit-buffer)))
                      (length (logand entry 15)))
                 (when (and (plusp length) (<= length bit-count))
                   (setf bit-buffer (ash bit-buffer (- length)))
                   (decf bit-count length)
                   (return-from decode (ash entry -4))))
               (let ((code 0) (first 0) (index 0) (count (car h)) (symbols (cadr h)))
                 (declare (type fixnum code first index)
                          (type (simple-array fixnum (16)) count) (type (simple-array fixnum (*)) symbols))
                 (loop for l from 1 to 15
                       do (setf code (logior code (bits 1)))
                          (let ((c (aref count l)))
                            (when (< (- code c) first)
                              (return-from decode (aref symbols (+ index (- code first)))))
                            (incf index c) (incf first c)
                            (setf first (ash first 1) code (ash code 1))))
                 (zip-fail "damaged packed data: a code that is none")))
             (codes (lengths-table distances-table)
               (loop
                 (let ((symbol (the fixnum (decode lengths-table))))
                   (cond ((< symbol 256) (put symbol))
                         ((= symbol 256) (return))
                         (t (let ((s (- symbol 257)))
                              (when (>= s 29) (zip-fail "damaged packed data: a length that is none"))
                              (let* ((length (+ (aref *inflate-length-base* s) (bits (aref *inflate-length-extra* s))))
                                     (d (the fixnum (decode distances-table)))
                                     (distance (progn
                                                 (when (>= d 30)
                                                   (zip-fail "damaged packed data: a distance that is none"))
                                                 (+ (aref *inflate-distance-base* d)
                                                    (bits (aref *inflate-distance-extra* d))))))
                                (when (> distance fill) (zip-fail "damaged packed data: a distance too far back"))
                                (dotimes (i length) (put (aref out (- fill distance))))))))))))
      (loop
        (let ((last (bits 1)) (type (bits 2)))
          (case type
            ;; the whole octets DECODE read ahead belong to the stored block; the bits short of an octet do not
            (0 (decf at (ash bit-count -3))
               (setf bit-buffer 0 bit-count 0)
               (let ((n (stored-block-length octets at end)))
                 (declare (type fixnum n))
                 (incf at 4)
                 (loop repeat n do (put (aref octets at)) (incf at))))
            (1 (codes *inflate-fixed-lengths* *inflate-fixed-distances*))
            (2 (let* ((nlen (+ 257 (bits 5))) (ndist (+ 1 (bits 5))) (ncode (+ 4 (bits 4)))
                      (lengths (make-array 19 :initial-element 0)))
                 (when (or (> nlen 286) (> ndist 30)) (zip-fail "damaged packed data: too many codes"))
                 (dotimes (i ncode) (setf (aref lengths (aref *inflate-code-order* i)) (bits 3)))
                 (let ((lencode (inflate-huffman-table lengths))
                       (all (make-array (+ nlen ndist) :initial-element 0))
                       (i 0))
                   (loop while (< i (+ nlen ndist))
                         do (let ((symbol (decode lencode)))
                              (if (< symbol 16)
                                  (progn (setf (aref all i) symbol) (incf i))
                                  (let* ((previous (cond ((/= symbol 16) 0)
                                                         ((plusp i) (aref all (1- i)))
                                                         (t (zip-fail "damaged packed data: a repeat of nothing"))))
                                         (times (case symbol
                                                  (16 (+ 3 (bits 2)))
                                                  (17 (+ 3 (bits 3)))
                                                  (t (+ 11 (bits 7))))))
                                    (when (> (+ i times) (+ nlen ndist))
                                      (zip-fail "damaged packed data: too many lengths"))
                                    (dotimes (k times) (setf (aref all i) previous) (incf i))))))
                   (when (zerop (aref all 256)) (zip-fail "damaged packed data: no code ends the block"))
                   (codes (inflate-huffman-table (subseq all 0 nlen)) (inflate-huffman-table (subseq all nlen))))))
            (t (zip-fail "damaged packed data: a block of no kind")))
          (when (= last 1) (return)))))
    ;; whole octets read ahead are no part of the data
    (values (if (= fill (length out)) out (subseq out 0 fill)) (- at (ash bit-count -3)))))

;;; Packing: deflated data (RFC 1951), one dynamic Huffman block per stretch

(defconstant +deflate-window+ 32768 "How far back in the text a match may reach.")
(defconstant +deflate-block-tokens+ 262144 "The most literals and matches of one block.")
(defconstant +deflate-chain+ 16 "How many earlier places with the same three octets a match is sought among.")

(defparameter *deflate-length-codes*
  (let ((codes (make-array 259 :element-type '(unsigned-byte 16) :initial-element 0)))
    (loop for code from 0 to 28
          do (loop for length from (aref *inflate-length-base* code)
                     to (min 258 (+ (aref *inflate-length-base* code) (1- (ash 1 (aref *inflate-length-extra* code)))))
                   do (setf (aref codes length) code)))
    codes)
  "For each length a match can have, its code (from 0, a symbol being this past 256).")

(defun deflate-distance-code (distance)
  "The code from 0 of a match going back DISTANCE octets."
  (declare (type fixnum distance))
  (1- (tuatara.runtime:bisect (code 0 30) (<= (the fixnum (aref *inflate-distance-base* code)) distance))))

(defun huffman-lengths (counts most)
  "For each symbol of COUNTS (how often it comes), the bits of a code for it
of at most MOST bits, 0 for one that never comes; those that come most have
the shortest. One symbol alone gets one bit."
  (let* ((lengths (make-array (length counts) :element-type '(unsigned-byte 8) :initial-element 0))
         (used (sort (loop for symbol from 0 below (length counts) when (plusp (aref counts symbol)) collect symbol)
                     #'> :key (lambda (symbol) (aref counts symbol)))))
    (cond ((null used))
          ((null (rest used)) (setf (aref lengths (first used)) 1))
          (t (let* ((depths (make-array (length counts) :initial-element 0))
                    (nodes (sort (loop for symbol in used collect (cons (aref counts symbol) (list symbol)))
                                 #'< :key #'car)))
               (loop while (rest nodes)
                     do (let* ((a (pop nodes)) (b (pop nodes)) (symbols (append (cdr a) (cdr b))))
                          (dolist (symbol symbols) (incf (aref depths symbol)))
                          (setf nodes (merge 'list (list (cons (+ (car a) (car b)) symbols)) nodes #'< :key #'car))))
               ;; the lengths that came out, the longest brought within MOST and paid for by others' being longer
               (let ((how-many (make-array (+ most 2) :initial-element 0)) (total 0))
                 (dolist (symbol used) (incf (aref how-many (min most (aref depths symbol)))))
                 (loop for length from 1 to most
                       do (incf total (ash (aref how-many length) (- most length))))
                 (loop while (> total (ash 1 most))
                       do (decf (aref how-many most))
                          (loop for length from (1- most) downto 1
                                do (when (plusp (aref how-many length))
                                     (decf (aref how-many length))
                                     (incf (aref how-many (1+ length)) 2)
                                     (return)))
                          (decf total))
                 (let ((symbols used))
                   (loop for length from 1 to most
                         do (loop repeat (aref how-many length)
                                  do (setf (aref lengths (pop symbols)) length))))))))
    lengths))

(defun huffman-codes (lengths)
  "The code of each symbol of LENGTHS (HUFFMAN-LENGTHS), as deflated data has
it, its first bit the lowest."
  (let ((how-many (make-array 16 :initial-element 0)) (next (make-array 16 :initial-element 0))
        (codes (make-array (length lengths) :element-type '(unsigned-byte 16) :initial-element 0)))
    (loop for length across lengths do (incf (aref how-many length)))
    (setf (aref how-many 0) 0)
    (loop for length from 1 to 15
          do (setf (aref next length) (ash (+ (aref next (1- length)) (aref how-many (1- length))) 1)))
    (loop for symbol from 0 for length across lengths
          when (plusp length)
            do (let ((code (aref next length)) (reversed 0))
                 (incf (aref next length))
                 (dotimes (bit length) (setf reversed (logior (ash reversed 1) (ldb (byte 1 bit) code))))
                 (setf (aref codes symbol) reversed)))
    codes))

(define-record (bit-writer (:constructor make-bit-writer (size &aux (octets (tuatara.text:make-octets size))))
                          (:copier nil))
  "Deflated data being written: the first FILL of OCTETS, then the COUNT bits
of BUFFER not yet a whole octet."
  (octets nil :type tuatara.text:octets :documentation "The octets WRITER has written.")
  (fill 0 :type fixnum :documentation "How many of WRITER's octets are written.")
  (buffer 0 :type (unsigned-byte 62) :documentation "The bits WRITER holds short of a whole octet.")
  (count 0 :type (integer 0 62) :documentation "How many bits WRITER holds short of a whole octet."))

(setf (documentation 'make-bit-writer 'function) "An empty BIT-WRITER with room for SIZE octets before it grows.")

(defun write-bits (writer value count)
  "Add the COUNT low bits of VALUE to WRITER, the lowest first."
  (declare (type bit-writer writer) (type (unsigned-byte 32) value) (type (integer 0 32) count))
  (setf (bit-writer-buffer writer) (logior (bit-writer-buffer writer) (ash value (bit-writer-count writer))))
  (incf (bit-writer-count writer) count)
  (loop while (>= (bit-writer-count writer) 8)
        do (when (= (bit-writer-fill writer) (length (bit-writer-octets writer)))
             (setf (bit-writer-octets writer)
                   (replace (tuatara.text:make-octets (* 2 (length (bit-writer-octets writer))))
                            (bit-writer-octets writer))))
           (setf (aref (bit-writer-octets writer) (bit-writer-fill writer)) (logand 255 (bit-writer-buffer writer)))
           (incf (bit-writer-fill writer))
           (setf (bit-writer-buffer writer) (ash (bit-writer-buffer writer) -8))
           (decf (bit-writer-count writer) 8)))

(defun code-length-runs (lengths)
  "LENGTHS, a list of a block's code lengths, run-length coded as deflated
data has them: a list of (SYMBOL . REPEATS), REPEATS NIL for a length as it is."
  (let ((runs '()) (all lengths))
    (loop while all
          do (let* ((length (first all))
                    (run (or (position-if-not (lambda (other) (= other length)) all) (length all))))
               (setf all (nthcdr run all))
               (loop while (plusp run)
                     do (cond ((and (zerop length) (>= run 11))
                               (let ((n (min run 138))) (push (cons 18 n) runs) (decf run n)))
                              ((and (zerop length) (>= run 3))
                               (let ((n (min run 10))) (push (cons 17 n) runs) (decf run n)))
                              (t (push (cons length nil) runs)
                                 (decf run)
                                 (let ((more (min run 6)))
                                   (when (and (plusp length) (>= more 3))
                                     (push (cons 16 more) runs)
                                     (decf run more))))))))
    (nreverse runs)))

(defun write-block-codes (writer literal-lengths distance-lengths final)
  "Begin a dynamic Huffman block in WRITER, the last when FINAL, saying the
code lengths LITERAL-LENGTHS and DISTANCE-LENGTHS."
  (let* ((hlit (max 257 (1+ (or (position-if #'plusp literal-lengths :from-end t) 0))))
         (hdist (max 1 (1+ (or (position-if #'plusp distance-lengths :from-end t) 0))))
         (runs (code-length-runs (concatenate 'list (subseq literal-lengths 0 hlit) (subseq distance-lengths 0 hdist))))
         (counts (make-array 19 :initial-element 0)))
    (dolist (run runs) (incf (aref counts (car run))))
    (let* ((lengths (huffman-lengths counts 7))
           (codes (huffman-codes lengths))
           (hclen (max 4 (1+ (or (position-if (lambda (symbol) (plusp (aref lengths symbol))) *inflate-code-order*
                                              :from-end t)
                                 0)))))
      (write-bits writer (if final 1 0) 1)
      (write-bits writer 2 2)
      (write-bits writer (- hlit 257) 5)
      (write-bits writer (- hdist 1) 5)
      (write-bits writer (- hclen 4) 4)
      (dotimes (i hclen) (write-bits writer (aref lengths (aref *inflate-code-order* i)) 3))
      (dolist (run runs)
        (write-bits writer (aref codes (car run)) (aref lengths (car run)))
        (case (car run)
          (16 (write-bits writer (- (cdr run) 3) 2))
          (17 (write-bits writer (- (cdr run) 3) 3))
          (18 (write-bits writer (- (cdr run) 11) 7)))))))

(defun write-deflate-block (writer tokens count final)
  "Write the first COUNT of TOKENS to WRITER as one dynamic Huffman block, the
last when FINAL. A token below 256 is that octet; any other a match, its
length in the bits above 16 and how far back it reaches in those below."
  (declare (type (simple-array (unsigned-byte 32) (*)) tokens) (type fixnum count))
  (let ((literal-counts (make-array 286 :initial-element 0))
        (distance-counts (make-array 30 :initial-element 0)))
    (setf (aref literal-counts 256) 1)
    (dotimes (i count)
      (let ((token (aref tokens i)))
        (if (< token 256)
            (incf (aref literal-counts token))
            (progn (incf (aref literal-counts (+ 257 (aref *deflate-length-codes* (ash token -16)))))
                   (incf (aref distance-counts (deflate-distance-code (logand token 65535))))))))
    (when (every #'zerop distance-counts) (setf (aref distance-counts 0) 1))
    (let* ((literal-lengths (huffman-lengths literal-counts 15)) (literal-codes (huffman-codes literal-lengths))
           (distance-lengths (huffman-lengths distance-counts 15)) (distance-codes (huffman-codes distance-lengths)))
      (write-block-codes writer literal-lengths distance-lengths final)
      (dotimes (i count)
        (let ((token (aref tokens i)))
          (if (< token 256)
              (write-bits writer (aref literal-codes token) (aref literal-lengths token))
              (let* ((length (ash token -16)) (distance (logand token 65535))
                     (lc (aref *deflate-length-codes* length)) (dc (deflate-distance-code distance)))
                (write-bits writer (aref literal-codes (+ 257 lc)) (aref literal-lengths (+ 257 lc)))
                (write-bits writer (- length (aref *inflate-length-base* lc)) (aref *inflate-length-extra* lc))
                (write-bits writer (aref distance-codes dc) (aref distance-lengths dc))
                (write-bits writer (- distance (aref *inflate-distance-base* dc))
                            (aref *inflate-distance-extra* dc))))))
      (write-bits writer (aref literal-codes 256) (aref literal-lengths 256)))))

(defun deflate-stored (octets start end &optional (final t))
  "OCTETS from START below END as deflated data of stored blocks, unpacked;
the last of them the last of the data when FINAL."
  (let* ((blocks (max 1 (ceiling (- end start) 65535)))
         (out (tuatara.text:make-octets (+ (- end start) (* 5 blocks))))
         (fill 0) (at start))
    (dotimes (block blocks out)
      (let ((count (min 65535 (- end at))))
        (setf (aref out fill) (if (and final (= block (1- blocks))) 1 0)
              (aref out (+ fill 1)) (logand 255 count)
              (aref out (+ fill 2)) (ash count -8)
              (aref out (+ fill 3)) (logand 255 (lognot count))
              (aref out (+ fill 4)) (logand 255 (ash (lognot count) -8)))
        (replace out octets :start1 (+ fill 5) :start2 at :end2 (+ at count))
        (incf fill (+ 5 count))
        (incf at count)))))

(defun deflate (octets &key (start 0) (end (length octets)) (final t))
  "OCTETS from START below END as deflated data (RFC 1951), as INFLATE takes
it: in dynamic Huffman blocks, or stored when that would not be smaller.
Without FINAL, a piece of longer data that more pieces follow: its last block
not marked the last, its end on a whole octet (an empty stored block after
it), so that the next piece is put straight after it. Matches reach back
within the piece alone. A ZIP-ERROR for a piece ending past 2 GiB into OCTETS."
  (when (>= end (expt 2 31))
    (zip-fail "~:d octets are more than are packed at once" end))
  (let* ((octets (coerce octets 'tuatara.text:octets))
         (writer (make-bit-writer (max 1024 (ash (- end start) -2))))
         (head (make-array 32768 :element-type '(signed-byte 32) :initial-element -1))
         (previous (make-array 32768 :element-type '(signed-byte 32) :initial-element -1))
         ;; each token takes an octet at least: no more of them than octets
         (tokens (make-array (max 1 (min +deflate-block-tokens+ (- end start))) :element-type '(unsigned-byte 32)))
         (token-count 0)
         (at start))
    (declare (type tuatara.text:octets octets) (type fixnum start end token-count at)
             (type (simple-array (signed-byte 32) (*)) head previous)
             (type (simple-array (unsigned-byte 32) (*)) tokens))
    (labels ((hash (place)
               (declare (type fixnum place))
               (logand 32767 (logxor (ash (aref octets place) 10) (ash (aref octets (+ place 1)) 5)
                                     (aref octets (+ place 2)))))
             (remember (place)
               (declare (type fixnum place))
               (when (<= (+ place 3) end)
                 (let ((h (hash place)))
                   (setf (aref previous (logand place 32767)) (aref head h)
                         (aref head h) place))))
             (longest-match ()
               (let ((best 0) (distance 0) (limit (min 258 (- end at))))
                 (declare (type fixnum best distance limit))
                 (when (>= limit 3)
                   (loop with from of-type fixnum = (aref head (hash at))
                         repeat +deflate-chain+
                         while (and (>= from start) (> from (- at +deflate-window+)))
                         do (let ((length 0))
                              (declare (type fixnum length))
                              (loop while (and (< length limit)
                                               (= (aref octets (+ from length)) (aref octets (+ at length))))
                                    do (incf length))
                              (when (> length best)
                                (setf best length distance (- at from))
                                (when (= best limit) (return))))
                            (setf from (aref previous (logand from 32767)))))
                 (if (>= best 3) (values best distance) (values 0 0))))
             (token (value)
               (setf (aref tokens token-count) value)
               (incf token-count)
               (when (= token-count +deflate-block-tokens+)
                 (write-deflate-block writer tokens token-count nil)
                 (setf token-count 0))))
      (loop while (< at end)
            do (multiple-value-bind (length distance) (longest-match)
                 (declare (type fixnum length distance))
                 (cond ((plusp length)
                        (token (logior (ash length 16) distance))
                        (loop repeat length do (remember at) (incf at)))
                       (t (token (aref octets at))
                          (remember at)
                          (incf at)))))
      (write-deflate-block writer tokens token-count final)
      (if final
          (write-bits writer 0 7)
          ;; an empty stored block: three bits, the rest of the octet, then 0000 FFFF
          (progn (write-bits writer 0 3)
                 (write-bits writer 0 (mod (- 8 (bit-writer-count writer)) 8))
                 (write-bits writer 0 16)
                 (write-bits writer #xFFFF 16)))
      (if (>= (bit-writer-fill writer) (- end start))
          (deflate-stored octets start end final)
          (subseq (bit-writer-octets writer) 0 (bit-writer-fill writer))))))

(defun adler32 (octets start end)
  "The Adler-32 sum (RFC 1950) of OCTETS from START below END."
  (let ((a 1) (b 0))
    (declare (type (unsigned-byte 32) a b))
    (sb-kernel:with-array-data ((octets octets) (start start) (end end))
      (declare (type (simple-array (unsigned-byte 8) (*)) octets) (optimize speed))
      ;; the sums are taken modulo 65521 only every 5552 octets, the most before B could pass 32 bits
      (loop with at of-type fixnum = start
            while (< at end)
            do (let ((stop (min end (+ at 5552))))
                 (declare (type fixnum stop))
                 (loop while (< at stop)
                       do (incf a (aref octets at))
                          (incf b a)
                          (incf at))
                 (setf a (mod a 65521) b (mod b 65521)))))
    (logior (ash b 16) a)))

(defun zlib-deflate (octets &key (start 0) (end (length octets)))
  "OCTETS from START below END as zlib data (RFC 1950): the two-octet header,
the data DEFLATE makes, and the Adler-32 sum of OCTETS. It is what a PDF
stream with the filter /FlateDecode holds; ZLIB-OCTETS and any zlib reader
take it back."
  (let* ((octets (coerce octets 'tuatara.text:octets))
         (packed (deflate octets :start start :end end))
         (out (tuatara.text:make-octets (+ 2 (length packed) 4)))
         (sum (adler32 octets start end)))
    (setf (aref out 0) #x78 (aref out 1) #x9C)
    (replace out packed :start1 2)
    (loop for k from 0 below 4
          do (setf (aref out (+ 2 (length packed) k)) (ldb (byte 8 (* 8 (- 3 k))) sum)))
    out))
