;;;; src/io/zip.lisp --- Zip archives written and read, as a Word document (.docx) is one.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A .docx file is a zip archive of XML files and pictures. ZIP-OCTETS
;;;; writes one, each file stored as it is (zip's method 0, which every reader
;;;; takes), its name in UTF-8, its time the same always, so that the same
;;;; document gives the same octets. ZIP-ENTRIES and ZIP-ENTRY-OCTETS read
;;;; one, stored or deflated (INFLATE, deflate.lisp), each file no larger
;;;; unpacked than *ZIP-LARGEST-ENTRY* nor *ZIP-LARGEST-RATIO* times its
;;;; packed size, its cyclic redundancy check (CRC) checked; a locked or
;;;; damaged archive is refused with a ZIP-ERROR. ZIP-LOCKED-P tells, from the
;;;; directory at its end alone, whether an archive of any size holds an entry
;;;; locked with a password.

(in-package #:tuatara.io)

(defconstant +zip-piece+ (* 1024 1024)
  "How many octets of an entry given in pieces are deflated at once.")

(defvar *zip-pieced-most* #xFFFFFFFE
  "The most octets, packed or unpacked, an entry of a zip archive given in
pieces may hold; ZIP-WRITE gives a ZIP-ERROR past it.")

(defun zip-record (&rest fields)
  "The octets of a record of a zip archive made of FIELDS, given in turn as a
value and its width in octets: a whole number, written least significant
octet first in that many octets, or octets, written as they are (the width
then ignored)."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t)))
    (loop for (value width) on fields by #'cddr
          do (if (integerp value)
                 (octets-put-integer out value width)
                 (loop for o across value do (vector-push-extend o out))))
    (coerce out 'tuatara.text:octets)))

(defun zip-local-header (name method crc packed size &key pieced)
  "The header written before an entry of a zip archive: NAME, octets in UTF-8;
METHOD 0 (stored) or 8 (deflated); CRC, PACKED and SIZE its cyclic redundancy
check (CRC), its size packed and unpacked, 1980-01-01 00:00 its time. With
PIECED its data is given in pieces, CRC and sizes 0 here and given in 4
octets each in the data descriptor after it. An entry of 4 GB or more given
whole has its sizes in zip64's field."
  (let* ((big (and (not pieced) (or (>= packed #xFFFFFFFF) (>= size #xFFFFFFFF))))
         (extra (if big (zip-record 1 2 16 2 size 8 packed 8) #())))
    (zip-record #x04034b50 4 (if big 45 20) 2 (if pieced #x0808 #x0800) 2 method 2 0 2 33 2 (if pieced 0 crc) 4
                (if big #xFFFFFFFF packed) 4 (if big #xFFFFFFFF size) 4 (length name) 2 (length extra) 2
                name 0 extra 0)))

(defun zip-central-header (name crc packed size offset flags method)
  "The record of the central directory of a zip archive for the entry NAME,
octets in UTF-8, whose local header begins at OFFSET, with its CRC, PACKED
and SIZE, FLAGS and METHOD as its local header gives them (ZIP-LOCAL-HEADER).
An entry of 4 GB or more has its sizes in zip64's field, and one beginning
past 4 GB its OFFSET; nothing else is put there, so that the sizes of an
entry given in pieces stay in 4 octets, as its data descriptor gives them."
  (let* ((big (or (>= packed #xFFFFFFFF) (>= size #xFFFFFFFF)))
         (far (>= offset #xFFFFFFFF))
         (version (if (or big far) 45 20))
         (extra (if (or big far)
                    (apply #'zip-record 1 2 (+ (if big 16 0) (if far 8 0)) 2
                           (append (and big (list size 8 packed 8)) (and far (list offset 8))))
                    #())))
    (zip-record #x02014b50 4 version 2 version 2 flags 2 method 2 0 2 33 2 crc 4
                (if big #xFFFFFFFF packed) 4 (if big #xFFFFFFFF size) 4 (length name) 2
                (length extra) 2 0 2 0 2 0 2 0 4 (if far #xFFFFFFFF offset) 4
                name 0 extra 0)))

(defun zip-write (entries put)
  "Write a zip archive holding ENTRIES, in the order given, by calling PUT with
each piece of it in turn, octets PUT must take before it returns. ENTRIES is a
list, or a function of no arguments giving the next entry each time it is
called and NIL after the last, for entries known only as the ones before them
are written (the sheets of a spreadsheet). Each entry is (NAME DATA &key
METHOD): NAME a string, written in UTF-8, or those octets; DATA octets, a
string (as UTF-8), or a function of one argument it calls with each piece of
the entry's data in turn, octets or strings, so that no more than a piece is
held at once; METHOD :DEFLATED (the default) or :STORED. An entry given whole
has its sizes in its header, as the first entry of an OpenDocument file must;
one given in pieces is deflated a piece at a time, its sizes after it in 4
octets each, without zip64's field, which some programs refuse; such an entry
holds at most *ZIP-PIECED-MOST* octets, packed or unpacked, a ZIP-ERROR past
it. A stored entry given in pieces can be read only by a program that reads
the directory at the archive's end, as most do, for nothing before its sizes
tells where it ends. Past what a zip archive holds without them, 4 GB or
65,534 entries, zip64's records are written. Every entry's time is 1980-01-01
00:00, so that the same entries give the same octets. A ZIP-ERROR for a name
of more than 65,535 octets or an entry given in pieces past *ZIP-PIECED-MOST*.
Returns the octets written. Complexity: O(the data), memory O(a piece +
entries)."
  (let ((written 0) (central '()) (held nil))
    (labels ((emit (octets)
               (when (plusp (length octets))
                 (funcall put octets)
                 (incf written (length octets))))
             (octets (data) (if (stringp data) (tuatara.text:string-octets data) data)))
      (loop for rest = entries then (if (listp rest) (rest rest) rest)
            for entry = (if (functionp rest) (funcall rest) (first rest))
            while entry
            do (destructuring-bind (name data &key (method :deflated)) entry
                 (let* ((name (octets name))
                        (stored (eq method :stored))
                        (method (if stored 0 8))
                        (offset written))
                   (when (> (length name) #xFFFF)
                     (zip-fail "a name of ~:d octets is longer than a zip archive holds" (length name)))
                   (if (functionp data)
                       (let ((crc 0) (size 0) (packed 0) (fill 0)
                             ;; one piece's room, made once for every entry given in pieces
                             (held (or held (setf held (tuatara.text:make-octets +zip-piece+)))))
                         (flet ((out (final)
                                  (setf crc (crc32 held 0 fill crc))
                                  (incf size fill)
                                  (let ((made (cond ((not stored) (deflate held :end fill :final final))
                                                    ((= fill +zip-piece+) held)
                                                    (t (subseq held 0 fill)))))
                                    (incf packed (length made))
                                    (when (> (max size packed) *zip-pieced-most*)
                                      (zip-fail "~a is larger than an entry given in pieces may be"
                                                (tuatara.text:octets-string name)))
                                    (emit made))
                                  (setf fill 0)))
                           (emit (zip-local-header name method 0 0 0 :pieced t))
                           (funcall data (lambda (piece)
                                           (let ((piece (octets piece)))
                                             (loop with at = 0
                                                   while (< at (length piece))
                                                   do (let ((n (min (- (length piece) at) (- +zip-piece+ fill))))
                                                        (replace held piece :start1 fill :start2 at :end2 (+ at n))
                                                        (incf fill n)
                                                        (incf at n)
                                                        (when (= fill +zip-piece+) (out nil)))))))
                           (out t)
                           (emit (zip-record #x08074b50 4 crc 4 packed 4 size 4))
                           (push (list name crc packed size offset #x0808 method) central)))
                       (let* ((data (octets data))
                              (crc (crc32 data))
                              (made (if stored data (deflate data))))
                         (emit (zip-local-header name method crc (length made) (length data)))
                         (emit made)
                         (push (list name crc (length made) (length data) offset #x0800 method) central))))))
      (zip-write-directory (reverse central) written #'emit))))

(defun zip-write-directory (central start emit)
  "Write the central directory of a zip archive, its records CENTRAL, each the
arguments of ZIP-CENTRAL-HEADER for one entry in order, beginning at START
octets into the archive, by calling EMIT with each record, then its end,
with zip64's end and its locator before it past 4 GB or 65,534 entries.
Returns the archive's length in octets. Complexity: O(entries)."
  (let ((at start) (entries (length central)))
    (flet ((put (octets) (funcall emit octets) (incf at (length octets))))
      (dolist (entry central)
        (put (apply #'zip-central-header entry)))
      (let ((length (- at start)))
        (when (or (>= entries #xFFFF) (>= start #xFFFFFFFF) (>= length #xFFFFFFFF))
          (let ((record-at at))
            (put (zip-record #x06064b50 4 44 8 45 2 45 2 0 4 0 4 entries 8 entries 8 length 8 start 8))
            (put (zip-record #x07064b50 4 0 4 record-at 8 1 4))))
        (put (zip-record #x06054b50 4 0 2 0 2 (min entries #xFFFF) 2 (min entries #xFFFF) 2
                         (min length #xFFFFFFFF) 4 (min start #xFFFFFFFF) 4 0 2))
        at))))

(defun zip-octets (entries)
  "A zip archive holding ENTRIES, each (NAME . OCTETS) or (NAME . STRING), a
string as UTF-8, in the order given, stored uncompressed, as octets
\(ZIP-WRITE). A ZIP-ERROR, before anything is made, when the archive would
pass what a zip archive without zip64 holds: 4 GB in all, 65,534 entries
\(65,535 would mark a zip64 archive), or a name of more than 65,535 octets."
  (let* ((entries (mapcar (lambda (entry)
                            (list (tuatara.text:string-octets (car entry))
                                  (if (stringp (cdr entry)) (tuatara.text:string-octets (cdr entry)) (cdr entry))
                                  :method :stored))
                          entries))
         (size (+ 22 (loop for (name data) in entries sum (+ 30 46 (* 2 (length name)) (length data))))))
    (let ((long (find-if (lambda (entry) (> (length (first entry)) #xFFFF)) entries)))
      (when long
        (zip-fail "a name of ~:d octets is longer than a zip archive holds" (length (first long)))))
    (when (or (>= size #xFFFFFFFF) (>= (length entries) #xFFFF))
      (zip-fail "~:d entries of ~:d octets in all are too many for a zip archive without zip64"
                (length entries) size))
    (let ((out (make-array size :element-type '(unsigned-byte 8))) (fill 0))
      (zip-write entries (lambda (octets) (replace out octets :start1 fill) (incf fill (length octets))))
      out)))

;;; Reading: a zip archive's entries, stored or deflated

(defparameter *zip-largest-ratio* 200
  "The most an entry may grow by when unpacked, as a multiple of what it takes
packed (beyond its first megabyte); more is taken for an archive made to
fill the memory, and refused.")

(defun zip-directory (tail size read)
  "Where the central directory of a zip archive of SIZE octets is, found in
TAIL, its last octets: five values, the count of its entries, its start and
its length in octets, true for a zip64 archive, whose are read from the
record its locator points to by READ, a function of a position and a count
giving those octets of the archive (or fewer), and true for an archive in
parts (split over several files, whose end names a part other than the
first). NIL when TAIL holds no end of a central directory."
  (let* ((n (length tail))
         (end (loop for at downfrom (- n 22) to (max 0 (- n 22 65535))
                    when (and (>= at 0) (= (octets-integer tail at 4) #x06054b50)) return at)))
    (when end
      (let ((count (octets-integer tail (+ end 10) 2))
            (length (octets-integer tail (+ end 12) 4))
            (start (octets-integer tail (+ end 16) 4))
            ;; the number of this part, and of the one its directory begins in
            (parts (or (/= 0 (octets-integer tail (+ end 4) 2)) (/= 0 (octets-integer tail (+ end 6) 2)))))
        (if (and (or (= count #xFFFF) (= length #xFFFFFFFF) (= start #xFFFFFFFF))
                 (>= end 20) (= (octets-integer tail (- end 20) 4) #x07064b50))
            ;; zip64: where the directory is, in the record the locator just before the end points to
            (let* ((at (octets-integer tail (- end 12) 8))
                   (record (and (<= (+ at 56) size) (funcall read at 56))))
              (if (and record (= (length record) 56) (= (octets-integer record 0 4) #x06064b50))
                  (values (octets-integer record 32 8) (octets-integer record 48 8) (octets-integer record 40 8) t
                          parts)
                  (values count start length nil parts)))
            (values count start length nil parts))))))

(defun zip-entries (octets)
  "The entries of the zip archive OCTETS, from its central directory: each a
plist (:NAME :METHOD :CRC :PACKED :SIZE :DATA), DATA where its packed octets
begin. Signals ZIP-ERROR for what is no zip archive, one whose directory holds
more entries than it says, or one in parts, locked or zip64, which are not
read."
  (let ((n (length octets)))
    (multiple-value-bind (count at length zip64 parts)
        (zip-directory octets n (lambda (at count) (subseq octets at (min n (+ at count)))))
      (declare (ignore length))
      (unless count (zip-fail "no zip archive: its directory is not at its end"))
      (when parts (zip-fail "an archive in parts, which is not read: its other parts are separate files"))
      (when zip64 (zip-fail "a zip64 archive, which is not read"))
      (let ((entries '()))
        (dotimes (i count (if (and (<= (+ at 4) n) (= (octets-integer octets at 4) #x02014b50))
                              (zip-fail "a damaged zip archive: its directory holds more entries than the ~:d it says"
                                        count)
                              (nreverse entries)))
          (unless (and (<= (+ at 46) n) (= (octets-integer octets at 4) #x02014b50))
            (zip-fail "a damaged zip archive: its directory's entry ~d" (1+ i)))
          (let* ((flags (octets-integer octets (+ at 8) 2))
                 (name-length (octets-integer octets (+ at 28) 2))
                 (extra (octets-integer octets (+ at 30) 2))
                 (comment (octets-integer octets (+ at 32) 2))
                 (local (octets-integer octets (+ at 42) 4))
                 (name (tuatara.text:octets-string (subseq octets (+ at 46) (min n (+ at 46 name-length))))))
            (when (logbitp 0 flags) (zip-fail "~a in the archive is locked with a password" name))
            (unless (and (<= (+ local 30) n) (= (octets-integer octets local 4) #x04034b50))
              (zip-fail "a damaged zip archive: ~a's header" name))
            (push (list :name name :method (octets-integer octets (+ at 10) 2) :crc (octets-integer octets (+ at 16) 4)
                        :packed (octets-integer octets (+ at 20) 4) :size (octets-integer octets (+ at 24) 4)
                        :data (+ local 30 (octets-integer octets (+ local 26) 2)
                                 (octets-integer octets (+ local 28) 2)))
                  entries)
            (setf at (+ at 46 name-length extra comment))))))))

;;; Whether a zip archive is locked, read from its directory at its end

(defparameter *zip-largest-directory* (* 16 1024 1024)
  "The largest central directory of a zip archive ZIP-LOCKED-P reads (16 MB,
some 200,000 entries).")

(defun zip-locked-p (fd size)
  "True when an entry of the zip archive open as file descriptor (FD), of SIZE
octets, is locked with a password, as the directory at its end says (a zip64
one too); NIL when none is, and when it has no such directory, or one larger
than *ZIP-LARGEST-DIRECTORY*. Only the directory is read."
  (let* ((tail (make-array (min size (+ 22 65535 20)) :element-type '(unsigned-byte 8)))
         (n (read-fd-at fd tail (- size (length tail)))))
    (multiple-value-bind (count start length)
        (zip-directory (subseq tail 0 n) size
                       (lambda (at count)
                         (let ((record (make-array count :element-type '(unsigned-byte 8))))
                           (subseq record 0 (read-fd-at fd record at)))))
      (when count
        (when (and (<= length *zip-largest-directory*) (<= (+ start length) size))
          (let ((directory (make-array length :element-type '(unsigned-byte 8))))
            (read-fd-at fd directory start)
            (loop for at = 0 then (+ at 46 (octets-integer directory (+ at 28) 2) (octets-integer directory (+ at 30) 2)
                                     (octets-integer directory (+ at 32) 2))
                  while (and (<= (+ at 46) length) (= (octets-integer directory at 4) #x02014b50))
                  thereis (logbitp 0 (octets-integer directory (+ at 8) 2)))))))))

(defun zip-entry-octets (octets entry)
  "The unpacked octets of ENTRY (ZIP-ENTRIES) of the zip archive OCTETS,
checked by its cyclic redundancy check (CRC); refused (ZIP-ERROR) when larger
than *ZIP-LARGEST-ENTRY*, growing by more than *ZIP-LARGEST-RATIO*, packed in
a way not read, or damaged."
  (destructuring-bind (&key name method crc packed size data &allow-other-keys) entry
    (when (> size *zip-largest-entry*)
      (zip-fail "~a unpacks to ~:d octets, more than ~:d" name size *zip-largest-entry*))
    (when (and (> size (* 1024 1024)) (> size (* *zip-largest-ratio* (max 1 packed))))
      (zip-fail "~a grows ~d times when unpacked: an archive made to fill the memory" name (floor size (max 1 packed))))
    (when (> (+ data packed) (length octets)) (zip-fail "a damaged zip archive: ~a ends too soon" name))
    ;; stored, its two sizes are one: told before anything is copied
    (when (and (eql method 0) (/= packed size))
      (zip-fail "a damaged zip archive: ~a is stored but its two sizes differ" name))
    (let ((out (case method
                 (0 (subseq octets data (+ data packed)))
                 (8 (inflate octets :start data :end (+ data packed) :limit (max 1 size) :size (max 1 size)))
                 (t (zip-fail "~a is packed in a way not read (method ~d)" name method)))))
      (unless (and (= (length out) size) (= (crc32 out) crc))
        (zip-fail "a damaged zip archive: ~a is not what its check says" name))
      out)))
