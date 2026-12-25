;;;; lisp/viewers/pdf-reader.lisp --- Tuatara's PDF reader: objects, streams, saves and content, from octets alone.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A PDF read by Tuatara alone, nothing in it run: its values (numbers,
;;;; strings, names, arrays, dictionaries, references), its objects where the
;;;; file writes them, its streams decoded by every filter and predictor, the
;;;; objects packed in object streams, the %%EOF lines and cross-reference
;;;; tables of its saves, and the operators of its pages' content. M-x
;;;; show-file-metadata reads a PDF's account of itself with it, and packages
;;;; examining PDFs use it too. Every offset and length a file gives is
;;;; checked against its octets, every structure held to a count, and a file
;;;; that names objects it does not have costs a bounded time
;;;; (*PDF-OBJECTS-FOUND*).

(in-package #:tuatara.defaults)

;;; Zlib data

(defun zlib-octets (octets start end &key (limit (* 4 1024 1024)) errors prefix)
  "The octets the zlib data in OCTETS from START below END stands for (its
two-octet header passed over, when it has one), at most LIMIT of them; NIL
when it is damaged or stands for more, or with ERRORS, a ZIP-ERROR saying
why. With PREFIX, data standing for more gives its first LIMIT octets. A second
value is where the data and the checksum after it end, NIL when not all of it was
unpacked."
  (let ((start (if (and (>= (- end start) 2) (= 8 (logand 15 (aref octets start)))
                        (zerop (mod (+ (* 256 (aref octets start)) (aref octets (1+ start))) 31)))
                   (+ start 2)
                   start)))
    (flet ((unpacked ()
             (multiple-value-bind (out stop) (inflate octets :start start :end end :limit limit :prefix prefix)
               (values out (and stop (min end (+ stop 4)))))))
      (if errors
          (unpacked)
          (ignoring-errors-reported ("inflating the zlib data at ~:d" start)
            (handler-case (unpacked) (zip-error () nil)))))))

;;; Values

;;; One reading of a PDF, and what it may cost

(defvar *pdf-objects-found* nil
  "While one PDF is read through (WITH-PDF-OBJECTS-FOUND), what PDF-FIND-OBJECT
knows of it, a hash table. Under :WRITTEN is where each object is written, by
\(NUMBER . GENERATION), the last first. Under :OBJECT-STREAMS are its object
streams, and under :OBJECTS every object it writes, without its value. Under
:PACKED is the object stream holding each object, by number. Under :ENTRIES and
:TRAILER is what its cross-reference says (PDF-CROSS-REFERENCE). Under :DECODED
are its object streams, decoded, each by where it is written, and under :VALUES
the values read from each. Under :UNREAD is where the last object stream not
read is written, and by (:UNREAD NUMBER . GENERATION) the number of the one an
object not found is in, or T. Under :ASKED is how many objects were looked for.
Each object found is there too, by (NUMBER . GENERATION), and by (:WRITTEN
NUMBER . GENERATION) when it was looked for only where the file writes it. NIL
elsewhere: each object is then looked for through the whole file.")

(defparameter *pdf-walk-reach* (* 16 1024 1024)
  "The most octets a string or a comment of a PDF is read through looking for
its end, its closing bracket or its line end: a longer one ends there. While
one PDF is read through (WITH-PDF-OBJECTS-FOUND), once its walks of strings,
comments and streams looking for their end have read eight times the file's
size and this besides, each one after reads 256 octets at most, so that
objects written inside an unclosed string, a comment or a stream with no
endstream, each walked to the end of the file, cost a time in step with the
file's size, however many there are.")

(defparameter *pdf-most-sections* 64
  "The most cross-reference sections of one PDF followed by their /Prev
\(PDF-SECTIONS).")

(defparameter *pdf-most-steps* (* 64 1024 1024)
  "The most octets of values one reading of a PDF goes through, besides sixteen
times the file's size (PDF-SPEND): past them no value is read. A value of an
object asked for again counts again, a quarter of the octets it is written in
\(PDF-INDIRECT-VALUE), and so does each look in a dictionary, two for an entry
\(PDF-DICTIONARY-P).")

(defparameter *pdf-most-kept* (* 256 1024 1024)
  "The most octets of memory one reading of a PDF may keep, its values, the
places of its objects and its streams decoded together, besides sixteen times
the file's size (PDF-SPEND): past them no more is kept.")

(defparameter *pdf-object-streams-read* (* 64 1024 1024)
  "The most octets of a PDF's object streams, and of the other streams read for
what the file is made of, decoded while it is read through (PDF-SPEND); the
objects of those past them are not found.")

(define-record (pdf-reading (:constructor make-pdf-reading ()) (:copier nil))
  "What reading one PDF through has cost so far, counted by PDF-SPEND, and what
is to be said of how it was read (PDF-READ-NOTES)."
  (size 0 :type fixnum :documentation "The octets of the file PDF-READING reads.")
  (walked 0 :type fixnum :documentation "The octets PDF-READING walked through looking for where something ends.")
  (steps 0 :type fixnum :documentation "The octets of values PDF-READING went through, each time it did.")
  (kept 0 :type fixnum :documentation "The octets of memory the values PDF-READING keeps take, as near as is told.")
  (decoded 0 :type fixnum :documentation "The octets of streams PDF-READING decoded.")
  (looked-up 0 :type fixnum :documentation "How many objects PDF-READING looked for.")
  (notes '() :documentation "What is to be said of PDF-READING, a plist (NOTE-PDF)."))

(defvar *pdf-reading* nil
  "The PDF-READING of the PDF being read through (WITH-PDF-OBJECTS-FOUND); NIL
elsewhere, where nothing is counted.")

(defun note-pdf (note &optional (value t))
  "Note VALUE under NOTE, a keyword, of the PDF being read through, for
PDF-READ-NOTES to tell."
  (when *pdf-reading*
    (setf (getf (pdf-reading-notes *pdf-reading*) note) value)))

(defun pdf-spend (kind amount)
  "Count AMOUNT of KIND against what the reading of the PDF may cost: true
while there is some left, or no PDF is being read through. KIND is :STEPS,
octets gone through (*PDF-MOST-STEPS*), :KEPT, octets of memory
\(*PDF-MOST-KEPT*), or :DECODED, octets of streams
\(*PDF-OBJECT-STREAMS-READ*). Once a kind is spent, that is noted
\(PDF-READ-NOTES), and no more is counted, as no more of it is done."
  (declare (type fixnum amount))
  (let ((reading *pdf-reading*))
    (or (null reading)
        (let ((share (* 16 (pdf-reading-size reading))))
          (flet ((room-p (spent most) (<= (the fixnum spent) (the fixnum most))))
            (declare (inline room-p))
            (macrolet ((spend (place most)
                         `(and (room-p ,place ,most) (room-p (incf ,place amount) ,most))))
              (or (ecase kind
                    (:steps (spend (pdf-reading-steps reading) (+ share (the fixnum *pdf-most-steps*))))
                    (:kept (spend (pdf-reading-kept reading) (+ share (the fixnum *pdf-most-kept*))))
                    (:decoded (spend (pdf-reading-decoded reading) *pdf-object-streams-read*)))
                  (progn (note-pdf kind) nil))))))))

(defmacro pdf-letting-go (form)
  "The values of FORM, which reads values of a PDF that are not kept: the
memory they took is not counted against the reading (PDF-SPEND)."
  (alexandria:with-gensyms (reading before)
    `(let* ((,reading *pdf-reading*) (,before (if ,reading (pdf-reading-kept ,reading) 0)))
       (multiple-value-prog1 ,form
         (when ,reading (setf (pdf-reading-kept ,reading) ,before))))))

(defun pdf-walk-reach (octets i &optional (most *pdf-walk-reach*))
  "Where a walk through OCTETS from I looking for where something ends may
read to: MOST octets on, or 256 once the reading of the PDF has walked its
share (NOTE-PDF-WALK), which is noted."
  (let ((n (length octets))
        (spent (if *pdf-reading* (pdf-reading-walked *pdf-reading*) 0)))
    (min n (+ i (cond ((> spent (+ (* 8 n) *pdf-walk-reach*)) (note-pdf :walked) 256)
                      (t most))))))

(defun note-pdf-walk (from to)
  "Count the octets from FROM below TO, walked through looking for where
something ends, against what the reading of the PDF may walk (PDF-WALK-REACH)."
  (when *pdf-reading*
    (incf (pdf-reading-walked *pdf-reading*) (- to from))))

(defun pdf-string-text (octets)
  "OCTETS, a PDF text string, as text: UTF-16 with its mark, UTF-8 with its,
else each octet its character."
  (cond ((and (>= (length octets) 2) (= (aref octets 0) #xFE) (= (aref octets 1) #xFF))
         (utf-16-text octets :big-endian t))
        ((plusp (tuatara.text:utf-8-mark-length (lambda (i) (aref octets i)) (length octets)))
         (octets-text octets 3 (length octets)))
        (t (tuatara.text:octets-latin-1 octets))))

(defparameter *pdf-octet-classes*
  (let ((table (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dolist (octet '(0 9 10 12 13 32)) (setf (aref table octet) 3))
    (dolist (octet '(40 41 60 62 91 93 123 125 47 37)) (setf (aref table octet) 1))
    table)
  "What each octet is in a PDF, by its value: bit 0 set for one ending a name
or a word (PDF-DELIMITER-P), bit 1 for white space (PDF-WHITE-P).")

(declaim (inline pdf-white-p pdf-delimiter-p))
(defun pdf-white-p (octet)
  "True when OCTET is white space in a PDF: null (NUL), tab, line feed, form
feed, carriage return or space."
  (and (typep octet '(unsigned-byte 8))
       (logbitp 1 (aref (the (simple-array (unsigned-byte 8) (256)) *pdf-octet-classes*) octet))))

(defun pdf-skip-space (octets i)
  "Where in OCTETS the first thing from I that is neither white space nor a
comment begins; the length of OCTETS when nothing does. A comment is read to
its line end, or as far as a walk may read (PDF-WALK-REACH)."
  (let ((n (length octets)))
    (loop while (< i n)
          do (let ((c (aref octets i)))
               (cond ((pdf-white-p c) (incf i))
                     ((= c 37)
                      ;; to the first newline, then to a carriage return before it: no further than the line
                      (let* ((reach (pdf-walk-reach octets i))
                             (newline (or (tuatara.text:octets-search
                                           (load-time-value (tuatara.text:string-octets (string #\Newline)))
                                           octets :start i :end reach)
                                          reach))
                             (end (or (tuatara.text:octets-search
                                       (load-time-value (tuatara.text:string-octets (string #\Return)))
                                       octets :start i :end newline)
                                      newline)))
                        (note-pdf-walk i end)
                        (setf i end)))
                     (t (return)))))
    i))

(defun pdf-delimiter-p (c)
  "True when octet C ends a name or a word in a PDF: white space, a bracket, / or %."
  (and (typep c '(unsigned-byte 8))
       (logbitp 0 (aref (the (simple-array (unsigned-byte 8) (256)) *pdf-octet-classes*) c))))

(defun pdf-line-end-after (octets i)
  "Where the line end at I in OCTETS (carriage return and line feed (CR LF),
line feed (LF) or carriage return (CR)) ends; I when there is none."
  (let ((n (length octets)))
    (cond ((and (< (1+ i) n) (= (aref octets i) 13) (= (aref octets (1+ i)) 10)) (+ i 2))
          ((and (< i n) (member (aref octets i) '(10 13))) (1+ i))
          (t i))))

(defun pdf-integer-at (octets i &optional (end (length octets)))
  "The whole number, unsigned, written in OCTETS at I (white space before it
passed over), and where it ends, below END; NIL when there is none, or it
has more than 15 digits."
  (let ((i (loop while (and (< i end) (pdf-white-p (aref octets i))) do (incf i) finally (return i))))
    (when (and (< i end) (<= 48 (aref octets i) 57))
      (let ((value 0) (j i))
        (loop while (and (< j end) (<= 48 (aref octets j) 57) (< (- j i) 16))
              do (setf value (+ (* value 10) (- (aref octets j) 48))) (incf j))
        (and (< (- j i) 16) (values value j))))))

(defparameter *pdf-item-limit* 100000
  "The most items of a PDF array, or entries of a dictionary, kept
\(PDF-OBJECT-AT): the rest of a longer one is read past, not kept, and noted
of the PDF being read through (PDF-READ-NOTES).")

(defun note-pdf-cut ()
  "Say, of the PDF read through (WITH-PDF-OBJECTS-FOUND), that a list or a
dictionary in it was kept in part, *PDF-ITEM-LIMIT* items of it
\(PDF-READ-NOTES)."
  (note-pdf :cut))

(defun walk-pdf-dictionary (function octets i depth)
  "Call FUNCTION with each entry of the << dictionary >> in OCTETS from I,
nested DEPTH deep, in the order written: its key, its value, where the key
ends and where the value ends. Return where the reading ended (past the >>,
or where an entry could not be read) and where the >> is, NIL when it was
not reached, as two values."
  (let ((n (length octets)) (j (+ i 2)))
    (loop
      (setf j (pdf-skip-space octets j))
      (when (>= j n) (return (values j nil)))
      (when (and (= (aref octets j) 62) (< (1+ j) n) (= (aref octets (1+ j)) 62)) (return (values (+ j 2) j)))
      (multiple-value-bind (key after) (pdf-object-at octets j (1+ depth))
        (unless (and (stringp key) (plusp (length key)) (char= (char key 0) #\/) (> after j)) (return (values j nil)))
        (multiple-value-bind (value next) (pdf-object-at octets after (1+ depth))
          (when (<= next after) (return (values j nil)))
          (funcall function key value after next)
          (setf j next))))))

(defun pdf-dictionary-at (octets i depth)
  "The << dictionary >> in OCTETS from I, nested DEPTH deep, as an alist of
(NAME . VALUE), its first *PDF-ITEM-LIMIT* entries, and where it ends: the
entries past the limit are read over without being kept."
  (let ((pairs '()) (count 0))
    (flet ((pair (key value after next)
             (declare (ignore after next))
             (cond ((>= count *pdf-item-limit*) (note-pdf-cut))
                   ((pdf-spend :kept 32) (push (cons key value) pairs) (incf count)))))
      (declare (dynamic-extent #'pair))
      (let ((end (walk-pdf-dictionary #'pair octets i depth)))
        (values (nreverse pairs) end)))))

(defun map-pdf-dictionary (function octets at)
  "Call FUNCTION with each entry of the << dictionary >> written in OCTETS
from AT (white space and comments before it passed over), in the order
written: its key (a name with its /), its value as PDF-OBJECT-AT reads it,
where the key ends and where the value ends. Return where the dictionary
begins and where its closing >> is, as two values; NIL when no dictionary
begins there, or it cannot be read to its >>."
  (let ((n (length octets)) (start (pdf-skip-space octets at)))
    (when (and (< (1+ start) n) (= (aref octets start) 60) (= (aref octets (1+ start)) 60))
      (let ((close (nth-value 1 (walk-pdf-dictionary function octets start 0))))
        (and close (values start close))))))

(defconstant +pdf-string-limit+ 65536
  "The most octets of a PDF string kept as standard (*PDF-STRING-LIMIT*).")

(defparameter *pdf-string-limit* +pdf-string-limit+
  "The most octets of a PDF string kept (PDF-OBJECT-AT): the rest of a longer
one, literal or hexadecimal, is read past, not kept. A whole number from 0;
any other value is taken as the standard, 65536 (+PDF-STRING-LIMIT+). A
larger one keeps more of a file's strings in memory, up to the whole file.")

(defun pdf-string-limit ()
  "The most octets of a PDF string kept: *PDF-STRING-LIMIT* when it is a whole
number from 0, else +PDF-STRING-LIMIT+."
  (if (typep *pdf-string-limit* '(integer 0)) *pdf-string-limit* +pdf-string-limit+))

(defun pdf-hex-string-at (octets i &optional raw)
  "The <hex string> in OCTETS from I, as text (with RAW, as the octets it
stands for), and where it ends, or where reading it stops
\(PDF-WALK-REACH). No more than *PDF-STRING-LIMIT* octets of it are read."
  (let* ((n (length octets))
         (reach (pdf-walk-reach octets i))
         (found (position 62 octets :start i :end reach))
         (close (or found reach))
         (limit (pdf-string-limit))
         (string (pdf-ascii-hex-decoded (subseq octets (1+ i) (min close (+ i 1 (* 2 limit)))) limit)))
    (note-pdf-walk i close)
    ;; past its closing >, or where reading stopped, never an octet beyond
    (values (if raw string (pdf-string-text string)) (min n (if found (1+ close) close)))))

(defun pdf-literal-string-at (octets i &optional raw)
  "The (literal string) in OCTETS from I, its escapes and balanced brackets
read, as text (with RAW, as its octets), and where it ends, past its closing
bracket, or where reading it stops (PDF-WALK-REACH). No more than
*PDF-STRING-LIMIT* octets of it are kept."
  (let ((n (pdf-walk-reach octets i))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (level 1)
        (j (1+ i))
        (limit (pdf-string-limit)))
    (flet ((keep (octet) (when (< (length out) limit) (vector-push-extend octet out))))
      (loop while (and (< j n) (plusp level))
            do (let ((x (aref octets j)))
                 (cond ((= x 92)
                        (incf j)
                        (when (< j n)
                          (let ((e (aref octets j)))
                            (case (code-char e)
                              (#\n (keep 10))
                              (#\r (keep 13))
                              (#\t (keep 9))
                              (#\b (keep 8))
                              (#\f (keep 12))
                              (#\Newline)
                              ;; a line end of CR LF, after a backslash, is passed over whole
                              (#\Return (when (and (< (1+ j) n) (= (aref octets (1+ j)) 10)) (incf j)))
                              (t (if (<= 48 e 55)
                                     (let ((value 0) (k 0))
                                       (loop while (and (< k 3) (< j n) (<= 48 (aref octets j) 55))
                                             do (setf value (+ (* value 8) (- (aref octets j) 48))) (incf j) (incf k))
                                       (decf j)
                                       (keep (logand value 255)))
                                     (keep e)))))))
                       ((= x 40) (incf level) (keep x))
                       ((= x 41) (decf level) (when (plusp level) (keep x)))
                       (t (keep x)))
                 (incf j))))
    ;; a backslash as the last octet of all takes J one past the end
    (note-pdf-walk i (min j n))
    (values (if raw (coerce out '(simple-array (unsigned-byte 8) (*))) (pdf-string-text out)) (min j n))))

(defun pdf-array-at (octets i depth)
  "The [array] in OCTETS from I, nested DEPTH deep, as a list of its first
*PDF-ITEM-LIMIT* items, and where it ends: past the closing bracket, the items
past the limit read over without being kept, or where an item could not be
read."
  (let ((n (length octets)) (items '()) (count 0) (j (1+ i)))
    (loop
      (setf j (pdf-skip-space octets j))
      (when (or (>= j n) (= (aref octets j) 93)) (setf j (min n (1+ j))) (return))
      (multiple-value-bind (item next) (pdf-object-at octets j (1+ depth))
        (when (<= next j) (return))
        (cond ((>= count *pdf-item-limit*) (note-pdf-cut))
              ((pdf-spend :kept 16) (push item items) (incf count)))
        (setf j next)))
    (values (nreverse items) j)))

(defun pdf-name-at (octets i)
  "The /Name in OCTETS from I, its #xx escapes read, as a string with its /,
and where it ends."
  (let ((n (length octets)) (j (1+ i)))
    (loop while (and (< j n) (not (pdf-delimiter-p (aref octets j)))) do (incf j))
    (values (if (position 35 octets :start i :end j)
                (concatenate 'string "/" (cl-ppcre:regex-replace-all
                                          "#([0-9A-Fa-f]{2})" (tuatara.text:octets-latin-1 octets :start (1+ i) :end j)
                                          (lambda (m g)
                                            (declare (ignore m))
                                            (string (code-char (parse-integer g :radix 16))))
                                          :simple-calls t))
                ;; most names have no escape: their octets, each its character, the / first
                (let ((name (make-string (- j i))))
                  (loop for k from i below j
                        for at from 0
                        do (setf (char name at) (code-char (aref octets k))))
                  name))
            j)))

(defun pdf-number-at (octets i &optional (end (length octets)))
  "The number written in OCTETS from I, below END, and where it ends: an
integer, or a double-float when it has a point; (:REF N G) when it begins a
reference, N G R. A sign within it is passed over, as PDF readers do. NIL
for a lone sign or point, and for a number of more than 32 characters,
which no PDF writes."
  (let ((j i) (sign 1) (whole 0) (fraction 0) (scale 1) (digits 0) (point nil))
    (when (and (< j end) (member (aref octets j) '(43 45)))
      (when (= (aref octets j) 45) (setf sign -1))
      (incf j))
    (loop while (< j end)
          do (let ((c (aref octets j)))
               (cond ((<= 48 c 57)
                      (incf digits)
                      (when (<= (- j i) 32)
                        (if point
                            (setf fraction (+ (* fraction 10) (- c 48)) scale (* scale 10))
                            (setf whole (+ (* whole 10) (- c 48))))))
                     ((and (= c 46) (not point)) (setf point t))
                     ((member c '(43 45)))
                     (t (return))))
             (incf j))
    (let ((number (and (plusp digits) (<= (- j i) 32)
                       (if point (* sign (coerce (+ whole (/ fraction scale)) 'double-float)) (* sign whole)))))
      ;; N G R, white space between each
      (multiple-value-bind (generation after)
          (and (integerp number) (< j end) (pdf-white-p (aref octets j)) (pdf-integer-at octets j end))
        (let ((r (and generation
                      (loop with k = after
                            while (and (< k end) (pdf-white-p (aref octets k)))
                            do (incf k)
                            finally (return k)))))
          (if (and r (> r after) (< r end) (= (aref octets r) 82)
                   (or (= (1+ r) end) (pdf-delimiter-p (aref octets (1+ r)))))
              (values (list :ref number generation) (1+ r))
              (values number j)))))))

(defun pdf-word-at (octets i)
  "The word in OCTETS from I (true, false, null or another), as a string, and
where it ends; at least one octet long."
  (let ((n (length octets)) (j i))
    (loop while (and (< j n) (not (pdf-delimiter-p (aref octets j)))) do (incf j))
    (values (tuatara.text:octets-latin-1 octets :start i :end (max (1+ i) j)) (max (1+ i) j))))

(defvar *pdf-strings-raw* nil
  "True while PDF-RAW-VALUE-AT reads: each string is kept as its octets.")

(defun pdf-value-at (octets at depth)
  "The PDF object in OCTETS from AT, nested DEPTH deep, and where it ends, as
PDF-OBJECT-AT gives them, its text counted against what the reading may keep."
  (let ((n (length octets))
        (i (pdf-skip-space octets at)))
    (when (or (>= i n) (> depth 32)) (return-from pdf-value-at (values nil i)))
    (flet ((text (reader)
             (multiple-value-bind (value end) (funcall reader)
               ;; a string's header, four octets for each of its characters and one more, in sixteens
               (when (vectorp value) (pdf-spend :kept (* 16 (ceiling (+ 20 (* 4 (length value))) 16))))
               (values value end))))
      (declare (inline text))
      (let ((c (aref octets i)))
        (cond ((and (= c 60) (< (1+ i) n) (= (aref octets (1+ i)) 60)) (pdf-dictionary-at octets i depth))
              ((= c 60) (text (lambda () (pdf-hex-string-at octets i *pdf-strings-raw*))))
              ((= c 40) (text (lambda () (pdf-literal-string-at octets i *pdf-strings-raw*))))
              ((= c 91) (pdf-array-at octets i depth))
              ((= c 47) (text (lambda () (pdf-name-at octets i))))
              ((or (<= 48 c 57) (member c '(43 45 46)))
               (multiple-value-bind (value end) (pdf-number-at octets i)
                 (typecase value (cons (pdf-spend :kept 48)) (double-float (pdf-spend :kept 16)))
                 (values value end)))
              (t (text (lambda () (pdf-word-at octets i)))))))))

(defun pdf-object-at (octets at &optional (depth 0))
  "The PDF object in OCTETS from AT, and where it ends: a dictionary as an
alist of (NAME . VALUE), an array as a list, a string as text, a name as
:NAME's string with a /, a number, (:REF N G) for a reference; NIL for what
is not one. Nested no deeper than 32. The lists, strings and numbers it
returns are the contract: callers outside Tuatara may rely on this shape, and
it changes only in a new major version."
  (let ((reading *pdf-reading*))
    (cond ((or (null reading) (plusp depth)) (pdf-value-at octets at depth))
          ((pdf-spend :steps 0)
           (multiple-value-bind (value end) (pdf-value-at octets at depth)
             (pdf-spend :steps (- end at))
             (values value end)))
          (t (values nil at)))))

(defun pdf-raw-value-at (octets at)
  "The PDF object in OCTETS from AT, and where it ends, as PDF-OBJECT-AT reads
it, except that each string in it is a vector of its octets, its escapes
undone and nothing decoded as text. A string is so told from a name, and an
identifier keeps every octet, whatever its first octets look like."
  (let ((*pdf-strings-raw* t))
    (pdf-object-at octets at)))

;;; PDF values, as PDF-OBJECT-AT reads them

(defun pdf-ref-p (value)
  "The number of the object VALUE refers to when it is a reference, (:REF
NUMBER GENERATION); NIL when it is none."
  (and (consp value) (eq (first value) :ref) (integerp (second value)) (second value)))

(defun pdf-dictionary-p (value)
  "True when VALUE is a dictionary: a list of (NAME . VALUE), each NAME
beginning with a /. Arrays are lists too, told apart only by this shape, so
an array whose items are all arrays beginning with a name ([[/A 1] [/B 2]])
passes as well. While a PDF is read through, each entry looked at counts
against what the reading may cost (PDF-SPEND), and once that is spent it is
NIL."
  (and (consp value) (not (eq (first value) :ref))
       (let ((entries 0))
         (declare (type fixnum entries))
         (and (every (lambda (pair)
                       (incf entries)
                       (and (consp pair) (stringp (car pair)) (plusp (length (car pair)))
                            (char= #\/ (char (car pair) 0))))
                     value)
              (pdf-spend :steps (* 2 entries))))))

(defun pdf-get (dictionary key)
  "The value of KEY (a name with its /) in DICTIONARY, or NIL; NIL too when
DICTIONARY is none."
  (and (pdf-dictionary-p dictionary) (cdr (assoc key dictionary :test #'string=))))

(defun pdf-given (dictionary key)
  "The value of KEY (a name with its /) in DICTIONARY, as PDF-GET gives it,
but NIL when it is written as null, which in a PDF is the same as no KEY."
  (let ((value (pdf-get dictionary key)))
    (if (equal value "null") nil value)))

(defun pdf-array-items (value)
  "VALUE as a list: its items when it is an array, else a list of it alone;
NIL for NIL."
  (cond ((null value) nil)
        ((and (listp value) (not (pdf-ref-p value)) (not (pdf-dictionary-p value))) value)
        (t (list value))))

;;; Objects as the file writes them

(define-record (pdf-indirect (:copier nil))
  "An object of a PDF as the file writes it (NUMBER GENERATION obj ...
endobj): its number, generation and value, where it and its stream lie, and
the object stream holding it, each read by PDF-INDIRECT-GET; CONFIRMED, true
when its stream's /Length reaches an endstream, so that where the stream
ends is known, not guessed."
  (number nil :documentation "The number of PDF-INDIRECT.")
  (generation nil :documentation "The generation number of PDF-INDIRECT.")
  (held nil :documentation "The value of PDF-INDIRECT, read through PDF-INDIRECT-VALUE alone, which counts it.")
  (cost 0 :type fixnum
          :documentation "The octets of memory the value of PDF-INDIRECT was counted as, 0 when others have it too.")
  (kept-in nil :documentation "The table of an object stream's values that keeps PDF-INDIRECT too, or NIL.")
  (at nil :documentation "The octet where PDF-INDIRECT starts in the file.")
  (end nil :documentation "The octet where PDF-INDIRECT ends in the file.")
  (stream-start nil :documentation "The octet where the stream of PDF-INDIRECT starts, or NIL when it has none.")
  (stream-end nil :documentation "The octet where the stream of PDF-INDIRECT ends, or NIL when it has none.")
  (length nil :documentation "The /Length the stream of PDF-INDIRECT declares.")
  (packed-in nil :documentation "The object stream holding PDF-INDIRECT, or NIL when it is written in the file itself.")
  (scanned nil
           :documentation "True when PDF-INDIRECT was found by scanning the file, not by its cross-reference; :DOUBTFUL
when an object stream written after it was not read, so that it may not be the last.")
  (confirmed nil
             :documentation "True when the /Length of PDF-INDIRECT's stream reaches an endstream, so that where the
stream ends is known."))

(defun pdf-indirect-value (object)
  "The value of OBJECT, a PDF-INDIRECT, as PDF-OBJECT-AT reads it. Many places
of a file may name one object, and whoever asks for its value goes through it,
so each time counts against what the reading of the PDF may cost (PDF-SPEND),
in step with how long the value is as written; once that is spent it is NIL."
  (and (pdf-spend :steps (+ 8 (ash (- (or (pdf-indirect-stream-start object) (pdf-indirect-end object))
                                      (pdf-indirect-at object))
                                   -2)))
       (pdf-indirect-held object)))

(defun pdf-object-costed (octets at)
  "What PDF-OBJECT-AT reads in OCTETS from AT, where it ends, and the octets of
memory it was counted as (PDF-SPEND), as three values."
  (let ((before (if *pdf-reading* (pdf-reading-kept *pdf-reading*) 0)))
    (multiple-value-bind (value end) (pdf-object-at octets at)
      (values value end (if *pdf-reading* (- (pdf-reading-kept *pdf-reading*) before) 0)))))

(defun pdf-indirect-get (object field)
  "FIELD of OBJECT, an object of a PDF as the file writes it (from
PDF-INDIRECT-OBJECT-AT, MAP-PDF-WRITTEN-OBJECTS or PDF-PACKED-OBJECT).
:NUMBER and :GENERATION are its object number and generation. :VALUE is its
value as PDF-OBJECT-AT reads it. :AT is where it begins (its number), and
:END is where it ends (after endobj). :STREAM-START and :STREAM-END are where
the octets of its stream lie in the file, or NIL for one with none. :LENGTH is
the length its dictionary gives its stream, as written. :PACKED-IN is the
number of the object stream holding it, :AT and :END then counting in that
stream's decoded octets, else NIL."
  (ecase field
    (:number (pdf-indirect-number object))
    (:generation (pdf-indirect-generation object))
    (:value (pdf-indirect-value object))
    (:at (pdf-indirect-at object))
    (:end (pdf-indirect-end object))
    (:stream-start (pdf-indirect-stream-start object))
    (:stream-end (pdf-indirect-stream-end object))
    (:length (pdf-indirect-length object))
    (:packed-in (pdf-indirect-packed-in object))))

(defun pdf-object-header-before (octets p)
  "Where the object whose obj keyword is at P in OCTETS begins (the first
digit of its number), its number and its generation, as three values; NIL
when no NUMBER GENERATION stands before P."
  (let ((i (1- p)))
    (flet ((back-white ()
             (let ((from i)) (loop while (and (>= i 0) (pdf-white-p (aref octets i))) do (decf i)) (< i from)))
           (back-numerals ()
             (let ((to i))
               (loop while (and (>= i 0) (<= 48 (aref octets i) 57) (< (- to i) 12)) do (decf i))
               (< i to))))
      (when (and (back-white) (back-numerals))
        (let ((generation-start (1+ i)))
          (when (and (back-white) (back-numerals))
            (let ((start (1+ i)))
              (when (or (< i 0) (pdf-white-p (aref octets i)) (pdf-delimiter-p (aref octets i)))
                (values start (pdf-integer-at octets start) (pdf-integer-at octets generation-start))))))))))

(defun pdf-endstream-from (octets start &optional (end (length octets)))
  "Where the first endstream at or after START and before END in OCTETS is, or
NIL."
  (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "endstream")) octets :start start :end end))

(defun pdf-endstream-within-reach (octets start)
  "Where the first endstream at or after START in OCTETS is, or NIL, looked
for as far as a walk may read (PDF-WALK-REACH): to the end of the file until
the reading of the PDF has walked its share."
  (let* ((reach (pdf-walk-reach octets start (length octets)))
         (found (pdf-endstream-from octets start reach)))
    (note-pdf-walk start (or found reach))
    found))

(defun pdf-indirect-object-at (octets at &key endstream-from only)
  "The object written in OCTETS from AT (its number: NUMBER GENERATION obj), as
a PDF-INDIRECT with where its stream lies; NIL when none begins there, or with
ONLY, a number, when the one there has another number, its value then not read.
A stream's length is the one its dictionary gives when endstream follows it
there, else as far as endstream, found by ENDSTREAM-FROM, a function of where to
look from, when given (else PDF-ENDSTREAM-WITHIN-REACH); its end is confirmed
when that /Length, written there or in an object written just after the
stream, reaches an endstream."
  (let ((n (length octets)))
    (when *pdf-reading* (alexandria:maxf (pdf-reading-size *pdf-reading*) n))
    (multiple-value-bind (number after) (pdf-integer-at octets at)
      (multiple-value-bind (generation after) (and number (or (null only) (eql number only))
                                                   (pdf-integer-at octets after))
        (let ((obj (and generation (pdf-skip-space octets after))))
          (when (and obj (tuatara.text:octets-at-p octets "obj" obj)
                     (or (>= (+ obj 3) n) (pdf-delimiter-p (aref octets (+ obj 3)))))
            (multiple-value-bind (value value-end cost) (pdf-object-costed octets (+ obj 3))
              (let* ((next (pdf-skip-space octets value-end))
                     (object (make-pdf-indirect :number number :generation generation :held value :cost cost
                                                :at at :end value-end)))
                (when (and (tuatara.text:octets-at-p octets "stream" next)
                           (or (>= (+ next 6) n) (member (aref octets (+ next 6)) '(10 13 32))))
                  (let* ((data (pdf-line-end-after octets (+ next 6)))
                         (length (pdf-get value "/Length"))
                         (exact (and (integerp length) (<= 0 length) (<= (+ data length) n)
                                     (tuatara.text:octets-at-p octets "endstream"
                                                               (pdf-skip-space octets (+ data length)))
                                     (+ data length)))
                         (close (or (and exact (pdf-skip-space octets exact))
                                    (if endstream-from
                                        (funcall endstream-from data)
                                        (pdf-endstream-within-reach octets data))))
                         (data-end (or exact
                                       (and close (let ((e close))
                                                    (when (and (> e data) (= (aref octets (1- e)) 10)) (decf e))
                                                    (when (and (> e data) (= (aref octets (1- e)) 13)) (decf e))
                                                    e))
                                       n)))
                    (setf (pdf-indirect-stream-start object) data (pdf-indirect-stream-end object) data-end
                          (pdf-indirect-length object) length
                          (pdf-indirect-confirmed object)
                          (and (or exact (and close (pdf-length-after-p octets length data close))) t)
                          next (if close (pdf-skip-space octets (+ close 9)) n))))
                (setf (pdf-indirect-end object)
                      (if (tuatara.text:octets-at-p octets "endobj" next)
                          (+ next 6)
                          (max next (pdf-indirect-end object))))
                object))))))))

;;; The file's objects, saves and cross-reference tables

(defun pdf-length-after-p (octets length data close)
  "True when LENGTH, a stream's /Length that is a reference (:REF N G), names
an object written in OCTETS within 4 KB after CLOSE, where the stream's
endstream is, whose value is a number of octets from DATA that reaches an
endstream, as writers put a stream's length after it."
  (when (pdf-ref-p length)
    (let ((n (length octets))
          (mark (tuatara.text:string-octets (format nil "~d ~d obj" (second length) (third length)))))
      (loop for at = (tuatara.text:octets-search mark octets :start close :end (min n (+ close 4096)))
              then (tuatara.text:octets-search mark octets :start (1+ at) :end (min n (+ close 4096)))
            while at
            thereis (and (pdf-white-p (aref octets (1- at)))
                         (let ((value (pdf-object-at octets (+ at (length mark)))))
                           (and (integerp value) (<= 0 value) (<= (+ data value) n)
                                (tuatara.text:octets-at-p octets "endstream"
                                                        (pdf-skip-space octets (+ data value))))))))))

(defun map-pdf-written-objects (function octets)
  "Call FUNCTION with each object written in the PDF in OCTETS, as a
PDF-INDIRECT, in the order written: each found by its NUMBER GENERATION obj,
none in a comment, the octets of each not looked in again, its stream's
among them when its end is confirmed (PDF-INDIRECT-OBJECT-AT). Stop when
FUNCTION returns true, and return that. In a job, it ends when the job is
asked to stop. Each endstream is looked for once, however many streams
without a right /Length stand before it, so that the file is read in a time
in step with its size."
  (let ((n (length octets)) (mark (load-time-value (tuatara.text:string-octets "obj"))) (i 0) (count 0)
        (cursor 0) (depth 0) (comment nil) (escape nil)
        ;; the last endstream looked for: from where, and where it is (NIL: none after there)
        (looked-from nil) (found nil))
    (flet ((in-comment-p (to)
             ;; read on from the cursor to TO: in a % comment there, outside a (string)?
             (loop while (< cursor to)
                   do (let ((c (aref octets cursor)))
                        (cond (comment (when (or (= c 10) (= c 13)) (setf comment nil)))
                              ((plusp depth) (cond (escape (setf escape nil))
                                                   ((= c 92) (setf escape t))
                                                   ((= c 40) (incf depth))
                                                   ((= c 41) (decf depth))))
                              ((= c 37) (setf comment t))
                              ((= c 40) (setf depth 1))))
                      (incf cursor))
             comment)
           (read-afresh (from)
             (setf cursor from depth 0 comment nil escape nil))
           (endstream-from (start)
             ;; the one found before stands when nothing between could hold another
             (unless (and looked-from (<= looked-from start) (or (null found) (>= found start)))
               (setf looked-from start found (pdf-endstream-from octets start)))
             found))
      (loop
        (let ((p (tuatara.text:octets-search mark octets :start i)))
          (unless p (return nil))
          (when (zerop (mod (incf count) 4096)) (tuatara.runtime:job-check-stop))
          (let ((at (pdf-object-header-before octets p))
                (next (+ p 3)))
            (when (and at (or (>= (+ p 3) n) (pdf-delimiter-p (aref octets (+ p 3)))) (not (in-comment-p at)))
              (let ((object (pdf-indirect-object-at octets at :endstream-from #'endstream-from)))
                (when object
                  (let ((result (funcall function object)))
                    (when result (return result)))
                  (setf next (max next (let ((start (pdf-indirect-stream-start object)))
                                         (if (and start (not (pdf-indirect-confirmed object)))
                                             start
                                             (pdf-indirect-end object)))))
                  (read-afresh next))))
            (setf i next)))))))

(defparameter *pdf-most-objects-found* 200
  "The most objects of one PDF looked for while it is read through
\(WITH-PDF-OBJECTS-FOUND): a reference past them is not followed, so that a
file naming a great many is read in a bounded time.")

(defmacro with-pdf-objects-found (&body body)
  "Run BODY reading one PDF: where its objects are written and which object
streams hold them found once, at the first object looked for, and at most
*PDF-MOST-OBJECTS-FOUND* objects looked for (*PDF-OBJECTS-FOUND*)."
  `(call-with-pdf-objects-found (make-hash-table :test 'equal) (lambda () ,@body)))

(defun call-with-pdf-objects-found (found function)
  "Call FUNCTION with FOUND, a hash table, for what is known of the PDF being
read (*PDF-OBJECTS-FOUND*), within the reading there is, whose cost and notes
are then of both, as for the start and the end of one file, or else a new one
\(*PDF-READING*)."
  (let ((*pdf-objects-found* found)
        (*pdf-reading* (or *pdf-reading* (make-pdf-reading))))
    (funcall function)))

(defmacro with-more-pdf-objects ((most) &body body)
  "Run BODY within the reading of a PDF through (WITH-PDF-OBJECTS-FOUND), or
one begun now, with MOST more objects it may look for. Those it looks for are
not counted once it ends, so that as many as before are left for what
follows."
  `(call-with-more-pdf-objects ,most (lambda () ,@body)))

(defun call-with-more-pdf-objects (most function)
  "Call FUNCTION with MOST more objects of a PDF that may be looked for
\(WITH-MORE-PDF-OBJECTS)."
  (let* ((found (or *pdf-objects-found* (make-hash-table :test 'equal)))
         (asked (gethash :asked found 0))
         (*pdf-most-objects-found* (max *pdf-most-objects-found* (+ asked most))))
    (unwind-protect (call-with-pdf-objects-found found function)
      (setf (gethash :asked found) asked))))

(defparameter *pdf-most-eof-lines* 100000
  "The most %%EOF lines of one PDF read (PDF-EOF-LINES): a file holding more
has the rest passed over.")

(defun pdf-eof-lines (octets &optional (objects (pdf-objects-in-file octets)))
  "The %%EOF lines that end the saves of the PDF in OCTETS, as a list of
\(EOF . END), in order: where its %%EOF is, and where its line ends. At
most *PDF-MOST-EOF-LINES* outside confirmed streams are read, those within
one passed over at once. OBJECTS, the objects the file writes in the order
written (as MAP-PDF-WRITTEN-OBJECTS gives them, a vector), say where its
streams are. When they are not given, the file is read for them.
A %%EOF within a stream whose end is confirmed ends nothing (an attached
PDF's own), unless it is the first after a cross-reference section of the
file itself. That is one the file's chain of sections names (PDF-SECTIONS),
or one within the stream that a startxref there names at its place in the
file, or whose entries name the file's own objects where the file writes them
\(PDF-SECTIONS-WITHIN). Two more values: those kept though they lie within
a stream whose end is not confirmed, each (EOF . NUMBER), NUMBER the
stream's object, a stream that may hide a save or a save cut into a
stream. Next come the streams whose confirmed end such a section gives the
lie to, the section or the save it ends lying within them, each
\(OFFSET . NUMBER). Last come the other confirmed streams, no file kept
within the PDF, whose data holds a %%EOF or object headers
\(PDF-HOLDS-SAVE-SIGNS-P), each (NUMBER . EOF), EOF the first %%EOF in its
data or NIL. A save may be hidden in them, though nothing of the file names
it."
  (let* ((mark (load-time-value (tuatara.text:string-octets "%%EOF")))
         (holding '()) (outside '()) (kept 0) (embedded nil))
    ;; the %%EOF lines outside confirmed streams, those within each passed over at once
    (loop with at = (tuatara.text:octets-search mark octets)
          for count from 1
          while (and at (< kept *pdf-most-eof-lines*))
          do (when (zerop (logand count 4095)) (tuatara.runtime:job-check-stop))
             (let ((stream (pdf-stream-holding objects at t)))
               (if stream
                   ;; the search goes on past the stream's end: a stream is met once
                   (progn (push stream holding)
                          (setf at (tuatara.text:octets-search mark octets :start (pdf-indirect-stream-end stream))))
                   (progn (push at outside) (incf kept)
                          (setf at (tuatara.text:octets-search mark octets :start (+ at 5)))))))
    (flet ((embedded ()
             (or embedded (setf embedded (pdf-embedded-file-numbers octets)))))
      (let* ((sections (append (mapcar #'car (pdf-sections octets))
                               (loop with kinds = (make-hash-table)
                                     for stream in holding
                                     append (pdf-sections-within octets stream kinds))))
             (named (remove nil (mapcar (lambda (at) (tuatara.text:octets-search mark octets :start at)) sections)))
             (eofs (sort (remove-duplicates
                          (append outside (remove-if-not (lambda (at) (pdf-stream-holding objects at t)) named)))
                         #'<))
             (unconfirmed (remove-if-not (lambda (o)
                                           (and (pdf-indirect-stream-start o) (not (pdf-indirect-confirmed o))))
                                         objects))
             (lines '()) (doubtful '()) (lying '()))
        (flet ((lie (at stream)
                 (unless (find (pdf-indirect-number stream) lying :key #'cdr)
                   (push (cons at (pdf-indirect-number stream)) lying))))
          (dolist (at sections)
            (let ((stream (pdf-stream-holding objects at t)))
              (when stream (lie at stream))))
          (dolist (at eofs)
            (let ((confirmed (pdf-stream-holding objects at t)))
              (push (cons at (pdf-line-end-after octets (+ at 5))) lines)
              (when confirmed (lie at confirmed))
              (let ((stream (pdf-stream-holding unconfirmed at nil)))
                (when stream (push (cons at (pdf-indirect-number stream)) doubtful))))))
        (values (nreverse lines) (nreverse doubtful) (nreverse lying)
                (loop for object across objects
                      for signs = (and (pdf-indirect-confirmed object)
                                       (not (find (pdf-indirect-number object) lying :key #'cdr))
                                       (pdf-holds-save-signs-p octets object (embedded)))
                      when signs collect (cons (pdf-indirect-number object) (and (integerp signs) signs))))))))

(defun pdf-embedded-file-numbers (octets)
  "The streams the PDF in OCTETS keeps as files, as a hash table of each one's
number to where its stream begins, NIL when it is not there: those the /EF of a
file specification names, the specification reached from the document's
catalog, by its embedded files' name tree or a page's annotation (/FS). The
last trailer naming /Root gives the catalog, and each object is the one PDF
readers take (PDF-FIND-OBJECT), read once however many refer to it. At most
100,000 dictionaries of the two trees are gone through, and going through more
is noted (PDF-READ-NOTES). In a job, it ends when the job is asked to stop."
  (with-more-pdf-objects (300000)
    (let ((numbers (make-hash-table)) (steps 0) (files-seen (make-hash-table)))
      (labels ((value (v) (pdf-resolve octets v))
               (items (v) (pdf-array-items (value v)))
               (file (spec)
                 (let ((files (pdf-get (value spec) "/EF")))
                   (tuatara.runtime:job-check-stop)
                   ;; the files many specifications name are gone through once
                   (unless (and (pdf-ref-p files) (shiftf (gethash (pdf-ref-p files) files-seen) t))
                     (let ((files (value files)))
                       (when (pdf-dictionary-p files)
                         (loop for (nil . file) in files
                               for number = (pdf-ref-p file)
                               do (when (and number (not (nth-value 1 (gethash number numbers))))
                                    (let ((object (pdf-find-object octets number (third file))))
                                      (setf (gethash number numbers)
                                            (and object (pdf-indirect-stream-start object)))))))))))
               (walk-tree (function root)
                 ;; FUNCTION on each dictionary of the tree under ROOT, by its /Kids, each object once
                 (let ((seen (make-hash-table)) (waiting '()))
                   (flet ((add (item)
                            (let ((number (pdf-ref-p item)))
                              (cond ((and number (shiftf (gethash number seen) t)))
                                    ((>= steps 100000) (note-pdf :trees))
                                    (t (incf steps)
                                       (push item waiting))))))
                     (add root)
                     (loop while waiting
                           do (tuatara.runtime:job-check-stop)
                              (let ((node (value (pop waiting))))
                                (when (pdf-dictionary-p node)
                                  (funcall function node)
                                  (mapc #'add (items (pdf-get node "/Kids"))))))))))
        (let ((catalog (value (some (lambda (section) (pdf-given (cdr section) "/Root")) (pdf-sections octets)))))
          (when (pdf-dictionary-p catalog)
            (walk-tree (lambda (node)
                         (loop for (nil spec) on (items (pdf-get node "/Names")) by #'cddr
                               do (file spec)))
                       (pdf-get (value (pdf-get catalog "/Names")) "/EmbeddedFiles"))
            (walk-tree (lambda (node)
                         (dolist (item (items (pdf-get node "/Annots")))
                           (let ((annotation (value item)))
                             (when (pdf-dictionary-p annotation) (file (pdf-get annotation "/FS"))))
                           ;; a book may have hundreds of thousands of links, none asked for again
                           (pdf-forget-object item)))
                       (pdf-get catalog "/Pages")))))
      numbers)))

(defun pdf-data-header (octets stream)
  "Where the %PDF- header of a file kept within the data of STREAM, a
PDF-INDIRECT of the PDF in OCTETS, begins: within the first 1024 octets of
that data, as readers find a header; NIL when there is none."
  (let ((start (pdf-indirect-stream-start stream)))
    (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "%PDF-")) octets
                                :start start :end (min (pdf-indirect-stream-end stream) (+ start 1024 5)))))

(defun pdf-own-saves-p (octets stream header)
  "True when each %%EOF in the data of STREAM, a PDF-INDIRECT of the PDF in
OCTETS, the first 64 of them, follows a startxref there, and one of them at
least names a cross-reference section that lists an object written within
that data, as its own. The startxref's number counts from HEADER, where the
data's %PDF- header is (PDF-DATA-HEADER); one naming 0, the header itself,
as the first page's section of a file prepared for the web does, is passed
over. These are the saves of a file kept within the PDF, not the PDF's own."
  (let ((end (pdf-indirect-stream-end stream)) (named-own nil)
        (mark (load-time-value (tuatara.text:string-octets "%%EOF"))))
    (and (loop for eof = (tuatara.text:octets-search mark octets :start header :end end)
                 then (tuatara.text:octets-search mark octets :start (+ eof 5) :end end)
               repeat 64
               while eof
               always (let ((named (pdf-startxref-written octets :start header :end eof)))
                        (cond ((null named) nil)
                              ((zerop named) t)
                              ((pdf-section-lists-within-p octets (+ header named) header end)
                               (setf named-own t)))))
         named-own)))

(defun pdf-section-lists-within-p (octets at start end)
  "True when the cross-reference section at AT in OCTETS, of a file whose
data runs from START below END and whose offsets count from START, lists
an object in use written there: a table, or a cross-reference stream."
  (let ((shift (- start (pdf-offset-base octets))) (found nil))
    (flet ((own-p (number place)
             (and (<= start place) (< place end)
                  (pdf-letting-go (pdf-indirect-object-at octets place :only number)))))
      (if (map-pdf-cross-reference-table (lambda (number offset generation kind)
                                           (declare (ignore generation))
                                           (and (eq kind :used) (own-p number (+ offset shift)) (setf found t)))
                                         octets at)
          found
          (let ((object (and (< -1 at (length octets)) (pdf-indirect-object-at octets at))))
            (when (and object (pdf-indirect-stream-start object)
                       (equal (pdf-get (pdf-indirect-value object) "/Type") "/XRef"))
              (let ((data (pdf-indirect-octets octets object)))
                (and data
                     (map-pdf-cross-reference-stream
                      (lambda (number type second third)
                        (declare (ignore third))
                        (and (eql type 1) (own-p number (+ start second)) (setf found t)))
                      (pdf-indirect-value object) data)
                     found))))))))

(defun pdf-attachment-p (octets stream embedded)
  "True when STREAM, a PDF-INDIRECT of the PDF in OCTETS, is a file kept
within it: a file specification the document reaches keeps it (its number in
EMBEDDED with the place its stream begins at, as PDF-EMBEDDED-FILE-NUMBERS
gives them, so that another stream given the same number is none), its data begins
with %PDF- (within its first 1024 octets), and each %%EOF in its data is that
file's own (PDF-OWN-SAVES-P). A stream merely beginning with %PDF-, calling
itself an /EmbeddedFile or named by a file specification nothing reaches is
none."
  (and (eql (pdf-indirect-stream-start stream) (gethash (pdf-indirect-number stream) embedded))
       (let ((header (pdf-data-header octets stream)))
         (and header (pdf-own-saves-p octets stream header)))))

(defun pdf-object-kind-at (octets at kinds)
  "The number of the object written in OCTETS at AT, and true when it is a
cross-reference stream, as two values; NIL when none is written there, or AT
is not within OCTETS. Kept in KINDS, a hash table, by where its number
begins, so that a place named many times is read once."
  (let ((at (and (< -1 at (length octets))
                 (position-if-not #'pdf-white-p octets :start at))))
    (if at
        (let ((kind (or (gethash at kinds)
                        (setf (gethash at kinds)
                              (let ((object (pdf-letting-go (pdf-indirect-object-at octets at))))
                                (cons (and object (pdf-indirect-number object))
                                      (and object
                                           (equal (pdf-get (pdf-indirect-value object) "/Type") "/XRef"))))))))
          (values (car kind) (cdr kind)))
        (values nil nil))))

(defun pdf-table-names-objects-p (octets at shift kinds)
  "True when the cross-reference table at AT in OCTETS lists two used
entries at least and its entries, at most 50 read, all name objects written
at their offsets moved by SHIFT. KINDS is the hash table of what is written
where (PDF-OBJECT-KIND-AT)."
  (let ((matched 0) (strange nil))
    (map-pdf-cross-reference-table
     (lambda (number offset generation kind)
       (declare (ignore generation))
       (when (eq kind :used)
         (if (eql number (pdf-object-kind-at octets (+ offset shift) kinds))
             (incf matched)
             (setf strange t)))
       (or strange (>= matched 50)))
     octets at)
    (and (>= matched 2) (not strange))))

(defun pdf-sections-within (octets stream &optional (kinds (make-hash-table)))
  "The cross-reference sections of the PDF in OCTETS itself written within
STREAM's octets (a PDF-INDIRECT): one a startxref there names at its place
in the file (PDF-OFFSET-BASE added), or a table whose entries, at most 50
read and two at least, all name the file's own objects where the file
writes them. Within data holding a %PDF- header (PDF-DATA-HEADER), a PDF
kept as data, a section that also stands where offsets counted from that
header put it is that file's own, and none of these. A list of their
offsets. Each place named is read once, however often it is named; KINDS, a
hash table given to each call for one file, keeps what is written where
\(PDF-OBJECT-KIND-AT). In a job, it ends when the job is asked to stop."
  (let* ((start (pdf-indirect-stream-start stream)) (end (pdf-indirect-stream-end stream))
         (base (pdf-offset-base octets))
         (header (pdf-data-header octets stream))
         (named (make-hash-table))
         (found (make-hash-table))
         (startxref (load-time-value (tuatara.text:string-octets "startxref")))
         (xref (load-time-value (tuatara.text:string-octets "xref"))))
    (loop for at = (tuatara.text:octets-search startxref octets :start start :end end)
            then (tuatara.text:octets-search startxref octets :start (+ at 9) :end end)
          while at
          do (tuatara.runtime:job-check-stop)
             (let ((n (pdf-integer-at octets (+ at 9) end)))
               (when (and n (<= start (+ n base)) (< (+ n base) end) (not (shiftf (gethash n named) t))
                          (pdf-section-at-p octets (+ n base) kinds)
                          (not (and header (pdf-section-at-p octets (+ n header) kinds))))
                 (setf (gethash (+ n base) found) t))))
    (loop for at = (tuatara.text:octets-search xref octets :start start :end end)
            then (tuatara.text:octets-search xref octets :start (+ at 4) :end end)
          while at
          do (tuatara.runtime:job-check-stop)
             (unless (or (and (>= at 5) (tuatara.text:octets-at-p octets "start" (- at 5))) (gethash at found))
               (when (and (pdf-table-names-objects-p octets at 0 kinds)
                          (not (and header (pdf-table-names-objects-p octets at (- header base) kinds))))
                 (setf (gethash at found) t))))
    (loop for at being the hash-keys of found collect at)))

(defun pdf-holds-save-signs-p (octets stream embedded)
  "Where the data of STREAM, a PDF-INDIRECT of the PDF in OCTETS that is no
file kept within it (PDF-ATTACHMENT-P, EMBEDDED the numbers of the streams
kept as files), holds a %%EOF, or T when it holds an object header
\(N G obj) but no %%EOF; NIL when it holds neither, or is such a file."
  (let ((start (pdf-indirect-stream-start stream)) (end (pdf-indirect-stream-end stream)))
    (unless (pdf-attachment-p octets stream embedded)
      (or (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "%%EOF")) octets
                                      :start start :end end)
          (loop for p = (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "obj")) octets
                                                  :start start :end end)
                  then (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "obj")) octets
                                                 :start (+ p 3) :end end)
                while p
                thereis (let ((at (pdf-object-header-before octets p)))
                          (and at (>= at start)
                               (or (>= (+ p 3) end) (pdf-delimiter-p (aref octets (+ p 3))))
                               t)))))))

(defun pdf-stream-holding (objects at confirmed)
  "The object of OBJECTS (a vector of PDF-INDIRECT in the order written)
whose stream holds AT, the last one beginning before it, when its end is
CONFIRMED or, with CONFIRMED NIL, when it is not; else NIL."
  (let ((low (tuatara.runtime:bisect (middle 0 (length objects)) (<= (pdf-indirect-at (aref objects middle)) at))))
    (let ((object (and (plusp low) (aref objects (1- low)))))
      (and object (pdf-indirect-stream-start object)
           (eq (and (pdf-indirect-confirmed object) t) (and confirmed t))
           (<= (pdf-indirect-stream-start object) at) (< at (pdf-indirect-stream-end object))
           object))))

(defun pdf-startxref-written (octets &key (start 0) (end (length octets)))
  "The number the last startxref from START below END in OCTETS is followed
by, as written, and where that startxref is, as two values (PDF-STARTXREF)."
  (let ((at (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "startxref")) octets
                                     :start start :end end :from-end t)))
    (values (and at (values (pdf-integer-at octets (+ at 9) end))) at)))

(defun pdf-section-at-p (octets at &optional (kinds (make-hash-table)))
  "True when a cross-reference section of the PDF in OCTETS begins at AT: a
table (xref) or a cross-reference stream. KINDS is the hash table of what is
written where, when many places are looked at (PDF-OBJECT-KIND-AT)."
  (and (integerp at) (< -1 at (length octets))
       (or (tuatara.text:octets-at-p octets "xref" (pdf-skip-space octets at))
           (nth-value 1 (pdf-object-kind-at octets at kinds)))))

(defvar *pdf-offset-base-kept* (cons (sb-ext:make-weak-pointer nil) 0)
  "The PDF PDF-OFFSET-BASE last worked out for, held weakly, and its base.")

(defun pdf-offset-base (octets)
  "Where the offsets the PDF in OCTETS gives (its startxref, /Prev, its
cross-reference entries) are counted from: its %PDF- header, when octets
come before it and its last startxref names a cross-reference section only
counted from there, as readers take such a file; else 0, its first octet."
  (let ((kept *pdf-offset-base-kept*))
    (if (eq (sb-ext:weak-pointer-value (car kept)) octets)
        (cdr kept)
        (let* ((header (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "%PDF-")) octets))
               (named (and header (plusp header) (pdf-startxref-written octets)))
               (base (if (and named (not (pdf-section-at-p octets named)) (pdf-section-at-p octets (+ header named)))
                         header
                         0)))
          (setf *pdf-offset-base-kept* (cons (sb-ext:make-weak-pointer octets) base))
          base))))

(defun pdf-startxref (octets &key (start 0) (end (length octets)))
  "The offset the last startxref from START below END in the PDF in OCTETS
names (where a save's cross-reference section is said to be), counted from
the file's first octet (PDF-OFFSET-BASE), and where that startxref is, as
two values: the offset NIL when it names none that can be read, both NIL
when there is no startxref."
  (multiple-value-bind (named at) (pdf-startxref-written octets :start start :end end)
    (values (and named (+ named (pdf-offset-base octets))) at)))

(defun map-pdf-cross-reference-table (function octets at)
  "Call FUNCTION with each entry of the cross-reference table written in
OCTETS at AT (its xref keyword, white space and comments before it passed
over), in the order written: the object's number, its offset counted from
the file's first octet (PDF-OFFSET-BASE; for a free object, the number of
the next free one), its generation, and :USED or :FREE. Stop when FUNCTION
returns true. NIL when no table is at AT; else, as three values, how its
entries ended: :END, at its trailer or the file's end; :STOPPED, by FUNCTION;
:CUT-SHORT, where the first number and count of a part of it could not be
read; :UNREADABLE, where an entry could not be read. Then the trailer
dictionary written where they ended, or NIL; and where they ended."
  (let* ((n (length octets)) (i (pdf-skip-space octets at)) (ending :end) (base 0))
    (when (tuatara.text:octets-at-p octets "xref" i)
      (setf base (pdf-offset-base octets))
      (setf i (+ i 4))
      (block sections
        (loop
          (setf i (pdf-skip-space octets i))
          (when (or (>= i n) (tuatara.text:octets-at-p octets "trailer" i)) (return))
          (multiple-value-bind (start after) (pdf-integer-at octets i)
            (multiple-value-bind (count after) (and start (pdf-integer-at octets after))
              (unless count (setf ending :cut-short) (return))
              (setf i after)
              (dotimes (k count)
                (when (zerop (logand k 4095)) (tuatara.runtime:job-check-stop))
                (multiple-value-bind (offset after) (pdf-integer-at octets i)
                  (multiple-value-bind (generation after) (and offset (pdf-integer-at octets after))
                    (let ((kind (and generation (pdf-skip-space octets after))))
                      (unless (and kind (< kind n) (member (aref octets kind) '(102 110)))
                        (setf ending :unreadable)
                        (return-from sections))
                      (when (if (= (aref octets kind) 110)
                                (funcall function (+ start k) (+ offset base) generation :used)
                                (funcall function (+ start k) offset generation :free))
                        (setf ending :stopped)
                        (return-from sections))
                      (setf i (1+ kind))))))))))
      (let ((trailer (and (tuatara.text:octets-at-p octets "trailer" i) (pdf-object-at octets (+ i 7)))))
        (values ending (and (pdf-dictionary-p trailer) trailer) i)))))

(defun map-pdf-cross-reference-stream (function dictionary data)
  "Call FUNCTION with each entry of a cross-reference stream, whose
DICTIONARY is given and whose decoded octets are DATA, in the order written.
FUNCTION gets the object's number, the entry's type (0 free, 1 written in the
file, 2 in an object stream; 1 when the stream gives no type) and its two
fields (an offset or object stream's number, and a generation or index; 0
when not given), as written. An offset counts from the PDF's header, so that
PDF-OFFSET-BASE is added to have it in the file. Stop when FUNCTION returns
true. NIL when /W gives no field widths it can be read by; else how its
entries ended: :END, as its /Index (or /Size) says; :STOPPED, by FUNCTION;
:SHORT, its octets ending first; :CUT-SHORT, its /Index longer than was kept
of it (*PDF-ITEM-LIMIT*)."
  (let* ((widths (pdf-get dictionary "/W"))
         (size (pdf-get dictionary "/Size"))
         (index (or (pdf-get dictionary "/Index") (and (integerp size) (list 0 size)))))
    (when (and (listp widths) (= (length widths) 3) (every (lambda (w) (and (integerp w) (<= 0 w 8))) widths)
               (plusp (reduce #'+ widths)))
      (let ((row (reduce #'+ widths)) (at 0))
        (flet ((field (k standard)
                 (let ((w (nth k widths)))
                   (if (zerop w)
                       standard
                       (prog1 (loop with v = 0 for j from at below (+ at w) do (setf v (+ (* v 256) (aref data j)))
                                    finally (return v))
                         (incf at w))))))
          (loop for (start count) on (and (listp index) index) by #'cddr
                while (and (integerp start) (integerp count))
                do (dotimes (k count)
                     (when (zerop (logand k 4095)) (tuatara.runtime:job-check-stop))
                     (when (> (+ at row) (length data))
                       (return-from map-pdf-cross-reference-stream :short))
                     (let* ((type (field 0 1)) (second (field 1 0)) (third (field 2 0)))
                       (when (funcall function (+ start k) type second third)
                         (return-from map-pdf-cross-reference-stream :stopped)))))
          (if (and (listp index) (>= (length index) *pdf-item-limit*)) :cut-short :end))))))

;;; Streams decoded

(defparameter *pdf-largest-stream* (* 16 1024 1024)
  "The most octets one stream of a PDF is decoded to (PDF-STREAM-OCTETS), as
standard: a stream that would decode to more is read no further.")

(defparameter *pdf-picture-filters*
  '("/DCTDecode" "/DCT" "/JPXDecode" "/JBIG2Decode" "/CCITTFaxDecode" "/CCF")
  "The filters of picture data, which PDF-STREAM-OCTETS never undoes: a
stream's decoding ends at one.")

(defun pdf-stream-filters (dictionary &optional resolve)
  "The filters a stream's DICTIONARY names, each (NAME . PARAMETERS), in the
order they are undone. A reference among them, a parameter's value too, is
followed by RESOLVE, a function giving what it names, or NIL when that is not
found (PDF-RESOLVE); /JBIG2Globals, a stream, stays a reference. A second
value lists those of the filters whose parameters hold a reference not
followed, as all do without RESOLVE. A filter's name not followed is given as
the reference."
  (let ((unread '()))
    (labels ((follow (value)
               (or (and resolve (pdf-ref-p value) (funcall resolve value)) value))
             (parameters (value)
               (loop for (key . v) in value
                     collect (cons key (if (string= key "/JBIG2Globals") v (follow v)))))
             (left-p (given)
               (loop for (key . v) in given
                     thereis (and (pdf-ref-p v) (string/= key "/JBIG2Globals")))))
      (let* ((named (follow (pdf-given dictionary "/Filter")))
             (filters (mapcar #'follow (if (equal named "null") '() (pdf-array-items named))))
             (given (follow (pdf-get dictionary "/DecodeParms")))
             (each (cond ((pdf-dictionary-p given) (list given))
                         ;; not followed, it may be a list for them all
                         ((pdf-ref-p given) (make-list (length filters) :initial-element given))
                         (t (pdf-array-items given)))))
        (values (loop for name in filters
                      for value = (follow (pop each))
                      for given = (and (pdf-dictionary-p value) (parameters value))
                      for filter = (cons name given)
                      when (or (pdf-ref-p value) (left-p given)) do (push filter unread)
                      collect filter)
                unread)))))

(defun pdf-tiff-predicted (data colours bits columns)
  "DATA undone of TIFF's predictor, in place, and returned: rows of COLUMNS
pixels, the last cut short or not, of COLOURS samples of BITS each, each
sample written as its difference from the one a pixel before it."
  (declare (type (simple-array (unsigned-byte 8) (*)) data) (type (integer 1 32) colours) (type (integer 1 16) bits)
           (type (integer 1 1000000) columns))
  (let ((n (length data)) (most (1- (ash 1 bits))) (row (ceiling (* colours bits columns) 8)))
    (flet ((sample (start k)
             (if (= bits 16)
                 (+ (ash (aref data (+ start (* 2 k))) 8) (aref data (+ start (* 2 k) 1)))
                 (multiple-value-bind (octet within) (floor (* k bits) 8)
                   (ldb (byte bits (- 8 bits within)) (aref data (+ start octet))))))
           (put (start k value)
             (if (= bits 16)
                 (setf (aref data (+ start (* 2 k))) (ash value -8)
                       (aref data (+ start (* 2 k) 1)) (logand value 255))
                 (multiple-value-bind (octet within) (floor (* k bits) 8)
                   (setf (ldb (byte bits (- 8 bits within)) (aref data (+ start octet))) value)))))
      (declare (inline sample put))
      (loop for start from 0 below n by row
            do (tuatara.runtime:job-check-stop)
               (loop for k from colours below (min (* colours columns) (floor (* 8 (- n start)) bits))
                     do (put start k (logand most (+ (sample start k) (sample start (- k colours))))))))
    data))

(defun pdf-png-predicted (data pixel row)
  "DATA undone of PNG's predictors: rows of ROW octets, each after an octet
naming how it was made, PIXEL octets to a pixel; a last row cut short gives
the octets there are of it."
  (declare (type (simple-array (unsigned-byte 8) (*)) data) (type fixnum pixel row))
  (multiple-value-bind (rows rest) (floor (length data) (1+ row))
    (declare (type fixnum rows rest))
    (let ((out (make-array (+ (* rows row) (max 0 (1- rest))) :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (r (if (plusp rest) (1+ rows) rows) out)
        (let ((kind (if (< (* r (1+ row)) (length data)) (aref data (* r (1+ row))) 0))
              (in (1+ (* r (1+ row))))
              (at (* r row)))
          (declare (type fixnum in at))
          (dotimes (k (min row (- (length out) at)))
            (let* ((x (aref data (+ in k)))
                   (left (if (>= k pixel) (aref out (+ at k (- pixel))) 0))
                   (up (if (plusp r) (aref out (+ at k (- row))) 0))
                   (corner (if (and (plusp r) (>= k pixel)) (aref out (+ at k (- row) (- pixel))) 0)))
              (setf (aref out (+ at k))
                    (logand 255 (+ x (case kind
                                       (1 left) (2 up) (3 (floor (+ left up) 2))
                                       (4 (let* ((p (- (+ left up) corner)) (pa (abs (- p left)))
                                                 (pb (abs (- p up)))
                                                 (pc (abs (- p corner))))
                                            (cond ((and (<= pa pb) (<= pa pc)) left)
                                                  ((<= pb pc) up)
                                                  (t corner))))
                                       (t 0))))))))))))

(defun pdf-predicted (data parameters)
  "DATA undone of the predictor PARAMETERS (a filter's /DecodeParms) name:
PNG's (10 to 15) row by row, or TIFF's (2), a last row cut short as far as it
goes; DATA itself for none."
  (let ((predictor (or (pdf-get parameters "/Predictor") 1))
        (data (coerce data '(simple-array (unsigned-byte 8) (*)))))
    (if (not (and (integerp predictor) (>= predictor 2)))
        data
        (let* ((colours (let ((c (pdf-get parameters "/Colors"))) (if (and (integerp c) (<= 1 c 32)) c 1)))
               (bits (let ((b (pdf-get parameters "/BitsPerComponent"))) (if (member b '(1 2 4 8 16)) b 8)))
               (columns (let ((c (pdf-get parameters "/Columns"))) (if (and (integerp c) (<= 1 c 1000000)) c 1))))
          (if (= predictor 2)
              (pdf-tiff-predicted (copy-seq data) colours bits columns)
              (pdf-png-predicted data (max 1 (ceiling (* colours bits) 8))
                                 (ceiling (* colours bits columns) 8)))))))

(defun pdf-decoded-out (size limit)
  "An adjustable vector of octets for a stream being decoded, room for about
SIZE of them, at most LIMIT."
  (make-array (max 64 (min limit size)) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defvar *pdf-decoding-prefix* nil
  "True while only the first octets of a stream are wanted (PDF-STREAM-OCTETS
with :PREFIX): a decoder reaching its limit gives what it has.")

(defun pdf-decoded-put (out octet limit)
  "Put OCTET at the end of OUT (PDF-DECODED-OUT); an error past LIMIT octets,
or, while *PDF-DECODING-PREFIX* is true, OUT thrown to PDF-DECODED-PREFIX."
  (declare (type (and (vector (unsigned-byte 8)) (not simple-array)) out) (type (unsigned-byte 8) octet))
  (when (>= (fill-pointer out) limit)
    (if *pdf-decoding-prefix*
        (throw 'pdf-decoded-prefix (coerce out 'tuatara.text:octets))
        (refuse "it decodes to more than ~:d octets" limit)))
  (vector-push-extend octet out))

(defun pdf-ascii-hex-decoded (data limit)
  "DATA, ASCII hex digits ending at >, as the octets they stand for, at most LIMIT of them."
  (let ((out (pdf-decoded-out (floor (length data) 2) limit)) (high nil))
    (loop for c across data
          do (cond ((= c 62) (return))
                   ((digit-char-p (code-char c) 16)
                    (let ((v (digit-char-p (code-char c) 16)))
                      (if high (progn (pdf-decoded-put out (+ (* 16 high) v) limit) (setf high nil)) (setf high v))))))
    (when high (pdf-decoded-put out (* 16 high) limit))
    (coerce out 'tuatara.text:octets)))

(defun pdf-ascii-85-decoded (data limit)
  "DATA, ASCII base-85 ending at ~>, as the octets it stands for, at most LIMIT
of them; a <~ before it, as Adobe's writers put, read past."
  (let ((out (pdf-decoded-out (length data) limit)) (group '())
        (start (let ((first (position-if-not #'pdf-white-p data)))
                 (if (and first (< (1+ first) (length data)) (= (aref data first) 60) (= (aref data (1+ first)) 126))
                     (+ first 2)
                     0))))
    (flet ((flush (count)
             (let ((value 0))
               (dolist (d (reverse group)) (setf value (+ (* value 85) d)))
               (loop repeat (- 5 count) do (setf value (+ (* value 85) 84)))
               (loop for k from 3 downto (- 4 (1- count))
                     do (pdf-decoded-put out (ldb (byte 8 (* 8 k)) value) limit)))))
      (loop for i from start below (length data)
            for c = (aref data i)
            do (cond ((= c 126) (return))
                     ((and (= c 122) (null group)) (dotimes (k 4) (pdf-decoded-put out 0 limit)))
                     ((<= 33 c 117)
                      (push (- c 33) group)
                      (when (= (length group) 5) (flush 5) (setf group '())))))
      (when (> (length group) 1) (flush (length group))))
    (coerce out 'tuatara.text:octets)))

(defun pdf-lzw-decoded (data limit early)
  "DATA, LZW-coded as a PDF codes it (EARLY 1 for the code length to grow one
code early, as standard), as the octets it stands for, at most LIMIT of them."
  (let ((out (pdf-decoded-out (* 3 (length data)) limit))
        (table (make-array 4096 :initial-element nil))
        (next 258) (width 9) (previous nil) (bit-buffer 0) (bit-count 0) (at 0))
    (dotimes (k 256) (setf (aref table k) (make-array 1 :element-type '(unsigned-byte 8) :initial-element k)))
    (loop
      (loop while (and (< bit-count width) (< at (length data)))
            do (setf bit-buffer (logior (ash bit-buffer 8) (aref data at)) bit-count (+ bit-count 8)) (incf at))
      (when (< bit-count width) (return))
      (let ((code (ldb (byte width (- bit-count width)) bit-buffer)))
        (decf bit-count width)
        (setf bit-buffer (ldb (byte bit-count 0) bit-buffer))
        (cond ((= code 256) (setf next 258 width 9 previous nil))
              ((= code 257) (return))
              ;; past NEXT the table holds what came before a clear code, not this code's
              (t (let ((entry (cond ((and (< code next) (aref table code)))
                                    ((and previous (= code next))
                                     (concatenate 'tuatara.text:octets previous (subseq previous 0 1)))
                                    (t (return)))))
                   (loop for o across entry do (pdf-decoded-put out o limit))
                   (when (and previous (< next 4096))
                     (setf (aref table next) (concatenate 'tuatara.text:octets previous (subseq entry 0 1)))
                     (incf next))
                   (setf previous entry)
                   (setf width
                         (cond ((>= (+ next early) 2048) 12)
                               ((>= (+ next early) 1024) 11)
                               ((>= (+ next early) 512) 10)
                               (t 9))))))))
    (coerce out 'tuatara.text:octets)))

(defun pdf-run-length-decoded (data limit)
  "DATA, run-length coded, as the octets it stands for, at most LIMIT of them."
  (let ((out (pdf-decoded-out (* 2 (length data)) limit)) (at 0) (n (length data)))
    (loop while (< at n)
          do (let ((length (aref data at)))
               (incf at)
               (cond ((= length 128) (return))
                     ((< length 128) (loop repeat (1+ length)
                                           while (< at n)
                                           do (pdf-decoded-put out (aref data at) limit) (incf at)))
                     (t (when (< at n)
                          (loop repeat (- 257 length) do (pdf-decoded-put out (aref data at) limit))
                          (incf at))))))
    (coerce out 'tuatara.text:octets)))

(defparameter *pdf-most-filters* 8
  "The most filters one stream of a PDF may name to be decoded
\(PDF-STREAM-OCTETS); no writer nests more than a few.")

(defun pdf-octets-between (data from to)
  "The octets of DATA from FROM below TO as a vector of their own: DATA itself
when that is all of it."
  (if (and (zerop from) (= to (length data))) data (subseq data from to)))

(defun pdf-filter-undone (name parameters data from to limit prefix)
  "The octets of DATA from FROM below TO with the filter NAME undone, and the
predictor its PARAMETERS name, at most LIMIT of them, an error for more or,
with PREFIX, the first LIMIT; NIL when NAME is no filter read here."
  (flet ((decoded (decoder &rest more)
           (catch 'pdf-decoded-prefix
             (let ((*pdf-decoding-prefix* prefix))
               (apply decoder (pdf-octets-between data from to) limit more))))
         (named-p (&rest names) (member name names :test #'equal)))
    (cond ((named-p "/FlateDecode" "/Fl")
           (pdf-predicted (zlib-octets data from to :limit limit :errors t :prefix prefix) parameters))
          ((named-p "/LZWDecode" "/LZW")
           (pdf-predicted (decoded #'pdf-lzw-decoded (if (eql (pdf-get parameters "/EarlyChange") 0) 0 1))
                          parameters))
          ((named-p "/ASCIIHexDecode" "/AHx") (decoded #'pdf-ascii-hex-decoded))
          ((named-p "/ASCII85Decode" "/A85") (decoded #'pdf-ascii-85-decoded))
          ((named-p "/RunLengthDecode" "/RL") (decoded #'pdf-run-length-decoded))
          ((and (named-p "/Crypt") (member (pdf-get parameters "/Name") '(nil "/Identity") :test #'equal))
           (pdf-octets-between data from to)))))

(defun pdf-stream-octets (dictionary raw &key (limit *pdf-largest-stream*) (start 0) (end (length raw)) prefix resolve)
  "The octets of the stream whose DICTIONARY is given and whose octets in the
file are RAW from START below END (the whole of it, as standard; the first
filter reads them there, never copied), its filters undone (Flate, LZW,
ASCII hex and base-85, run length, with their predictors), at most LIMIT of
them, and at most *PDF-MOST-FILTERS* filters, as two values. The
first is the octets. The second is NIL when every filter was undone. It is
the name of the picture's filter it stopped at (*PDF-PICTURE-FILTERS*), the
octets then the picture's data, when one stopped it. It is why it could not
be decoded, in words, the octets then NIL, when decoding failed. With PREFIX,
a stream that decodes to more than LIMIT octets gives its first LIMIT, its
last filter stopped there and the filters before it held to
*PDF-LARGEST-STREAM*, rather than none: what a caller needs to tell a stream
by how it begins, without decoding the rest. RESOLVE follows the references
among the filters and their parameters (PDF-STREAM-FILTERS); a stream whose
parameters name one not followed is not decoded, and that is said. A stream
whose data another file keeps is not read. Nothing in it is run."
  (multiple-value-bind (filters unread) (pdf-stream-filters dictionary resolve)
    (let ((last (car (last filters))) (data raw) (from start) (to end))
      (flet ((whole () (pdf-octets-between data from to)))
        (cond ((pdf-given dictionary "/F")
               (values nil "its data is kept in another file, which is not read"))
              ((> (length filters) *pdf-most-filters*)
               (values nil (format nil "it names ~:d filters, more than are undone (*pdf-most-filters*)"
                                   (length filters))))
              (t
               (dolist (filter filters (values (whole) nil))
                 (destructuring-bind (name . parameters) filter
                   (cond ((member name *pdf-picture-filters* :test #'equal) (return (values (whole) name)))
                         ((and (member filter unread)
                               (member name '("/FlateDecode" "/Fl" "/LZWDecode" "/LZW" "/Crypt") :test #'equal))
                          (return (values nil (format nil "what its filter ~a needs to know is in another object, ~
                                                           which was not found or not looked for" name)))))
                   (let* ((cut (and prefix (eq filter last)))
                          (limit (if (and prefix (not cut)) (max limit *pdf-largest-stream*) limit)))
                     (handling-errors-reported ("decoding a stream's ~a" name)
                         (setf data (or (pdf-filter-undone name parameters data from to limit cut)
                                        (return (values (whole)
                                                        (if (pdf-ref-p name)
                                                            (format nil "its filter is named by object ~d, which was ~
                                                                         not found or not looked for" (second name))
                                                            (format nil "its filter ~a is not one read here" name)))))
                               from 0
                               to (length data))
                       (error (e)
                         (return (values nil (format nil "it could not be decoded (~a): ~a" name e))))))))))))))

;;; Object streams

(defun pdf-object-stream-offsets (dictionary data)
  "Where each object an object stream holds begins in DATA, its decoded
octets, as its DICTIONARY's /N and /First and the list before them say: a
vector of (NUMBER . OFFSET), in the order listed, at most 100,000, and as a
second value true when it lists more; NIL when they do not make sense."
  (let ((count (pdf-get dictionary "/N")) (first (pdf-get dictionary "/First")))
    (when (and (integerp count) (integerp first) (<= 0 count) (<= 0 first (length data)))
      (let ((pairs (make-array 0 :adjustable t :fill-pointer 0)) (i 0))
        (loop repeat (min count 100000)
              do (multiple-value-bind (number after) (pdf-integer-at data i first)
                   (multiple-value-bind (offset after) (and number (pdf-integer-at data after first))
                     (unless (and offset (pdf-spend :kept 32)) (return))
                     (vector-push-extend (cons number (+ first offset)) pairs)
                     (setf i after))))
        (values pairs (and (> count 100000) (= (length pairs) 100000)))))))

(defun pdf-packed-object (data offsets number &key index in values)
  "The object NUMBER an object stream holds, as a PDF-INDIRECT read from
DATA, the stream's decoded octets, by its OFFSETS
(PDF-OBJECT-STREAM-OFFSETS): the one at INDEX among them when it is that
object, else wherever it is; IN is the object stream's own number. VALUES,
when given, is a hash table given to each call for one object stream, by which
what is written at one place there is read once, however many numbers it has.
NIL when it holds none."
  (let ((pair (or (and (integerp index)
                       (< -1 index (length offsets))
                       (eql number (car (aref offsets index)))
                       (aref offsets index))
                  (and (pdf-spend :steps (length offsets)) (find number offsets :key #'car)))))
    (when (and pair (< (cdr pair) (length data)))
      (let ((first (and values (gethash (cdr pair) values))))
        (if first
            (progn
              ;; its value is then of two objects, and is not let go with the first of them
              (setf (pdf-indirect-cost first) 0)
              (make-pdf-indirect :number number :generation 0 :held (pdf-indirect-held first)
                                 :at (cdr pair) :end (pdf-indirect-end first) :packed-in in))
            (multiple-value-bind (value end cost) (pdf-object-costed data (cdr pair))
              (let ((object (make-pdf-indirect :number number :generation 0 :held value :cost cost :kept-in values
                                               :at (cdr pair) :end end :packed-in in)))
                (when values (setf (gethash (cdr pair) values) object))
                object)))))))

(defun pdf-packed-object-found (found data offsets number &key index in)
  "The object NUMBER of an object stream as PDF-PACKED-OBJECT gives it, the
values read from the stream before kept in FOUND, what is known of the file."
  (let ((streams (alexandria:ensure-gethash :values found (make-hash-table :test 'eq))))
    (pdf-packed-object data offsets number
                       :index index :in in
                       :values (alexandria:ensure-gethash offsets streams (make-hash-table)))))

(defun pdf-object-stream-p (object)
  "True when OBJECT, a PDF-INDIRECT, is an object stream: a stream whose
/Type says so, or which gives an /N and a /First, as readers take one that
leaves its /Type out."
  (and (pdf-indirect-stream-start object)
       (let ((dictionary (pdf-indirect-value object)))
         (or (equal (pdf-get dictionary "/Type") "/ObjStm")
             (and (pdf-get dictionary "/N") (pdf-get dictionary "/First") t)))))

(defun pdf-indirect-octets (octets object &key resolve (limit *pdf-largest-stream*))
  "The octets of the stream of OBJECT, a PDF-INDIRECT of the PDF in OCTETS, as
PDF-STREAM-OCTETS decodes them, RESOLVE and LIMIT as it takes them, counted
against what the reading may decode (PDF-SPEND), as a kilobyte at least, so
that a great many small streams end too: NIL and why, in words, once that and
this stream as it is written pass it."
  (let* ((start (pdf-indirect-stream-start object)) (end (pdf-indirect-stream-end object))
         (length (max 1024 (- end start))))
    (tuatara.runtime:job-check-stop)
    (if (not (pdf-spend :decoded length))
        (values nil (format nil "the streams read before it pass ~:d octets (*pdf-object-streams-read*)"
                            *pdf-object-streams-read*))
        (multiple-value-bind (data why)
            (pdf-stream-octets (pdf-indirect-value object) octets :start start :end end :resolve resolve :limit limit)
          ;; what it was decoded to beyond that counts for the next
          (when *pdf-reading*
            (incf (pdf-reading-decoded *pdf-reading*) (max 0 (- (length data) length))))
          (values data why)))))

(defun pdf-object-stream-contents (octets stream)
  "The decoded octets of STREAM, an object stream of the PDF in OCTETS (a
PDF-INDIRECT), and where each object it holds begins in them
\(PDF-OBJECT-STREAM-OFFSETS), as two values. When it cannot be decoded or
does not say where its objects are, NIL, NIL and why, in words. How it is
decoded is read from it and from objects the file itself writes, never from
those an object stream holds."
  (let ((dictionary (pdf-indirect-value stream)))
    (multiple-value-bind (data why)
        (pdf-indirect-octets octets stream :resolve (lambda (value) (pdf-resolve-written octets value)))
      (multiple-value-bind (offsets more) (and data (null why) (pdf-object-stream-offsets dictionary data))
        (when more (note-pdf :packed-cut))
        (cond (offsets (values data offsets))
              ((and data (null why)) (values nil nil "it does not say where its objects are"))
              (t (values nil nil (or why "it could not be decoded"))))))))

(defun pdf-object-stream-decoded (octets found stream)
  "The decoded octets of STREAM, an object stream of the PDF in OCTETS (a
PDF-INDIRECT), and where its objects begin, as PDF-OBJECT-STREAM-CONTENTS
gives them, kept in FOUND, what is known of the file, by where the stream is
written, so that each is decoded once. NIL, NIL and why, in words, when it
cannot be decoded, or what the reading may decode is spent
\(PDF-INDIRECT-OCTETS): that is noted, as another form of an object it holds
may then be taken for that one (PDF-READ-NOTES)."
  (let ((decoded (alexandria:ensure-gethash :decoded found (make-hash-table))))
    (values-list
     (alexandria:ensure-gethash
      (pdf-indirect-at stream) decoded
      (let* ((packed (- (pdf-indirect-stream-end stream) (pdf-indirect-stream-start stream)))
             (contents (if (report-room-p packed)
                           (multiple-value-list (pdf-object-stream-contents octets stream))
                           (list nil nil "the report of the file has no more room (*report-most-octets*)"))))
        (report-room-p (max 0 (- (length (first contents)) packed)))
        (if (third contents)
            (note-pdf :unread (1+ (or (getf (pdf-read-notes) :unread) 0)))
            (pdf-spend :kept (length (first contents))))
        contents)))))

(defun pdf-read-notes ()
  "What is known of how the PDF read through (WITH-PDF-OBJECTS-FOUND) was
read, as a plist. :SCANNED is true once an object was found by scanning the
file rather than by its cross-reference. :TOO-MANY is true when its
cross-reference lists more than *PDF-MOST-ENTRIES* objects, and :SECTIONS when
it has more than *PDF-MOST-SECTIONS* sections. :CUT is true once a list or a
dictionary of more than *PDF-ITEM-LIMIT* items was kept in part. :UNFOLLOWED
is true once an object was not looked for, as *PDF-MOST-OBJECTS-FOUND* had
been. :UNREAD is how many object streams could not be read, and :PACKED-CUT is
true when not every object of those read is known. :TREES is true when the
files kept within it were not looked for through all its pages. :WALKED is
true once strings, comments and streams were followed 256 octets at most for
their end (PDF-WALK-REACH). :STEPS, :KEPT and :DECODED are true once that part
of what a reading may cost was spent (PDF-SPEND)."
  (and *pdf-reading* (pdf-reading-notes *pdf-reading*)))

(defun note-pdf-scanned ()
  "Say, of the PDF read through (WITH-PDF-OBJECTS-FOUND), that something of it
was found by scanning the file (PDF-READ-NOTES)."
  (note-pdf :scanned))

(defun pdf-reading-ended-words ()
  "How far the reading of the PDF came when a part of what it may cost was
spent (PDF-SPEND), in words; NIL when none was."
  (let ((notes (pdf-read-notes)) (reading *pdf-reading*))
    (when (or (getf notes :steps) (getf notes :kept))
      (format nil "read only until ~:[~*~;its values took ~a of memory (*pdf-most-kept*)~]~:[~; and ~]~
                   ~:[~*~;~a of it had been gone through, some of it over and over (*pdf-most-steps*)~], ~
                   ~:d object~:p looked for by then"
              (getf notes :kept) (octets-words (pdf-reading-kept reading))
              (and (getf notes :kept) (getf notes :steps))
              (getf notes :steps) (octets-words (pdf-reading-steps reading))
              (pdf-reading-looked-up reading)))))

(defun pdf-read-in-part-words (&optional encrypted)
  "What of the PDF read through was not read, in words, one clause for each of
PDF-READ-NOTES that says so; NIL when all that was asked for was read. With
ENCRYPTED, it is said that the file is, as its object streams then are too."
  (let ((notes (pdf-read-notes)))
    (flet ((when-noted (note format &rest arguments)
             (and (getf notes note) (list (apply #'format nil format arguments)))))
      (format nil "~@[~{~a~^; ~}~]"
              (append
               (alexandria:ensure-list (pdf-reading-ended-words))
               (when-noted :walked "strings, comments and streams followed only 256 octets for their end, after ~
                                     ~a of looking for such ends (*pdf-walk-reach*)"
                           (octets-words (pdf-reading-walked *pdf-reading*)))
               (when-noted :cut "a list or dictionary of more than ~:d items, the rest passed over" *pdf-item-limit*)
               (when-noted :unfollowed "objects named past the first ~:d looked for" (getf notes :unfollowed))
               (when-noted :unread "~:d object stream~:p not read~:[~; (the file is encrypted, and nothing in it is ~
                                    decrypted here)~], so that an object may be missing here, or an older form of it ~
                                    told of"
                           (getf notes :unread) encrypted)
               (alexandria:ensure-list (getf notes :structure))
               (when (getf notes :lost)
                 (list (format nil "~:d object~:p said to be in an object stream that was not found, the first such ~
                                    stream ~d" (first (getf notes :lost)) (second (getf notes :lost)))))
               (when-noted :packed-cut "objects past the first 100,000 of an object stream, or the first million ~
                                        of all, not known of")
               (when-noted :sections "cross-reference sections before the last ~:d" *pdf-most-sections*)
               (when-noted :trees "files kept inside it past the first 100,000 pages and names"))))))

(defun pdf-objects-written (octets)
  "Where each object of the PDF in OCTETS is written, as three values: a hash
table of (NUMBER . GENERATION) to the offsets of their headers, the last first;
its object streams, in the order written; and every object, a vector in the
order written, the value of each but an object stream let go, as nothing needs
it and those of a large file would fill the memory. The file is read once,
from its start, by MAP-PDF-WRITTEN-OBJECTS: what a stream's octets hold is
never taken for an object."
  (let ((table (make-hash-table :test 'equal)) (object-streams '())
        (objects (make-array 0 :adjustable t :fill-pointer 0))
        (kept (if *pdf-reading* (pdf-reading-kept *pdf-reading*) 0)))
    (map-pdf-written-objects
     (lambda (object)
       (push (pdf-indirect-at object)
             (gethash (cons (pdf-indirect-number object) (pdf-indirect-generation object)) table))
       (vector-push-extend object objects)
       (cond ((pdf-object-stream-p object) (push object object-streams))
             (t (setf (pdf-indirect-held object) nil)
                (when *pdf-reading* (setf (pdf-reading-kept *pdf-reading*) kept))))
       ;; the object itself and its place in the tables; the scan ends where there is no room for more
       (prog1 (not (pdf-spend :kept 256))
         (when *pdf-reading* (setf kept (pdf-reading-kept *pdf-reading*)))))
     octets)
    (values table (nreverse object-streams) objects)))

(defun pdf-objects-scanned (octets &optional (found (or *pdf-objects-found* (make-hash-table :test 'equal))))
  "FOUND, what is known of the PDF in OCTETS (*PDF-OBJECTS-FOUND* while it is
read through, else a table made now), with where its objects are written
found once (PDF-OBJECTS-WRITTEN): under :WRITTEN, :OBJECT-STREAMS and
:OBJECTS."
  (unless (gethash :written found)
    (multiple-value-bind (written object-streams objects) (pdf-objects-written octets)
      (setf (gethash :written found) written
            (gethash :object-streams found) object-streams
            (gethash :objects found) objects)))
  found)

(defun pdf-objects-in-file (octets)
  "Every object the PDF in OCTETS writes, a vector in the order written,
found once while it is read through (PDF-OBJECTS-SCANNED)."
  (gethash :objects (pdf-objects-scanned octets)))

(defun pdf-objects-packed (octets found)
  "The object streams of the PDF in OCTETS holding each object, as a hash
table of an object's number to (STREAM DATA OFFSETS INDEX), the last stream
that holds it, as a later save's stands after the one it replaces: those
FOUND, what is known of the file, has under :OBJECT-STREAMS
\(PDF-OBJECTS-SCANNED), read from the last back until
*PDF-OBJECT-STREAMS-READ* octets of them are decoded, and at most a million
objects, more being noted (PDF-READ-NOTES). FOUND then has under :UNREAD where
the last of them that was not read, or not all of it, is written."
  (let ((table (make-hash-table)))
    (dolist (stream (reverse (gethash :object-streams found)) table)
      (multiple-value-bind (data offsets) (pdf-object-stream-decoded octets found stream)
        (unless data (alexandria:maxf (gethash :unread found -1) (pdf-indirect-at stream)))
        (loop for (number) across (or offsets #())
              for index from 0
              do (cond ((gethash number table))
                       ((and (< (hash-table-count table) 1000000) (pdf-spend :kept 128))
                        (setf (gethash number table) (list stream data offsets index)))
                       (t (note-pdf :packed-cut)
                          (alexandria:maxf (gethash :unread found -1) (pdf-indirect-at stream))
                          (return))))))))

(defparameter *pdf-most-entries* 1000000
  "The most cross-reference entries read from one PDF, all its sections
together (PDF-SECTIONS): a file listing more has the rest not read, and
that is said.")

(defun pdf-sections (octets &optional row)
  "The cross-reference sections of the PDF in OCTETS, from the one its last
startxref names back by each trailer's /Prev, at most *PDF-MOST-SECTIONS*,
each read once: a list of (OFFSET . TRAILER), the last first, OFFSET counted
from the file's first octet. With ROW, a function, the entries they list
are read too, cross-reference streams decoded and those a table names by
/XRefStm: ROW is called with each, the last section's first, as NUMBER and
:USED OFFSET GENERATION, :PACKED STREAM INDEX, or :FREE and two NILs. At
most *PDF-MOST-ENTRIES* entries are read; a second value is true when the
sections list more. Sections past the limit are noted (PDF-READ-NOTES)."
  (let ((base (pdf-offset-base octets)) (n (length octets)) (at (pdf-startxref octets))
        (sections '()) (count 0) (too-many nil))
    (labels ((entry (number kind first second)
               (cond ((> (incf count) *pdf-most-entries*) (setf too-many t) t)
                     (row (funcall row number kind first second) nil)))
             (stream-at (offset)
               (let ((object (and (integerp offset) (< -1 offset n) (pdf-indirect-object-at octets offset))))
                 (when (and object (pdf-indirect-stream-start object)
                            (equal (pdf-get (pdf-indirect-value object) "/Type") "/XRef"))
                   (let ((data (and row (pdf-indirect-octets octets object))))
                     (when data
                       (map-pdf-cross-reference-stream
                        (lambda (number type second third)
                          (case type
                            (1 (entry number :used (+ base second) third))
                            (2 (entry number :packed second third))
                            (t (entry number :free nil nil))))
                        (pdf-indirect-value object) data)))
                   (pdf-indirect-value object)))))
      (loop repeat *pdf-most-sections*
            while (and (not too-many) (integerp at) (< -1 at n) (not (assoc at sections)))
            do (tuatara.runtime:job-check-stop)
               (multiple-value-bind (ending dictionary)
                   (map-pdf-cross-reference-table (lambda (number offset generation kind)
                                                    (if (eq kind :used)
                                                        (entry number :used offset generation)
                                                        (entry number :free nil nil)))
                                                  octets at)
                 (let ((dictionary (if ending
                                       (let ((hidden (pdf-get dictionary "/XRefStm")))
                                         (when (integerp hidden) (stream-at (+ base hidden)))
                                         dictionary)
                                       (stream-at at))))
                   (unless (or ending dictionary) (return))
                   (push (cons at dictionary) sections)
                   (setf at (let ((prev (pdf-get dictionary "/Prev"))) (and (integerp prev) (+ base prev)))))))
      (when (and (>= (length sections) *pdf-most-sections*) (integerp at) (< -1 at n) (not (assoc at sections)))
        (note-pdf :sections)))
    (values (nreverse sections) too-many)))

(defun pdf-cross-reference (octets)
  "What the cross-reference sections of the PDF in OCTETS say (PDF-SECTIONS),
as three values: a hash table of each object's number to (:USED OFFSET
GENERATION), (:PACKED STREAM INDEX) or (:FREE), the last section's word on
it first; the last trailer, or the latest one giving /Info when that does
not; and true when they list more entries than are read. NIL when none of
them can be read."
  (let ((entries (make-hash-table)))
    (multiple-value-bind (sections too-many)
        (pdf-sections octets (lambda (number kind first second)
                               (unless (gethash number entries)
                                 (setf (gethash number entries)
                                       (if (eq kind :free) '(:free) (list kind first second))))))
      (let ((trailers (remove-if-not #'pdf-dictionary-p (mapcar #'cdr sections))))
        (and sections
             (values entries
                     (or (find-if (lambda (trailer) (pdf-given trailer "/Info")) trailers) (first trailers))
                     too-many))))))

(defun pdf-trailer (octets)
  "The PDF in OCTETS' last trailer (PDF-CROSS-REFERENCE), read once while it
is read through; NIL when its cross-reference cannot be read."
  (gethash :trailer (pdf-cross-reference-known octets)))

(defun pdf-cross-reference-known (octets &optional (found (or *pdf-objects-found* (make-hash-table :test 'equal))))
  "FOUND, what is known of the PDF in OCTETS, with its cross-reference read
\(PDF-CROSS-REFERENCE) once: under :ENTRIES and :TRAILER."
  (unless (nth-value 1 (gethash :entries found))
    (multiple-value-bind (entries trailer too-many) (pdf-cross-reference octets)
      (setf (gethash :entries found) entries (gethash :trailer found) trailer)
      (when too-many (note-pdf :too-many))))
  found)

(defun pdf-object-by-cross-reference (octets found number generation)
  "The object NUMBER GENERATION where the PDF in OCTETS' cross-reference
says it is, as a PDF-INDIRECT; :FREE when it says the object is free; :UNREAD
when it says that an object stream holds it which cannot be read or is not
there, a second value saying so in words; NIL when it says nothing of it, or it is not
where it says."
  (let* ((entries (gethash :entries (pdf-cross-reference-known octets found)))
         (entry (and entries (gethash number entries))))
    (case (first entry)
      (:free :free)
      (:used (destructuring-bind (offset written) (rest entry)
               (and (eql written generation) (< -1 offset (length octets))
                    (pdf-indirect-object-at octets offset :only number))))
      (:packed (destructuring-bind (stream-number index) (rest entry)
                 (multiple-value-bind (data offsets) (and (zerop generation)
                                                          (pdf-object-stream-named octets found stream-number))
                   (cond (data (pdf-packed-object-found found data offsets number :index index :in stream-number))
                         ((zerop generation)
                          (values :unread (format nil "in object stream ~d, which ~:[could not be read~;was not found~]"
                                                  stream-number (eq offsets :missing)))))))))))

(defun pdf-older-object (octets reference)
  "The object REFERENCE names in the PDF in OCTETS, read through now, as the file
still writes it, a PDF-INDIRECT, when the one its cross-reference tells of could
not be read (PDF-DOUBT-WORDS): not the file's last, but what it was before. As a
second value, in words, which object it is, where it stands and that it is not
the last. NIL when there is none, or the last was read."
  (when (and *pdf-objects-found* (pdf-ref-p reference))
    (destructuring-bind (number generation) (rest reference)
      (let* ((found *pdf-objects-found*)
             (object (and (stringp (gethash (list* :unread number generation) found))
                          (values (pdf-scanned-object octets found number generation)))))
        (and object
             (values object
                     (format nil "object ~d, ~:[written at octet ~:d~;in object stream ~:*~d~]; not the file's last"
                             number (pdf-indirect-packed-in object) (pdf-indirect-at object))))))))

(defun note-pdf-lost (octets)
  "Note, for PDF-READ-IN-PART-WORDS, what the PDF in OCTETS, read through now,
says it holds but was not found: its catalog or its page tree, which lead to all
it shows and keeps, and the objects of an object stream that is not there.
Object 0 is none, whatever is said of it, as some programs that make PDFs do."
  (let* ((found (pdf-objects-scanned octets)) (trailer (pdf-trailer octets))
         (catalog (pdf-resolve octets (pdf-get trailer "/Root")))
         (streams (make-hash-table)) (count 0) (first nil))
    (flet ((lost (what reference)
             (note-pdf :structure
                       (format nil "the document's ~a~@[ (object ~d)~] was not read~@[: ~a~]" what
                               (and (pdf-ref-p reference) (second reference)) (pdf-doubt-words reference)))))
      (cond ((null trailer))
            ((not (pdf-dictionary-p catalog)) (lost "catalog" (pdf-get trailer "/Root")))
            ((and (pdf-given catalog "/Pages") (not (pdf-dictionary-p (pdf-resolve octets (pdf-get catalog "/Pages")))))
             (lost "page tree" (pdf-get catalog "/Pages")))))
    (dolist (stream (gethash :object-streams found))
      (setf (gethash (pdf-indirect-number stream) streams) t))
    (when (gethash :entries found)
      (loop for number being the hash-keys of (gethash :entries found) using (hash-value entry)
            for (kind stream) = entry
            when (and (eq kind :packed) (plusp number) (not (gethash stream streams)))
              do (incf count)
                 (setf first (if first (min first stream) stream))))
    (when first (note-pdf :lost (list count first)))))

(defun pdf-object-stream-named (octets found number)
  "The decoded octets of the object stream NUMBER of the PDF in OCTETS and
where its objects begin, or why it cannot be read (PDF-OBJECT-STREAM-DECODED,
FOUND what is known of the file). NIL and :MISSING when there is no such stream.
One the cross-reference says is itself packed in an object stream, which no PDF
may have, is taken where the file writes it."
  (let* ((entries (gethash :entries (pdf-cross-reference-known octets found)))
         (stream (if (eq :packed (first (and entries (gethash number entries))))
                     (pdf-written-object octets (pdf-objects-scanned octets found) number 0)
                     (pdf-find-object octets number 0))))
    (if (and stream (null (pdf-indirect-packed-in stream)) (pdf-indirect-stream-start stream))
        (pdf-object-stream-decoded octets found stream)
        (values nil :missing))))

(defun pdf-find-object (octets number generation)
  "The object NUMBER GENERATION of the PDF in OCTETS, as a PDF-INDIRECT, or
NIL. It is found where its cross-reference sections say it is
\(PDF-CROSS-REFERENCE). When they say nothing of it, or cannot be read, the
last one of them written in the file is taken, or the last an object stream
holds, whichever stands later in the file (PDF-SCANNED-OBJECT): finding one so
is noted (PDF-READ-NOTES). One they say is in an object stream that cannot be
read is not found: an older one of its number is never taken for it. Why it
was not, or may not be the last, PDF-DOUBT-WORDS says. While the PDF is read through
\(WITH-PDF-OBJECTS-FOUND), where objects are is found once for all. Past
*PDF-MOST-OBJECTS-FOUND* objects looked for, or once what the reading may cost
is spent (PDF-SPEND), none is found, which is noted too."
  (if (null *pdf-objects-found*)
      (with-pdf-objects-found (pdf-find-object octets number generation))
      (let* ((found *pdf-objects-found*) (key (cons number generation)))
        (multiple-value-bind (object known) (gethash key found)
          (cond ((and known (not (eq object :again))))
                ;; one let go of was counted when it was first asked for
                ((and (not known) (> (incf (gethash :asked found 0)) *pdf-most-objects-found*))
                 (note-pdf :unfollowed *pdf-most-objects-found*)
                 (return-from pdf-find-object nil))
                ((not (pdf-spend :kept 256)) (return-from pdf-find-object nil))
                (t (incf (pdf-reading-looked-up *pdf-reading*))
                   (multiple-value-bind (listed why) (pdf-object-by-cross-reference octets found number generation)
                     (setf object (case listed
                                    (:free nil)
                                    (:unread (setf (gethash (cons :unread key) found) why)
                                     nil)
                                    ((nil) (multiple-value-bind (scanned doubtful)
                                               (pdf-scanned-object octets found number generation)
                                             (cond (scanned (setf (pdf-indirect-scanned scanned)
                                                                  (if doubtful :doubtful t)))
                                                   (doubtful (setf (gethash (cons :unread key) found) t)))
                                             scanned))
                                    (t listed))
                           (gethash key found) object)
                     (when (and known object) (setf (pdf-indirect-cost object) 0)))))
          (when (and object (pdf-indirect-scanned object)) (note-pdf-scanned))
          object))))

(defun pdf-forget-object (value)
  "Let go of the object VALUE, a reference in the PDF being read through, names,
once it was looked at and is not likely to be asked for again: the memory it
took counts no more (PDF-SPEND). Asked for again, it is read again and then
kept. One whose value another object has too is kept from the start."
  (when (and *pdf-objects-found* *pdf-reading* (pdf-ref-p value))
    (let* ((key (cons (second value) (third value))) (object (gethash key *pdf-objects-found*)))
      (when (and (pdf-indirect-p object) (plusp (pdf-indirect-cost object)))
        (setf (gethash key *pdf-objects-found*) :again)
        (when (pdf-indirect-kept-in object) (remhash (pdf-indirect-at object) (pdf-indirect-kept-in object)))
        (decf (pdf-reading-kept *pdf-reading*) (+ 192 (pdf-indirect-cost object)))))))

(defun pdf-doubt-words (value)
  "Why what VALUE, a reference in the PDF being read through, names was not
found, or may be older than the file's last, in words, once it was looked for
\(PDF-FIND-OBJECT); NIL when neither is so, or VALUE is no reference."
  (when (and *pdf-objects-found* (pdf-ref-p value))
    (let* ((key (cons (second value) (third value)))
           (object (gethash key *pdf-objects-found*))
           (unread (gethash (cons :unread key) *pdf-objects-found*)))
      (cond ((stringp unread) unread)
            (unread "not found, and an object stream was not read")
            ((and (pdf-indirect-p object) (eq :doubtful (pdf-indirect-scanned object)))
             "perhaps not the last: an object stream after it was not read")))))

(defun pdf-written-object (octets found number generation)
  "The object NUMBER GENERATION as the PDF in OCTETS writes it last, FOUND
what a scan of the file found (PDF-OBJECTS-SCANNED); NIL when it writes none."
  (loop for start in (gethash (cons number generation) (gethash :written found))
          thereis (pdf-indirect-object-at octets start)))

(defun pdf-scanned-object (octets found number generation)
  "The object NUMBER GENERATION as the PDF in OCTETS writes it last, or as the
last object stream holding it does, found by scanning the file
\(PDF-OBJECTS-SCANNED, FOUND what is known of it): the one that stands later
in the file, as each save is written after those before it. One an object
stream holds is of generation 0, and is taken for another generation only
when the file writes none. NIL when it is in neither. A second value is true
when an object stream after it, or any when it is in neither, was not read, so
that a later one may be there."
  (pdf-objects-scanned octets found)
  (let* ((written (pdf-written-object octets found number generation))
         (packed (or (gethash :packed found)
                     (setf (gethash :packed found) (pdf-objects-packed octets found))))
         (place (gethash number packed))
         (unread (and (or (null written) (zerop generation)) (gethash :unread found)))
         (within (and place
                      (or (null written)
                          (and (zerop generation) (> (pdf-indirect-at (first place)) (pdf-indirect-at written))))
                      (destructuring-bind (stream data offsets index) place
                        (pdf-packed-object-found found data offsets number
                                                 :index index :in (pdf-indirect-number stream)))))
         (at (cond (within (pdf-indirect-at (first place))) (written (pdf-indirect-at written)) (t -1))))
    (values (or within written) (and unread (> unread at)))))

(defun pdf-name-written-p (data name)
  "True when DATA, a PDF's octets or an object stream's, writes NAME (a string
with its /) as a whole name, the next octet ending it."
  (let ((mark (tuatara.text:string-octets name)) (n (length data)))
    (loop for at = (tuatara.text:octets-search mark data) then (tuatara.text:octets-search mark data :start (1+ at))
          while at
          thereis (let ((after (+ at (length mark))))
                    (or (= after n) (pdf-delimiter-p (aref data after)))))))

(defun pdf-escaped-names (data names)
  "Those of NAMES, names with their / (/JavaScript), that DATA, a PDF's octets
or an object stream's, writes with #xx escapes (/Java#53cript), as a list.
Every name written with an escape is read, each once, however many there
are, until all of NAMES are found."
  (let ((found '()) (at 0) (wanted (length names)))
    (loop for hash = (position 35 data :start at)
          while (and hash (< (length found) wanted))
          do (let ((slash (loop for i from (1- hash) downto (max 0 (- hash 127))
                                for c = (aref data i)
                                when (= c 47) return i
                                when (pdf-delimiter-p c) return nil)))
               (setf at (1+ hash))
               (when slash
                 (multiple-value-bind (name end) (pdf-name-at data slash)
                   (let ((name (find name names :test #'string=)))
                     (when name (pushnew name found :test #'string=)))
                   (setf at (max at end))))))
    found))

(defun pdf-names-found (octets names)
  "Those of NAMES, names with their / (/JavaScript), that the PDF in OCTETS
writes, in the order of NAMES: looked for in its octets and in its object
streams decoded, as far as *PDF-OBJECT-STREAMS-READ* allows, a name written with
#xx escapes (/Java#53cript) taken as the one it stands for. A second value tells
of the object streams not looked in, as a list of (WHY . COUNT), WHY in words
\(one could not be decoded, those past *PDF-OBJECT-STREAMS-READ* octets): NIL
when every one was, so that a name not found was looked for everywhere. Within
WITH-PDF-OBJECTS-FOUND, the object streams are decoded once for all that reads
the file."
  (let* ((found (pdf-objects-scanned octets))
         (unread '())
         (places (cons octets (loop for stream in (gethash :object-streams found)
                                    for (data nil why) = (multiple-value-list
                                                          (pdf-object-stream-decoded octets found stream))
                                    when data collect data
                                    when why do (let ((kept (assoc why unread :test #'string=)))
                                                  (if kept (incf (cdr kept)) (push (cons why 1) unread)))))))
    (let ((escaped (loop for data in places append (pdf-escaped-names data names))))
      (values (remove-if-not (lambda (name)
                               (or (member name escaped :test #'string=)
                                   (some (lambda (data) (pdf-name-written-p data name)) places)))
                             names)
              (nreverse unread)))))

(defun pdf-resolve (octets value)
  "VALUE, an object of the PDF in OCTETS, or what it names when it is a reference
\(PDF-REF-P), followed once; NIL when the file has no such object. The object may be
held in an object stream, which is then decoded. Give PDF-STREAM-OCTETS and
PDF-STREAM-FILTERS a function calling this as their :RESOLVE, so that a stream
whose filters or parameters are written in another object is decoded as it
says."
  (if (pdf-ref-p value)
      (let ((object (pdf-find-object octets (second value) (third value))))
        (and object (pdf-indirect-value object)))
      value))

(defun pdf-resolve-written (octets reference)
  "What REFERENCE names in the PDF in OCTETS when the file itself writes that
object, where its cross-reference says or, when that says nothing of it, the
last one written (PDF-WRITTEN-OBJECT), read once however often it is asked
for; NIL when it is free or held in an object stream. No stream is decoded for
it but a cross-reference's."
  (if (null *pdf-objects-found*)
      (with-pdf-objects-found (pdf-resolve-written octets reference))
      (destructuring-bind (number generation) (rest reference)
        (let* ((found *pdf-objects-found*)
               (entries (gethash :entries (pdf-cross-reference-known octets found)))
               (object (alexandria:ensure-gethash
                        (list* :written number generation) found
                        (unless (member (first (and entries (gethash number entries))) '(:free :packed))
                          (or (pdf-object-by-cross-reference octets found number generation)
                              (let ((written (pdf-written-object octets (pdf-objects-scanned octets found)
                                                                 number generation)))
                                (when written (note-pdf-scanned))
                                written))))))
          (and object (pdf-indirect-value object))))))

;;; Content streams

(defparameter *pdf-most-operators* 2000000
  "The most operators of one content stream MAP-PDF-CONTENT reads, as
standard: past them the rest is not read.")

(defun pdf-operand-at (octets i &optional (depth 0))
  "The operand or operator written in OCTETS, a content stream, at I, nested
DEPTH deep in arrays, as MAP-PDF-CONTENT gives it, and where it ends; :SKIP
for an octet that is part of none."
  (let ((n (length octets)) (c (aref octets i)))
    (cond ((= c 40) (pdf-literal-string-at octets i t))
          ((and (= c 60) (< (1+ i) n) (= (aref octets (1+ i)) 60)) (pdf-object-at octets i))
          ((= c 60) (pdf-hex-string-at octets i t))
          ((= c 47) (pdf-name-at octets i))
          ((= c 91)
           (let ((items '()) (j (1+ i)))
             (loop
               (setf j (pdf-skip-space octets j))
               (when (or (>= j n) (> depth 16)) (return))
               (when (= (aref octets j) 93) (incf j) (return))
               (multiple-value-bind (item end) (pdf-operand-at octets j (1+ depth))
                 (when (<= end j) (return))
                 (setf j end)
                 (unless (eq item :skip) (push item items))))
             (values (nreverse items) j)))
          ((or (<= 48 c 57) (member c '(43 45 46)))
           (multiple-value-bind (number end) (pdf-number-at octets i n)
             (values (if (numberp number) number :skip) (max end (1+ i)))))
          ((pdf-delimiter-p c) (values :skip (1+ i)))
          (t (let ((j i))
               (loop while (and (< j n) (not (pdf-delimiter-p (aref octets j)))) do (incf j))
               (values (tuatara.text:octets-latin-1 octets :start i :end j) j))))))

(defun pdf-inline-picture-at (octets i)
  "The dictionary of the inline picture in OCTETS, a content stream, whose BI
ends at I, its keys and values to ID, and where its EI ends, its data passed
over."
  (let ((n (length octets)) (pairs '()) (j i))
    (loop
      (setf j (pdf-skip-space octets j))
      (when (>= j n) (return))
      (when (and (tuatara.text:octets-at-p octets "ID" j)
                 (or (>= (+ j 2) n) (pdf-white-p (aref octets (+ j 2)))))
        (incf j 3)
        (return))
      (multiple-value-bind (key end) (pdf-operand-at octets j)
        (when (or (<= end j) (>= (pdf-skip-space octets end) n)) (return))
        (multiple-value-bind (value after) (pdf-operand-at octets (pdf-skip-space octets end))
          (when (<= after end) (return))
          (when (stringp key) (push (cons key value) pairs))
          (setf j after))))
    (let ((close (loop with mark = (load-time-value (tuatara.text:string-octets "EI"))
                       for at = (tuatara.text:octets-search mark octets :start j)
                         then (tuatara.text:octets-search mark octets :start (+ at 2))
                       while at
                       when (and (> at 0) (pdf-white-p (aref octets (1- at)))
                                 (or (>= (+ at 2) n) (pdf-white-p (aref octets (+ at 2)))
                                     (pdf-delimiter-p (aref octets (+ at 2)))))
                         return at)))
      (values (nreverse pairs) (if close (+ close 2) n)))))

(defun map-pdf-content (function octets &key (limit *pdf-most-operators*))
  "Read OCTETS, a content stream (or a CMap), calling FUNCTION with each
operator met (a string), its operands (a list, in order: numbers, names as
strings with their /, strings as octets, arrays as lists, dictionaries as
alists, :TRUE, :FALSE and :NULL; the strings in a << >> dictionary as text,
as PDF-OBJECT-AT reads them, the same as in a dictionary of the page's
resources), where its first operand begins (or the operator, when it has
none) and where the operator ends. An inline picture (BI ... ID ... EI) is
given as the operator BI with its dictionary as its one operand, its strings
as octets, its data passed over. At most LIMIT operators; returns how many
there were. Nothing in it is run. In a job, it ends when the job is asked to
stop."
  (let ((n (length octets)) (i 0) (stack '()) (depth 0) (count 0) (from nil))
    (loop
      (setf i (pdf-skip-space octets i))
      (when (or (>= i n) (>= count limit)) (return))
      (multiple-value-bind (item end) (pdf-operand-at octets i)
        (setf end (max end (1+ i)))
        (unless (or from (eq item :skip)) (setf from i))
        (flet ((operand (x)
                 (push x stack)
                 (when (> (incf depth) 100000) (setf stack '() depth 0)))
               (counted ()
                 (when (zerop (logand (incf count) 4095)) (tuatara.runtime:job-check-stop))))
          (cond ((eq item :skip))
                ((and (stringp item) (plusp (length item)) (char/= #\/ (char item 0)))
                 (cond ((string= item "true") (operand :true))
                       ((string= item "false") (operand :false))
                       ((string= item "null") (operand :null))
                       ((string= item "BI")
                        (multiple-value-bind (dict after) (pdf-inline-picture-at octets end)
                          (counted)
                          (funcall function "BI" (list dict) from after)
                          (setf stack '() depth 0 from nil end after)))
                       (t (counted)
                          (funcall function item (reverse stack) from end)
                          (setf stack '() depth 0 from nil))))
                (t (operand item))))
        (setf i end)))
    count))

;;; Pages

(defun pdf-box (octets value)
  "VALUE, a rectangle of the PDF in OCTETS (an array of four numbers, or a
reference to one), as (LEFT BOTTOM RIGHT TOP) in points, its corners put in
order; NIL when it is no rectangle with some width and height."
  (let* ((items (pdf-array-items (pdf-resolve octets value)))
         ;; a longer list is no rectangle, and is not gone through
         (numbers (and (nthcdr 3 items) (null (nthcdr 4 items))
                       (mapcar (lambda (item) (pdf-resolve octets item)) items))))
    (when (and numbers (every #'realp numbers))
      (destructuring-bind (x1 y1 x2 y2) numbers
        (and (/= x1 x2) (/= y1 y2)
             (list (min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)))))))

(defun map-pdf-pages (function octets &key (most 100000))
  "Call FUNCTION on each page of the PDF in OCTETS in their order, with the
page's dictionary and its MEDIA box, CROP box and TURN as the page or the
page tree above it gives them (each NIL when none does): at most MOST pages,
the tree held to 64 levels and each node read once. Returns the number of
pages, or NIL when the PDF's page tree cannot be read, or not all of it for
what a reading may cost (PDF-SPEND). In a job, it ends
when the job is asked to stop. Within a reading of the PDF through
\(WITH-PDF-OBJECTS-FOUND), what that reading found is used, not found again,
and the objects it may look for are raised by those the walk needs."
  (with-more-pdf-objects ((+ 64 (* 2 most)))
    (let* ((*pdf-item-limit* (max *pdf-item-limit* most))
           (trailer (pdf-trailer octets))
           (root (pdf-resolve octets (pdf-get trailer "/Root")))
           (count 0)
           (seen (make-hash-table))
           (stack (list (list (pdf-get root "/Pages") nil nil 0 0)))
           (popped 0)
           (whole t))
      (declare (type fixnum popped count))
      (flet ((unseen-p (value)
               ;; each node once, told by its number before it is read
               (let ((number (pdf-ref-p value)))
                 (or (null number)
                     (and (not (gethash number seen)) (setf (gethash number seen) t))))))
        (unseen-p (first (first stack)))
        (loop while (and stack (< count most))
              do (when (zerop (logand (incf popped) 255)) (tuatara.runtime:job-check-stop))
                 (destructuring-bind (value media crop turn depth) (pop stack)
                   (let ((node (pdf-resolve octets value)))
                     (when (and (pdf-dictionary-p node) (<= depth 64))
                       (let* ((media (or (pdf-box octets (pdf-get node "/MediaBox")) media))
                              (crop (or (pdf-box octets (pdf-get node "/CropBox")) crop))
                              (rotate (pdf-resolve octets (pdf-get node "/Rotate")))
                              (turn (if (and (integerp rotate) (zerop (mod rotate 90))) (mod rotate 360) turn))
                              (kids (pdf-resolve octets (pdf-get node "/Kids")))
                              (type (pdf-get node "/Type")))
                         ;; a node of the tree with no kids, as a writer leaves one after taking pages out, adds none
                         (if (and (not (equal type "/Page"))
                                  (or kids (equal type "/Pages") (assoc "/Kids" node :test #'string=)))
                             (dolist (kid (reverse (pdf-array-items kids)))
                               (when (unseen-p kid)
                                 (push (list kid media crop turn (1+ depth)) stack)))
                             (progn (incf count)
                                    (funcall function node media crop turn)))))
                     (unless (and (pdf-spend :steps 0) (pdf-spend :kept 0)) (setf whole nil stack nil)))))
        (and whole (plusp count) count)))))

(defun pdf-page-boxes (octets &key (most 100000))
  "The pages of the PDF in OCTETS in their order, as a vector of (MEDIA CROP
TURN) for each: MEDIA, the page's media box, and CROP, the part of it shown
\(its crop box within the media box, the media box when it gives none), each
\(LEFT BOTTOM RIGHT TOP) in points; TURN, the degrees it is turned clockwise
when shown, 0, 90, 180 or 270. Each is read from the page, or the page tree
above it when the page leaves it out (MAP-PDF-PAGES, at most MOST pages); a
page of no media box takes the page's before it, the first a US Letter page,
as PDF readers take it, so that the Nth page is always the Nth entry. NIL
when the PDF's page tree cannot be read, or has no page."
  (let* ((pages (make-array 0 :adjustable t :fill-pointer 0))
         (last-media '(0 0 612 792))
         (count (map-pdf-pages
                 (lambda (node media crop turn)
                   (declare (ignore node))
                   (let ((media (if media (setf last-media media) last-media)))
                     (vector-push-extend
                      (list media
                            (if crop
                                (destructuring-bind (l b r tp) crop
                                  (destructuring-bind (ml mb mr mt) media
                                    ;; a crop box wholly outside the media box: the media box
                                    (if (and (< (max l ml) (min r mr)) (< (max b mb) (min tp mt)))
                                        (list (max l ml) (max b mb) (min r mr) (min tp mt))
                                        media)))
                                media)
                            (or turn 0))
                      pages)))
                 octets :most most)))
    (and count (coerce pages 'simple-vector))))
