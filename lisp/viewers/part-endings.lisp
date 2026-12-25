;;;; lisp/viewers/part-endings.lisp --- How far each part of a file was read, and how that is said.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What a file says of itself is read in parts: a JPEG's segments, a TIFF's
;;;; directories, an XMP packet, a HEIF's items. Each reader runs in
;;;; READING-PART and says with PART-ENDED how its reading ended: whole, held
;;;; back by a limit, stopped by damage, or led past the file's end. A reader
;;;; that says nothing is itself reported, so that no part is ever passed over
;;;; in silence. PART-ENDING-FIELDS makes the words of the report, for M-x
;;;; show-file-metadata and for the pictures inside a file alike.

(in-package #:tuatara.defaults)

(defparameter *part-endings-most* 40
  "The most endings of parts told of one file, those of parts read whole not
counted: past them the rest are only counted.")

(defparameter *part-texts-most* 1000
  "The most places of one file told that hold words its report does not show; how
many more there are is said.")

(define-record (part-endings (:constructor make-part-endings ()) (:copier nil))
  "How the parts of one file read so far ended."
  (whole '() :documentation "The parts read to their end, in words, the last first, each once.")
  (told '() :documentation "The endings of the others, each (HOW . WORDS), the last first; HOW as PART-ENDED takes it.")
  (more 0 :documentation "How many endings past *PART-ENDINGS-MOST* were met.")
  (texts '() :documentation "What is said of words not shown (:TEXT), the last first.")
  (texts-told 0 :documentation "How many TEXTS there are.")
  (texts-left 0 :documentation "How many texts past *PART-TEXTS-MOST* were met."))

(defvar *part-endings* nil
  "While a file is read, the PART-ENDINGS its readers add to; NIL elsewhere,
where endings are not kept.")

(defvar *part-read* nil
  "The part being read (READING-PART), as (WORDS BASE ENOUGH ENDED): what it is
in words, the octet of the file its places count from or a function giving
places in the file (FILE-STRETCHES), what of the file is read when that is not
all of it, in words, and whether an ending was given.")

(defun file-stretches (start end)
  "Where in the file the octets from START below END of the part being read
\(READING-PART) stand: a list of stretches, each (START . END), in order. A
second value is true when they are kept there packed, so that no octet of the
file is one of them."
  (let ((base (or (second *part-read*) 0)))
    (if (functionp base)
        (funcall base start end)
        (list (cons (+ base start) (+ base end))))))

(defun place-words (at)
  "Where in the file the octet AT of the part being read (READING-PART) stands, in words."
  (multiple-value-bind (stretches packed) (file-stretches at (1+ at))
    (format nil "~:[at~;in what is packed at~] octet ~:d" packed (car (first stretches)))))

(defmacro reading-part ((words &key base (read-of nil read-of-given)) &body body)
  "Do BODY, which reads the part of a file that WORDS name (its EXIF), and
return its values. BODY gives how the reading ended with PART-ENDED, :WHOLE
where it came to the part's end; when it returns having given nothing, that is
reported. BASE is where in the file the places given to PART-ENDED count from,
when not from the same place as in the part around this one: a number, or for a
part read from a copy, a function that FILE-STRETCHES calls with a start and an
end in it and whose values it returns.
READ-OF names what of the file is in hand (its first 1 MB) when that is not all
of it, so that running past it is a limit and no damage: that of the part around
this one unless given, NIL for a part known to be there whole."
  `(call-reading-part (lambda () ,@body) ,words ,base ,(if read-of-given read-of '(third *part-read*))))

(defun call-reading-part (function words base read-of)
  "Call FUNCTION as READING-PART does its body, WORDS, BASE and READ-OF as given
there. A part read within one of the same name is that one, handed on to its
reader: its ending is the ending of both."
  (let* ((around *part-read*)
         (*part-read* (list words (or base (second around) 0) read-of nil)))
    (multiple-value-prog1 (funcall function)
      (if (fourth *part-read*)
          (when (and around (equal words (first around))) (setf (fourth around) t))
          (part-ended :unsaid nil "was read, but how far is not known")))))

(defun part-ended (how &optional at format &rest arguments)
  "Say how the reading of the part at hand (READING-PART) ended, or what in it
could not be read. HOW is
- :WHOLE, it was read to its end;
- :LIMIT, Tuatara reads no more of it;
- :DAMAGED, what stands there breaks its format's rules, so that something could
  not be read;
- :UNUSUAL, it is not as programs write it, and yet was read;
- :OUTSIDE, it runs or points past the end of what is in hand;
- :TEXT, words stand there, or may, that the report does not show: these are told
  before all else, and more of them (*PART-TEXTS-MOST*).
A part may be given several. FORMAT with ARGUMENTS says what was met, as words
that follow the part's name (names a tag of no known type), and AT where, an
index counted from the part's base, or NIL. Returns NIL, for a reader to give
in place of what it did not read."
  (let ((endings *part-endings*))
    (when *part-read* (setf (fourth *part-read*) t))
    (when (and endings *part-read*)
      (destructuring-bind (part base read-of ended) *part-read*
        (declare (ignore base ended))
        (cond ((eq how :whole) (pushnew part (part-endings-whole endings) :test #'string=))
              ((eq how :text)
               (tell-text endings (format nil "~a ~?~@[, ~a~]" part format arguments (and at (place-words at)))))
              ((>= (length (part-endings-told endings)) *part-endings-most*) (incf (part-endings-more endings)))
              (t (let ((limited (and (eq how :outside) read-of)))
                   (pushnew (cons (if limited :limit how)
                                  (format nil "~a ~?~@[, ~a~]~@[, past ~a, all that is read~]"
                                          part format arguments (and at (place-words at)) limited))
                            (part-endings-told endings) :test #'equal)))))))
  nil)

(defun tell-text (endings words)
  "Add WORDS, which tell of words of the file that its report does not show, to
ENDINGS, a PART-ENDINGS, or count them past *PART-TEXTS-MOST*."
  (cond ((>= (part-endings-texts-told endings) *part-texts-most*) (incf (part-endings-texts-left endings)))
        (t (incf (part-endings-texts-told endings))
           (push words (part-endings-texts endings)))))

(defun part-read-of ()
  "What of the file is in hand while a part of it is read (READING-PART), in
words, when that is not all of it; NIL when it is."
  (third *part-read*))

(defun walk-ended (how at what)
  "Say with PART-ENDED how a walk over the pieces of the part at hand ended, as
JPEG-SEGMENTS, BOX-CHILDREN and MAP-PNG-CHUNKS give it: HOW, and where, AT.
WHAT names one piece in words (segment)."
  (ecase how
    ((:whole :found) (part-ended :whole))
    (:spent nil) ; said by REPORT-SPENT-P
    (:limit (part-ended :limit at "go on past the most looked at, and the rest was not read"))
    (:outside (part-ended :outside at "are cut short: a ~a runs past the end" what))
    (:damaged (part-ended :damaged at "are damaged: no ~a stands where one should" what))))

(defun part-ending-fields (endings &key (texts t))
  "ENDINGS, a PART-ENDINGS, as fields (LABEL . WORDS) of the report, in the
order they were met: words that are not shown first, then what else was not
read, what is damaged or cut short; without TEXTS, no words not shown. NIL when
every part was read whole."
  (append (and texts (loop for words in (reverse (part-endings-texts endings)) collect (cons "Not read" words)))
          (and texts (plusp (part-endings-texts-left endings))
               (list (cons "Not listed" (format nil "~:d more place~:p that hold~:*~[~;s~:;~] words (*part-texts-most*)"
                                                (part-endings-texts-left endings)))))
          (loop for (how . words) in (reverse (part-endings-told endings))
                collect (cons (ecase how
                                (:limit "Not read")
                                (:damaged "Damaged")
                                (:unusual "Unusual")
                                (:outside "Damaged or cut short")
                                (:unsaid "Not known"))
                              words))
          (and (plusp (part-endings-more endings))
               (list (cons "Not listed" (format nil "~:d more such place~:p" (part-endings-more endings)))))))

(defun part-ending-words (endings)
  "ENDINGS, a PART-ENDINGS, as words on one line, for the line above a picture;
NIL when every part was read whole. Words a file keeps that are not shown are
no matter of the picture, and left to the note of what it says of itself."
  (let ((fields (part-ending-fields endings :texts nil)))
    (and fields (format nil "~{~a~^; ~}"
                        (loop for (label . words) in fields
                              ;; the note escapes what it lists (METADATA-VALUE), a line above a picture does not
                              collect (escape-controls (if (string= label "Not listed") words
                                                           (format nil "~(~a~): ~a" label words))))))))

(defparameter *part-ending-headings*
  '(("Not read by Tuatara" "Not read" "Not known" "Not listed") ("Unusual, and read all the same" "Unusual")
    ("Damaged" "Damaged" "Damaged or cut short"))
  "The headings of the report under which PART-ENDING-FIELDS are listed, each with the labels of those it is for.")

(defun call-with-endings-said (function)
  "Call FUNCTION, which returns the sections of a note, each a string, and
return them with those after them that say how the parts read that did not end
whole did (PART-ENDING-FIELDS): what was not read, what is unusual and what is
damaged, each under a heading of its own when there is any. Within another such
call it is that one that says them, once, for all."
  (if *part-endings*
      (funcall function)
      (let ((*part-endings* (make-part-endings)))
        (let ((sections (funcall function)) (fields (part-ending-fields *part-endings*)))
          (append sections
                  (loop for (heading . labels) in *part-ending-headings*
                        for under = (remove-if-not (lambda (field) (member (car field) labels :test #'string=)) fields)
                        when under collect (metadata-section heading under)))))))
