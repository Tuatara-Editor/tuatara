;;;; lisp/editing/sentences.lisp --- Where sentences end: the marks that end them, and the abbreviations that do not.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defparameter *sentence-enders* ".?!…‽"
  "The characters that can end a sentence.")

(defparameter *sentence-closers* ")]}\"'”’»›"
  "What may follow a sentence's end before the space after it, and belongs to
the sentence: closing quote marks and brackets.")

(defun sentence-end-char-p (char)
  "True for the characters that can end a sentence (*SENTENCE-ENDERS*): . ? ! … and ‽."
  (find char *sentence-enders*))

(defun sentence-closing-char-p (char)
  "True for what may follow a sentence's end before the space after it
\(*SENTENCE-CLOSERS*): closing quote marks and brackets."
  (find char *sentence-closers*))

(defun sentence-gap (next double-space)
  "Whether a sentence ends at its full stop (or ? ! …) and the closing marks
after it, followed by NEXT, the character after them (NIL at the end of the
text): T when it does, NIL when it does not, and :BLANK when it does only
if a blank, a line end or the end of the text comes after NEXT too. A
blank or a line end after them ends it; where sentences are two spaces
apart (DOUBLE-SPACE), a tab or a line end does, a space only with one more
after it."
  (cond ((null next) t)
        ((not (blank-char-p next)) nil)
        ((and double-space (char= next #\Space)) :blank)
        (t t)))

(defparameter *sentence-abbreviations*
  '("e.g." "i.e." "cf." "viz." "vs." "etc." "al." "et seq." "ibid." "q.v."
    "ca." "approx." "esp." "incl." "excl." "resp." "misc." "a.k.a." "ff."
    "p." "pp." "ed." "eds." "edn." "trans." "repr." "suppl."
    "No." "Nos." "Fig." "Figs." "Ch." "Chap." "Vol." "Vols." "Sec." "Secs."
    "Eq." "Eqs." "Ref." "Refs." "App."
    "Mr." "Mrs." "Ms." "Mx." "Messrs." "Dr." "Prof." "Rev." "Fr." "Msgr."
    "Sr." "Jr." "St." "Hon." "Pres." "Gov." "Sen." "Rep." "Amb."
    "Adm." "Capt." "Cmdr." "Col." "Cpl." "Det." "Gen." "Insp." "Lt."
    "Maj." "Pvt." "Sgt." "Supt."
    "Co." "Corp." "Bros." "Dept." "Univ." "Inst." "Mt." "Ft." "Ave."
    "Blvd." "Rd." "U.S." "U.K." "U.N." "D.C."
    "Jan." "Feb." "Mar." "Apr." "Jun." "Jul." "Aug." "Sep." "Sept."
    "Oct." "Nov." "Dec."
    "Mon." "Tue." "Tues." "Wed." "Weds." "Thu." "Thur." "Thurs." "Fri."
    "Sat." "Sun."
    "a.m." "p.m." "A.M." "P.M." "N.B." "P.S.")
  "Tuatara's abbreviations whose full stop ends no sentence: the sentence
commands, the sentence selections and filling pass over them. Latin and
editorial shorthand, bibliographic marks, forms of address and rank,
organisations and places, the months and days, the clock. Degrees, company
names and units (Ph.D., Inc., lb.) are not among them, as they end sentences
as often as not: *EXTRA-SENTENCE-ABBREVIATIONS* adds them,
*REMOVED-SENTENCE-ABBREVIATIONS* takes these out. Letter case counts, but one
beginning with a small letter counts capitalised too (e.g. and E.g.). Of an
abbreviation of several words, only the last may have a full stop.")

(define-setting *extra-sentence-abbreviations* '()
  "Abbreviations of your own whose full stop ends no sentence, added to
Tuatara's (*SENTENCE-ABBREVIATIONS*).
- a list of text: each abbreviation written as typed, '(\"Ph.D.\" \"et al.\"
  \"Inc.\")."
  :values (list-of string))

(define-setting *removed-sentence-abbreviations* '()
  "Abbreviations of Tuatara's (*SENTENCE-ABBREVIATIONS*) that should end a
sentence after all.
- a list of text: each abbreviation written as it is there, '(\"St.\"
  \"No.\")."
  :values (list-of string))

(defun sentence-abbreviations-in-force ()
  "The abbreviations whose full stop ends no sentence: Tuatara's
\(*SENTENCE-ABBREVIATIONS*) less *REMOVED-SENTENCE-ABBREVIATIONS*, then
*EXTRA-SENTENCE-ABBREVIATIONS*; only text that is not empty."
  (remove-if-not (lambda (a) (and (stringp a) (plusp (length a))))
                 (append (remove-if (lambda (a) (member a *removed-sentence-abbreviations* :test #'equal))
                                    *sentence-abbreviations*)
                         *extra-sentence-abbreviations*)))

(defvar *abbreviations-read-back* nil
  "The abbreviations in force as ABBREVIATIONS-READ-BACK makes them, with the
three lists they were made of: (TREE LISTS REACH); made again when one of
the lists is another.")

(defun abbreviations-read-back ()
  "Two values: the abbreviations in force (SENTENCE-ABBREVIATIONS-IN-FORCE),
and capitalised those beginning with a small letter, as a tree read from
their last character back, each node (END . NEXT), END true where an
abbreviation begins and NEXT a table of the character before to the next
node; and how many characters back the longest reaches, the character before
it included."
  (let ((lists (list *sentence-abbreviations* *extra-sentence-abbreviations* *removed-sentence-abbreviations*))
        (made *abbreviations-read-back*))
    (unless (and made (every #'eq lists (second made)))
      (let* ((in-force (sentence-abbreviations-in-force))
             (all (append in-force
                          (loop for a in in-force
                                when (lower-case-p (char a 0))
                                  collect (concatenate 'string (string (char-upcase (char a 0))) (subseq a 1)))))
             (root (cons nil (make-hash-table))))
        (dolist (abbreviation all)
          (let ((node root))
            (loop for i from (1- (length abbreviation)) downto 0
                  do (let ((c (char abbreviation i)))
                       (setf node (or (gethash c (cdr node))
                                      (setf (gethash c (cdr node)) (cons nil (make-hash-table)))))))
            (setf (car node) t)))
        (setf made (list root lists (1+ (reduce #'max all :key #'length :initial-value 0)))
              *abbreviations-read-back* made)))
    (values (first made) (third made))))

(defun abbreviation-ends-p (char-at end &optional (tree (abbreviations-read-back)))
  "True when the text before END ends in an abbreviation in force
\(SENTENCE-ABBREVIATIONS-IN-FORCE) after a character that is no part of a
word (no letter, digit or _), or the start of the text: CHAR-AT, a function
of an index, gives the character there, NIL before the text. TREE is the
abbreviations as ABBREVIATIONS-READ-BACK reads them back. Reads no further
back than the longest abbreviation, and makes nothing."
  (declare (type function char-at) (type fixnum end))
  (let ((node tree) (i (1- end)))
    (declare (type fixnum i))
    (loop
      (let* ((c (funcall char-at i))
             (next (and c (gethash c (cdr node)))))
        (unless next (return nil))
        (setf node next)
        (decf i)
        (when (car node)
          (let ((before (funcall char-at i)))
            (unless (and before (or (alphanumericp before) (char= before #\_)))
              (return t))))))))

(defun abbreviation-ending-p (text &key (end (length text)))
  "True when TEXT before END (its end unless given, never past it), a word or
a line's text with the full stop after the abbreviation, ends in an
abbreviation in force (SENTENCE-ABBREVIATIONS-IN-FORCE:
*SENTENCE-ABBREVIATIONS*, *EXTRA-SENTENCE-ABBREVIATIONS*,
*REMOVED-SENTENCE-ABBREVIATIONS*), as \"Dr.\" and \"e.g.\" do, after a
character that is no part of a word (no letter, digit or _) or TEXT's start:
a full stop there ends no sentence. So for the full stop at I of TEXT, END is
I plus one. Complexity: O(a), a the length of the longest abbreviation;
nothing is made, once the abbreviations are read after a change of the
settings."
  (setf end (min end (length text)))
  (flet ((char-at (i) (and (>= i 0) (char text i))))
    (declare (dynamic-extent #'char-at))
    (abbreviation-ends-p #'char-at end)))

(defun abbreviation-before-p (buffer position)
  "True when the text of BUFFER's line before POSITION, just after a full stop,
ends in an abbreviation in force (SENTENCE-ABBREVIATIONS-IN-FORCE). Reads the
characters back from POSITION one at a time, no further than the longest
abbreviation, and makes nothing."
  (let ((rope (tuatara.buffer:buffer-text buffer)) (at position) (back 0) (char nil))
    (declare (type fixnum at back))
    ;; the character I before POSITION (-1 the one just before), NIL before the line
    (abbreviation-ends-p (lambda (i)
                           (declare (type fixnum i))
                           (loop while (and (> back i) (> at 0) (not (eql char #\Newline)))
                                 do (setf at (tuatara.text:rope-previous-boundary rope at)
                                          char (tuatara.text:rope-char-at rope at))
                                    (decf back))
                           (and (= back i) (not (eql char #\Newline)) char))
                         0)))
