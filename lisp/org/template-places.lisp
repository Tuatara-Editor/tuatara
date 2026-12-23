;;;; lisp/org/template-places.lisp --- The places of a template a note fills, as every half of it reads them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A template's LaTeX, Word and other halves have the same places,
;;;; {{{NAME}}} and its conditions, and dates written as Word's patterns say.

(in-package #:tuatara.defaults)

(defparameter *template-place-re*
  (concatenate 'string "\\{\\{\\{([#^/])?([A-Za-z][-\\w]{0,63})"
               "(?::(text|raw|path|date=([^}]{0,80})))?(?::(height|width)=([^}]{0,80}))?\\}\\}\\}")
  "A place of a template, as both halves read it: {{{NAME}}}, {{{NAME:WAY}}}
(text, raw, path), a date's {{{NAME:date=d MMMM yyyy}}}, a picture's
{{{NAME:path:height=1.8cm}}} (or width=), and the marks of a condition,
{{{#NAME}}}, {{{^NAME}}} and {{{/NAME}}}; a name of at most 64 characters, a
date's pattern and a size of at most 80, so that a place is never longer than
*TEMPLATE-PLACE-LONGEST*.")

(defparameter *template-place-longest* 256
  "The most characters a place of a template (*TEMPLATE-PLACE-RE*) may have.")

(defun template-refused-pictures (text)
  "The names of the pictures TEXT, a template's, asks the note for
\({{{NAME:path}}}) whose files the note names from where they may not come
\(TEMPLATE-PICTURE-PATH, which says so after the export): their places, and
the conditions on them, are filled as if the note gave none."
  (let ((names '()))
    (cl-ppcre:do-scans (start end group-starts group-ends *template-place-re* text)
      (when (and (aref group-starts 2) (string-equal "path" (subseq text (aref group-starts 2) (aref group-ends 2))))
        (pushnew (string-downcase (subseq text (aref group-starts 1) (aref group-ends 1))) names :test #'string=)))
    (remove-if (lambda (name)
                 (let ((value (org-export-keyword (string-upcase name))))
                   ;; one holding a macro is refused whole, as hidden text where it cannot be hidden
                   (or (null value) (search "{{{" value) (template-picture-path value))))
               names)))

(defun template-place (text &key whole)
  "The place TEXT begins with (all of TEXT with WHOLE), as *TEMPLATE-PLACE-RE*
reads it: a plist of :NAME (lower case), :WAY (:TEXT, :RAW or :PATH), :DATE
(the pattern), :SIZE ((:HEIGHT LENGTH) or (:WIDTH LENGTH), as written),
:CONDITION (#\\# #\\^ or #\\/) and :END (where it ends in TEXT); NIL for no
such place."
  (multiple-value-bind (start end groups-start groups-end)
      (cl-ppcre:scan *template-place-re* text)
    (when (and start (zerop start) (or (not whole) (= end (length text))))
      (flet ((group (i) (and (aref groups-start i) (subseq text (aref groups-start i) (aref groups-end i)))))
        (let ((way (group 2)))
          (list :name (string-downcase (group 1))
                :condition (and (group 0) (char (group 0) 0))
                :way (cond ((equal way "raw") :raw) ((equal way "path") :path) (t :text))
                :date (group 3)
                :size (and (group 4) (list (if (string= (group 4) "height") :height :width) (group 5)))
                :end end))))))

(defun template-closings (text)
  "Where the ends of the conditions in TEXT, a template's, are: a function of a
condition's name and a position, which gives where the first {{{/NAME}}} from
there on begins, or NIL. Complexity: O(TEXT) to make, O(log TEXT) to ask."
  (let ((all (make-hash-table :test 'equal)))
    (when (search "{{{/" text)
      (cl-ppcre:do-scans (start end group-starts group-ends "\\{\\{\\{/([A-Za-z][-\\w]{0,63})\\}\\}\\}" text)
        (let ((name (string-downcase (subseq text (aref group-starts 0) (aref group-ends 0)))))
          (vector-push-extend start (or (gethash name all)
                                        (setf (gethash name all) (make-array 4 :adjustable t :fill-pointer 0)))))))
    (lambda (name from)
      (let ((places (gethash name all)))
        (when places
          (let ((low 0) (high (length places)))
            (loop while (< low high)
                  do (let ((middle (floor (+ low high) 2)))
                       (if (< (aref places middle) from) (setf low (1+ middle)) (setf high middle))))
            (and (< low (length places)) (aref places low))))))))

(defun map-template-spans (text on-text on-place has-value-p &key (unclosed :refuse))
  "Read TEXT, a template's, from its start: ON-TEXT is called with where each
stretch of plain text begins and ends, ON-PLACE with each place outside a
condition (as TEMPLATE-PLACE gives it) and where it begins. {{{#NAME}}}...{{{/NAME}}} is read, its content
too, when HAS-VALUE-P, called with NAME, is true; {{{^NAME}}}...{{{/NAME}}}
when it is not; a condition's end with no beginning is dropped. A brace
before a place, as in {{{{title}}}}, stays a brace. A condition with no end
within the one it stands in is refused, or with UNCLOSED :SKIP, only its mark is
dropped."
  (let ((n (length text)) (closing-of (template-closings text)))
    (labels ((place-at (i)
               (when (and (<= (+ i 3) n) (string= "{{{" text :start2 i :end2 (+ i 3)))
                 (let ((place (template-place (subseq text i (min n (+ i *template-place-longest*))))))
                   (when place
                     (values place (+ i (getf place :end)))))))
             (walk (start end)
               (let ((i start) (from start))
                 (flet ((flush (to) (when (< from to) (funcall on-text from to))))
                   (loop while (< i end)
                         do (multiple-value-bind (place after) (and (char= (char text i) #\{) (place-at i))
                              (cond ((null place) (incf i))
                                    (t (flush i)
                                       (let ((condition (getf place :condition)))
                                         (cond
                                           ((member condition '(#\# #\^))
                                            (let* ((name (getf place :name))
                                                   (closing (format nil "{{{/~a}}}" name))
                                                   (stop (funcall closing-of name after)))
                                              (cond ((and stop (< stop end))
                                                     (when (eq (char= condition #\#)
                                                               (and (funcall has-value-p name) t))
                                                       (walk after stop))
                                                     (setf i (+ stop (length closing))))
                                                    ((eq unclosed :refuse)
                                                     (refuse "The template has ~a with no {{{/~a}}}"
                                                             (subseq text i after) name))
                                                    (t (setf i after)))))
                                           (condition (setf i after))
                                           (t (funcall on-place place i) (setf i after))))
                                       (setf from i)))))
                   (flush end)))))
      (walk 0 n))))

(defun map-template-text (text on-text on-place has-value-p &key (unclosed :refuse))
  "Read TEXT, a template's, as MAP-TEMPLATE-SPANS does: ON-TEXT is called with
each stretch of plain text itself, ON-PLACE with each place alone."
  (map-template-spans text
                      (lambda (start end) (funcall on-text (subseq text start end)))
                      (lambda (place start) (declare (ignore start)) (funcall on-place place))
                      has-value-p :unclosed unclosed))

(defun template-places (text)
  "The names of the places TEXT, a template's, holds ({{{NAME}}}, its
conditions {{{#NAME}}} and the like, a picture's {{{NAME:path:height=..}}}),
in lower case, sorted, each once."
  (let ((names '()))
    (cl-ppcre:do-scans (start end group-starts group-ends *template-place-re* text)
      (pushnew (string-downcase (subseq text (aref group-starts 1) (aref group-ends 1))) names :test #'string=))
    (sort names #'string<)))

(defparameter *latex-only-places*
  '("packages" "latex_header" "font_fallbacks" "fonts" "engine" "created" "latex_class" "latex_class_options"
    "secnumdepth" "tocdepth" "toc" "maketitle" "pdfauthor" "pdftitle"
    "pdfsubject" "pdfkeywords"
    "pdflang" "pdfcreator")
  "The places only a LaTeX template has use for, never asked of a Word one.")

(defvar *template-date-format* nil
  "The date format of the content control whose place is being filled (Word's,
d MMMM yyyy), or NIL: a date given for it is written so.")

(defun template-date-parts (text)
  "The date TEXT gives, 2026-09-30 or <2026-09-30 Wed> or [2026-09-30 Wed 10:00],
as year, month and day; NIL when it gives none."
  (let* ((end (length text))
         (start (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline))) text) end))
         (start (if (char-at-p text start end "<[") (1+ start) start)))
    (multiple-value-bind (y m d) (written-date-at text start end :iso)
      (and y (values y m d)))))

(defun word-date-pattern (format)
  "Word's date FORMAT (d, dd, ddd, dddd, M, MM, MMM, MMMM, yy, yyyy, other
characters as they are, 'quoted' text too) as a pattern of FORMAT-DAY's %
specifiers."
  (with-output-to-string (out)
    (let ((i 0) (n (length format)))
      (flet ((literal (text) (write-string (cl-ppcre:regex-replace-all "%" text "%%") out)))
        (loop while (< i n)
              do (let* ((c (char format i))
                        (run (or (position-if (lambda (x) (char/= x c)) format :start i) n))
                        (count (- run i)))
                   (cond ((char= c #\')
                          (let ((close (or (position #\' format :start (1+ i)) n)))
                            (literal (subseq format (1+ i) close))
                            (setf run (min n (1+ close)))))
                         ((char= c #\d) (write-string (case count (1 "%-d") (2 "%d") (3 "%a") (t "%A")) out))
                         ((char= c #\M) (write-string (case count (1 "%-m") (2 "%m") (3 "%b") (t "%B")) out))
                         ((char= c #\y) (write-string (if (<= count 2) "%y" "%Y") out))
                         (t (literal (subseq format i run))))
                   (setf i run)))))))

(defun template-format-date (format year month day)
  "The date YEAR MONTH DAY written as Word's date FORMAT says (WORD-DATE-PATTERN)."
  (format-day (word-date-pattern format) (day-number year month day)))

;;; The halves of a template

(defun template-half-directory (value directory templates part &key (suffix ""))
  "The directory of a half of the template VALUE names, what a note's
#+template: says, as a native name ending in /, or NIL when there is none: a
name's directory in TEMPLATES, where such halves are, never . or .., or for a
path (./report.tex, ~/Templates/report) the directory of that name with SUFFIX
after it beside it, without .tex, DIRECTORY the note's own, where
TEMPLATE-PATH-ALLOWED-P lets it be. PART, the name of a file such a half always
has."
  (let ((dir (if (latex-template-path-p value)
                 (concatenate 'string (nth-value 1 (template-pair-paths value directory)) suffix "/")
                 (concatenate 'string templates value "/"))))
    (and (not (member value '("." "..") :test #'string=))
         (eq :regular (tuatara.io:path-kind (concatenate 'string dir part)))
         (or (not (latex-template-path-p value)) (template-path-allowed-p dir directory))
         dir)))

(defun template-pair-notes (name text half directory)
  "What to say of the template NAME's two halves when they ask for different
places: its LaTeX half's places that its other half, HALF (Word), whose words
are TEXT, has not, and the other way, but those only LaTeX has use for
(*LATEX-ONLY-PLACES*)."
  (let ((latex (ignoring-errors-reported ("reading the template ~a" name) (latex-template-for name directory))))
    (when latex
      (let* ((tex (set-difference (template-places latex) *latex-only-places* :test #'string=))
             ;; its contents a LaTeX template writes with \\tableofcontents
             (other (remove "contents" (template-places text) :test #'string=))
             (only-tex (sort (set-difference tex other :test #'string=) #'string<))
             (only-other (sort (set-difference other tex :test #'string=) #'string<)))
        (remove nil
                (list (and only-tex
                           (format nil "The template ~a's ~a half has no place for ~{{{{~a}}}~^, ~}, which its ~
LaTeX half has" name half only-tex))
                      (and only-other
                           (format nil "The template ~a's LaTeX half has no place for ~{{{{~a}}}~^, ~}, which its ~
~a half has" name only-other half))))))))

(defun template-tables-left-p (name directory)
  "True when the LaTeX half of the template NAME, a note's #+template: in
DIRECTORY, sets its tables against the left margin: its other halves do too."
  (let ((latex (ignoring-errors-reported ("reading the template ~a" name) (latex-template-for name directory))))
    (and latex
         (cl-ppcre:scan #.(concatenate 'string "\\\\setlength\\s*\\{?\\s*\\\\LTleft\\s*"
                                       "\\}?\\s*\\{\\s*0(pt|cm|mm|em)?\\s*\\}")
                        latex)
         t)))

(defun template-merge-into (xml closing addition)
  "XML with ADDITION put before its CLOSING tag."
  (let ((at (search closing xml :from-end t)))
    (if at (concatenate 'string (subseq xml 0 at) addition (subseq xml at)) (concatenate 'string xml addition))))

(defvar *template-part-texts* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The texts of the parts of each template read so far, by its list of
parts: a table of each part's text by its name, made the first time one is
asked for (TEMPLATE-PART-TEXT), kept for as long as the list is.")

(defun template-part-text (parts name)
  "The part NAME of PARTS as text (UTF-8, an octet that is not UTF-8 kept as
its raw byte's character, so that it is written back as it was), or NIL;
turned into text once however often it is asked for (*TEMPLATE-PART-TEXTS*)."
  (let ((texts (or (gethash parts *template-part-texts*)
                   (setf (gethash parts *template-part-texts*) (make-hash-table :test 'equal)))))
    (multiple-value-bind (text found) (gethash name texts)
      (if found
          text
          (setf (gethash name texts)
                (let ((part (assoc name parts :test #'string=)))
                  (and part (tuatara.text:octets-string (coerce (cdr part) 'tuatara.text:octets)))))))))

(defparameter *template-design-file* "tuatara.txt"
  "The file of a Word or OpenDocument template's directory saying how the note's
text follows its design, as lines of NAME: VALUE. table style, in Word, the
style of the note's tables (a table style's id in the template's styles); text
style, in OpenDocument, the style of its paragraphs; bullets and numbers, what
its bulleted and numbered lists take, in Word an abstract numbering (an
abstractNumId in its numbering), in OpenDocument a list style's name; table
position, left, centre or right. Made with the template; never written into a
document.")

(defun template-design (parts &key digits)
  "What the template PARTS says of its design (*TEMPLATE-DESIGN-FILE*), a plist:
:TABLE-STYLE, :TEXT-STYLE, :TABLE-POSITION, :BULLETS, :NUMBERS. Bullets and
numbers with DIGITS only when they are digits, and no value that could end an
XML attribute, for they go into the document as they are."
  (let ((text (template-part-text parts *template-design-file*)) (design '()))
    (dolist (line (and text (uiop:split-string text :separator '(#\Newline))) design)
      (let ((colon (position #\: line)))
        (when colon
          (let* ((name (string-downcase (string-trim *blank-characters* (subseq line 0 colon))))
                 (value (string-trim *blank-characters* (subseq line (1+ colon))))
                 (key (cdr (assoc name '(("table style" . :table-style) ("text style" . :text-style)
                                         ("table position" . :table-position) ("bullets" . :bullets)
                                         ("numbers" . :numbers))
                                  :test #'string=))))
            (when (and key (plusp (length value)) (notany (lambda (c) (find c "<>&\"'")) value)
                       (or (not digits) (not (member key '(:bullets :numbers)))
                           (whole-number value :digits-only t :most-digits 9)))
              (setf (getf design key) value))))))))
