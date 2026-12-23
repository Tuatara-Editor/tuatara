;;;; lisp/org/template-import.lisp --- What a template imported from a Word or LaTeX document has; its note template.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A document given to you to fill in, a Word document (docx-import.lisp)
;;;; or a LaTeX one (latex-import.lisp), is made a template and a note
;;;; template the same way. Each import gathers the fields it finds here, a
;;;; key, a kind and what the document had in it, and TEMPLATE-NOTE-TEXT
;;;; writes the note template every new note to fill in begins from:
;;;;
;;;; - #+title:, #+template: NAME, and #+options: with redact:nil and
;;;;   protect:nil, a comment saying what {{{R(...)}}} and {{{P(...)}}} do;
;;;;
;;;; - for each field a comment naming it, with the document's example, and
;;;;   its keyword: empty where the document had placeholder text ([Enter
;;;;   name], XXXX), %date% for a date, %author% for an empty author, else
;;;;   what the document had; and
;;;;
;;;; - the document's text as Org, a heading with nothing under it given a
;;;;   comment saying what to write there.
;;;;
;;;; A place written in the document already, {{{case}}}, is a field too:
;;;; tagging the fields before the import names them as you want.
;;;;
;;;; Both imports also refuse to write over anything, make every file before
;;;; writing any, take away what they wrote when a write fails, and say what
;;;; they made the same way, with the functions here.

(in-package #:tuatara.defaults)

(define-record (template-import (:constructor make-template-import ()) (:copier nil))
  "What an import has found: FIELDS, each (KEY KIND EXAMPLE LABEL FORMAT
CHOICES) in the order met; KEYS, the keys given to what its labels say; NOTES,
what to say of it."
  (fields '()
          :documentation "The fields TEMPLATE-IMPORT found, each (KEY KIND EXAMPLE LABEL FORMAT CHOICES), in the order
met.")
  (last-field '() :documentation "The last cons of the fields of TEMPLATE-IMPORT, where the next is added.")
  (known (make-hash-table :test 'equal) :documentation "The keys of the fields of TEMPLATE-IMPORT, each to its field.")
  (keys (make-hash-table :test 'equal)
        :documentation "The key TEMPLATE-IMPORT gave each label, by the list of the label's words, and for
each key given the last number put after it.")
  (notes '() :documentation "What TEMPLATE-IMPORT says of its import."))

(defvar *template-import* nil
  "The TEMPLATE-IMPORT under way.")

(defparameter *template-import-reserved-keys*
  '("body" "contents" "created" "engine" "packages" "fonts" "toc" "latex_header" "font_fallbacks")
  "Names a field cannot have, the places Tuatara fills itself: such a field is named with _field after.")

(defparameter *template-import-keywords-kept*
  '("title" "subtitle" "author" "date" "description" "keywords" "key")
  "The keywords of an Org note that a field of an imported document may be
named after: their values are printed as they are, and change nothing else
the note does.")

(defparameter *template-import-acting-keywords*
  '("seq_todo" "typ_todo" "include" "name" "results" "call" "header" "bind" "end" "link" "tags" "priorities"
    "columns" "constants" "startup" "property" "macro" "drawers" "archive" "category" "filetags" "html_head"
    "html_head_extra" "html_link_home" "html_link_up" "html_mathjax" "infojs_opt" "latex_header_extra")
  "The keywords of an Org note, besides those of *ORG-KEYWORD-SETTINGS*, whose
lines change what the note does in Tuatara or in another Org program: the
other TODO lines, #+INCLUDE:, #+NAME:, #+RESULTS:, #+CALL:, the lines that set
links, tags, priorities, columns, constants and properties, and those another
program writes into a page made from the note.")

(defun template-import-reserved-key-p (key)
  "True when KEY, a field's name in lower case, may not be a field's: a place
Tuatara fills itself (*TEMPLATE-IMPORT-RESERVED-KEYS*), or a keyword whose
line changes what a note does (every keyword of *ORG-KEYWORD-SETTINGS* but
*TEMPLATE-IMPORT-KEYWORDS-KEPT*, those of *TEMPLATE-IMPORT-ACTING-KEYWORDS*,
and the lines that begin and end a block or set what follows them,
#+BEGIN_..., #+END_..., #+ATTR_...)."
  (or (member key *template-import-reserved-keys* :test #'string=)
      (member key *template-import-acting-keywords* :test #'string=)
      (cl-ppcre:scan "^(?:begin|end|attr)_" key)
      (and (not (member key *template-import-keywords-kept* :test #'string=))
           (find-if (lambda (setting)
                      (let ((written (first setting)))
                        (and (uiop:string-prefix-p "#+" written)
                             (string-equal key written :start2 2 :end2 (or (position #\: written) (length written))))))
                    *org-keyword-settings*))))

(defun template-label-words (text)
  "The words of TEXT, a field's tag, title, label or placeholder, in lower case,
those that ask (enter, insert, type, your) left out at its beginning."
  (loop for rest on (cl-ppcre:all-matches-as-strings "[^\\W_]+" (string-downcase text))
        while (and (rest rest)
                   (member (first rest)
                           '("enter" "insert" "type" "add" "select" "choose" "your" "the" "click" "or" "tap" "here" "to")
                           :test #'string=))
        finally (return rest)))

(defun template-plain-letters (word)
  "WORD, in lower case, with the letters a to z and digits alone: an accent is
taken off its letter (å is a, é is e), a letter of two is written as both (æ is
ae), and one of another alphabet is left out."
  (with-output-to-string (out)
    (loop for char across (sb-unicode:normalize-string word :nfd)
          for plain = (cdr (assoc char '((#\æ . "ae") (#\œ . "oe") (#\ß . "ss") (#\ø . "o") (#\đ . "d") (#\ð . "d")
                                         (#\þ . "th") (#\ł . "l") (#\ı . "i"))))
          do (cond (plain (write-string plain out))
                   ((and (< (char-code char) 128) (alphanumericp char)) (write-char char out))))))

(defun template-field-key (text)
  "TEXT, a field's tag, title, label or placeholder, as the name of a place
and a keyword in lower case, its first four words joined by _, the words that
ask (enter, insert, type, your) left out: \"[Enter surveyor name]\" is
surveyor_name. While an import is under way (*TEMPLATE-IMPORT*) labels of
other words never share a key: the second to come to one has _2 after it, the
next _3."
  (let* ((words (template-label-words text))
         (letters (remove "" (mapcar #'template-plain-letters words) :test #'string=))
         (key (format nil "~{~a~^_~}" (subseq letters 0 (min 4 (length letters)))))
         (key (cond ((zerop (length key)) "field")
                    ((digit-char-p (char key 0)) (concatenate 'string "field_" key))
                    ((template-import-reserved-key-p key) (concatenate 'string key "_field"))
                    (t key))))
    (if (null *template-import*)
        key
        (let ((keys (template-import-keys *template-import*)))
          (or (gethash words keys)
              (let ((given (if (gethash key keys)
                               (loop for n from (1+ (gethash key keys))
                                     for numbered = (format nil "~a_~d" key n)
                                     unless (gethash numbered keys)
                                       do (setf (gethash key keys) n)
                                          (return numbered))
                               key)))
                (setf (gethash given keys) 1
                      (gethash words keys) given)))))))

(defun template-field (key kind &key example label format choices)
  "Note the field KEY of KIND (:TEXT, :DATE, :LIST, :CHECKBOX) with what the
document had in it, EXAMPLE; LABEL, how the document named it; FORMAT, a
date's; CHOICES, a list's. A key met before keeps its first description."
  (let ((import *template-import*) (added (list (list key kind example label format choices))))
    (unless (gethash key (template-import-known import))
      (setf (gethash key (template-import-known import)) (first added))
      (if (template-import-last-field import)
          (setf (cdr (template-import-last-field import)) added)
          (setf (template-import-fields import) added))
      (setf (template-import-last-field import) added))))

(defun template-import-note (words)
  "Note WORDS, a sentence, to say of the import when it is done; said once."
  (pushnew words (template-import-notes *template-import*) :test #'string=))

(defun template-import-check-free (places)
  "Signal an error unless each of PLACES, the files and directories an import
makes, is free: an import writes over nothing that exists."
  (dolist (place places)
    (when (tuatara.io:path-stamp place)
      (refuse "~a exists already: nothing made" (abbreviated-path place)))))

(defun template-import-refuse-case-twins (path)
  "Refuse the document at PATH, being imported, when two of its parts have
names that differ only in case: an office program may take them for one part,
and which of them it reads is not known."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (entry (office-reading-entries *office-reading*))
      (let* ((name (getf entry :name))
             (other (gethash (string-downcase name) seen)))
        (when other
          (refuse "~a holds two parts named ~s and ~s, one part to Word or LibreOffice: nothing made"
                  (tuatara.io:native-file-name path) other name))
        (setf (gethash (string-downcase name) seen) name)))))

(defun template-import-check-parts (path)
  "Take the entries of directories out of the parts of the document at PATH
being imported, and refuse it when a part is named to land outside the document
\(../../init.lisp), or two have one name but for case
\(TEMPLATE-IMPORT-REFUSE-CASE-TWINS)."
  ;; a directory's own entry, which zip -r makes, holds nothing to write
  (setf (office-reading-entries *office-reading*)
        (remove-if (lambda (e)
                     (let ((name (getf e :name)))
                       (and (uiop:string-suffix-p name "/") (safe-part-name-p (string-right-trim "/" name)))))
                   (office-reading-entries *office-reading*)))
  (let ((unsafe (find-if-not #'safe-part-name-p (office-reading-entries *office-reading*)
                             :key (lambda (e) (getf e :name)))))
    (when unsafe
      (refuse "~a holds a part named ~s, outside the document: nothing made"
              (tuatara.io:native-file-name path) (getf unsafe :name))))
  (template-import-refuse-case-twins path))

(defun template-import-media (note name)
  "The directory the pictures of the note template NOTE of the template NAME are
saved in: NAME-media beside NOTE."
  (concatenate 'string (tuatara.io:native (tuatara.io:parent-path note)) name "-media"))

(defun template-import-write (path contents)
  "Write CONTENTS, a string (as UTF-8) or octets, as the file PATH (REPLACE-FILE), its directories made first."
  (tuatara.io:ensure-directories path)
  (tuatara.io:replace-file path contents))

(defun template-import-commit (places files)
  "Write FILES, each (PATH . CONTENTS) as TEMPLATE-IMPORT-WRITE takes them, all
made before; when one cannot be written, take away again each of PLACES, the
files and directories the import makes (TEMPLATE-IMPORT-CHECK-FREE found them
free), so that a failed import leaves nothing behind and can be tried again."
  (handler-bind ((error (lambda (condition)
                          (declare (ignore condition))
                          (dolist (place places)
                            (when (tuatara.io:path-stamp place :follow nil :failure nil)
                              (ignoring-errors-reported ("taking away ~a" (abbreviated-path place))
                                                        (tuatara.io:delete-tree place)))))))
    (loop for (path . contents) in files
          do (template-import-write path contents))))

(defun template-import-result (note)
  "What an import returns once it has written the note template NOTE: NOTE,
and as a second value what to say of it, a list of sentences: its fields
first, then what was noted (TEMPLATE-IMPORT-NOTE)."
  (let ((fields (template-import-fields *template-import*)))
    (values note
            (cons (format nil "~d field~:p (~{~a~^, ~})" (length fields) (mapcar #'first fields))
                  (reverse (template-import-notes *template-import*))))))

(defparameter *template-placeholder*
  "\\[([^\\[\\]{}]{2,60})\\]|«([^«»{}]{2,60})»|<([^<>{}]{2,40})>"
  "Placeholder text in a template's text: [Enter name], «Name», <Version>.")

(defparameter *template-placeholder-scanner* (cl-ppcre:create-scanner *template-placeholder*)
  "Finds placeholder text (*TEMPLATE-PLACEHOLDER*) in a template's text.")

(defparameter *template-placeholder-whole-scanner*
  (cl-ppcre:create-scanner (format nil "^(?:~a)$" *template-placeholder*))
  "Matches text that is placeholder text (*TEMPLATE-PLACEHOLDER*) and nothing else.")

(defun template-placeholder-p (text)
  "True when TEXT, what a document has in a field, only shows where a value
goes: [Enter name], «Name», <Version>, XXXX or 20XX in it, X X, ..., ___."
  (let ((text (string-trim '(#\Space #\Tab) (or text ""))))
    (or (zerop (length text))
        (cl-ppcre:scan *template-placeholder-whole-scanner* text)
        (cl-ppcre:scan "(?:^|[^A-Za-z])(?:X{2,}|x{3,})(?:[^A-Za-z]|$)" text)
        (cl-ppcre:scan "^[Xx](?:[\\s./:-]+[Xx])*$" text)
        (cl-ppcre:scan "^(?:\\.{3,}|…+|_{3,})$" text))))

(defun template-date-label-p (label)
  "True when LABEL, how a document names a field, names a date."
  (cl-ppcre:scan "(?i)\\bdated?\\b" label))

(defun template-places-in (text)
  "Note a field for each place TEXT has written already, {{{case}}} or a
date's {{{issue_date:date=d MMMM yyyy}}}, but those Tuatara fills itself
\(body, title, contents, the LaTeX places, a keyword that changes what a note
does: TEMPLATE-IMPORT-RESERVED-KEY-P) and a condition's marks."
  (cl-ppcre:do-matches (start end *template-place-re* text)
    (let ((place (template-place (subseq text start end))))
      (when (and place (null (getf place :condition))
                 (not (member (getf place :name) (list* "body" "title" "contents" *latex-only-places*)
                              :test #'string=))
                 (not (template-import-reserved-key-p (getf place :name))))
        (let ((name (getf place :name)))
          (template-field name
                          (if (or (getf place :date) (template-date-label-p (substitute #\Space #\_ name))) :date :text)
                          :format (getf place :date) :label (template-field-words name nil)))))))

(defun template-paragraph-places (text &key front style beside)
  "The fields the words TEXT of a paragraph of a document imported show, each
noted (TEMPLATE-FIELD), as a list of (START END KEY): the words from START
below END stand for the place KEY; and as a second value how they were found,
:WHOLE for all its words, :PLACEHOLDERS, or :LABEL for the value after a label.
With FRONT, a paragraph before the document's text: all of one whose STYLE is
Title or Subtitle, and the value of one written Label: value. A place written
in it already is noted as TEMPLATE-PLACES-IN does, and nothing replaced; with
BESIDE, placeholder text beside it is still a field."
  (flet ((whole (key label)
           (template-field key :text :example (string-trim " " text) :label label)
           (values (list (list 0 (length text) key)) :whole)))
    (cond ((zerop (length (string-trim " " text))) nil)
          ((and (search "{{{" text)
                (progn (template-places-in text)
                       (not (and beside (cl-ppcre:scan *template-placeholder-scanner* text)))))
           nil)
          ((and front (equal style "Title") (not (search "{{{" text))) (whole "title" "Title"))
          ((and front (equal style "Subtitle") (not (search "{{{" text))) (whole "subtitle" "Subtitle"))
          ((cl-ppcre:scan *template-placeholder-scanner* text)
           (let ((found '()))
             (cl-ppcre:do-scans (start end starts ends *template-placeholder-scanner* text)
               (let* ((group (position-if #'identity starts))
                      (key (template-field-key (subseq text (aref starts group) (aref ends group)))))
                 (template-field key :text :label (subseq text start end))
                 (push (list start end key) found)))
             (values (nreverse found) :placeholders)))
          ((and front (cl-ppcre:scan "^\\s*[A-Za-z][A-Za-z /'-]{0,30}:\\s+\\S.{0,80}$" text))
           (let* ((colon (position #\: text))
                  (label (string-trim " " (subseq text 0 colon)))
                  (key (template-field-key label)))
             (template-field key :text :example (string-trim " " (subseq text (1+ colon))) :label label)
             (values (list (list (1+ colon) (length text) key)) :label))))))

(defun template-label-p (words)
  "True when WORDS, what a table's cell holds, may name the field in the cell
after it: a few words that begin with a letter."
  (let ((label (string-trim " :" words)))
    (and (<= 1 (length label) 40) (alpha-char-p (char label 0)))))

(defun template-row-places (rows)
  "The cells of a document's table that are fields, each noted (TEMPLATE-FIELD),
as a list of (ROW CELL KEY), counted from 0: ROWS is each row's cells' words.
In a table of labels and values, at least half of its rows a label and
something after it, the cell after each row's label, and along the row the one
after each further label ending in a colon; none that holds a place already."
  (when (and (rest rows)
             (>= (* 2 (count-if (lambda (row) (and (rest row) (template-label-p (first row)))) rows)) (length rows)))
    (loop for row in rows
          for r from 0
          nconc (loop for (written value . more) on row by #'cddr
                      for c from 1 by 2
                      for first = t then nil
                      while value
                      when (and (template-label-p written) (not (search "{{{" value))
                                (or first (uiop:string-suffix-p (string-trim " " written) ":")))
                        collect (let* ((label (string-trim " :" written)) (value (string-trim " " value))
                                       (key (template-field-key label)))
                                  (template-field key (if (template-date-label-p label) :date :text)
                                                  :example (and (plusp (length value))
                                                                (not (cl-ppcre:scan *template-placeholder-whole-scanner*
                                                                                    value))
                                                                value)
                                                  :label label)
                                  (list r c key))))))

(defun template-field-words (key label)
  "How a note template's comment names the field KEY the document called
LABEL: LABEL without the brackets of a placeholder, else KEY in words, its
first letter a capital."
  (let ((label (and label (string-trim " :" (cl-ppcre:regex-replace "^[\\[«<](.*)[\\]»>]$" label "\\1")))))
    (let ((words (if (and label (plusp (length label))) label (substitute #\Space #\_ key))))
      (concatenate 'string (string-upcase (subseq words 0 1)) (subseq words 1)))))

(defun template-note-fields (fields stream)
  "Write FIELDS (each as TEMPLATE-FIELD keeps them) to STREAM as a note
template has them: a comment naming each and what it takes, then its keyword."
  (dolist (field fields)
    (destructuring-bind (key kind example label format choices) field
      (let* ((words (org-safe-line (template-field-words key label)))
             (empty (template-placeholder-p example))
             (example (and example (plusp (length (string-trim " " example))) (org-safe-line example))))
        (unless (string= key "title")
          (ecase kind
            (:date (format stream "# ~a, a date, as 2026-10-05~@[; the document writes it ~a~]~%#+~a: %date%~%"
                           words (and format (org-safe-line format)) key))
            (:list (format stream "# ~a, one of ~{~a~^, ~}~%#+~a: ~@[~a~]~%"
                           words (mapcar #'org-safe-line choices) key (and (not empty) example)))
            (:checkbox (format stream "# ~a, yes or no~%#+~a: ~@[~a~]~%" words key (and (not empty) example)))
            (:text (cond
                     ((and empty (string= key "author"))
                      (format stream "# ~a~%#+author: %author%~%" words))
                     (empty
                      (format stream "# ~a~@[, as ~a~]~%#+~a:~%" words
                              (and example (not (string-equal example words))
                                   (not (cl-ppcre:scan *template-placeholder-whole-scanner* example))
                                   example)
                              key))
                     (t (format stream "# ~a~%#+~a: ~a~%" words key example))))))))))

(defun template-heading-guidance (text)
  "TEXT, an Org note's text, each heading with nothing under it before the
next heading of its level or above given a comment line saying what to write
there: # Write the executive summary."
  (let* ((lines (coerce (cl-ppcre:split "\\n" text :limit most-positive-fixnum) 'vector))
         (count (length lines))
         (out (make-string-output-stream)))
    (flet ((level (line)
             (let ((m (nth-value 1 (cl-ppcre:scan-to-strings "^(\\*+) " line)))) (and m (length (aref m 0))))))
      (loop with i = 0
            while (< i count)
            do (let* ((line (aref lines i))
                      (level (level line)))
                 (write-line line out)
                 (when level
                   ;; what follows, past blank lines and drawers: a heading as deep or less, or the end
                   (let ((j (1+ i)) (in-drawer nil))
                     (loop while (< j count)
                           do (let ((next (string-trim " " (aref lines j))))
                                (cond (in-drawer (when (string-equal next ":END:") (setf in-drawer nil)))
                                      ((cl-ppcre:scan "^:[A-Za-z_-]+:$" next) (setf in-drawer t))
                                      ((zerop (length next)))
                                      (t (return))))
                           (incf j))
                     (let ((next-level (and (< j count) (level (aref lines j)))))
                       (when (or (>= j count) (and next-level (<= next-level level)))
                         ;; the drawers under the heading first, then the comment, then the blank lines
                         (loop for k from (1+ i) below j
                               unless (zerop (length (string-trim " " (aref lines k))))
                               do (write-line (aref lines k) out))
                         (let* ((title (string-trim " " (cl-ppcre:regex-replace "^\\*+ +" line "")))
                                (title (cl-ppcre:regex-replace "\\s+:[\\w@:]+:$" title ""))
                                (title (if (and (> (length title) 1) (lower-case-p (char title 1)))
                                           (concatenate 'string (string-downcase (subseq title 0 1)) (subseq title 1))
                                           title)))
                           (format out "# Write the ~a.~%" (org-safe-line title)))
                         (when (< (1+ i) j) (terpri out))
                         (setf i (1- j)))))))
            (incf i)))
    (string-right-trim '(#\Newline) (get-output-stream-string out))))

(defun template-note-text (name title fields body &key contents numbered drawers)
  "The note template of the template NAME: TITLE, the keywords of FIELDS
\(TEMPLATE-NOTE-FIELDS), then BODY, the document's text as Org, its empty
headings given what to write (TEMPLATE-HEADING-GUIDANCE). CONTENTS, true
for a table of contents; NUMBERED, for numbered headings; DRAWERS, for
export drawers in BODY to leave out of the document."
  (with-output-to-string (s)
    (if (template-placeholder-p title)
        (format s "# The title~@[, as ~a~]~%#+title:~%" (and title (plusp (length title)) (org-safe-line title)))
        (format s "#+title: ~a~%" (org-safe-line title)))
    (format s "#+template: ~a~%#+options: toc:~:[nil~;t~] num:~:[nil~;t~] redact:nil protect:nil~:[~; d:(not ~
\"EXPORT\" \"LOGBOOK\")~]~%"
            name contents numbered drawers)
    (format s "# redact:t covers what {{{R(...)}}} wraps, protect:t what {{{P(...)}}} wraps (~a wraps the text ~
selected).~%"
            (substitute-command-keys "\\<org-mode>\\[org-macro-wrap]"))
    (when fields
      (format s "~%")
      (template-note-fields fields s))
    (let ((body (string-trim '(#\Newline #\Space) body)))
      (when (plusp (length body))
        (format s "~%~a~%" (template-heading-guidance body))))))
