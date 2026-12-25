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
  (notes '() :documentation "What TEMPLATE-IMPORT says of its import.")
  (details '() :documentation "What TEMPLATE-IMPORT says in *Messages* alone, lines, the last first.")
  (names (make-hash-table :test 'equal)
         :documentation "The names TEMPLATE-IMPORT gave what a person had named, each by its kind and that name; and
by each kind how many.")
  (kept-names (make-hash-table)
              :documentation "What stays in the template of TEMPLATE-IMPORT though it may name somebody: by kind a table
of names.")
  (taken '()
         :documentation "What TEMPLATE-IMPORT took out of the document, an alist of a kind and the names of that
kind."))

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
                           '("enter" "insert" "type" "add" "select" "choose" "your" "the" "click" "or" "tap" "here"
                             "to")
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
    ;; a new note has its own author
    (when (string= key "author") (setf (third (first added)) nil))
    (dolist (choice choices) (template-import-kept :choices choice))
    (unless (gethash key (template-import-known import))
      (when (and (third (first added)) (find-if #'alphanumericp example)) (template-import-kept :examples example))
      (setf (gethash key (template-import-known import)) (first added))
      (if (template-import-last-field import)
          (setf (cdr (template-import-last-field import)) added)
          (setf (template-import-fields import) added))
      (setf (template-import-last-field import) added))))

(defun template-import-note (words)
  "Note WORDS, a sentence, to say of the import when it is done; said once."
  (pushnew words (template-import-notes *template-import*) :test #'string=))

(defun template-import-detail (words)
  "Note WORDS, a line, to say in *Messages* alone when the import is done."
  (push words (template-import-details *template-import*)))

(defparameter *template-changes-left-out* "its tracked changes left out, as if accepted"
  "What an import says of a document with tracked changes.")

(defun template-import-note-changes (changes)
  "Note the tracked CHANGES of the document being imported, as
OFFICE-CHANGES-SECTION takes them: how many by whom, and each in *Messages*."
  (when changes
    (template-import-note (format nil "~a: ~{~a~^, ~} (each in *Messages*)" *template-changes-left-out*
                                  (office-changes-by changes)))
    (loop for change in changes
          repeat *office-most-listed*
          do (template-import-detail (format nil "Accepted: ~a" (office-change-words change))))
    (when (> (length changes) *office-most-listed*)
      (template-import-detail (format nil "Accepted: ~:d more (*office-most-listed*)"
                                      (- (length changes) *office-most-listed*))))))

(defparameter *template-import-taken*
  '((:fields . "its fields ~{~a~^, ~} taken out, with what they showed")
    (:facts . "what it said of itself in ~{~a~^, ~} taken out: each is a field to fill in")
    (:words . "taken out, as it may say who wrote the document, where or when: ~{~a~^, ~}"))
  "What an import says of each kind of thing it took out of a document, a format of their names.")

(defun template-import-took (kind name)
  "Note that something called NAME, of KIND (*TEMPLATE-IMPORT-TAKEN*), was taken
out of the document being imported, as it says who wrote it, where or when, or is
not known to say nothing of that; what an import takes out is said once it is
done."
  (pushnew name (alexandria:assoc-value (template-import-taken *template-import*) kind) :test #'string=))

(defun template-import-own-name (kind name format)
  "The name a template has in place of NAME, which a person gave something of KIND
\(:BOOKMARK) in the document it is made from: FORMAT of a number, the same each
time it is asked for."
  (let ((names (template-import-names *template-import*)))
    (alexandria:ensure-gethash (cons kind name) names
                               (format nil format (incf (gethash (list kind) names 0))))))

(defparameter *template-import-kept-kinds*
  '((:links "link" "links") (:mail "mail address" "mail addresses") (:styles "style name" "style names")
    (:fonts "font name" "font names") (:descriptions "description of a picture" "descriptions of pictures")
    (:words "text beside numbers or in a watermark" "texts beside numbers or in a watermark")
    (:choices "choice of a list" "choices of lists") (:examples "text a field had" "texts fields had")
    (:pictures "picture with data of its own" "pictures with data of their own")
    (:unread-pictures "picture whose own data could not be read" "pictures whose own data could not be read"))
  "The kinds of thing that stay in a template though they may name somebody,
each with what one of them is called and what more are.")

(defun kept-name-words (kind name)
  "The line of *Messages* telling that NAME, of KIND (*TEMPLATE-IMPORT-KEPT-KINDS*),
stays in what is made though it may name somebody."
  (format nil "Kept, ~a: ~a" (second (assoc kind *template-import-kept-kinds*)) (org-safe-line name)))

(defun template-import-kept (kind name)
  "Note that NAME, of KIND (*TEMPLATE-IMPORT-KEPT-KINDS*), stays in the template
being made though it may name somebody. Those that differ in case, blanks and
signs alone are one: My Style and MyStyle."
  (let* ((kept (template-import-kept-names *template-import*))
         (table (or (gethash kind kept) (setf (gethash kind kept) (make-hash-table :test 'equal))))
         (key (string-downcase (if (member kind '(:styles :fonts)) (remove-if-not #'alphanumericp name) name)))
         (before (gethash key table)))
    ;; as a person wrote it, where a program takes the blanks out
    (when (or (null before) (> (length name) (length before))) (setf (gethash key table) name))))

(defun template-import-kept-pictures (parts media)
  "Note each picture that stays in the template being made and carries data that can
tell of a person, a place or a time (PICTURE-TELLING-DATA): by its name in the
template, with the kinds of data and none of the data itself (PICTURE-KEPT). PARTS are the parts of
the template and MEDIA the pictures beside its note, each (NAME . CONTENTS); one of
MEDIA that is also among PARTS is named once. The pictures are left as they are.
They share the allowance of one report (WITH-REPORT-ROOM). Complexity: O(the octets of
the pictures), looked through in the import's job."
  (let ((told '()))
    (with-report-room
      (loop for (name . octets) in (append parts media)
            for kind = (and (not (stringp octets))
                            (nth-value 1 (tuatara.io:octets-kind (subseq octets 0 (min 65536 (length octets))))))
            when (and (member kind *office-picture-kinds*) (not (member octets told :test #'equalp)))
              do (office-check-stop)
                 (multiple-value-bind (kept words) (picture-kept name octets kind)
                   (when kept
                     (push octets told)
                     (template-import-kept kept words)))))))

(defun template-import-media-files (parts &optional (kept-p (constantly t)))
  "The pictures the note template being made shows, for its media directory, each
\(PATH . OCTETS): those of the document's parts that KEPT-P, a function of a part's
name, is true of. What they and PARTS, the parts of the template, say of themselves
is noted (TEMPLATE-IMPORT-KEPT-PICTURES)."
  (let ((files (loop for (part . file) in (import-pictures-saved *office-read-pictures*)
                     for octets = (and (funcall kept-p part) (office-reading-octets-of part))
                     when octets collect (cons (tuatara.io:native (tuatara.io:expand-path file)) octets))))
    (template-import-kept-pictures parts (loop for (path . octets) in files
                                               collect (cons (file-namestring path) octets)))
    files))

(defun template-import-kept-link (address)
  "Note that a link to ADDRESS stays in the template being made (TEMPLATE-IMPORT-KEPT)."
  (cond ((uiop:string-prefix-p "#" address))
        ((cl-ppcre:scan "(?i)\\Amailto:" address) (template-import-kept :mail (subseq address 7)))
        (t (template-import-kept :links address))))

(defun template-import-say-kept ()
  "Note what stays in the template being made though it may name somebody: a count
of each kind in one sentence, and each in *Messages*."
  (let ((counts '()) (kept (template-import-kept-names *template-import*)))
    (loop for (kind one more) in *template-import-kept-kinds*
          for names = (let ((table (gethash kind kept)))
                        (and table (sort (alexandria:hash-table-values table) #'string<)))
          when names
            do (push (format nil "~d ~:[~a~;~*~a~]" (length names) (null (rest names)) more one) counts)
               (dolist (name (office-listed names))
                 (template-import-detail (kept-name-words kind name))))
    (when counts
      (template-import-note (format nil "it keeps, and they may name somebody: ~{~a~^, ~} (each in *Messages*)"
                                    (nreverse counts))))))

(defparameter *office-long-number*
  (cl-ppcre:create-scanner "(?:\\d[-./ ]?){4}")
  "Matches a number long enough to be a person's, a telephone's or a case's: four digits or more.")

(defun template-design-name (name &optional kind)
  "NAME, what a style, a font or a mark of a document's design is called. With
KIND, :STYLES or :FONTS, one that is none of Word's or LibreOffice's own is noted
\(TEMPLATE-IMPORT-KEPT). Where it says where a file is or is a mail address, with
KIND another name, the same each time, as the format requires one; else NIL."
  (cond ((cl-ppcre:scan "[\\\\@]|/.*/|\\A\\w:/" name)
         (and kind (template-import-own-name kind name (if (eq kind :fonts) "Own font ~d" "Own_style_~d"))))
        (t (when kind
             (let ((words (string-trim " '\"" (cl-ppcre:regex-replace-all
                                               "_([0-9a-f]{2,4})_" name
                                               (lambda (match code)
                                                 (declare (ignore match))
                                                 (string (code-char (parse-integer code :radix 16))))
                                               :simple-calls t))))
               (unless (or (string= words "") (and (eq kind :styles) (office-own-style-p words)))
                 (template-import-kept kind words))))
           name)))

(defun template-shown-words (words)
  "WORDS that a document shows beside its numbers or behind its text, noted when
there is a word among them that is none of a program's own (OFFICE-OWN-STYLE-P)
or a long number (*OFFICE-LONG-NUMBER*);
NIL when they say where a file is."
  (when (template-design-name words)
    (when (and (or (cl-ppcre:scan "[^\\W\\d_]{3}" words) (cl-ppcre:scan *office-long-number* words))
               (not (office-own-style-p words)))
      (template-import-kept :words words))
    words))

(defun template-field-name (&rest names)
  "The first of NAMES, what a document calls a field, that says nothing of a file
or a mail address (TEMPLATE-DESIGN-NAME); one with a number when all do; NIL
when it has none."
  (let ((names (remove-if (lambda (name) (or (null name) (string= name ""))) names)))
    (and names
         (or (some #'template-design-name names)
             (template-import-own-name :field (first names) "Field ~d")))))

(defun template-described (words)
  "WORDS, what a picture or a table is said to show, or nothing when they are the
name of a file or say where one is: a program wrote those."
  (if (or (string/= words (template-file-name-alone words))
          (cl-ppcre:scan "\\A\\S.{0,250}\\.[A-Za-z][A-Za-z0-9]{1,4}\\s*\\z" words))
      ""
      (progn (when (find-if #'alphanumericp words) (template-import-kept :descriptions words))
             words)))

(defun template-import-link-p (address)
  "True when ADDRESS, what words of a document are linked to, is a page, mail or
a place in the document itself, never a script or a file."
  (and (cl-ppcre:scan "(?i)\\A(?:https?://|mailto:|#)" address) t))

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
      (let* ((name (or (getf entry :named) (getf entry :name)))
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
files and directories the import makes, so that a failed import leaves nothing
behind and can be tried again. PLACES are looked at once more first
\(TEMPLATE-IMPORT-CHECK-FREE): one made since the import began is left as it is,
and nothing is written."
  (template-import-check-free places)
  (handler-bind ((error (lambda (condition)
                          (declare (ignore condition))
                          (dolist (place places)
                            (when (tuatara.io:path-stamp place :follow nil :failure nil)
                              (ignoring-errors-reported ("taking away ~a" (abbreviated-path place))
                                                        (tuatara.io:delete-tree place)))))))
    (loop for (path . contents) in files
          do (template-import-write path contents))))

(defun template-import-title (part)
  "The title of the document being imported: its title field's, else the one its
PART of facts about itself (docProps/core.xml, meta.xml) gives, or NIL."
  (or (third (gethash "title" (template-import-known *template-import*)))
      (let* ((facts (office-reading-part part))
             (title (and facts (first (xml-find-all facts "dc:title"))))
             (words (and title (xml-all-text title))))
        (and (plusp (length words)) words))))

(defun template-import-result (note)
  "What an import returns once it has written the note template NOTE: NOTE,
as a second value what to say of it, a list of sentences: its fields first,
then what was noted (TEMPLATE-IMPORT-NOTE); and as a third the lines to say in
*Messages* alone (TEMPLATE-IMPORT-DETAIL)."
  (template-import-say-kept)
  (let ((fields (template-import-fields *template-import*))
        (notes (reverse (template-import-notes *template-import*))))
    (values note
            (cons (format nil "~d field~:p (~{~a~^, ~})" (length fields) (mapcar #'first fields))
                  (append (if (find-if (lambda (words)
                                         (uiop:string-prefix-p (format nil "~a:" *template-changes-left-out*) words))
                                       notes)
                              ;; said with who made them
                              (remove *template-changes-left-out* notes :test #'string=)
                              notes)
                          (loop for (kind . words) in *template-import-taken*
                                for names = (alexandria:assoc-value (template-import-taken *template-import*) kind)
                                when names
                                  collect (format nil words (mapcar #'org-safe-line (office-listed names))))))
            (reverse (template-import-details *template-import*)))))

;;; What a template keeps of a document's XML

(defvar *template-import-part* nil
  "The name of the part of the document being imported that is being read, or NIL.")

(defun template-import-refuse-broken ()
  "Refuse the document being imported, whose XML has an element with no end or an end too many."
  (refuse "The document's XML~@[ in ~a~] is not whole: nothing made" *template-import-part*))

(define-record (office-element (:constructor make-office-element (what name start inside facts)) (:copier nil))
  "An element OFFICE-CHANGE-ELEMENTS is within."
  (what nil :documentation "What was decided of ELEMENT.")
  (name "" :documentation "The name of ELEMENT.")
  (start 0 :documentation "Where ELEMENT begins in what is written.")
  (inside 0 :documentation "Where the inside of ELEMENT begins in what is written.")
  (facts nil :documentation "What was found in ELEMENT, the cons (NAMES . MARKS): the names of the elements kept
right in it, the last first, and the marks met within; one that is unwrapped shares those of the element around it."))

(defun office-tag-filled (tag name inside)
  "TAG, the tag of an empty element NAME, <a/>, as the element with INSIDE in it."
  (format nil "~a>~a</~a>" (string-right-trim "/ " (subseq tag 0 (1- (length tag)))) inside name))

(defun office-change-elements (xml decide &key (words-p (constantly t)))
  "XML with its elements changed as DECIDE says, called with the name and tag of
each in order. NIL keeps it, a string keeps it with that as its tag, :DROP takes
it away with all in it, and :UNWRAP keeps what is in it alone. (:MARK KEY) drops
it and leaves the mark KEY to the elements around it. A function is called with
the XML in it, changed already, and returns what stands in the element's place:
for one that holds little, as its text is copied. (:ASK TAG FUNCTION) keeps it
with TAG as FUNCTION says at its end, called with the names of the elements kept
right in it, the last first, and the marks left within it; it returns NIL to take
the element away, T to keep it, a string to keep it with that at its end, and as
a second value the marks to leave to the elements around it. Words stay only in
an element whose name WORDS-P, a function, is true of. Comments and
declarations are left out, but for the one XML begins with and CDATA sections.
Complexity: O(XML), however deep its elements stand."
  (let ((open '()) (dropped 0) (count 0) (top (list '())) (beside nil)
        (out (make-office-output (make-string (length xml)))))
    (declare (type fixnum dropped count))
    (labels ((put (string &optional (start 0) (end (length string))) (office-put out string start end))
             (around () (if open (office-element-facts (first open)) top))
             (kept (name &aux (facts (around)))
               (unless (equal name (first (car facts))) (push name (car facts))))
             (mark (keys) (dolist (key keys) (pushnew key (cdr (around)))))
             (ask (function element &aux (facts (office-element-facts element)) (name (office-element-name element)))
               (multiple-value-bind (answer marks) (funcall function (car facts) (cdr facts))
                 (cond (answer (put (format nil "~@[~a~]</~a>" (and (stringp answer) answer) name)) (kept name))
                       (t (setf (office-output-fill out) (office-element-start element))))
                 (mark marks))))
      (office-map-tokens
       xml
       (lambda (start end kind)
         (when (zerop (mod (incf count) 4096)) (tuatara.runtime:job-check-stop))
         (ecase kind
           (:other (when (or (and (zerop start) (uiop:string-prefix-p "<?xml " xml))
                             (and (zerop dropped) (not beside) (string-at-p "<![CDATA[" xml start)))
                     (put xml start end)))
           (:text (when (and (zerop dropped)
                             (or (not beside) (not (find-if-not #'blank-char-p xml :start start :end end))))
                    (put xml start end)))
           ((:open :empty)
            (let* ((empty (eq kind :empty)) (name (office-tag-name xml start))
                   (what (if (plusp dropped) :drop (funcall decide name (subseq xml start end)))))
              (when (and (consp what) (eq (first what) :mark))
                (setf what (progn (mark (rest what)) :drop)))
              (unless empty (setf beside (not (funcall words-p name))))
              (cond (empty (cond ((null what) (put xml start end) (kept name))
                                 ((stringp what) (put what) (kept name))
                                 ((functionp what) (put (funcall what "")))
                                 ((consp what)
                                  (destructuring-bind (tag function) (rest what)
                                    (multiple-value-bind (answer marks) (funcall function '() '())
                                      (when answer
                                        (put (if (stringp answer) (office-tag-filled tag name answer) tag))
                                        (kept name))
                                      (mark marks))))))
                    (t (let ((begins (office-output-fill out)))
                         (cond ((null what) (put xml start end))
                               ((stringp what) (put what))
                               ((eq what :drop) (incf dropped))
                               ((consp what) (put (second what))))
                         (push (make-office-element what name begins (office-output-fill out)
                                                    (if (eq what :unwrap) (around) (list '())))
                               open))
                       (when (> (length open) *xml-deepest*)
                         (refuse "The document nests its XML more than ~d deep: nothing made" *xml-deepest*))))))
           (:close
            (let* ((element (or (pop open) (template-import-refuse-broken)))
                   (what (office-element-what element)))
              ;; the words after it are those of the element around it
              (setf beside (and open (not (funcall words-p (office-element-name (first open))))))
              (cond ((eq what :drop) (decf dropped))
                    ((eq what :unwrap))
                    ((consp what) (ask (third what) element))
                    (t (if (functionp what)
                           (let ((inside (office-output-from out (office-element-inside element))))
                             (setf (office-output-fill out) (office-element-start element))
                             (put (funcall what inside)))
                           (progn (put xml start end) (kept (office-element-name element))))
                       (mark (cdr (office-element-facts element))))))))))
      (when open (template-import-refuse-broken))
      (office-output-from out 0))))

(defun template-file-name-alone (words)
  "WORDS, what a document imported says of a picture, or the name of the file
alone when they are where the file is on someone's computer, which names them:
logo.png for C:\\Users\\kim\\logo.png."
  (if (cl-ppcre:scan "(?i)\\A\\s*(?:file:|[a-z]:[\\\\/]|\\\\\\\\|~/|/[^/\\s][^/]*/)" words)
      (subseq words (1+ (position-if (lambda (c) (find c "/\\:")) words :from-end t)))
      words))

(defun template-tag-without-paths (tag)
  "TAG, an opening tag of a document's XML, with what it calls a picture or
describes it as made a file's name alone (TEMPLATE-FILE-NAME-ALONE)."
  (if (cl-ppcre:scan "\\s(?:descr|(?:\\w+:)?(?:title|name)|alt)\\s*=" tag)
      (cl-ppcre:regex-replace-all "(\\s(?:descr|(?:\\w+:)?(?:title|name)|alt)\\s*=\\s*)(?:\"([^\"]*)\"|'([^']*)')" tag
                                  (lambda (match before double single)
                                    (declare (ignore match))
                                    (format nil "~a~:[\"~a\"~;'~a'~]" before single
                                            (template-file-name-alone (or double single))))
                                  :simple-calls t)
      tag))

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
        ;; Xs apart from each other, as X X or x/x/x: no group is repeated, for the text is of any length
        (and (cl-ppcre:scan "^[Xx](?:[Xx\\s./:-]*[Xx])?$" text) (not (cl-ppcre:scan "[Xx]{2}" text)))
        (cl-ppcre:scan "^(?:\\.{3,}|…+|_{3,})$" text))))

(defun template-without-typed-numbers (text)
  "TEXT, an Org note's, without the numbers typed before the words of its headings
\(1.2 Method), and as a second value true when there was one: the export numbers
the headings of the note itself. A number of more than nine parts is none."
  (multiple-value-bind (text found)
      (cl-ppcre:regex-replace-all "(?m)^(\\*+ )\\d+(?:\\.\\d+){0,8}\\.?\\s+" text "\\1")
    (values text (and found t))))

(defun template-date-label-p (label)
  "True when LABEL, how a document names a field, names a date."
  (cl-ppcre:scan "(?i)\\bdated?\\b" label))

(defun template-places-in (text)
  "Note a field for each place TEXT has written already, {{{case}}} or a
date's {{{issue_date:date=d MMMM yyyy}}}, but those Tuatara fills itself
\(body, title, contents, the LaTeX places, a keyword that changes what a note
does: TEMPLATE-IMPORT-RESERVED-KEY-P) and a condition's marks."
  (cl-ppcre:do-matches (start end *template-place-scanner* text)
    (let ((place (template-place (subseq text start end))))
      (when (and place (null (getf place :condition))
                 (not (member (getf place :name) (list* "body" "title" "contents" *latex-only-places*)
                              :test #'string=))
                 (not (template-import-reserved-key-p (getf place :name))))
        (let ((name (getf place :name)))
          (template-field name
                          (if (or (getf place :date) (template-date-label-p (substitute #\Space #\_ name))) :date :text)
                          :format (getf place :date) :label (template-field-words name nil)))))))

(defun template-paragraph-places (text &key front style)
  "The fields the words TEXT of a paragraph of a document imported show, each
noted (TEMPLATE-FIELD), as a list of (START END KEY), in order: the words from
START below END stand for the place KEY. They are its placeholder texts; or with
FRONT, a paragraph before the document's text, all of one whose STYLE is Title or
Subtitle, and the value of one written Label: value. A place written in it already
is noted as TEMPLATE-PLACES-IN does and stays, placeholder text beside it still a
field."
  (flet ((whole (key label)
           (template-field key :text :example (string-trim " " text) :label label)
           (list (list 0 (length text) key))))
    (cond ((zerop (length (string-trim " " text))) nil)
          ((and (search "{{{" text)
                (progn (template-places-in text)
                       (not (cl-ppcre:scan *template-placeholder-scanner* text))))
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
             (nreverse found)))
          ((and front (cl-ppcre:scan "^\\s*[A-Za-z][A-Za-z /'-]{0,30}:\\s+\\S.{0,80}$" text))
           (let* ((colon (position #\: text))
                  (label (string-trim " " (subseq text 0 colon)))
                  (key (template-field-key label)))
             (template-field key (if (template-date-label-p label) :date :text)
                             :example (string-trim " " (subseq text (1+ colon))) :label label)
             ;; the blanks after the colon stay
             (list (list (position-if-not #'blank-char-p text :start (1+ colon)) (length text) key)))))))

(defun template-label-p (words)
  "True when WORDS, what a table's cell holds, may name the field in the cell
after it: a few words that begin with a letter."
  (let ((label (string-trim " :" words)))
    (and (<= 1 (length label) 40) (alpha-char-p (char label 0)))))

(defun template-row-places (rows picture-p)
  "The cells of a document's table that are fields, each noted (TEMPLATE-FIELD),
as a list of (ROW CELL KEY), counted from 0: ROWS is each row's cells' words.
In a table of labels and values, at least half of its rows a label and
something after it, the cell after each row's label, and along the row the one
after each further label ending in a colon; none that holds a place already, and
none that shows a picture: PICTURE-P, a function of a row and a cell, says so of
one."
  (when (and (rest rows)
             (>= (* 2 (count-if (lambda (row) (and (rest row) (template-label-p (first row)))) rows)) (length rows)))
    (loop for row in rows
          for r from 0
          nconc (loop for (written value . more) on row by #'cddr
                      for c from 1 by 2
                      for first = t then nil
                      while value
                      when (and (template-label-p written) (not (search "{{{" value)) (not (funcall picture-p r c))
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
