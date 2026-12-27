;;;; lisp/org/foreign-text.lisp --- Words from a file given to you, written into an Org note as words.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A note made from a document someone else wrote (a Word, OpenDocument,
;;;; Excel or PowerPoint file read, a LaTeX or Word template imported) holds
;;;; that document's words. Org gives meaning to some of them: a line that
;;;; begins with * is a heading, [[...]] a link, @@latex:...@@ is written into
;;;; an export as it is, {{{...}}} a macro call. Every reader and importer
;;;; writes the words it takes from such a file through the functions here,
;;;; so that what the file says stays text in the note, however it is
;;;; written, and the names of its parts never reach outside the directory
;;;; they are saved in.

(in-package #:tuatara.defaults)

(defparameter *org-date-mark* "\\d{4}-\\d\\d-\\d\\d|%%\\("
  "What makes a date of the note of the < or [ before it, as a pattern: a day, or a
rule for days.")

(defun org-escaped-words (text)
  "TEXT, words a file given to you holds, written so that the note made from
it reads them as those words and never as markup that writes into an export as
it is, or is left out of one. A zero-width space goes after each backslash (no
LaTeX command, \\=\\(\\=\\) or \\=\\[ \\=\\] formula, \\begin{...} environment) and between the
@s of @@ (no @@latex:...@@ snippet), the [s of [[ (no link), the first two {s of
{{{ (no macro call) and the <s of << (no target), after the [ of [fn: (no
footnote reference) and of [cite (no citation), after the < or [ of a date (no
entry of an agenda), and before the _ of call_ and src_ (no call of a block or code
in a line). One goes too where a zero-width space follows already, so that
ORG-SAFE-LINE-WORDS gives back the words' own.
Each $ as \\dollar{}, which shows as $ (no $...$ formula)."
  (cl-ppcre:regex-replace-all (load-time-value
                               (cl-ppcre:create-scanner
                                (let ((space *org-zero-width-space*) (date *org-date-mark*))
                                  (format nil "\\\\|\\$|@(?=@|~a)|\\[(?=\\[|fn:|(?i:cite)|~a|~a)|\\{(?=\\{\\{|~a)~
                                               |<(?=<|~a|~a)|\\b(?i:call|src)(?=~a*_)"
                                          space date space space date space space))))
                              text
                              (lambda (match)
                                (if (string= match "$")
                                    "\\dollar{}"
                                    (concatenate 'string match *org-zero-width-space*)))
                              :simple-calls t))

(defvar *org-words-before* nil
  "While the words of a paragraph of a file given to you are written piece by
piece (ORG-ESCAPED-NEXT-WORDS), a list of one string, the end of the line
written so far; NIL otherwise.")

(defparameter *org-words-before-most* 100
  "How many characters of the words before a piece are looked at with it.")

(defparameter *org-split-words-scanner*
  (cl-ppcre:create-scanner (format nil "(?=(@@|\\[(?:\\[|fn:|(?i:cite))|\\{\\{\\{|<<|[<\\[](?:~a)|\\b(?i:call|src)_))"
                                   *org-date-mark*))
  "Matches at what Org reads as the beginning of markup inside a line, which a file
may write in two pieces.")

(defparameter *org-split-line-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "(?=(^[ \\t]*(?:\\*+\\s|#[+ \\t]|:[-\\w]*:|-{5}|\\[fn:|%%\\(|"
                                        "(?i:CLOCK:)|(?:SCHEDULED|DEADLINE|CLOSED):)))"))
  "Matches at the beginning of a line that Org reads as more than words, which a file
may write in two pieces.")

(defun org-escaped-next-words (text &key line)
  "TEXT, the next piece of a paragraph a file given to you holds, as
ORG-ESCAPED-WORDS writes it, with a zero-width space first when the end of the
piece before (*ORG-WORDS-BEFORE*) and its beginning make the beginning of markup
between them: a run ending with { before one of {{name}}} makes no macro call.
With LINE true, the beginning of a line that Org reads as more than words, #
before +include:, is kept from it too."
  (let ((escaped (org-escaped-words text)))
    (when (and *org-words-before* (plusp (length text)))
      (let* ((before (first *org-words-before*)) (seam (length before)) (most *org-words-before-most*)
             (joined (concatenate 'string before (if (> (length text) most) (subseq text 0 most) text))))
        (flet ((split-p (scanner)
                 (cl-ppcre:do-scans (start end begins stops scanner joined nil)
                   (when (< start seam (aref stops 0)) (return t)))))
          (when (and (plusp seam) (or (split-p *org-split-words-scanner*)
                                      (and line (split-p *org-split-line-scanner*))))
            (setf escaped (concatenate 'string *org-zero-width-space* escaped))))
        ;; the end of the line being written, of this piece and the one before
        (let* ((all (if (> (length text) most) text joined)) (newline (position #\Newline all :from-end t)))
          (setf (first *org-words-before*)
                (subseq all (max (if newline (1+ newline) 0) (- (length all) most)))))))
    escaped))

(defun org-own-next-words (text)
  "TEXT, Org text a reader makes itself ([fn:1], [tab]), to be written after the
words of a paragraph before it (*ORG-WORDS-BEFORE*): a zero-width space first when
it begins with [ and they end with one, which together would begin a link."
  (if (or (null *org-words-before*) (string= text ""))
      text
      (let ((before (first *org-words-before*)) (last (char text (1- (length text)))))
        (setf (first *org-words-before*) (if (char= last #\Newline) "" (string last)))
        (if (and (char= (char text 0) #\[) (plusp (length before)) (char= #\[ (char before (1- (length before)))))
            (concatenate 'string *org-zero-width-space* text)
            text))))

(defun org-safe-line (text &key escaped)
  "TEXT, words a document holds, on one line: its line ends (and any run of
them) a space, so that what a document says can never begin a line of the
note made from it, and its words kept from being read as markup
\(ORG-ESCAPED-WORDS). With ESCAPED true, TEXT is Org text already kept from
markup, and its line breaks become a space as its line ends do."
  (if escaped
      (cl-ppcre:regex-replace-all
       "[\\r\\n]+" (cl-ppcre:regex-replace-all "\\\\\\\\(?=[\\r\\n])" text "") " ")
      (org-escaped-words (cl-ppcre:regex-replace-all "[\\r\\n]+" text " "))))

(defun org-safe-term (text &key escaped)
  "TEXT, words a document holds, as the term of a description list's item
\(- TERM :: words): on one line and kept from markup as ORG-SAFE-LINE keeps
it, with ESCAPED as it takes it, and each run of two colons or more written
as one, so that the item's own :: always ends the term, for Org and for a
program reading the note."
  (cl-ppcre:regex-replace-all "::+" (org-safe-line text :escaped escaped) ":"))

(defun org-safe-line-words (text)
  "The words TEXT, a line ORG-SAFE-LINE made, said before they were kept from
markup: the first zero-width space after each backslash, @, [, { and <, and
after call and src before a _, the one ORG-ESCAPED-WORDS set there, taken out,
and each \\dollar{} a $ again."
  (cl-ppcre:regex-replace-all (load-time-value
                               (cl-ppcre:create-scanner
                                (format nil "\\\\dollar\\{\\}|~
                                             (?:(?<=[\\\\@\\[{<])|(?i:(?<=\\bcall)|(?<=\\bsrc))(?=~a+_))~:*~a"
                                        *org-zero-width-space*)))
                              text
                              (lambda (match) (if (string= match "\\dollar{}") "$" ""))
                              :simple-calls t))

(defun foreign-whole-number (text)
  "TEXT, a whole number a file given to you writes (an attribute's value, a
size, a count), as an integer, as WHOLE-NUMBER reads it; NIL for none, and for
one of more than nine digits, which no size or count in a document needs. A
number of a million digits then costs no more to read than a short one, and
every number read stays within the range of a float it is worked into."
  (whole-number text :most-digits 9))

(defun org-guarded-lines (text)
  "TEXT with a zero-width space set before what begins each of its lines when
Org would read the line as a heading, a keyword (#+, after spaces too), a
comment (# and a space), a table, a drawer's line, a fixed-width line (: and a
space), a horizontal rule (five dashes or more), a footnote, a diary entry, a
clock or the dates of a task (CLOCK:, SCHEDULED:, DEADLINE:, CLOSED:).
Text a file holds stays text in the note, whatever it says, and reads as it
did."
  (cl-ppcre:regex-replace-all (load-time-value
                               (cl-ppcre:create-scanner
                                (concatenate 'string "(?m)^([ \\t]*)(\\*+\\s|#\\+|#(?=[ \\t]|$)|\\||:[-\\w]*:|"
                                             ":(?=[ \\t]|$)|-{5,}(?=[ \\t]*$)|\\[fn:|%%\\(|"
                                             "(?i:CLOCK:)|(?:SCHEDULED|DEADLINE|CLOSED):)")))
                              text
                              (format nil "\\1~a\\2" *org-zero-width-space*)))

(defun org-heading-word-guarded-p (word)
  "True when WORD, the first word of a heading's title, would be taken by Org
for more than a word: a TODO keyword in force (*ORG-STANDARD-TODO-KEYWORDS*),
COMMENT, or any word of two capital letters or more, digits, _ and - (one of
the keywords of a file of its own), or the [# of a priority."
  (or (uiop:string-prefix-p "[#" word)
      (member word (append (car *org-standard-todo-keywords*) (cdr *org-standard-todo-keywords*) '("COMMENT"))
              :test #'string=)
      (and (>= (length word) 2)
           (upper-case-p (char word 0))
           (every (lambda (c) (or (upper-case-p c) (digit-char-p c) (find c "_-"))) word))))

(defun org-heading-words (text)
  "TEXT, a heading's words a file given to you holds, on one line kept from
markup (ORG-SAFE-LINE), written so that Org reads them all as the heading's
title: the spaces and tabs around them left out, a zero-width space before a
first word that Org could take for a TODO keyword or COMMENT
\(ORG-HEADING-WORD-GUARDED-P), and before a priority's [#; and after the
first colon of tags at its end (:noexport:). A heading so read keeps its
words, and is never a task, commented out, archived or left out of an export
by them."
  (let* ((text (string-trim *org-blanks* text))
         (first-word (subseq text 0 (or (position-if (lambda (c) (member c *org-blanks*)) text) (length text))))
         (guarded (if (org-heading-word-guarded-p first-word)
                      (concatenate 'string *org-zero-width-space* text)
                      text)))
    (cl-ppcre:regex-replace "(?:^|(?<=[ \\t])):(?=[\\w@#%:]*:[ \\t]*$)" guarded
                            (concatenate 'string ":" *org-zero-width-space*))))

(defun org-safe-link (target words)
  "A link to TARGET, an address a file given to you holds, showing WORDS, Org
text, as a note writes it, on one line: the brackets and control characters of
TARGET, its backslashes and the < of a date, written as %5B, %5D, %5C, %0A, %3C and
so on, and the brackets of WORDS left out, so that neither can end the link or the line, and
what stood on both sides of one makes no markup."
  (format nil "[[~a][~a]]"
          (cl-ppcre:regex-replace-all (load-time-value
                                       (cl-ppcre:create-scanner
                                        (format nil "[\\[\\]\\\\\\x00-\\x1F\\x7F]|<(?=~a)" *org-date-mark*)))
                                      target
                                      (lambda (match) (format nil "%~2,'0X" (char-code (char match 0))))
                                      :simple-calls t)
          (cl-ppcre:regex-replace-all (load-time-value
                                       (cl-ppcre:create-scanner
                                        (format nil "@(?=@)|<(?=<|~a)|\\{(?=\\{\\{)|\\b(?i:call|src)(?=_)"
                                                *org-date-mark*)))
                                      (org-safe-line (remove #\] (remove #\[ words)) :escaped t)
                                      (lambda (match) (concatenate 'string match *org-zero-width-space*))
                                      :simple-calls t)))

(defun safe-part-name-p (name &key link)
  "True when NAME, the name of a part of a document or of a file in it, may be
written under a directory of ours as it is: a relative path of plain names,
none of them . or .., with no backslash and no control character; with LINK,
one named in a link of a note, no square bracket either. A document given to
you may name its parts ../../init.lisp; such a one is never written."
  (and (plusp (length name))
       (not (char= (char name 0) #\/))
       (notany (lambda (c) (or (char= c #\\) (< (char-code c) 32) (= (char-code c) 127) (and link (find c "[]"))))
               name)
       (every (lambda (piece) (and (plusp (length piece)) (not (member piece '("." "..") :test #'string=))))
              (uiop:split-string name :separator '(#\/)))))

(define-record (import-pictures (:conc-name import-pictures-) (:copier nil))
  "The pictures of a document being imported and the files they are saved as
\(IMPORT-PICTURE-FILE). SAVED lists them, each (SOURCE . FILE), the last met first."
  (saved '() :documentation "The pictures of a document imported, each (SOURCE . FILE), the last met first.")
  (files (make-hash-table :test 'equal) :documentation "The file each source of an import's pictures is saved as.")
  (taken (make-hash-table :test 'equal)
         :documentation "For each file an import's pictures take, T; for each name met, the last number given it."))

(defun import-picture-file (source directory name pictures)
  "Where the picture SOURCE is saved when a document is imported: DIRECTORY/NAME,
NAME numbered (TUATARA.IO:NUMBERED-NAME) when another of PICTURES, the
IMPORT-PICTURES of this import, has that file already; the file SOURCE was given
before when it has one. Complexity: O(1), however many there are."
  (let ((files (import-pictures-files pictures)) (taken (import-pictures-taken pictures)))
    (or (gethash source files)
        (loop for n from (1+ (gethash (list name) taken 0))
              for file = (format nil "~a/~a" directory (tuatara.io:numbered-name name n))
              unless (gethash file taken)
                do (setf (gethash (list name) taken) n
                         (gethash file taken) t
                         (gethash source files) file)
                   (push (cons source file) (import-pictures-saved pictures))
                   (return file)))))
