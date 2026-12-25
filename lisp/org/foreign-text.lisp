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

(defun org-escaped-words (text)
  "TEXT, words a file given to you holds, written so that the note made from
it reads them as those words and never as markup that writes into an export as
it is, or is left out of one. A zero-width space goes after each backslash (no
LaTeX command, \\=\\(\\=\\) or \\=\\[ \\=\\] formula, \\begin{...} environment) and between the
@s of @@ (no @@latex:...@@ snippet), the [s of [[ (no link), the first two {s of
{{{ (no macro call) and the <s of << (no target), after the [ of [fn: (no
footnote reference) and of [cite (no citation), and before the _ of call_ and
src_ (no call of a block or code in a line). One goes too where a zero-width
space follows already, so that ORG-SAFE-LINE-WORDS gives back the words' own.
Each $ as \\dollar{}, which shows as $ (no $...$ formula)."
  (cl-ppcre:regex-replace-all (load-time-value
                               (cl-ppcre:create-scanner
                                (format nil "\\\\|\\$|@(?=@|~a)|\\[(?=\\[|fn:|(?i:cite)|~:*~a)|\\{(?=\\{\\{|~:*~a)~
                                             |<(?=<|~:*~a)|\\b(?i:call|src)(?=~:*~a*_)"
                                        *org-zero-width-space*)))
                              text
                              (lambda (match)
                                (if (string= match "$")
                                    "\\dollar{}"
                                    (concatenate 'string match *org-zero-width-space*)))
                              :simple-calls t))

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
  (cl-ppcre:regex-replace-all (concatenate 'string "(?m)^([ \\t]*)(\\*+\\s|#\\+|#(?=[ \\t]|$)|\\||:[-\\w]*:|"
                                           ":(?=[ \\t]|$)|-{5,}(?=[ \\t]*$)|\\[fn:|%%\\(|"
                                           "(?i:CLOCK:)|(?:SCHEDULED|DEADLINE|CLOSED):)")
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
TARGET, and its backslashes, written as %5B, %5D, %5C, %0A and so on, and the
brackets of WORDS left out, so that neither can end the link or the line."
  (format nil "[[~a][~a]]"
          (cl-ppcre:regex-replace-all "[\\[\\]\\\\\\x00-\\x1F\\x7F]" target
                                      (lambda (match) (format nil "%~2,'0X" (char-code (char match 0))))
                                      :simple-calls t)
          (org-safe-line (remove #\] (remove #\[ words)) :escaped t)))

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
