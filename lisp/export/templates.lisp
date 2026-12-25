;;;; lisp/export/templates.lisp --- Templates made from a Word or LaTeX document given you to fill in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x export-template-from-docx, M-x export-template-from-odt and
;;;; M-x export-template-from-latex ask for the document and the template's
;;;; name, make the template and its note template in the background
;;;; (docx-import.lisp, odt-import.lisp, latex-import.lisp), then show a new
;;;; note begun from the note template; M-x insert-formatted-note-template
;;;; begins each one after.

(in-package #:tuatara.export)

(define-record (template-import-job (:include tuatara.runtime:job) (:constructor make-template-import-job
                                                                                (buffer path name make)) (:copier nil))
  "A document at PATH being made the template NAME and its note template by
MAKE, a function of PATH and NAME (DOCX-IMPORT, ODT-IMPORT, LATEX-IMPORT), a
job for BUFFER; NOTE, the note template's path once made; WORDS, what to say
of it."
  (path nil :documentation "The path of the document TEMPLATE-IMPORT-JOB makes a template of.")
  (name nil :documentation "The name of the template TEMPLATE-IMPORT-JOB makes.")
  (make nil
        :documentation "The function of the path and the name that makes the template for TEMPLATE-IMPORT-JOB
\(DOCX-IMPORT, ODT-IMPORT, LATEX-IMPORT).")
  (note nil :documentation "The path of the note template made by TEMPLATE-IMPORT-JOB, once made.")
  (words nil :documentation "What TEMPLATE-IMPORT-JOB says of its work.")
  (details nil :documentation "What TEMPLATE-IMPORT-JOB says of its work in *Messages* alone, lines."))

(tuatara.runtime:define-job-words template-import-job
    :doing "Making the template"
    :description (format nil
                         "Making ~a the template ~a"
                         (tuatara.io:native-file-name (template-import-job-path job))
                         (template-import-job-name job))
    :verb "make the template"
    :left-words "no template made")

(defmethod tuatara.runtime:job-take-in ((job template-import-job))
  "Show a new note begun from the note template made, and say what the template has, or why none was made."
  (if (eq (tuatara.runtime:job-status job) :done)
      (let ((buffer (new-empty-buffer))
            (name (template-import-job-name job)))
        (set-major-mode buffer 'org-mode)
        (tuatara.buffer:buffer-insert buffer 0
                                      (formatted-template-text (list name :file (template-import-job-note job))))
        (mapc #'log-message (template-import-job-details job))
        (message (concatenate 'string "Template ~a made: ~{~a~^; ~}. A new note begun from it; "
                              "\\[insert-formatted-note-template] ~a begins another")
                 name (template-import-job-words job) name))
      (message "~a" (tuatara.runtime:job-ending-words job))))

(defun template-name-p (name)
  "True when NAME may name a template: letters, digits, - and _, beginning
with a letter or digit, and nothing after them, not even a line end."
  (and (cl-ppcre:scan "\\A[A-Za-z0-9][-A-Za-z0-9_]*\\z" name) t))

(defun start-template-import (path make)
  "Ask the template's name (offered from PATH's) and make the document at
PATH a template and its note template with MAKE in the background; nothing
when PATH is NIL, no document named. A document Tuatara may not read with
its own readers (READ-HERE-REASON: from outside, evidence, or shown safely)
is refused before anything is asked, nothing of it read."
  (let* ((withheld (and path (read-here-reason (tuatara.io:native path) (current-buffer))))
         (name (and path (not withheld)
                    (read-string "Template name: " :initial (title-slug (tuatara.io:native-file-stem path))))))
    (cond ((null path))
          (withheld
           (message "~a is not made a template: ~a, so Tuatara does not read it"
                    (tuatara.io:native-file-name path) withheld))
          ((zerop (length name)) (message "No name: nothing made"))
          ((not (template-name-p name))
           (message "A template's name is letters, digits, - and _: nothing made"))
          (t (tuatara.runtime:start-job-thread
              (make-template-import-job (current-buffer) path name make)
              (lambda (job)
                (multiple-value-bind (note words details)
                    (funcall (template-import-job-make job)
                             (template-import-job-path job)
                             (template-import-job-name job))
                  (setf (template-import-job-note job) note
                        (template-import-job-words job) words
                        (template-import-job-details job) details)))
              :name "tuatara template import")
             (message "Making ~a the template ~a..." (tuatara.io:native-file-name path) name)))))

(defun shown-office-file (kind)
  "The path of the file the current buffer shows when it is an office file of KIND (:DOCX, :ODT), else NIL."
  (let* ((buffer (current-buffer))
         (shown (or (let ((view (pdf-view-of buffer)))
                      (and view (pdf-view-maker view) (pdf-view-path view)))
                    (shown-file buffer :copy t))))
    (and shown (eq kind (getf (office-file-format shown) :kind)) shown)))

(define-command export-template-from-docx (:cursors :once)
  "Make a Word document given to you a template to write reports in. Asked for
the document (the one shown, if any) and the template's name, it makes the
template's Word half (the document up to its first heading, its headers,
footers, styles and page). In it each field is a place to fill, such as a
content control, a form field, placeholder text such as [Enter name], a table
row or a line labelled \"Version: 0.1\". It makes also its LaTeX half (the same
design as near as LaTeX says it) and its note template, NAME in
~/.config/tuatara/note-templates/. That is #+template: NAME, a comment and a
keyword for each field (empty where the document had placeholder text, %date%
for a date), then the document's text, its tables Org tables, to write over.
When it is done a new note begun from it is shown, and
\\[insert-formatted-note-template] NAME begins each one after.
\\[org-export-docx] then writes a document that looks as the one given, your
values in its fields and your text in its design. Its macros, comments and
tracked changes are left out; nothing in it is run, and nothing is written
beside it. A document from outside or in evidence (*untrusted-directories*,
*evidence-directories*) is not read.
In the background."
  (start-template-import (or (shown-office-file :docx)
                             (read-native-path "Word document to make a template of: " :kind :file))
                         #'docx-import))

(define-command export-template-from-odt (:cursors :once)
  "Make an OpenDocument text (.odt) the OpenDocument half of a template, what
\\[org-export-odt] then writes in. Asked for the document (the one shown, if
any) and the template's name, it takes the document up to its first heading, its
headers, footers, styles and pages, each field in it a place to fill, found as
\\[export-template-from-docx] finds a Word document's. A template you have
already keeps its other halves and its note template: save its Word document as
.odt in LibreOffice once and take it in here under the same name. For a new name
it makes the note template too. Then a new note begun from the note template is
shown.
Macros, comments, tracked changes, hidden text, objects, forms and what is
fetched from elsewhere are left out; nothing in the document is run, and nothing
is written beside it. A document from outside or in evidence
\(*untrusted-directories*, *evidence-directories*) is not read. In the
background."
  (start-template-import (or (shown-office-file :odt)
                             (read-native-path "OpenDocument text to make a template of: " :kind :file))
                         #'odt-import))

(define-command export-template-from-latex (:cursors :once)
  "Make a LaTeX document given to you a template to write reports in. Asked for
the document (the one visited, if any) and the template's name, it makes the
LaTeX template NAME in ~/.config/tuatara/latex-templates/ (the document up to
its first \\section, the rest being {{{body}}}). Each of its fields is a place
to fill, such as \\title, \\author, \\date, a value its preamble defines such as
\\newcommand{\\refnumber}{REF-0001}, placeholder text such as [Enter name], a
tabular row of a label and its value, a line labelled \"Version: 0.1\". It makes
also its note template, NAME in ~/.config/tuatara/note-templates/. That is
#+template: NAME, a comment and a keyword for each field, then the document's
text as Org (sections, lists, tables, pictures, footnotes) to write over. When
it is done a new note begun from it is shown, and
\\[insert-formatted-note-template] NAME begins each one after.
\\[org-export-latex-pdf-enhanced] then writes a PDF that looks as the document
given. A document that has {{{body}}} already is taken as it is. Nothing in it
is run, the files it \\inputs are not read, and nothing is written beside it. A
document from outside or in evidence (*untrusted-directories*,
*evidence-directories*) is not read. In the background."
  (let* ((file (tuatara.buffer:buffer-file (current-buffer)))
         (shown (and file (string-equal "tex" (tuatara.io:native-file-type file)) (tuatara.io:native file))))
    (start-template-import (or shown (read-native-path "LaTeX document to make a template of: " :kind :file))
                           #'latex-import)))
