;;;; tools/manual-html.lisp --- The manual as web pages and as LaTeX for a PDF, by Tuatara's own Org export.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by tools/manual-html.sh and tools/manual-pdf.sh, with tools/manual-tables.lisp beside it.

(load (merge-pathnames "manual-tables.lisp" *load-truename*))

(defpackage #:tuatara.manual-html
  (:use #:cl)
  (:documentation "The manual's own build: its chapters as web pages and as one LaTeX document.")
  (:export #:run-html #:run-pdf))

(in-package #:tuatara.manual-html)

(defvar *manual-title* "Tuatara Manual"
  "The title of the manual being made: Tuatara's own, or a package's (palimpsest
Manual).")

(defparameter *navigation-lines* (cl-ppcre:create-scanner "(?m)^(?:Previous|Next): \\[\\[file:[^\\n]*\\n?")
  "A chapter's lines of links to the chapters before and after it, which the
pages draw for themselves and a whole manual has no need of.")

(defun chapter-texts (tree)
  "The chapters of the manual, from doc/manual/generated/ under TREE, in order:
each a plist of :NUMBER, :FILE, :STEM, the name of the page without its ending,
and :TEXT, the Org text without its navigation lines. The chapters are the
files whose names begin with a number."
  (sort (loop for file in (directory (merge-pathnames "doc/manual/generated/*.org" tree))
              for stem = (pathname-name file)
              for number = (parse-integer stem :junk-allowed t)
              when number
                collect (list :number number :file (namestring file) :stem stem
                              :text (cl-ppcre:regex-replace-all
                                     *navigation-lines* (uiop:read-file-string file :external-format :utf-8) "")))
        #'< :key (lambda (chapter) (getf chapter :number))))

(defun page-name (chapter)
  "The name of the page of CHAPTER."
  (format nil "~a.html" (getf chapter :stem)))

(defun parts-of (chapter)
  "CHAPTER written as HTML: its parts (ORG-HTML-PARTS), what is left to say printed."
  (let ((parts (tuatara.defaults::org-html-parts (getf chapter :text) :file (getf chapter :file)
                                                 :chapter (getf chapter :number) :keys t)))
    (dolist (note (getf parts :notes))
      (format t "~&~a: ~a~%" (getf chapter :stem) note))
    parts))

(defun chapter-title (parts)
  "The title of a chapter from its PARTS: that of its first heading, as HTML."
  (third (first (getf parts :headings))))

(defparameter *contents-depth* 2
  "How deep the contents column goes under a chapter: its sections and theirs.")

(defun contents-list (entries &key (front t))
  "The manual's contents as a list of chapters, each with its sections under it,
ENTRIES its (CHAPTER . PARTS) in order: all of them in every page, for the
filter to look through, and folded but for the chapter a page shows. With
FRONT, the contents page itself comes first, as 0 Contents."
  (with-output-to-string (out)
    (write-string "<ol class=\"chapters\">" out)
    (when front
      (write-string "<li id=\"nav-index\"><a href=\"index.html\">0 Contents</a></li>" out))
    (loop for (chapter . parts) in entries
          do (format out "<li id=\"nav-~a\"><a href=\"~a\">~d ~a</a>~a</li>"
                     (getf chapter :stem) (page-name chapter) (getf chapter :number) (chapter-title parts)
                     (tuatara.defaults::org-html-contents
                      (loop for (level number title id) in (rest (getf parts :headings))
                            collect (list (1- level) number title id))
                      :page (page-name chapter) :depth *contents-depth*)))
    (write-string "</ol>" out)))

(defun here-marked (contents stem)
  "CONTENTS, the contents list, with the chapter STEM unfolded and marked as the
one this page shows."
  (let ((mark (format nil "<li id=\"nav-~a\"><a href=" stem)))
    (cl-ppcre:regex-replace-all (cl-ppcre:quote-meta-chars mark) contents
                                (format nil "<li id=\"nav-~a\" class=\"here\"><a class=\"here\" href=" stem))))

(defun node-links (previous next &key end)
  "The bar of links above a page, or below one with END: to PREVIOUS and NEXT,
each (CHAPTER . PARTS) or NIL, and up to the contents."
  (flet ((link (word entry)
           (when entry
             (format nil "<span>~a: <a href=\"~a\">~a</a></span>"
                     word (page-name (car entry)) (chapter-title (cdr entry))))))
    (format nil "<div class=\"node~:[~; end~]\">~@[~a~]~@[~a~]~
                 <span>Up: <a href=\"index.html\">Contents</a></span></div>"
            end (link "Previous" previous) (link "Next" next))))

(defparameter *heading-starts* (cl-ppcre:create-scanner "<h[1-6] id=\"([^\"]*)\"")
  "Where a heading of a chapter's HTML begins, with its id.")

(defparameter *entities* '(("nbsp" . " ") ("ndash" . "–") ("mdash" . "—"))
  "The entities a page of the manual may hold by name besides those of XML, and the characters they stand for.")

(defun plain-text (html)
  "The words of HTML, a piece of a page, as a reader sees them: no tags, entities
spelled out, in lower case, every run of spaces one space."
  (let ((text (tuatara.text:xml-text-value
               (cl-ppcre:regex-replace-all "<[^>]*>" html " ")
               (lambda (name)
                 (or (tuatara.text:xml-entity name) (cdr (assoc name *entities* :test #'string=)))))))
    (string-downcase (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " ")))))

(defun section-texts (chapter parts)
  "The text a reader finds under each entry of the contents column for CHAPTER,
PARTS its HTML, as a list of (KEY . TEXT). KEY is the page's name without its
ending for the chapter's opening, and that name, # and the heading's id for a
section. A heading too deep for the column adds its text to the one above."
  (let* ((stem (getf chapter :stem))
         (listed (loop for (level nil nil id) in (rest (getf parts :headings))
                       when (<= (1- level) *contents-depth*) collect id))
         (body (getf parts :body))
         (starts (list (cons 0 nil)))
         (texts '())
         (key stem))
    (cl-ppcre:do-scans (start end group-starts group-ends *heading-starts* body)
      (push (cons start (subseq body (aref group-starts 0) (aref group-ends 0))) starts))
    (loop for ((start . id) next) on (nreverse starts)
          for piece = (plain-text (subseq body start (if next (car next) (length body))))
          do (when (member id listed :test #'equal)
               (setf key (format nil "~a#~a" stem id)))
             (if (and texts (string= (car (first texts)) key))
                 (setf (cdr (first texts)) (format nil "~a ~a" (cdr (first texts)) piece))
                 (push (cons key piece) texts)))
    (nreverse texts)))

(defun text-index (entries)
  "The line of script that hands the contents filter the text under each entry
of the column, for every chapter of ENTRIES, so that a word found only in the
text still finds its heading."
  (let ((index (make-hash-table :test 'equal)))
    (loop for (chapter . parts) in entries
          do (loop for (key . text) in (section-texts chapter parts)
                   do (setf (gethash key index) text)))
    (format nil "window.tuataraManualText = ~a;~%" (tuatara.text:json-write index))))

(defun write-file (path text)
  "Write TEXT, a string, as the whole of the file at PATH, in UTF-8."
  (alexandria:write-string-into-file text path :if-exists :supersede :external-format :utf-8))

(defun site (contents version main &key whole)
  "The HTML of a page's layout: the contents column, named CONTENTS, and MAIN
beside it, VERSION saying which version it is for. The column links to the whole
manual on one page, or with WHOLE back to the chapters, and holds the button
that changes between light and dark colours."
  (format nil "<div class=\"site\">
<nav class=\"toc\" id=\"contents\" aria-label=\"Contents\">
<strong>~a</strong>
<small>~a</small>
<p class=\"tools\">~:[<a href=\"all.html\">All on one page</a>~;<a href=\"index.html\">By chapter</a>~]
<button type=\"button\" class=\"theme\" hidden>Dark</button></p>
<input type=\"search\" placeholder=\"Search the manual\" aria-label=\"Search the manual\">
~a
</nav>
<main>
~a</main>
</div>
" *manual-title* version whole contents main))

(defun write-page (out title body)
  "Write the page OUT (a path) of BODY named TITLE (already escaped)."
  (write-file out (tuatara.defaults::org-html-page title body :stylesheet "manual.css" :script "manual.js"
                                                               :icon "tuatara.png")))

(defparameter *manual-style*
  ":root { --mono: \"Cascadia Code\", \"Cascadia Mono\", \"JetBrains Mono\", \"Fira Code\", \"Source Code Pro\",
  \"DejaVu Sans Mono\", ui-monospace, monospace; --head: var(--mono); }
body, code, kbd, pre, input, button { font-family: var(--mono); }
main article p, main article li, main article dd { line-height: 1.2; }
nav.contents a, .node a { text-decoration: none; }
nav.toc li.here > a, nav.toc a.in-view { color: var(--accent); font-weight: 700; }
main article h1, main article h2 { font-weight: 700; }
main article h3, main article h4, main article h5 { font-weight: 600; }
main article h2 { border-bottom: 3px solid var(--accent); padding-bottom: 4px; }
nav.toc .tools { display: flex; flex-wrap: wrap; align-items: center; gap: 6px 14px; margin: 0 0 14px;
  font-size: 14px; }
nav.toc .tools a { color: var(--accent); }
button.theme { font-size: 13px; padding: 2px 10px; color: var(--fg); background: var(--bg);
  border: 1px solid var(--rule); border-radius: 4px; cursor: pointer; }
section.chapter + section.chapter { border-top: 1px solid var(--rule); margin-top: 48px; padding-top: 8px; }
.site { max-width: none; }
main article { max-width: none; }
main article td:not(:last-child) { overflow-wrap: normal; }
main article td:not(:last-child) kbd, main article td:not(:last-child) code { white-space: nowrap; }
@media (min-width: 761px) {
  nav.toc { position: sticky; top: 0; align-self: start; max-height: 100vh; overflow-y: auto; box-sizing: border-box;
    border-right: 0; }
  .site main { border-left: 1px solid var(--rule); }
  main article { padding-inline: 5%; }
}
@media print {
  nav.toc, .node { display: none; }
  .site { display: block; max-width: none; }
  a { color: inherit; text-decoration: none; }
  section.chapter + section.chapter { break-before: page; border-top: 0; margin-top: 0; }
}
"
  "The manual's own rules after the export's stylesheet: every text in a
monospaced font, the headings, the contents column and the captions too, the
first of these the reader has, as the pages load no font from elsewhere. The
lines of a paragraph or list item sit as close as a terminal's rows. The pages
use the window's whole width, the text beside the contents column with no
narrower measure of its own, but on a wide screen with a tenth of the text's
width left empty, a twentieth each side (on a narrow one the pages keep a gutter
of 16 pixels); tables and examples wider than that scroll within themselves. In
a table every column but the last keeps each key and name whole, breaking only
between them, so a long description takes the room it needs from its own column,
never from the keys and names beside it. Links in the contents are not
underlined. The headings of the text are bold, and a section's has a rule in the
link colour under it, to be found while scrolling. The section being read is
marked in the column as the current chapter is, and on the whole manual its
chapter too. The contents column is kept in view on a wide screen, and so is the
colour button. On paper the text is alone, each chapter of the whole manual from
a new page.")

(defparameter *one-page-ids* (cl-ppcre:create-scanner "\\b(id|href)=\"(#?)([^\"]*)\"")
  "An id or href attribute of a chapter's HTML, with any # its value begins with.")

(defun on-one-page (html &optional stem)
  "HTML, a chapter's body (STEM its page's name) or the contents (no STEM), with
its ids and links made fit for the whole manual on one page. Each id and link
within the page is given STEM and two hyphens in front, as the chapters share
names of headings. A link to a chapter's page is made a link to that chapter's
section, and one to a heading in it, to that heading there."
  (cl-ppcre:regex-replace-all
   *one-page-ids* html
   (lambda (match attribute hash value)
     (declare (ignore match))
     (multiple-value-bind (whole parts)
         (cl-ppcre:scan-to-strings "^([0-9]+-[^/#.]*)\\.html(?:#(.*))?$" value)
       (cond (whole
              (format nil "href=\"#~a~@[--~a~]\"" (aref parts 0) (aref parts 1)))
             ((and stem (string= attribute "id"))
              (format nil "id=\"~a--~a\"" stem value))
             ((and stem (string= hash "#"))
              (format nil "href=\"#~a--~a\"" stem value))
             (t (format nil "~a=\"~a~a\"" attribute hash value)))))
   :simple-calls t))

(defparameter *modal-editing-note*
  (concatenate 'string "This manual is written with modal editing on, first and foremost. "
               "Where a command also has a key that works with modal editing off, it is given as well, "
               "as the non-modal key.")
  "The sentences that open the manual, on its index page and at the start of its
PDF, saying which way of editing it is written for.")

(defun whole-page (entries contents version)
  "The page of the whole manual, every chapter of ENTRIES in turn, CONTENTS its
contents list, for VERSION: to print at once or search through with a browser's
find."
  (site (on-one-page contents) version
        (format nil "<article>~%<h1>~a</h1>~%<p class=\"lead\">~a, every chapter on ~
                     one page</p>~%<p>~a</p>~%~{~a~}</article>~%"
                *manual-title* version *modal-editing-note*
                (loop for (chapter . parts) in entries
                      collect (format nil "<section class=\"chapter\" id=\"~a\">~%~a</section>~%"
                                      (getf chapter :stem)
                                      (on-one-page (getf parts :body) (getf chapter :stem)))))
        :whole t))

(defun run-html (tree &key package)
  "Write the manual under TREE as web pages to build/manual/: a page for each
chapter, index.html, all.html with every chapter on one page, the stylesheet,
and the script with the text of every section for the contents filter, nothing
loaded from elsewhere. What the directory held before is deleted first, so
that it holds these pages alone, as they are published. With PACKAGE, the
directory of a package's repository, write that package's manual from its
doc/manual/ to its build/manual/, in the same look, titled with its name and
the Tuatara it needs."
  (tuatara.fence:fence-person-data nil)
  (let* ((base (or package tree))
         (name (and package (tuatara.manual-tables:package-manual-name package)))
         (*manual-title* (if name (format nil "~a Manual" name) *manual-title*))
         (out (merge-pathnames "build/manual/" base))
         (version (if package
                      (format nil "for Tuatara ~a and later"
                              (or (nth-value 1 (tuatara.manual-tables:package-main-file package))
                                  (error "No Lisp file at the top of ~a names the version of Tuatara the package ~
                                          ~a needs (;;;; Needs: Tuatara VERSION)" package name)))
                      (format nil "for version ~a" (asdf:component-version (asdf:find-system :tuatara)))))
         (chapters (chapter-texts base))
         (entries (mapcar (lambda (chapter) (cons chapter (parts-of chapter))) chapters))
         (contents (contents-list entries)))
    (when (probe-file out)
      (uiop:delete-directory-tree out :validate t))
    (ensure-directories-exist out)
    (write-file (merge-pathnames "manual.css" out)
                (concatenate 'string (tuatara.defaults::org-html-stylesheet :chosen t) *manual-style*))
    (write-file (merge-pathnames "manual.js" out)
                (concatenate 'string (text-index entries)
                             (uiop:read-file-string (merge-pathnames "doc/manual/manual.js" tree)
                                                    :external-format :utf-8)))
    (uiop:copy-file (merge-pathnames "data/icons/hicolor/32x32/apps/tuatara.png" tree)
                    (merge-pathnames "tuatara.png" out))
    (loop for (previous entry next) on (cons nil entries)
          while entry
          do (destructuring-bind (chapter . parts) entry
               (write-page (merge-pathnames (page-name chapter) out)
                           (format nil "~a &ndash; ~a" (getf parts :title) *manual-title*)
                           (site (here-marked contents (getf chapter :stem)) version
                                 (format nil "<article>~%~a~%~a~a~%</article>~%"
                                         (node-links previous next) (getf parts :body)
                                         (node-links previous next :end t))))))
    (write-page (merge-pathnames "index.html" out) *manual-title*
                (site (here-marked contents "index") version
                      (format nil "<article>~%<h1>~a</h1>~%<p class=\"lead\">~a</p>~%~
                                   <p>~a</p>~%<nav class=\"contents\">~a</nav>~%</article>~%"
                              *manual-title* version *modal-editing-note* (contents-list entries :front nil))))
    (write-page (merge-pathnames "all.html" out) (format nil "~a, all chapters" *manual-title*)
                (whole-page entries contents version))
    (format t "~&~d chapters in ~a~%" (length chapters) (namestring out))))

;; The "try" box of the PDF is a LaTeX box of the manual alone, not a face of the editor: its grey is set here.
(defparameter *pdf-front-matter*
  (format nil "#+title: ~a~%#+options: author:nil date:nil toc:2 num:t H:4~%#+template: article~%~
               #+latex_header: \\usepackage[most]{tcolorbox}~%~
               #+latex_header: \\newenvironment{try}{\\begin{tcolorbox}~
               [breakable,enhanced,colback=black!4,boxrule=0pt,arc=0pt]}{\\end{tcolorbox}}~%~
               #+latex_header: \\usepackage{etoolbox}~%~
               #+latex_header: \\usepackage[labelformat=empty,font=normalfont]{caption}~%~
               #+latex_header: \\newcommand{\\tablefont}{\\ttfamily\\hyphenchar\\font=`\\-\\relax~
               {\\bfseries\\hyphenchar\\font=`\\-\\relax}\\lefthyphenmin=40 \\righthyphenmin=40 \\catcode`\\/=13 }~%~
               #+latex_header: \\begingroup\\catcode`\\/=13 \\gdef/{\\char`\\/\\penalty0\\hskip0pt\\relax}\\endgroup~%~
               #+latex_header: \\newcommand{\\tablefontend}{\\hyphenchar\\font=-1 {\\bfseries\\hyphenchar\\font=-1 }}~%~
               #+latex_header: \\AtBeginEnvironment{try}{\\ttfamily\\hbadness=10000 }~%~
               #+latex_header: \\AtBeginEnvironment{xltabular}{\\tablefont}~%~
               #+latex_header: \\AtEndEnvironment{xltabular}{\\tablefontend}~%~
               #+latex_header: \\AtBeginEnvironment{tabularx}{\\tablefont}~%~
               #+latex_header: \\AtEndEnvironment{tabularx}{\\tablefontend}~%~
               #+latex_header: \\AtBeginEnvironment{tabular}{\\tablefont}~%~
               #+latex_header: \\AtEndEnvironment{tabular}{\\tablefontend}~%~
               #+latex_header: \\AtBeginEnvironment{longtable}{\\tablefont}~%~
               #+latex_header: \\AtEndEnvironment{longtable}{\\tablefontend}~%~
               #+latex_header: \\pretocmd{\\section}{\\clearpage}{}{}~%~%~a~%~%" *manual-title* *modal-editing-note*)
  "What begins the whole manual as one Org document, for its PDF: the title, a
page for each chapter, the look of a box to try things in, captions that carry
no number of their own (the text has it), and tables and boxes set in the font
and size of inline code.")

(defun chapter-file-links (chapters)
  "A list of (FILE-NAME . TITLE) for CHAPTERS: each chapter's file and its first heading."
  (loop for chapter in chapters
        collect (cons (format nil "~a.org" (getf chapter :stem))
                      (nth-value 1 (cl-ppcre:scan-to-strings "(?m)^\\* (.*)$" (getf chapter :text))))))

(defparameter *longest-table* 40
  "The most rows of one table in the PDF: LaTeX measures a table whole, and its
height may not pass 16000 points, so a table of long rows cannot be many:
every command and every setting are many tables.")

(defun table-chunks (rows)
  "ROWS, the lines of one table, as tables of no more than *LONGEST-TABLE* rows
each, every one under the heading the first has (its first row and the rule
under it, when its second row is a rule), separated by a blank line."
  (let* ((head (subseq rows 0 (if (and (rest rows) (uiop:string-prefix-p "|-" (second rows))) 2 0)))
         (body (nthcdr (length head) rows)))
    (format nil "~{~{~a~^~%~}~^~%~%~}"
            (loop while body
                  collect (append head (subseq body 0 (min *longest-table* (length body))))
                  do (setf body (nthcdr (min *longest-table* (length body)) body))))))

(defun long-tables-split (text)
  "TEXT with each table of more rows than *LONGEST-TABLE* split up (TABLE-CHUNKS);
lines of a block (#+begin_example, #+begin_src) are no table, whatever they
begin with."
  (let ((out '()) (table '()) (block nil))
    (flet ((flush ()
             (when table
               (let ((rows (reverse table)))
                 (push (if (> (length rows) (+ 2 *longest-table*))
                           (table-chunks rows)
                           (format nil "~{~a~^~%~}" rows))
                       out))
               (setf table '()))))
      (dolist (line (uiop:split-string text :separator '(#\Newline)))
        (let ((trimmed (string-left-trim " " line)))
          (cond ((uiop:string-prefix-p "#+begin_" (string-downcase trimmed)) (setf block t))
                ((uiop:string-prefix-p "#+end_" (string-downcase trimmed)) (setf block nil))))
        (if (and (not block) (uiop:string-prefix-p "|" line))
            (push line table)
            (progn (flush) (push line out))))
      (flush))
    (format nil "~{~a~^~%~}" (reverse out))))

(defun whole-chapter (chapter links)
  "CHAPTER's text as a part of the whole manual: no #+title: or #+language: of its
own, a box's title its first line in bold, links between chapters made links
to the chapter's heading, LINKS as CHAPTER-FILE-LINKS gives them."
  (let* ((text (cl-ppcre:regex-replace-all "(?mi)^#\\+(?:title|language):[^\\n]*\\n" (getf chapter :text) ""))
         (text (cl-ppcre:regex-replace-all "(?mi)^#\\+begin_try[ \\t]+([^\\n]*)$" text
                                           (format nil "#+begin_try~%*\\1*")))
         (text (cl-ppcre:regex-replace-all "\\[\\[file:([0-9]+-[^]]*\\.org)\\]\\[" text
                                           (lambda (match file)
                                             (declare (ignore match))
                                             (let ((title (cdr (assoc file links :test #'string=))))
                                               (if title
                                                   (format nil "[[*~a][" (aref title 0))
                                                   (format nil "[[file:~a][" file))))
                                           :simple-calls t)))
    (long-tables-split text)))

(defparameter *characters-across* 64
  "About how many characters of the PDF's code font go across its text: the
tables are set in that font, and the export lays a table out by this count
\(it takes 78 for the proportional type of a page).")

(defun run-pdf (tree)
  "Write the manual under TREE as one LaTeX document,
build/manual-pdf/tuatara-manual.tex, through the enhanced Org export, xelatex's
to make into a PDF beside it. It is kept apart from the web pages, which are
published as build/manual/ holds them."
  (tuatara.fence:fence-person-data nil)
  (let* ((chapters (chapter-texts tree))
         (links (chapter-file-links chapters))
         (out (merge-pathnames "build/manual-pdf/tuatara-manual.tex" tree))
         (note (merge-pathnames "doc/manual/generated/tuatara-manual.org" tree))
         (whole (format nil "~a~{~a~^~%~}" *pdf-front-matter*
                        (mapcar (lambda (chapter) (whole-chapter chapter links)) chapters))))
    (ensure-directories-exist out)
    (write-file note whole)
    (let* ((parts (let ((tuatara.defaults::*org-latex-text-characters* *characters-across*))
                    (tuatara.defaults::org-latex-parts whole :file (namestring note) :enhanced t)))
           (missing (getf parts :missing))
           (notes (getf parts :notes)))
      (write-file out (getf parts :latex))
      (dolist (found missing)
        (format t "~&No font here has ~a (U+~4,'0X), first on line ~d~%"
                (car found) (char-code (car found)) (cdr found)))
      (dolist (said notes)
        (format t "~&~a~%" said)))
    (format t "~&~a~%" (namestring out))))
