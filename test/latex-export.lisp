;;;; test/latex-export.lisp --- Org and LaTeX files made into PDFs.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun report-template ()
  "The path of the report template the tests use, a small one of their own
\(test/latex-export/report.tex), as #+template: names one."
  (namestring (asdf:system-relative-pathname :tuatara "test/latex-export/report.tex")))

(define-test latex-export
  :description "An Org document is written as LaTeX as Org writes it: its keywords, setup file, options,
sections, lists, tables as #+ATTR_LATEX lays them out, blocks, markup, links, footnotes and macros, what
is tagged noexport left out, nothing run. M-x org-export-latex-pdf makes the PDF beside the file with the
first LaTeX program that works, org-export-latex-pdf-buffer shows it beside the file or alone, read again
on the next export, org-export-latex-pdf-externally opens it outside; what the programs said when none works is
in *LaTeX errors*; a file opened safely, or one that is no Org or LaTeX, is refused.")

(defun org-latex-of (text &rest keys)
  "TEXT, an Org document, as LaTeX (ORG-LATEX-PARTS, with KEYS); as a second value the file its
#+EXPORT_FILE_NAME names, and as a third what else is said of it, a list of sentences."
  (let ((parts (apply #'tuatara.defaults::org-latex-parts text keys)))
    (values (getf parts :latex) (getf parts :output) (getf parts :notes))))

(define-test (latex-export org-as-latex)
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+latex_header: \\usepackage{setupmark}~%#+options: toc:nil~%")
                                       (merge-pathnames "setup.org" dir))
    (let* ((file (namestring (merge-pathnames "notes.org" dir)))
           (latex (org-latex-of "#+title: My Notes
#+author: Ann
#+date: [2026-02-13 Fri 08:58]
#+setupfile: setup.org
#+macro: greet Hello $1
#+macro: code (eval (shell-command \"touch pwned\"))
#+latex_class_options: [a4paper]
* Intro
Some *bold*, /italic/, _under_, +gone+, =verb= and ~code~ text: 50% of $5 & #1 {braces}.
{{{greet(world)}}} {{{code}}} by {{{author}}}. LaTeX and TeX... \\alpha
- [X] done
- [ ] open
Ordered:
1. first
2. second
Terms:
- term :: meaning
* Hidden :noexport:
secret words
* Links
[[https://example.org/a_b%20c][the site]] <https://example.org> [[*Intro][back]] [[denote:20260101T000000][a note]]
Text with a footnote[fn:1].
#+attr_latex: :environment tabularx :width \\textwidth :align p{0.3\\textwidth}X
| Name | Value |
|------+-------|
| a    | 12    |
#+begin_src lisp
  (print 1)
#+end_src
#+begin_src lisp
#+end_src
#+begin_quote
Quoted.
#+end_quote
#+latex: \\newpage
[fn:1] The note.
** Deep
*** Deeper
**** Deepest
item text
" :file file)))
      ;; the preamble: the program meant, the class, the packages, the setup file's header, the keywords
      (true (search "% Intended LaTeX compiler: xelatex" latex))
      (true (search "\\documentclass[a4paper]{article}" latex))
      (true (search "\\usepackage{fontspec}" latex))
      (true (search "\\usepackage{setupmark}" latex))
      (true (search "\\title{My Notes}" latex))
      (true (search "\\author{Ann}" latex))
      (true (search "\\date{\\textit{[2026-02-13 Fri 08:58]}}" latex))
      (true (search "\\maketitle" latex))
      ;; toc:nil from the setup file
      (false (search "\\tableofcontents" latex))
      ;; sections, and what is past the third level as a list
      (true (search "\\section{Intro}" latex))
      (true (search "\\subsection{Deep}" latex))
      (true (search "\\subsubsection{Deeper}" latex))
      (true (search "\\item Deepest" latex))
      ;; noexport left out
      (false (search "Hidden" latex))
      (false (search "secret" latex))
      ;; markup and escapes
      (true (search "\\textbf{bold}, \\emph{italic}, \\uline{under}, \\sout{gone}, \\texttt{verb} and \\texttt{code}" latex))
      (true (search "50\\% of \\$5 \\& \\#1 \\{braces\\}" latex))
      (true (search "\\LaTeX{} and \\TeX{}\\ldots{}" latex))
      (true (search "\\(\\alpha\\)" latex))
      ;; macros: a value of its own and the author; one that would run code is left empty
      (true (search "Hello world  by Ann." latex))
      (false (probe-file (merge-pathnames "pwned" dir)))
      ;; lists, checkboxes as their marks
      (true (search "\\item[{$\\boxtimes$}] done" latex))
      (true (search "\\item[{$\\square$}] open" latex))
      (true (search "\\begin{enumerate}" latex))
      (true (search "\\item[{term}] meaning" latex))
      ;; links: the web, a headline, a note by its identifier
      (true (search "\\href{https://example.org/a_b\\%20c}{the site}" latex))
      (true (search "\\url{https://example.org}" latex))
      (true (search "]{back}" latex))
      (true (search "a note" latex))
      (true (search "footnote\\footnote{The note.}" latex))
      ;; the table as its #+ATTR_LATEX says
      (true (search "\\begin{tabularx}{\\textwidth}{p{0.3\\textwidth}X}" latex))
      (true (search "Name & Value\\\\" latex))
      (true (search "\\hline" latex))
      ;; code as written, its indentation taken away; an empty block left out
      (true (search (format nil "\\begin{verbatim}~%(print 1)~%\\end{verbatim}") latex))
      (is = 1 (count-matches "\\begin{verbatim}" latex))
      (true (search "\\begin{quote}" latex))
      (true (search "\\newpage" latex))
      (true (search "\\end{document}" latex)))
    ;; where #+export_file_name puts it, .tex added
    (is equal (namestring (merge-pathnames "out/report.tex" dir))
        (nth-value 1 (org-latex-of (format nil "#+export_file_name: out/report~%Text~%")
                                   :file (namestring (merge-pathnames "notes.org" dir)))))
    ;; a headline tagged export: only that one, with what is above it
    (let ((latex (org-latex-of (format nil "* One~%one text~%* Two~%** Kept :export:~%kept text~%"))))
      (false (search "one text" latex))
      (true (search "kept text" latex))
      (true (search "\\section{Two}" latex)))
    ;; #+latex_compiler names the program meant
    (true (search "% Intended LaTeX compiler: lualatex"
                  (org-latex-of (format nil "#+latex_compiler: lualatex~%Text~%"))))))

(defun count-matches (part text)
  "How many times PART is in TEXT."
  (loop with start = 0
        for at = (search part text :start2 start)
        while at count t do (setf start (1+ at))))

(defmacro without-landlock (&body body)
  "Run BODY with Landlock taken not to hold a TeX program here (CALL-WITH-LANDLOCK-AS)."
  `(call-with-landlock-as nil (lambda () ,@body)))

(defun call-with-landlock-as (answer function)
  "Call FUNCTION with Landlock taken to hold a TeX program here when ANSWER is
true and not when it is NIL (TUATARA.EXPORT::LATEX-LANDLOCK-P), whatever this
machine can do."
  (sb-int:encapsulate 'tuatara.export::latex-landlock-p 'landlock-as
                      (lambda (old &rest arguments) (declare (ignore old arguments)) answer))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'tuatara.export::latex-landlock-p 'landlock-as)))

(defmacro without-tex-live (&body body)
  "Run BODY as on a machine with no TeX of its own: no kpsewhich on the PATH, and none in TeX Live's directories."
  `(let ((directories tuatara.export::*tex-live-directories*))
     (unwind-protect
          (progn
            ;; the threads of the exports see the value too
            (setf tuatara.export::*tex-live-directories* '())
            (sb-int:encapsulate 'tuatara.io:find-program 'without-tex-live
                                (lambda (function name &rest more)
                                  (and (not (equal name "kpsewhich")) (apply function name more))))
            ,@body)
       (sb-int:unencapsulate 'tuatara.io:find-program 'without-tex-live)
       (setf tuatara.export::*tex-live-directories* directories))))

(defun stand-in-latex (directory name &key fail also)
  "A program NAME in DIRECTORY that does as a LaTeX program does for an export:
writes the file's PDF and log into its -output-directory, or with FAIL a log
with an error and no PDF, ending 1. ALSO, shell lines it runs first, with $out
the output directory and $stem the file's name. Returns its full name."
  (let ((pdf (namestring (merge-pathnames "stand-in.pdf" directory))))
    (unless (probe-file pdf)
      (alexandria:write-byte-vector-into-file (pdf-octets '("Exported page one" "Exported page two")) pdf))
    (put-program
     (merge-pathnames name directory)
     (format nil "#!/bin/sh
for a in \"$@\"; do case \"$a\" in -output-directory=*) out=\"${a#-output-directory=}\";; *.tex) tex=\"$a\";; esac; done
stem=$(basename \"$tex\" .tex)
echo \"~a ran\" >> '~a'
~@[~a~%~]~:[cp '~a' \"$out/$stem.pdf\"; echo 'Output written' > \"$out/$stem.log\"; exit 0~;~*n=$(grep -n nonsense \"$tex\" | head -1 | cut -d: -f1); printf './%s.tex:%s: Undefined control sequence.\\nl.%s Some \\\\nonsense\\n' \"$stem\" \"${n:-1}\" \"${n:-1}\" > \"$out/$stem.log\"; exit 1~]
"
             name (namestring (merge-pathnames "ran.txt" directory)) also fail pdf))))

(defun export-session (file steps &key (width 120) (height 30) cell-pixels)
  "Visit FILE in an editor session and take STEPS in turn, each keys to type
or a function to call, the next once the exports in the background have
ended and the PDFs' views are drawn and done with their other work. Returns
the frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels)))
    ;; M-x lists the commands used lately first: none, as for RUN-KEYS
    (setf tuatara.defaults::*command-history* '())
    (labels ((busy ()
               (or (some #'tuatara.export::pdf-export-p tuatara.runtime:*jobs*)
                   (some #'tuatara.export::note-export-p tuatara.runtime:*jobs*)
                   (some (lambda (b) (let ((view (tuatara.defaults::pdf-view-of b)))
                                       (and view
                                            (or (tuatara.defaults::pdf-view-jobs view)
                                                (tuatara.defaults::pdf-view-text-job view)))))
                         tuatara.defaults::*pdf-views*)
                   (some #'tuatara.defaults::pdf-view-task-p tuatara.runtime:*jobs*)))
             (take (steps start)
               (cond ((and (busy) (< (- (get-internal-real-time) start) (* 30 internal-time-units-per-second)))
                      (sleep 0.02)
                      (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps start))))
                     (steps
                      (queue-test-keys f (list (first steps)))
                      ;; the work it starts begins before the next look
                      (tuatara.frontend.fake:fake-queue-event
                       f (lambda () (take (rest steps) (get-internal-real-time))))))))
      (tuatara.frontend.fake:fake-queue-event f
                                               (lambda ()
                                                 (take (if (listp steps) steps (list steps))
                                                       (get-internal-real-time)))))
    (values f
            (tuatara.command:run-editor f :files (list (namestring file)) :setup #'tuatara.defaults:install-defaults))))

(defun refusal-in (file command)
  "What COMMAND says instead of running, in a session visiting FILE, where it
is not offered by M-x either; NIL when it runs there."
  (let ((said nil))
    (export-session file (list (lambda () (setf said (tuatara.defaults::mode-command-refusal command)))))
    said))

(defun export-command (name)
  "The keys that run the command NAME by M-x."
  (format nil "M-x ~a RET" (rimu-typed name)))

(define-test (latex-export pdf-beside)
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "notes.org" dir))
           (xelatex (stand-in-latex dir "xelatex"))
           (lualatex (stand-in-latex dir "lualatex"))
           (tuatara-user:*latex-engines* (list xelatex lualatex)))
      (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%") file)
      ;; the PDF and the LaTeX beside it, by the first program; the working files kept apart
      (pdf-forget)
      (let ((f (export-session file (export-command "org-export-latex-pdf"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Exporting notes.org to PDF..."))
        (true (tuatara.frontend.fake:fake-frame-showing f "notes.pdf (xelatex)"))
        (true (probe-file (merge-pathnames "notes.pdf" dir)))
        (true (search "\\section{One}" (alexandria:read-file-into-string (merge-pathnames "notes.tex" dir))))
        (false (probe-file (merge-pathnames "notes.aux" dir)))
        (false (probe-file (merge-pathnames "notes.log" dir)))
        ;; not shown
        (false (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2")))
      ;; the first program failing, the next makes it, and that is said
      (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex-broken" :fail t) lualatex)))
        (delete-file (merge-pathnames "notes.pdf" dir))
        (let ((f (export-session file (export-command "org-export-latex-pdf"))))
          (true (tuatara.frontend.fake:fake-frame-showing f "(lualatex; xelatex-broken failed)"))
          (true (probe-file (merge-pathnames "notes.pdf" dir)))))
      ;; every program failing: what they said, in *LaTeX errors*, each error at the Org line it comes from
      (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex-broken" :fail t)))
            (file (merge-pathnames "broken.org" dir)))
        (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%Some \\nonsense here~%") file)
        (multiple-value-bind (f)
            (export-session file (list (export-command "org-export-latex-pdf")
                                       (lambda () (tuatara.defaults::pop-to-buffer (tuatara.buffer:find-buffer "*LaTeX errors*")))
                                       "n")
                            :width 200)
          (true (tuatara.frontend.fake:fake-frame-showing
                 f "Could not export broken.org to PDF: xelatex-broken failed (broken.org:4: Undefined control sequence.)"))
          (let* ((errors (tuatara.buffer:find-buffer "*LaTeX errors*"))
                 (text (tuatara.buffer:buffer-string errors)))
            (true (search "  broken.org:4: Undefined control sequence." text))
            (true (search "    | Some \\nonsense here" text))
            ;; a list of the errors under the program's name, each one entry on all its lines; n goes to the first
            (is equal '(:engine "xelatex-broken")
                (tuatara.defaults::list-entry-at errors (tuatara.buffer:buffer-goto-line errors 2)))
            (let ((entry (tuatara.defaults::list-entry-at errors (tuatara.buffer:buffer-goto-line errors 3))))
              (is eq :error (first entry))
              (is eq entry (tuatara.defaults::list-entry-at errors (tuatara.buffer:buffer-goto-line errors 4))))
            (is = 3 (tuatara.buffer:buffer-line-number errors (tuatara.buffer:buffer-point errors)))
            (true (eq 'tuatara.defaults::list-visit (list-key-binding 'latex-errors-mode "RET")))))
        ;; RET on the error shows the line of the note it comes from
        (multiple-value-bind (f editor)
            (export-session file (list (export-command "org-export-latex-pdf")
                                       (lambda () (tuatara.defaults::pop-to-buffer (tuatara.buffer:find-buffer "*LaTeX errors*")))
                                       "n RET")
                            :width 200)
          (declare (ignore f))
          (is string= "broken.org" (current-name editor))
          (is = 3
              (tuatara.buffer:buffer-line-number (tuatara.buffer:find-buffer "broken.org") (session-point editor)))))
      ;; no program at all: said, nothing started
      (let ((tuatara-user:*latex-engines* (list "no-such-latex-program")))
        (let ((f (export-session file (export-command "org-export-latex-pdf") :width 200)))
          (true (tuatara.frontend.fake:fake-frame-showing f "none of no-such-latex-program was found on the PATH or in TeX Live")))))))

(define-test (latex-export shown-and-read-again)
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "notes.org" dir))
           (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file (format nil "* One~%Text~%") file)
      ;; a wide screen: the PDF down the right side, the focus staying in the Org file
      (pdf-forget)
      (multiple-value-bind (f editor) (export-session file (export-command "org-export-latex-pdf-buffer") :width 200
                                                                                                      :cell-pixels '(10 20))
        (let ((windows (tuatara.command:editor-windows editor)))
          (is = 2 (length windows))
          (is string= "notes.org"
              (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (is string= "notes.pdf" (tuatara.buffer:buffer-name (tuatara.display:window-buffer (second windows))))
          (true (> (tuatara.display:area-left (second windows)) 0)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2")))
      ;; a narrow screen: the PDF alone on it
      (pdf-forget)
      (multiple-value-bind (f editor) (export-session file (export-command "org-export-latex-pdf-buffer") :width 100
                                                                                                      :cell-pixels '(10 20))
        (declare (ignore f))
        (is = 1 (length (tuatara.command:editor-windows editor)))
        (is string= "notes.pdf"
            (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      ;; exported again: the view shown reads the new PDF, at the same page
      (pdf-forget)
      (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
        (multiple-value-bind (f editor)
            (export-session file (list (export-command "org-export-latex-pdf-buffer")
                                       (lambda ()
                                         ;; the stand-in's PDF made anew with three pages
                                         (alexandria:write-byte-vector-into-file
                                          (pdf-octets '("New one" "New two" "New three"))
                                          (merge-pathnames "stand-in.pdf" dir)
                                          :if-exists :supersede))
                                       (export-command "org-export-latex-pdf"))
                            :width 200 :cell-pixels '(10 20))
          (declare (ignore editor))
          (let ((view (some #'tuatara.defaults::pdf-view-of tuatara.defaults::*pdf-views*)))
            (true view)
            (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 3"))))))))

(define-modal-test (latex-export not-exported)
  (with-test-directory (dir)
    (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      ;; a file that is neither Org nor LaTeX
      (let ((file (merge-pathnames "notes.txt" dir)))
        (alexandria:write-string-into-file "Text" file)
        (is equal "org-export-latex-pdf works in Org files only"
            (refusal-in file 'tuatara.export::org-export-latex-pdf))
        (is equal "latex-export-pdf works in LaTeX files only"
            (refusal-in file 'tuatara.export::latex-export-pdf)))
      ;; a file opened safely: nothing run
      (let ((file (merge-pathnames "evidence.org" dir))
            (tuatara-user:*untrusted-directories* (list (namestring dir))))
        (alexandria:write-string-into-file "* Evidence" file)
        (is equal "org-export-latex-pdf works in Org files only"
            (refusal-in file 'tuatara.export::org-export-latex-pdf))
        ;; and called all the same, nothing run
        (export-session file (list (lambda () (tuatara.export::start-latex-export :file))))
        (false (probe-file (merge-pathnames "ran.txt" dir))))
      ;; a LaTeX file with changes: saved first, then made into a PDF from what was saved
      (let ((file (merge-pathnames "paper.tex" dir)))
        (alexandria:write-string-into-file "\\documentclass{article}" file)
        (let ((f (export-session file (list "g e o x C-g" (export-command "latex-export-pdf")))))
          (true (tuatara.frontend.fake:fake-frame-showing f "Compiling paper.tex to PDF..."))
          (true (tuatara.frontend.fake:fake-frame-showing f "paper.pdf (xelatex)"))
          (true (search "x" (alexandria:read-file-into-string file) :start2 20))
          (true (probe-file (merge-pathnames "paper.pdf" dir))))))))

(define-test (latex-export tex-live-directories)
  (with-test-directory (dir)
    ;; a release of TeX Live the PATH does not have: the newest one with the program is used
    (let* ((root (namestring (merge-pathnames "texlive/" dir)))
           (old (ensure-directories-exist (merge-pathnames "texlive/2024/bin/x86_64-linux/" dir)))
           (new (ensure-directories-exist (merge-pathnames "texlive/2026/bin/x86_64-linux/" dir)))
           (tuatara.export::*tex-live-directories* (list "/nonexistent/texlive/" root))
           (tuatara-user:*latex-engines* (list "tuatara-test-xelatex" "tuatara-test-lualatex")))
      (declare (ignore old))
      (stand-in-latex (merge-pathnames "texlive/2024/bin/x86_64-linux/" dir) "tuatara-test-xelatex")
      (stand-in-latex new "tuatara-test-xelatex")
      (stand-in-latex (merge-pathnames "texlive/2024/bin/x86_64-linux/" dir) "tuatara-test-lualatex")
      (is equal (list (cons "tuatara-test-xelatex" (namestring (merge-pathnames "tuatara-test-xelatex" new)))
                      (cons "tuatara-test-lualatex"
                            (namestring (merge-pathnames "texlive/2024/bin/x86_64-linux/tuatara-test-lualatex" dir))))
          (tuatara.export::latex-engines-found))
      ;; a full path is taken as it is, never looked for elsewhere
      (let ((tuatara-user:*latex-engines* (list "/nonexistent/tuatara-test-xelatex")))
        (is equal '() (tuatara.export::latex-engines-found))))))

(define-test (latex-export enhanced)
  (with-test-directory (dir)
    (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      ;; an Org file: its PDF, as the compatible export makes it so far
      (let ((file (merge-pathnames "notes.org" dir)))
        (alexandria:write-string-into-file (format nil "* One~%Text~%") file)
        (let ((f (export-session file (export-command "org-export-latex-pdf-enhanced"))))
          (true (tuatara.frontend.fake:fake-frame-showing f "notes.pdf (xelatex)"))
          (true (probe-file (merge-pathnames "notes.pdf" dir)))))
      ;; a LaTeX file: for the compatible export only
      (let ((file (merge-pathnames "paper.tex" dir)))
        (alexandria:write-string-into-file "\\documentclass{article}" file)
        (is equal "org-export-latex-pdf-enhanced works in Org files only"
            (refusal-in file 'tuatara.export::org-export-latex-pdf-enhanced))
        (is equal nil (refusal-in file 'tuatara.export::latex-export-pdf))
        (false (probe-file (merge-pathnames "paper.pdf" dir)))))))

(define-test (latex-export styles)
  ;; the places of a style: values, values as written, files' full names, parts kept or left out
  (let ((field (lambda (name way)
                 (cond ((string= name "title") (if (eq way :raw) "A & B" "A \\& B"))
                       ((string= name "logo") (and (eq way :path) "/full/logo.png"))
                       ((string= name "empty") "")
                       (t nil)))))
    (is string= "\\title{A \\& B} raw A & B {/full/logo.png}"
        (tuatara.defaults::fill-latex-template "\\title{{{{title}}}} raw {{{title:raw}}} {{{{logo:path}}}}" field))
    (is string= "[yes][none]" (tuatara.defaults::fill-latex-template
                               "{{{#title}}}[yes]{{{/title}}}{{{#empty}}}[empty]{{{/empty}}}{{{^missing}}}[none]{{{/missing}}}{{{#missing}}}[no]{{{/missing}}}"
                               field))
    ;; a brace before a place, and braces that are no place, stay braces
    (is string= "\\a{x}{ {{y}} }" (tuatara.defaults::fill-latex-template "\\a{x}{ {{y}} }" field)))
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "survey.org" dir)))
           (text (format nil "#+title: Report~%#+template: ~a~%#+organisation: Example Ltd~%#+reference: REF-1~%#+status: Draft~%#+copy_to: Ann~%#+copy_to: Bo~%* Findings~%Text~%#+begin_signature~%Town 2026-10-04~%Ann - Lead~%#+end_signature~%* Appendix: Terms :appendix:~%Words~%"
                         (report-template))))
      ;; the enhanced export takes the style: cover, facts, signature, annexes, the tag not printed
      (let ((latex (org-latex-of text :file file :enhanced t)))
        (true (search "Example Ltd" latex))
        (true (search "\\MakeUppercase{Report}" latex))
        (true (search "Title & Report REF-1 & \\textbf{Draft}" latex))
        (true (search "Copies to & Ann\\newline Bo" latex))
        (true (search "\\begin{signature}" latex))
        (true (search (format nil "\\appendix~%\\section{Appendix: Terms}") latex))
        (false (search "\\textsc{appendix}" latex))
        (false (search "includegraphics" latex)))
      ;; the export as Org makes it never takes a style, nor begins annexes
      (let ((latex (org-latex-of text :file file)))
        (false (search "Example Ltd" latex))
        (false (search "\\appendix" latex))
        (true (search "\\textsc{appendix}" latex)))
      ;; a template of your own by name, in latex-templates/ of the configuration directory, before a built-in one;
      ;; #+latex_style: is the same keyword's older name
      (let ((old (uiop:getenv "XDG_CONFIG_HOME"))
            (named (format nil "#+organisation: Example Ltd~%~~a: report~%Text~%")))
        (unwind-protect
             (progn
               (sb-posix:setenv "XDG_CONFIG_HOME" (namestring dir) 1)
               (ensure-directories-exist (merge-pathnames "tuatara/latex-templates/" dir))
               (alexandria:write-string-into-file "MINE {{{organisation}}} {{{body}}}"
                                                  (merge-pathnames "tuatara/latex-templates/report.tex" dir))
               (dolist (keyword '("#+template" "#+latex_template" "#+latex_style"))
                 (true (uiop:string-prefix-p "MINE Example Ltd"
                                             (org-latex-of (format nil named keyword)
                                                           :file file
                                                           :enhanced t))))
               (alexandria:write-string-into-file "ARTICLE OF MINE [{{{latex_class:raw}}}] {{{body}}}"
                                                  (merge-pathnames "tuatara/latex-templates/article.tex" dir))
               (true (uiop:string-prefix-p "ARTICLE OF MINE"
                                           (org-latex-of (format nil "Text~%")
                                                         :file file
                                                         :enhanced t)))
               ;; by path: from the note's directory, or ~
               (ensure-directories-exist (merge-pathnames "templates/" dir))
               (alexandria:write-string-into-file "FORENSIC {{{reference}}} {{{body}}}"
                                                  (merge-pathnames "templates/forensic.tex" dir))
               (true (uiop:string-prefix-p "FORENSIC R-9" (org-latex-of
                                                           (format nil "#+template: ./templates/forensic.tex~%#+reference: R-9~%Text~%")
                                                           :file file :enhanced t)))
               (let ((home (sb-posix:getenv "HOME")))
                 (unwind-protect
                      (progn (sb-posix:setenv "HOME" (string-right-trim "/" (namestring dir)) 1)
                             (true (uiop:string-prefix-p "FORENSIC" (org-latex-of
                                                                     (format nil "#+template: ~~/templates/forensic.tex~%Text~%")
                                                                     :enhanced t))))
                   (sb-posix:setenv "HOME" home 1)))
               ;; the export as Org makes it takes none of them
               (false (search "FORENSIC" (org-latex-of
                                          (format nil "#+template: ./templates/forensic.tex~%Text~%") :file file)))
               ;; LaTeX's own kinds of document keep the enhanced export's look; a class of your own does not
               (let ((report (org-latex-of (format nil "#+latex_class: report~%* Part~%Text~%")
                                           :file file
                                           :enhanced t)))
                 (true (search "[report]" report))
                 (true (uiop:string-prefix-p "ARTICLE OF MINE" report)))
               (false (search "ARTICLE OF MINE"
                              (org-latex-of (format nil "#+latex_class: myclass~%Text~%")
                                            :file file :enhanced t)))
               ;; a template there is not, by name or by path
               (flet ((said (keyword-line)
                        (handler-case (progn (org-latex-of (format nil "~a~%Text~%" keyword-line) :file file :enhanced t) "")
                          (error (e) (princ-to-string e)))))
                 (true (search "There is no LaTeX template called nosuch (#+template:)" (said "#+template: nosuch")))
                 (true (search "There is no LaTeX template at" (said "#+template: ./gone.tex")))))
          (if old (sb-posix:setenv "XDG_CONFIG_HOME" old 1) (sb-posix:unsetenv "XDG_CONFIG_HOME")))))))

(define-test (latex-export redaction)
  (let ((text (format nil "#+title: Notes on {{{redact(John Otago)}}}~%#+author: {{{protect(Ann Napier)}}}~%* About {{{redact(Bo Raglan)}}}~%Subject {{{redact(Otago, John)}}} met {{{protect(Ann Napier)}}}.~%| User | Host |~%|------+------|~%| {{{redact(user4711)}}} | {{{redact(wks1)}}} |~%")))
    ;; redacted as standard: neither in the LaTeX nor in the PDF's facts, a box as wide as the text in their place
    (let ((latex (org-latex-of text :enhanced t)))
      (dolist (secret '("John Otago" "Bo Raglan" "Otago" "user4711" "wks1"))
        (false (search secret latex)))
      (true (search "\\texorpdfstring{\\redactedbox{nnnnnnnnnnn}}{[redacted]}" latex)) ; Otago, John, its comma and space
      (true (search "\\DeclareRobustCommand{\\redactedbox}" latex))
      (true (search "pdftitle={Notes on [redacted]}" latex))
      ;; protected text is shown as standard
      (true (search "Ann Napier" latex)))
    ;; protect:t hides it too; redact:nil shows what redact marks
    (let ((latex (org-latex-of (format nil "#+options: protect:t redact:nil~%~a" text)
                               :enhanced t)))
      (false (search "Ann Napier" latex))
      (true (search "John Otago" latex)))
    ;; the export as Org makes it does not know them: an error, never the text printed
    (true (search "hides text only in the enhanced export"
                  (handler-case (progn (org-latex-of text) "")
                    (error (e) (princ-to-string e)))))
    ;; with a #+macro: line of your own there, as for Emacs, that is used
    (true (search "[John Otago]" (org-latex-of (format nil "#+macro: redact [$1]~%#+macro: protect $1~%Subject {{{redact(John Otago)}}}~%"))))
    ;; in the enhanced export a #+macro: redact line never takes Tuatara's place
    (false (search "John Otago" (org-latex-of (format nil "#+macro: redact $1~%Subject {{{redact(John Otago)}}}~%")
                                             :enhanced t)))))

(define-test (latex-export short-hiding-names)
  ;; R and P, in any case, are redact and protect
  (let* ((text (format nil "#+options: protect:t~%#+title: Notes on {{{R(John Otago)}}}~%Subject {{{r(Bo Raglan)}}} met {{{P(Ann Napier)}}}.~%"))
         (latex (org-latex-of text :enhanced t)))
    (dolist (secret '("John Otago" "Bo Raglan" "Ann Napier"))
      (false (search secret latex)))
    (true (search "pdftitle={Notes on [redacted]}" latex))
    ;; elsewhere, an error, never the text printed
    (true (search "hides text only in the enhanced export"
                  (handler-case (progn (org-latex-of text) "")
                    (error (e) (princ-to-string e)))))
    (is string= "R" (tuatara.export::only-enhanced-macro text))
    ;; found shown elsewhere as the long names are
    (is equal '("Bo Raglan") (mapcar #'second (tuatara.export::redaction-findings
                                           (format nil "Subject {{{R(Bo Raglan)}}}; later Bo Raglan.~%") :org)))
    ;; where Org reads no macros, refused as the long names are
    (true (search "on line 3 is where Org reads no macros"
                  (handler-case (progn (org-latex-of
                                        (format nil "Text~%#+begin_example~%{{{R(Bo Raglan)}}}~%#+end_example~%")
                                        :enhanced t)
                                       "")
                    (error (e) (princ-to-string e)))))))

(define-test (latex-export fitted-tables)
  (flet ((enhanced (text) (org-latex-of text :enhanced t)))
    (let ((wide (format nil "| Key | Command | Description |~%|-----+---------+-------------|~%| SPC , | switch-to-buffer | Switch to another buffer, chosen from the list of buffers open, the last used first in the list |~%| SPC h | scratch-buffer | Open or return to the scratch buffer, where Lisp can be tried out and notes taken |~%")))
      ;; wider than the text: as wide as the text, the column of words wrapping, the header bold and again on each page
      (let ((latex (enhanced wide)))
        (true (search "\\begin{xltabular}{\\textwidth}{@{}l l >{\\raggedright\\arraybackslash\\hsize=1.000\\hsize}X@{}}" latex))
        (true (search (format nil "\\toprule~%\\textbf{Key} & \\textbf{Command} & \\textbf{Description}\\\\~%\\midrule~%\\endhead") latex))
        (true (search (format nil "\\bottomrule~%\\end{xltabular}") latex))
        (true (search "\\usepackage{xltabular}" latex)))
      ;; laid out by its own #+attr_latex: as it says
      (let ((latex (enhanced (format nil "#+attr_latex: :environment tabularx :width \\textwidth :align lXX~%~a" wide))))
        (true (search "\\begin{tabularx}{\\textwidth}{lXX}" latex))
        (false (search "xltabular}{" latex)))
      ;; the export as Org makes it: as Org lays it out
      (true (search "\\begin{tabular}{lll}" (org-latex-of wide))))
    ;; narrow enough: as wide as it is, numbers to the right, no header without a rule under it
    (let ((latex (enhanced (format nil "| Tool | 1.2 |~%| Other | 3.4 |~%"))))
      (true (search "\\begin{longtable}{@{}l r@{}}" latex))
      (false (search "\\endhead" latex)))
    ;; too wide with nothing to wrap: smaller type
    (let ((latex (enhanced (format nil "| ~a | ~a | ~a |~%" (make-string 30 :initial-element #\a)
                                   (make-string 30 :initial-element #\b) (make-string 30 :initial-element #\c)))))
      (true (search (format nil "{\\footnotesize~%\\begin{longtable}") latex)))))

(define-test (latex-export lists-blocks-underscores)
  (let ((text (format nil "Asked:~%a) Days from home.~%b) Days abroad.~%~%#+attr_latex: :columns 2 :font \\small~%#+begin_example~%Logon  08:07~%Logoff 17:32~%#+end_example~%~%Event login_success and x_{2}.~%")))
    ;; the enhanced export: a) b) as written, a block in two columns, an underscore in a word kept
    (let ((latex (org-latex-of text :enhanced t)))
      (true (search (format nil "\\begin{enumerate}~%\\renewcommand{\\labelenumi}{\\alph{enumi})}") latex))
      (true (search "\\item Days from home." latex))
      (true (search (format nil "{\\small~%\\begin{multicols}{2}~%\\begin{Verbatim}") latex))
      (true (search "login\\_success" latex))
      (true (search "x\\textsubscript{2}" latex)))
    ;; the export as Org makes it: a) is text, the block as it is, _success a subscript, as Org has them
    (let ((latex (org-latex-of text)))
      (false (search "\\begin{enumerate}" latex))
      (false (search "multicols" latex))
      (true (search "login\\textsubscript{success}" latex)))
    ;; #+options: ^:t in the enhanced export: subscripts as Org reads them
    (true (search "login\\textsubscript{success}"
                  (org-latex-of (format nil "#+options: ^:t~%~a" text) :enhanced t)))))

(define-test (latex-export latex-only)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "notes.org" dir))
          ;; no LaTeX program needed to write LaTeX
          (tuatara-user:*latex-engines* (list "no-such-latex-program")))
      (alexandria:write-string-into-file (format nil "#+template: ~a~%* One~%Text~%" (report-template)) file)
      (let ((f (export-session file (export-command "org-export-latex"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Exporting notes.org to LaTeX..."))
        (true (tuatara.frontend.fake:fake-frame-showing f "notes.tex"))
        (true (search "\\section{One}" (alexandria:read-file-into-string (merge-pathnames "notes.tex" dir))))
        ;; as Org writes it: no style
        (false (search "Appendices" (alexandria:read-file-into-string (merge-pathnames "notes.tex" dir))))
        (false (probe-file (merge-pathnames "notes.pdf" dir))))
      (export-session file (export-command "org-export-latex-enhanced"))
      (true (search "Appendices" (alexandria:read-file-into-string (merge-pathnames "notes.tex" dir))))
      (false (probe-file (merge-pathnames "notes.pdf" dir))))))

;; what is said of a PDF made: each part only when there is something to say, none taking another's place
(define-test (latex-export pdf-written-words)
  (let ((job (tuatara.export::make-pdf-export nil "/srv/notes.org" :org :file nil nil nil)))
    (setf (tuatara.export::pdf-export-pdf job) "/srv/notes.pdf"
          (tuatara.export::pdf-export-engine job) "xelatex"
          (tuatara.export::pdf-export-started job) (- (get-internal-real-time) (* 3 internal-time-units-per-second)))
    (let ((words (tuatara.export::pdf-written-words job)))
      (true (search "/srv/notes.pdf (xelatex) in " words))
      (true (alexandria:ends-with-subseq "seconds" words)))
    (setf (tuatara.export::export-job-delivered job) (list "/srv/out/notes.pdf"))
    (true (alexandria:ends-with-subseq "seconds; copied to /srv/out/notes.pdf"
                                       (tuatara.export::pdf-written-words job)))
    (setf (tuatara.export::pdf-export-errors job) (list (list "biber")))
    (true (search "seconds; biber failed: *LaTeX errors* has what it said; copied to /srv/out/notes.pdf"
                  (tuatara.export::pdf-written-words job)))
    (setf (tuatara.export::export-job-delivered job) '()
          (tuatara.export::pdf-export-errors job) (list (list "biber") (list "makeindex")))
    (true (alexandria:ends-with-subseq "seconds; biber and makeindex failed: *LaTeX errors* has what they said"
                                       (tuatara.export::pdf-written-words job)))))

(define-test (latex-export latex-link-to-nothing-said)
  ;; a link to a heading or id the note does not have keeps its words, and is said after the export
  (multiple-value-bind (latex output notes)
      (org-latex-of (format nil "* Here~%See [[*Here]], [[*Missing one]] and [[id:0000-none]].~%"))
    (declare (ignore output))
    (true (search "Missing one" latex))
    (false (search "*Missing one" latex))
    (is equal '("[[*Missing one]] leads to nothing in the document: written as its words"
                "[[id:0000-none]] leads to nothing in the document: written as its words")
        notes)))

(define-test (latex-export enhanced-said)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "survey.org" dir))
          (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file (format nil "* One~%Subject {{{redact(Bo Raglan)}}}.~%") file)
      ;; the export as Org makes it, on a note hiding names: said at once, with the enhanced command for it
      (let ((f (export-session file (export-command "org-export-latex-pdf-buffer") :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing
               f "survey.org hides text with {{{redact(...)}}}, which only the enhanced export does: M-x org-export-latex-pdf-enhanced-buffer"))
        (false (probe-file (merge-pathnames "survey.tex" dir)))))))

(define-test (latex-export part-looked-through-alone)
  ;; a subtree exported alone is refused only for what it hides itself, and asked about only for what it shows
  (with-test-directory (dir)
    (let ((file (merge-pathnames "survey.org" dir))
          (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file
       (format nil "* One~%Plain words.~%* Two~%Subject {{{redact(Bo Raglan)}}}.~%") file)
      (let ((f (export-session file (list "C-u" (export-command "org-export-latex-pdf")) :width 200)))
        (false (tuatara.frontend.fake:fake-frame-showing f "which only the enhanced export does"))
        (true (probe-file (merge-pathnames "survey.pdf" dir))))
      ;; the name it hides shown in the second subtree, not in the first: the first made without a question
      (alexandria:write-string-into-file
       (format nil "* One~%Plain words.~%* Two~%Subject {{{redact(Bo Raglan)}}}, then Bo Raglan.~%") file
       :if-exists :supersede)
      (delete-file (merge-pathnames "survey.pdf" dir))
      (export-session file (list "C-u" (export-command "org-export-latex-pdf-enhanced")) :width 200)
      (false (tuatara.buffer:find-buffer "*Redactions*"))
      (true (probe-file (merge-pathnames "survey.pdf" dir))))))

(define-test (latex-export error-in-a-file-of-the-same-name)
  ;; an error in sub/note.tex is not put in note.tex: a name from the root is compared whole
  (let ((job (tuatara.export::make-pdf-export nil "/d/note.tex" :latex nil nil nil nil)))
    (setf (tuatara.export::pdf-export-tex job) "/d/note.tex")
    (is equal '("/d/note.tex" 4) (multiple-value-list (tuatara.export::error-place job '(:file "/d/note.tex" :line 4))))
    (is equal '("/d/note.tex" 4) (multiple-value-list (tuatara.export::error-place job '(:file "./note.tex" :line 4))))
    (false (tuatara.export::error-place job '(:file "/d/sub/note.tex" :line 4)))))

(define-test (latex-export cover-title-and-copy)
  ;; the report's cover and facts take #+front_title:, the contents #+title:
  (let ((latex (org-latex-of
                (format nil
                        "#+title: Mock Report~%#+front_title: Report~%#+template: ~a~%#+reference: R-1~%* One~%"
                        (report-template))
                :enhanced t)))
    (true (search "\\MakeUppercase{Report}" latex))
    (true (search "Title & Report R-1" latex))
    (true (search "\\contentsline{section}{Mock Report}" latex)))
  ;; M-x export-template-copy-latex: a built-in template copied into your own, and visited
  (with-test-directory (dir)
    (let ((old (uiop:getenv "XDG_CONFIG_HOME"))
          (file (merge-pathnames "note.org" dir)))
      (alexandria:write-string-into-file "Text" file)
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_CONFIG_HOME" (namestring dir) 1)
             (multiple-value-bind (f editor)
                 (export-session file
                                 "M-x e x p o r t - t e m p l a t e - c o p y - l a t e x RET a r t i c l e RET"
                                 :width 200)
               (let ((copy (merge-pathnames "tuatara/latex-templates/article.tex" dir)))
                 (true (probe-file copy))
                 (is string= (tuatara.defaults::find-latex-template "article" :built-in t)
                     (alexandria:read-file-into-string copy))
                 (is string= "article.tex" (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Copied the export template article.tex to"))
                 ;; a copy of yours is visited, never written over
                 (alexandria:write-string-into-file "mine" copy :if-exists :supersede)
                 (forget-file-buffers)
                 (true (tuatara.frontend.fake:fake-frame-showing
                        (export-session file
                                        "M-x e x p o r t - t e m p l a t e - c o p y - l a t e x RET a r t i c l e RET"
                                        :width 200)
                        "is yours already"))
                 (is string= "mine" (alexandria:read-file-into-string copy)))))
        (if old (sb-posix:setenv "XDG_CONFIG_HOME" old 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))))))

(define-test (latex-export code-wrapped-and-coloured)
  (true (tuatara.syntax::own-grammar-p "elisp") "elisp grammar not built: run tools/grammars.sh in this tree")
  (let ((text (format nil "#+begin_src emacs-lisp~%(defun hello () \"A string\")~%#+end_src~%~%#+begin_example~%path\\to{x}~%#+end_example~%")))
    ;; the enhanced export: lines that break at the margin, the code in its colours, the rest as written
    (let ((latex (org-latex-of text :enhanced t)))
      (true (search "\\begin{Verbatim}[breaklines,breakautoindent=false,breakindent=1em,breakafter=/-.\\,;:=,commandchars=\\\\\\{\\}]" latex))
      (true (search "\\usepackage{fvextra}" latex))
      (true (search "\\color[HTML]{" latex))
      (true (search "defun" latex))
      (true (search "path\\char92{}to\\char123{}x\\char125{}" latex)))
    ;; the export as Org makes it: verbatim, no colour
    (let ((latex (org-latex-of text)))
      (true (search (format nil "\\begin{verbatim}~%(defun hello () \"A string\")~%\\end{verbatim}") latex))
      (false (search "\\color[HTML]" latex))))
  ;; a face's colour under a theme not in force
  (true (tuatara.display:colour-hex (tuatara.display:face-attribute-in-theme :keyword :fg 'tuatara.defaults::ao-light)))
  (false (tuatara.display:face-attribute-in-theme :keyword :fg 'tuatara.defaults::plain)))

(define-test (latex-export fonts-and-fallbacks)
  (let* ((installed (loop for name being the hash-values of (tuatara.defaults::installed-font-families) collect name))
         (latin (or (find "Cantarell" installed :test #'string-equal) (first installed)))
         (tuatara.defaults::*latex-main-font* latin)
         (tuatara.defaults::*latex-sans-font* latin)
         (tuatara.defaults::*latex-mono-font* latin))
    (when latin
      ;; a note that sets no look of its own: the article style, its fonts chosen
      (destructuring-bind (&key latex missing &allow-other-keys)
          (tuatara.defaults::org-latex-parts (format nil "* One~%Done ✓ and a hieroglyph 𓀀.~%") :enhanced t)
        (true (search "\\usepackage{parskip}" latex))
        (true (search (format nil "\\setmainfont{~a}" latin) latex))
        ;; the code font's ligatures off: :: and // are copied from the PDF as written
        (true (search (format nil "\\setmonofont[Scale=MatchLowercase,Contextuals=NoAlternate,Ligatures=NoCommon]{~a}" latin) latex))
        ;; a character the fonts lack: in a font that has it, or named as missing; never both
        (dolist (c (list (code-char #x2713) (code-char #x13000)))
          (let ((wrapped (search (format nil "{}~c}" c) latex))
                (named (assoc c missing))
                (has (tuatara.defaults::characters-have-p (tuatara.defaults::font-characters latin) (char-code c))))
            ;; one the font has is left as it is; else it is in a font that has it, or named as missing
            (if has
                (false (or wrapped named))
                (progn (true (or wrapped named))
                       (false (and wrapped named))))))
        ;; the hieroglyph's place: the line of the LaTeX it is on
        (let ((entry (assoc (code-char #x13000) missing)))
          (when entry
            (true (search "hieroglyph" (nth (1- (cdr entry)) (uiop:split-string latex :separator '(#\Newline)))))))))
    ;; a note with a look of its own (#+latex_header): Org's layout, fonts as it sets them
    (let ((latex (org-latex-of (format nil "#+latex_header: \\usepackage{x}~%Text~%")
                               :enhanced t)))
      (false (search "\\usepackage{parskip}" latex))
      (false (search "\\setmainfont" latex)))
    ;; the export as Org makes it: no chosen fonts, no fallbacks
    (let ((latex (org-latex-of (format nil "Done ✓~%"))))
      (false (search "\\setmainfont" latex))
      (false (search "tuataraFallback" latex)))))

(define-test (latex-export font-own-names)
  ;; a font by the name it gives itself, not one fontconfig's rules put before it
  (is string= "STIX Two Text" (tuatara.defaults::own-family "STIX,STIX Two Text" "en"))
  (is string= "STIX Two Text" (tuatara.defaults::own-family "STIX,STIX Two Text,STIX Two Text Medium" "en,en"))
  (is string= "DejaVu Math TeX Gyre" (tuatara.defaults::own-family "DejaVu Serif,DejaVu Math TeX Gyre" "en"))
  (is string= "Noto Sans" (tuatara.defaults::own-family "Noto Sans" "en"))
  (is string= "Noto Sans" (tuatara.defaults::own-family "Noto Sans" "")))

(define-test (latex-export pictures-made-png-rows-and-sum)
  ;; a picture of several stored blocks, rows across their edges: its rows as they were, each after its filter, and
  ;; the zlib sum of them
  (let* ((width 300) (height 250) (row (* width 4))
         (pixels (let ((p (make-array (* row height) :element-type '(unsigned-byte 8))))
                   (dotimes (i (length p) p) (setf (aref p i) (mod (* i 7) 256)))))
         (png (tuatara.defaults::png-octets (tuatara.frontend:make-image width height 4 pixels)))
         (z-length (tuatara.text:octets-integer png 33 4 :big-endian t))
         (raw (tuatara.io:inflate png :start 43 :end (+ 41 z-length -4)))
         (expected (let ((e (make-array (* height (1+ row)) :element-type '(unsigned-byte 8) :initial-element 0)))
                     (dotimes (y height e)
                       (replace e pixels :start1 (1+ (* y (1+ row))) :start2 (* y row) :end2 (* (1+ y) row))))))
    (is equalp expected raw)
    (is = (let ((a 1) (b 0))
            (loop for octet across expected do (setf a (mod (+ a octet) 65521) b (mod (+ b a) 65521)))
            (logior (ash b 16) a))
        (tuatara.text:octets-integer png (+ 41 z-length -4) 4 :big-endian t))))

(define-test (latex-export pictures-made-png)
  ;; the PNG written: its signature, its header's size and kind, the chunks' checks
  (let* ((image (tuatara.frontend:make-image 2 1 3 (make-array 6
                                                               :element-type '(unsigned-byte 8)
                                                               :initial-contents '(255 0 0 0 255 0))))
         (png (tuatara.defaults::png-octets image)))
    (is equalp #(137 80 78 71 13 10 26 10) (subseq png 0 8))
    (is equalp #(0 0 0 2 0 0 0 1 8 2) (subseq png 16 26))
    (is = (tuatara.defaults::crc32 png 12 29)
        (tuatara.text:octets-integer png 29 4 :big-endian t)))
  (with-test-directory (dir)
    (alexandria:write-string-into-file
     "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\"><rect width=\"40\" height=\"20\" fill=\"#3a6ea5\"/></svg>"
     (merge-pathnames "drawing.svg" dir))
    (alexandria:write-string-into-file "not a picture" (merge-pathnames "broken.svg" dir))
    (alexandria:write-byte-vector-into-file *tiny-png* (merge-pathnames "photo.png" dir) :if-exists :supersede)
    (let ((file (namestring (merge-pathnames "notes.org" dir)))
          (text (format nil "[[file:drawing.svg]]~%~%[[file:photo.png]]~%~%[[file:broken.svg]]~%")))
      (multiple-value-bind (latex named notes)
          (org-latex-of text :file file :enhanced t)
        (declare (ignore named))
        ;; a PNG or the like as it is; a drawing made into a PNG in the cache, drawn for print
        (true (search (format nil "{~a}" (namestring (merge-pathnames "photo.png" dir))) latex))
        (let* ((at (search "latex/pictures/" latex))
               (png (and at (subseq latex (position #\{ latex :end at :from-end t) (position #\} latex :start at)))))
          (true png)
          (when png
            (let ((octets (alexandria:read-file-into-byte-vector (subseq png 1))))
              (is equalp #(137 80 78 71) (subseq octets 0 4))
              ;; 40 pixels wide drawn at 300 dots an inch, not at its own size
              (true (> (tuatara.text:octets-integer octets 18 2 :big-endian t) 40)))))
        ;; one that is no picture: its name in a frame, and why said
        (true (search "\\fbox{\\texttt{broken.svg}}" latex))
        (true (some (lambda (n) (search "broken.svg is no picture" n)) notes)))
      ;; the export as Org makes it: a drawing is a link, as Org has it
      (false (search "latex/pictures/" (org-latex-of text :file file))))))

(define-modal-test (latex-export part-alone)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "notes.org" dir))
          (tuatara-user:*latex-engines* (list "no-such-latex-program")))
      (alexandria:write-string-into-file
       (format nil "#+title: Whole~%#+options: toc:nil~%* First~%first text~%* Second~%:PROPERTIES:~%:EXPORT_FILE_NAME: second~%:END:~%second text~%Some \\nonsense~%") file)
      ;; C-u: the subtree at point alone, its headline the title, its file name its own
      (export-session file (list "M-> C-u" (export-command "org-export-latex")))
      (let ((latex (alexandria:read-file-into-string (merge-pathnames "second.tex" dir))))
        (true (search "\\title{Second}" latex))
        (true (search "second text" latex))
        (false (search "first text" latex))
        ;; the document's options still hold
        (false (search "\\tableofcontents" latex)))
      ;; an error in a part alone is told at the line of the file it is on
      (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex-broken" :fail t))))
        (let ((f (export-session file (list "M-> C-u" (export-command "org-export-latex-pdf")) :width 220)))
          (true (tuatara.frontend.fake:fake-frame-showing f "notes.org:10: Undefined control sequence."))
          ;; with the line of the file it is on, as written
          (true (tuatara.frontend.fake:fake-frame-showing f "| Some \\nonsense"))))
      ;; a selection alone: the lines it is on, under the document's keywords
      (export-session file (list "g g j j C-SPC j j" (export-command "org-export-latex")))
      (let ((latex (alexandria:read-file-into-string (merge-pathnames "notes.tex" dir))))
        (true (search "first text" latex))
        (false (search "second text" latex))
        (true (search "\\title{Whole}" latex))))))

(define-test (latex-export hidden-where-it-cannot-be)
  (flet ((refusal (text &rest keys)
           (handler-case (progn (apply #'org-latex-of text :enhanced t keys) nil)
             (error (e) (princ-to-string e)))))
    ;; where Org reads no macros: refused, the line named
    (true (search "{{{redact(...)}}} on line 3 is where Org reads no macros"
                  (refusal (format nil "* One~%#+begin_src sh~%echo {{{redact(John Otago)}}}~%#+end_src~%"))))
    (true (search "on line 2" (refusal (format nil "Text~%See =code {{{redact(John Otago)}}}= here.~%"))))
    (true (search "on line 1" (refusal (format nil "[[https://x.example/{{{redact(John Otago)}}}][a link]]~%"))))
    (true (search "on line 2" (refusal (format nil "Text~%#+latex: \\textbf{{{{redact(John Otago)}}}}~%"))))
    (true (search "on line 1" (refusal (format nil "#+latex_header: % {{{redact(John Otago)}}}~%Text~%"))))
    ;; a style printing a keyword as written (report's logo, a file's name); one it prints as Org text is let be
    (true (search "#+logo: holds {{{redact(...)}}}"
                  (refusal (format nil
                                   "#+template: ~a~%#+reference: {{{redact(R-1)}}}~%#+logo: {{{redact(x)}}}.png~%Text~%"
                                   (report-template)))))
    (false (refusal (format nil "#+template: ~a~%#+reference: {{{redact(R-1)}}}~%Text~%" (report-template))))
    ;; where it works: in text, tables, headlines, and a keyword printed as Org text
    (false (refusal (format nil "#+title: About {{{redact(Bo)}}}~%* {{{redact(Bo)}}}~%Text {{{redact(Bo)}}}~%| {{{redact(Bo)}}} |~%")))
    ;; protect shown (protect:nil, as standard): nothing hidden, nothing refused, in a block too
    (false (refusal (format nil "#+begin_src sh~%echo {{{protect(Ann)}}}~%#+end_src~%")))
    (true (search "on line 3"
            (refusal (format nil "#+options: protect:t~%#+begin_src sh~%echo {{{protect(Ann)}}}~%#+end_src~%"))))
    ;; a part alone: the line of the whole file
    (true (search "on line 12"
            (refusal (format nil "#+begin_example~%{{{redact(Bo)}}}~%#+end_example~%") :lines (vector 11 12 13))))))

(define-test (latex-export redactions-read-back)
  ;; hidden text is written one way and read back by the one pattern: as plain
  ;; words for the Word document's titles, as as many letters for a table's width
  (let* ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-latex "" nil nil))
         (hidden (tuatara.defaults::org-export-redaction "redact" "Bo Raglan")))
    (false (search "Bo Raglan" hidden))
    (is equalp (list hidden #("9"))
        (multiple-value-list (cl-ppcre:scan-to-strings tuatara.defaults::*org-redaction-scanner* hidden)))
    (is string= "About [redacted]" (tuatara.defaults::office-plain-title (concatenate 'string "About " hidden)))
    (is string= "About nnnnnnnnn" (tuatara.defaults::org-export-visible-text (concatenate 'string "About " hidden)))
    ;; the Word document's part alone
    (is string= "[redacted]" (tuatara.defaults::office-plain-title "@@docx:redacted:3@@"))
    ;; shown when not hidden
    (is string= "Ann Napier" (tuatara.defaults::org-export-redaction "protect" "Ann Napier"))))

(defun take-in-redactions-looks ()
  "Wait for the looks through a file for hidden text to end, at most ten
seconds, and take them in, as the editor does."
  (loop repeat 500
        while (some (lambda (job) (and (tuatara.export::redactions-look-p job) (tuatara.runtime:job-running-p job)))
                    tuatara.runtime:*jobs*)
        do (sleep 0.02))
  (tuatara.runtime:take-in-jobs #'tuatara.export::redactions-look-p))

(define-test (latex-export redactions-looked-for-in-background)
  ;; M-x export-check-redactions leaves the editor at once, the look a job of the note's; the places come when
  ;; it is taken in
  (with-test-directory (dir)
    (let ((file (merge-pathnames "leak.org" dir))
          (gate (sb-thread:make-semaphore))
          (running nil))
      (alexandria:write-string-into-file (format nil "* Survey~%Subject {{{redact(Bo Raglan)}}}.~%~
                                                      Later Bo Raglan wrote.~%")
                                         file)
      (sb-int:encapsulate 'tuatara.export::hidden-spans 'held
                          (lambda (function &rest arguments)
                            (sb-thread:wait-on-semaphore gate :timeout 5)
                            (apply function arguments)))
      (unwind-protect
           (let ((f (export-session file
                                    (list (export-command "export-check-redactions")
                                          (lambda ()
                                            (setf running (find-if (lambda (job)
                                                                     (and (tuatara.export::redactions-look-p job)
                                                                          (tuatara.runtime:job-running-p job)))
                                                                   tuatara.runtime:*jobs*))
                                            (sb-thread:signal-semaphore gate))
                                          #'take-in-redactions-looks)
                                    :width 200)))
             (true running)
             (true (tuatara.frontend.fake:fake-frame-showing f "1 place in leak.org shows text hidden elsewhere"))
             (true (search "Bo Raglan (redact), 1 place:"
                           (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Redactions*")))))
        (sb-int:unencapsulate 'tuatara.export::hidden-spans 'held)))))

(define-test (latex-export formula-drawn-without-a-theme-colour)
  ;; a theme giving the text no colour of its own: the formula drawn black on its white paper, not failed;
  ;; the HTML export of an Org note offered in Org buffers only
  (let* ((pixels (make-array 27 :element-type '(unsigned-byte 8) :initial-element 255))
         (image (progn (fill pixels 0 :start 12 :end 15)
                       (tuatara.frontend:make-image 3 3 3 pixels)))
         (ink (tuatara.export::formula-ink image nil nil 10)))
    (true ink)
    (is equalp #(255 255 255 255) (subseq (tuatara.frontend:image-pixels ink) 0 4))
    (is equalp #(0 0 0 255) (subseq (tuatara.frontend:image-pixels ink) 16 20)))
  (tuatara.export::install-latex-export)
  (true (assoc 'tuatara.export::org-mode
               (gethash 'tuatara.export::org-export-html-externally tuatara.defaults::*mode-commands*))))

(define-test (latex-export redactions-found-by-their-long-word)
  ;; a hidden text of one long word among short ones (a title, an initial) is still looked for word by word
  (flet ((found (text kind) (mapcar #'second (tuatara.export::redaction-findings text kind))))
    (is equal '("Otago") (found (format nil "{{{redact(Dr Otago)}}} said so.~%Later Otago left.~%") :org))
    (is equal '("Otago") (found (format nil "{{{redact(J. Otago)}}} said so.~%Later Otago left.~%") :org))
    (is equal '("Otago") (found (format nil "\\R{Dr Otago} met Otago.~%") :latex))))

(define-test (latex-export redactions-found-however-written)
  ;; a word of a hidden text is found though punctuation is written against it there, and wherever the text
  ;; writes it in another Unicode form, with a character that draws nothing in it, or in LaTeX's own spelling
  (flet ((found (text kind) (mapcar #'second (tuatara.export::redaction-findings text kind))))
    (is equal '("Otago") (found (format nil "{{{redact(Otago: the suspect)}}} was seen.~%Later Otago left.~%") :org))
    (is equal '("Otago") (found (format nil "{{{redact(Otago. Wellington)}}} was seen.~%Later Otago left.~%") :org))
    (is equal '("Otago" "Smith") (found (format nil "\\R{Otago/Smith case} was seen.~%Otago and Smith left.~%")
                                        :latex))
    (is equal '("Pierre") (found (format nil "{{{redact(Jean-Pierre)}}} was seen.~%Later Pierre left.~%") :org))
    (is equal '("otago") (found (format nil "{{{redact(john.otago@example.com)}}} wrote.~%Ask otago.~%") :org))
    (is equal '("Otago") (found (format nil "Dr.{{{redact(Otago)}}} was seen.~%Later Otago left.~%") :org))
    ;; a text beginning with a mark, found by its first word
    (is equal '("@kea-bird") (found (format nil "{{{redact(@kea-bird)}}} wrote.~%Ask @kea-bird.~%") :org))
    ;; another normal form either way, a soft hyphen or a zero-width space inside, a ligature, curly apostrophe
    (is equal (list (format nil "A~csa" (code-char #x30A)))
        (found (format nil "{{{redact(Åsa Berg)}}} was seen.~%Later A~csa left.~%" (code-char #x30A)) :org))
    (is equal '("Åsa")
        (found (format nil "{{{redact(A~csa Berg)}}} was seen.~%Later Åsa left.~%" (code-char #x30A)) :org))
    (is equal (list (format nil "Ota~cgo" (code-char #xAD)))
        (found (format nil "{{{redact(Otago)}}} was seen.~%Later Ota~cgo left.~%" (code-char #xAD)) :org))
    (is equal (list (format nil "Ota~cgo" (code-char #x200B)))
        (found (format nil "{{{redact(Otago)}}} was seen.~%Later Ota~cgo left.~%" (code-char #x200B)) :org))
    (is equal (list (format nil "~cnn" (code-char #xFB01)))
        (found (format nil "{{{redact(Finn Raglan)}}} was seen.~%Later ~cnn left.~%" (code-char #xFB01)) :org))
    (is equal (list (format nil "O~cBrien" (code-char #x2019)))
        (found (format nil "{{{redact(O'Brien)}}} was seen.~%Later O~cBrien left.~%" (code-char #x2019)) :org))
    ;; LaTeX: a letter as a command, either side; a break hint, a joining group or comment in the word
    (is equal '("J\\\"org") (found (format nil "\\R{Jörg Berg} was seen. Later J\\\"org left.~%") :latex))
    (is equal '("Jörg") (found (format nil "\\R{J\\\"{o}rg Berg} was seen. Later Jörg left.~%") :latex))
    (is equal '("\\AA sa") (found (format nil "\\R{Åsa Berg} was seen. Later \\AA sa left.~%") :latex))
    (is equal '("Ota\\-go") (found (format nil "\\R{Otago} was seen. Later Ota\\-go left.~%") :latex))
    (is equal '("Ota{}go") (found (format nil "\\R{Otago} was seen. Later Ota{}go left.~%") :latex))
    (is equal (list (format nil "Ota%~%  go"))
        (found (format nil "\\R{Otago} was seen. Later Ota%~%  go left.~%") :latex))
    (is equal '("Otago") (found (format nil "\\R{Otago} was seen. Later \\textbf{Otago} left.~%") :latex))
    (is equal '() (found (format nil "\\R{Otago} was seen. Later \\textbf{Ota} go left.~%") :latex))
    (is equal '("Jörg Berg") (mapcar #'third (tuatara.export::hidden-spans "\\R{J\\\"org Berg} said" :latex)))))

(define-test (latex-export macro-call-found-over-lines)
  ;; a call over two lines is found from either line; on a line of megabytes only the text near point is read
  (let ((buffer (tuatara.buffer:make-buffer "calls.org" :text (format nil "Met {{{R(John~%Otago)}}} then.~%"))))
    (unwind-protect
         (progn
           (is equal (list 4 23 "R" (format nil "John~%Otago")) (tuatara.export::macro-call-at buffer 16))
           (is equal (list 4 23 "R" (format nil "John~%Otago")) (tuatara.export::macro-call-at buffer 6))
           (false (tuatara.export::macro-call-at buffer 25))
           ;; on the braces that open the call too
           (is equal (list 4 23 "R" (format nil "John~%Otago")) (tuatara.export::macro-call-at buffer 4))
           (is equal (list 4 23 "R" (format nil "John~%Otago")) (tuatara.export::macro-call-at buffer 5))
           (false (tuatara.export::macro-call-at buffer 3))
           (is equal '(9 13) (multiple-value-list (tuatara.export::token-at buffer 10))))
      (tuatara.buffer:kill-buffer buffer)))
  (let* ((long (concatenate 'string (make-string (* 4 1024 1024) :initial-element #\{) "{{{R(x)}}}"))
         (buffer (tuatara.buffer:make-buffer "long.org" :text long))
         (read 0))
    (sb-int:encapsulate 'tuatara.buffer:buffer-string 'counted
                        (lambda (f &rest arguments)
                          (let ((text (apply f arguments))) (incf read (length text)) text)))
    (unwind-protect
         (progn
           (is equal (list (* 4 1024 1024) (+ 10 (* 4 1024 1024)) "R" "x")
               (tuatara.export::macro-call-at buffer (+ 6 (* 4 1024 1024))))
           (true (< read 20000) "~:d characters read" read))
      (sb-int:unencapsulate 'tuatara.buffer:buffer-string 'counted)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (latex-export redactions-found-across-blanks)
  ;; a hidden text of several words is found where the text breaks it over a line, doubles a space or ties it
  (flet ((found (text kind) (mapcar #'second (tuatara.export::redaction-findings text kind))))
    (is equal (list (format nil "Li~%Wu")) (found (format nil "{{{redact(Li Wu)}}} said so.~%Later Li~%Wu left.~%") :org))
    (is equal '("Li  Wu") (found (format nil "{{{redact(Li Wu)}}} said so.~%Later Li  Wu left.~%") :org))
    (is equal '("Li~Wu") (found (format nil "\\R{Li Wu} met Li~~Wu.~%") :latex))
    (is equal '("Li\\,Wu") (found (format nil "\\R{Li Wu} met Li\\,Wu.~%") :latex))
    (is equal '("LiWu") (found (format nil "{{{redact(Li Wu)}}} said so.~%Later LiWu left.~%") :org))
    ;; a no-break space on either side
    (is equal (list (format nil "Li~cWu" (code-char #xA0)))
        (found (format nil "{{{redact(Li Wu)}}} said so.~%Later Li~cWu left.~%" (code-char #xA0)) :org))
    (is equal '("Li Wu") (found (format nil "\\R{Li~cWu} met Li Wu.~%" (code-char #x202F)) :latex))))

(define-test (latex-export redactions-checked)
  ;; found: the whole (any case), a word of it alone, a token a hidden part completes; never a time that only ends alike
  (let ((findings (tuatara.export::redaction-findings
                   (format nil "Subject {{{redact(John Otago)}}} used 90.233.1.{{{redact(40)}}}.~%Later john otago wrote; Otago again; from 90.233.1.40 at 08:12:40.~%")
                   :org)))
    (is equal '("john otago" "Otago" "90.233.1.40") (mapcar #'second findings)))
  ;; protect counts only when its text is hidden
  (is = 0 (length (tuatara.export::redaction-findings (format nil "{{{protect(Ann Nelson)}}} and Ann Nelson~%") :org)))
  (is = 1 (length (tuatara.export::redaction-findings (format nil "#+options: protect:t~%{{{protect(Ann Nelson)}}} and Ann Nelson~%") :org)))
  ;; a LaTeX file's own commands
  (is equal '("John Otago")
      (mapcar #'second (tuatara.export::redaction-findings (format nil "\\R{John Otago} met John Otago.~%") :latex)))
  (with-test-directory (dir)
    (let ((file (merge-pathnames "leak.org" dir))
          (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file (format nil "* Survey~%Subject {{{redact(Bo Raglan)}}}.~%Later Bo Raglan wrote.~%") file)
      ;; M-x export-check-redactions: each place listed, n going to it, RET showing it
      (multiple-value-bind (f editor)
          (export-session file (list (export-command "export-check-redactions")
                                     #'take-in-redactions-looks
                                     (lambda ()
                                       (tuatara.defaults::pop-to-buffer (tuatara.buffer:find-buffer "*Redactions*")))
                                     "n RET")
                          :width 200)
        (true (tuatara.frontend.fake:fake-frame-showing f "1 place in leak.org shows text hidden elsewhere in it: see *Redactions*"))
        (let ((list (tuatara.buffer:find-buffer "*Redactions*")))
          (true (search "Bo Raglan (redact), 1 place:" (tuatara.buffer:buffer-string list)))
          (true (search "| Later Bo Raglan wrote." (tuatara.buffer:buffer-string list)))
          ;; the place one entry on both its lines
          (let ((entry (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 3))))
            (is eq :place (first entry))
            (is eq entry (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 4)))))
        (is string= "leak.org" (current-name editor))
        (is = 2 (tuatara.buffer:buffer-line-number (tuatara.buffer:find-buffer "leak.org") (session-point editor))))
      ;; before the enhanced export: asked; no, and nothing is made
      (let ((f (export-session file (list (export-command "org-export-latex-pdf-enhanced") "n RET") :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing-across-rows
               f "1 place shows text hidden elsewhere in the note (see *Redactions*):"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Make the PDF anyway?"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Not exported: *Redactions* lists where hidden text shows"))
        (false (probe-file (merge-pathnames "leak.pdf" dir))))
      ;; yes: made
      (export-session file (list (export-command "org-export-latex-pdf-enhanced") "y e s RET") :width 200)
      (true (probe-file (merge-pathnames "leak.pdf" dir))))))

(defparameter *export-drawer-note*
  (format nil "#+title: Settings~%* Plain~%:EXPORT:~%numbered: no~%columns: 2~%:END:~%Words.~%~
               :EXPORT:~%widths: 30% 5cm *~%align: left right center~%position: left~%repeat header: no~%:END:~%~
               | a | b | c |~%|---+---+---|~%| 1 | 2 | 3 |~%~%~
               :EXPORT:~%style: roman~%:END:~%- one~%- two~%~%~
               :EXPORT:~%style: none~%font: small~%:END:~%1. first~%~%~
               :EXPORT:~%columns: 2~%indent: 2em~%:END:~%#+begin_example~%x~%#+end_example~%~%~
               :EXPORT:~%width: 60%~%place: here~%:END:~%#+caption: A picture~%[[file:pic.png]]~%~%~
               * Annex :EXPORT:~%:EXPORT:~%annex: yes~%:END:~%Text.~%")
  "A note using an :EXPORT: drawer for each kind of thing it sets.")

(define-test (latex-export export-drawer)
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                            (merge-pathnames "pic.png" dir))
    (let ((file (namestring (merge-pathnames "note.org" dir))))
      (let ((latex (org-latex-of *export-drawer-note* :file file :enhanced t)))
        ;; a heading: no number, what is under it in two columns
        (true (search (format nil "\\section*{Plain}") latex))
        (true (search "\\begin{multicols}{2}" latex))
        ;; a table: its widths and alignments, against the left margin, its header once
        (true (search ">{\\raggedright\\arraybackslash}p{0.300\\linewidth} >{\\raggedleft\\arraybackslash}p{5cm} >{\\centering\\arraybackslash}X" latex))
        ;; in the heading's two columns, kept whole in its column (position right is tested outside columns)
        (true (search "\\begin{table}[H]" latex))
        (false (search "\\endhead" latex))
        ;; lists: roman numbers; no bullets, in small type
        (true (search "\\renewcommand{\\labelenumi}{\\roman{enumi}.}" latex))
        (true (search "\\renewcommand{\\labelitemi}{}" latex))
        (true (search (format nil "{\\small~%\\begin{itemize}") latex))
        ;; a block: in from the left, in two columns
        (true (search "\\setlength{\\leftmargin}{2em}" latex))
        ;; a picture: 60% wide, exactly here
        (true (search "width=0.600\\linewidth" latex))
        (true (search "\\begin{figure}[H]" latex))
        ;; annexes begin at the heading set so
        (true (search (format nil "\\appendix~%") latex))
        ;; the drawers' lines are never printed, nor by the export as Org makes it
        (false (search "widths:" latex))
        (false (search "widths:" (org-latex-of *export-drawer-note* :file file))))
      ;; a picture beside the paragraph after it, that paragraph written once
      (let ((latex (org-latex-of
                    (format nil ":EXPORT:~%beside: right~%:END:~%[[file:pic.png]]~%~%The words beside it.~%")
                    :file file
                    :enhanced t)))
        (true (search "\\begin{minipage}[c]{0.47\\linewidth}" latex))
        (is = 1 (count-matches "The words beside it" latex))
        (true (< (search "The words beside it" latex) (search "includegraphics" latex))))))
  ;; what cannot be is said, with the drawer's line, and left out
  (let ((notes (nth-value 2 (org-latex-of
                             (format nil "Text~%~%:EXPORT:~%colour: red~%widths: 1cm~%:END:~%- item~%") :enhanced t))))
    (true (find-if (lambda (n) (search "Line 3, an :EXPORT: drawer: colour is no setting" n)) notes))
    (true (find-if (lambda (n) (search "widths does not apply to list" n)) notes)))
  ;; its line in the file, however many lines the macros called before it take there
  (let ((notes (nth-value 2 (org-latex-of (format nil "#+MACRO: kea moa~%{{{kea(a~%b)}}}~%~%:EXPORT:~%colour: red~%:END:~%Text~%")
                                          :enhanced t))))
    (true (find-if (lambda (n) (search "Line 5, an :EXPORT: drawer: colour is no setting" n)) notes) "~s" notes)))

(define-modal-test (latex-export export-drawer-written)
  ;; M-x org-insert-export-drawer: the settings for what point is on, and Org's own exports told to leave it out
  (flet ((after (keys text)
           (multiple-value-bind (f editor)
               (run-keys (format nil "M-x o r g - m o d e RET ~a" keys) :text text :width 160 :height 10)
             (declare (ignore f))
             (session-text editor))))
    (let ((text (after "j j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                       (format nil "#+title: T~%* Head~%| a | b |~%"))))
      (true (search (format nil "#+title: T~%#+options: d:(not \"EXPORT\" \"LOGBOOK\")~%") text))
      (true (search (format nil ":EXPORT:~%new page: auto~%space before: auto~%space after: auto~%spacing: auto~%columns: auto~%page: auto~%font: auto~%indent: auto~%width: auto~%widths: auto~%align: auto~%position: auto~%repeat header: auto~%lines: auto~%:END:~%| a | b |") text)))
    (let ((text (after "j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                       (format nil "#+options: toc:nil~%* Head~%Text~%"))))
      (true (search "#+options: toc:nil d:(not \"EXPORT\" \"LOGBOOK\")" text))
      (true (search (format nil "* Head~%:EXPORT:~%numbered: auto~%annex: auto~%contents: auto~%new page: auto~%space before: auto~%space after: auto~%spacing: auto~%columns: auto~%page: auto~%font: auto~%:END:~%Text") text)))))

(define-test (latex-export links-in-the-document)
  (let ((text (format nil "* Findings~%See [[Logons]], [[Logons][the logons]], [[*Findings]], [[*Notes]], [[here]].~%~%~
                           #+name: Logons~%#+caption: Logons~%| a | b |~%~%* Notes~%:PROPERTIES:~%:UNNUMBERED: t~%:END:~%<<here>> Text.~%")))
    ;; with no description, as Org writes it: the number
    (let ((latex (org-latex-of text)))
      (true (search "See \\ref{" latex))
      (true (search "\\hyperref[" latex)))
    (let ((latex (org-latex-of text :enhanced t)))
      ;; the kind and number: Table 1, section 1
      (is = 2 (count-matches "\\autoref{" latex))
      ;; described: the words, linked
      (true (search "]{the logons}" latex))
      ;; a heading with no number by its title, a target by its words
      (true (search "]{Notes}" latex))
      (true (search "]{here}" latex)))))

(defun docx-text (octets)
  "The octets of a Word document Tuatara wrote, its files stored as they are, read as text."
  (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :external-format '(:utf-8 :replacement #\?)))

(defun docx-parts-text (octets)
  "The parts of a Word document Tuatara wrote, unpacked and read as text one
after the other, without the archive's own headers between them."
  (let ((octets (coerce octets '(vector (unsigned-byte 8)))))
    (format nil "~{~a~}" (mapcar (lambda (entry)
                                   (sb-ext:octets-to-string (tuatara.io:zip-entry-octets octets entry)
                                                            :external-format '(:utf-8 :replacement #\?)))
                                 (tuatara.io:zip-entries octets)))))

(define-test (latex-export denote-link-alike-in-every-export)
  ;; a link to a note by its identifier, with no description, shows the identifier in each export
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (format nil "See [[denote:20260102T090000]] and [[nowhere]].~%"))
           (all (docx-text (tuatara.defaults::org-docx-document note :file file))))
      (true (search "See 20260102T090000 and" (html-body-of note :file file)))
      (true (search "20260102T090000" all))
      (false (search "denote:" all))
      (true (search "nowhere" all)))))

(defparameter *one-pixel-png*
  (coerce (loop with hex = "89504e470d0a1a0a0000000d4948445200000001000000010802000000907753de0000000c49444154789c63f8cfc0000003010100c9fe92ef0000000049454e44ae426082"
                for i from 0 below (length hex) by 2 collect (parse-integer hex :start i :end (+ i 2) :radix 16))
          '(vector (unsigned-byte 8)))
  "A PNG picture of one pixel, for the tests.")

(define-test (latex-export docx-written)
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file *one-pixel-png* (merge-pathnames "pic.png" dir))
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (format nil "#+title: The Survey~%#+author: {{{P(Ann Nelson)}}}~%#+options: protect:t~%~
                              * Findings~%Subject {{{R(John Otago)}}} met *Bo*.[fn:1] See [[Logons]] and [[*Annex][the annex]].~%~%~
                              #+name: Logons~%#+caption: Logons~%| User | n |~%|------+---|~%| a | 1 |~%~%~
                              :EXPORT:~%style: roman~%:END:~%- one~%- two that goes~%  on a line of its own~%~%~
                              #+caption: A picture~%[[file:pic.png]]~%~%~
                              * Plain~%:EXPORT:~%numbered: no~%:END:~%Text.~%~%~
                              * Annex :appendix:~%Words.~%~%[fn:1] A note.~%")))
      (multiple-value-bind (octets named notes) (tuatara.defaults::org-docx-document note :file file)
        (declare (ignore named))
        (is equal '() notes)
        (let ((text (docx-text octets)))
          ;; a zip archive any reader takes
          (let ((path (merge-pathnames "note.docx" dir)))
            (alexandria:write-byte-vector-into-file octets path)
            (is = 0 (nth-value 2 (uiop:run-program (list "unzip" "-tq" (namestring path)) :ignore-error-status t))))
          ;; what is hidden is nowhere in it, a bar of as many letters in its place
          (false (search "John Otago" text))
          (false (search "Ann Nelson" text))
          (true (search ">nnnnnnnnnn<" text))
          ;; headings numbered as the PDF numbers them, the annex from a page of its own, numbered anew
          (true (search ">1  </w:t>" text))
          (true (search "<w:pageBreakBefore/>" text))
          ;; the annex lettered, as LaTeX letters it
          (true (search ">A  </w:t>" text))
          (true (search "Heading1" text))
          ;; a table's caption, its header row again on each page; a roman list; a footnote; links to bookmarks
          (true (search "Table 1: " text))
          (true (search "<w:tblHeader/>" text))
          (true (search "lowerRoman" text))
          (true (search "<w:footnoteReference w:id=\"2\"/>" text))
          (true (search "w:anchor=\"_Tuatara" text))
          (true (search ">Table 1</w:t>" text))
          ;; the picture in the file, captioned
          (true (search "word/media/image1.png" text))
          (true (search "Figure 1: " text))
          ;; a line end and the spaces setting in the next line one space; air under a table
          (true (search "two that goes on a line" text))
          (true (search "</w:tbl>
<w:p><w:pPr><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"160\"" text))
          ;; the drawer's lines never written
          (false (search "numbered:" text)))))))

(define-test (latex-export docx-sizes)
  ;; a table too wide in 11 points set in 10 when that is enough, its code block in the text's size
  (let ((text (docx-text (tuatara.defaults::org-docx-document
                          (format nil "| ~a | ~a |~%~%#+begin_example~%short line~%#+end_example~%"
                                  (make-string 40 :initial-element #\a) (make-string 29 :initial-element #\b))))))
    (true (search "<w:sz w:val=\"20\"/>" text))
    (true (search "<w:pStyle w:val=\"SourceCode\"/></w:pPr><w:r><w:t xml:space=\"preserve\">short line" text))))

(define-test (latex-export docx-command)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "survey.org" dir)))
      (alexandria:write-string-into-file (format nil "#+title: Survey~%* One~%Subject {{{R(Bo Raglan)}}}.~%") file)
      (let ((f (export-session file (export-command "org-export-docx") :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Wrote "))
        (true (probe-file (merge-pathnames "survey.docx" dir)))
        (false (search "Bo Raglan"
                       (docx-text (alexandria:read-file-into-byte-vector (merge-pathnames "survey.docx" dir)))))))))

(defun write-docx-template (directory document &key (header nil) title-page size (section t))
  "Write a Word template, unpacked, into DIRECTORY: DOCUMENT its word/document.xml
body (paragraphs and tables), HEADER, when given, a header's paragraphs, SIZE
its text's size in half points, when given. SECTION false leaves out the
body's w:sectPr, the page Word then takes its own."
  (flet ((put (name text)
           (let ((path (uiop:parse-native-namestring (concatenate 'string (namestring directory) name))))
             (ensure-directories-exist path)
             (alexandria:write-string-into-file text path :if-exists :supersede))))
    (let ((ns "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\""))
      (put "[Content_Types].xml" "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/><Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/><Override PartName=\"/word/header1.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml\"/></Types>")
      (put "_rels/.rels" "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/></Relationships>")
      (put "word/_rels/document.xml.rels" "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/><Relationship Id=\"rId2\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/header\" Target=\"header1.xml\"/></Relationships>")
      (put "word/styles.xml" (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:styles ~a>~@[<w:docDefaults><w:rPrDefault><w:rPr><w:sz w:val=\"~d\"/></w:rPr></w:rPrDefault></w:docDefaults>~]<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/><w:rPr><w:sz w:val=\"20\"/></w:rPr></w:style><w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:rPr><w:color w:val=\"C00000\"/></w:rPr></w:style></w:styles>" ns size))
      (put "word/header1.xml" (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:hdr ~a>~a</w:hdr>" ns (or header "<w:p/>")))
      (put "word/document.xml"
           (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>~
                        <w:document ~a><w:body>~a~:[~;<w:sectPr>~
                        <w:headerReference w:type=\"default\" r:id=\"rId2\"/>~
                        <w:pgSz w:w=\"12240\" w:h=\"15840\"/>~
                        <w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" ~
                        w:header=\"720\" w:footer=\"720\" w:gutter=\"0\"/>~
                        ~:[~;<w:titlePg/>~]</w:sectPr>~]</w:body></w:document>"
                   ns document section title-page)))))

(define-test (latex-export docx-template-filled)
  (with-test-directory (dir)
    (let* ((templates (merge-pathnames "templates/" dir))
           (file (namestring (merge-pathnames "note.org" dir)))
           (text (format nil "#+title: The Survey~%#+template: ./templates/survey~%#+organisation: Example Ltd~%#+reference: R-7~%#+copy_to: Ann~%#+copy_to: Bo~%* Findings~%Subject {{{R(John Otago)}}}.~%")))
      (ensure-directories-exist templates)
      (alexandria:write-string-into-file "\\documentclass{article}\\begin{document}{{{organisation}}} {{{reference}}} {{{body}}}\\end{document}"
                                         (merge-pathnames "survey.tex" templates) :if-exists :supersede)
      (write-docx-template
       (merge-pathnames "survey/" templates)
       (concatenate 'string
                    ;; a place Word split among runs of different looks
                    "<w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Organisation: {{{organi</w:t></w:r><w:proofErr w:type=\"spellStart\"/><w:r><w:t>sation}}}</w:t></w:r></w:p>"
                    "<w:p><w:r><w:t>{{{contents}}}</w:t></w:r></w:p>"
                    ;; a row kept, a row taken away
                    "<w:tbl><w:tr><w:tc><w:p><w:r><w:t>{{{#copy_to}}}Copy to</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>{{{copy_to}}}{{{/copy_to}}}</w:t></w:r></w:p></w:tc></w:tr>"
                    "<w:tr><w:tc><w:p><w:r><w:t>{{{#team}}}Team</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>{{{team}}}{{{/team}}}</w:t></w:r></w:p></w:tc></w:tr></w:tbl>"
                    ;; paragraphs kept only with no unit
                    "<w:p><w:r><w:t>{{{^unit}}}</w:t></w:r></w:p><w:p><w:r><w:t>No unit given.</w:t></w:r></w:p><w:p><w:r><w:t>{{{/unit}}}</w:t></w:r></w:p>"
                    "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>")
       :header "<w:p><w:r><w:t>Reference {{{reference}}}</w:t></w:r></w:p>")
      (multiple-value-bind (octets named notes) (tuatara.defaults::org-docx-document text :file file)
        (declare (ignore named))
        (let ((all (docx-text octets)))
          ;; the split place filled in the look of the run it began in, the proofing mark kept
          (true (search "<w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">Organisation: </w:t></w:r><w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">Example Ltd</w:t></w:r>" all))
          (false (search "{{{" all))
          (true (search ">Ann</w:t></w:r><w:r><w:br/></w:r>" all))
          (false (search "Team" all))
          (true (search "No unit given." all))
          ;; the note's text where {{{body}}} was, its heading in the template's own style; the contents
          (true (search ">Findings</w:t>" all))
          (true (search "w:val=\"C00000\"" all))
          (true (search "TOC1" all))
          ;; the header filled; the template's page kept; what is hidden nowhere
          (true (search ">R-7</w:t>" all))
          (true (search "w:w=\"12240\"" all))
          (false (search "John Otago" all))
          ;; the two halves ask for the same places but these: said
          (true (find-if (lambda (n)
                           (and (search "LaTeX half has no place for" n)
                                (search "{{{copy_to}}}" n)
                                (not (search "{{{contents}}}" n)))) notes))
          (let ((path (merge-pathnames "note.docx" dir)))
            (alexandria:write-byte-vector-into-file octets path)
            (is = 0 (nth-value 2 (uiop:run-program (list "unzip" "-tq" (namestring path)) :ignore-error-status t))))))
      ;; a place printed as written refuses a keyword holding a name to hide, as the LaTeX half does
      (alexandria:write-string-into-file "\\documentclass{article}\\begin{document}{{{body}}}\\end{document}"
                                         (merge-pathnames "raw.tex" templates) :if-exists :supersede)
      (write-docx-template (merge-pathnames "raw/" templates) "<w:p><w:r><w:t>{{{reference:raw}}}</w:t></w:r></w:p><w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>")
      (true (search "#+reference: holds {{{redact(...)}}}"
                    (handler-case (progn (tuatara.defaults::org-docx-document
                                          (format nil
                                                  "#+template: ./templates/raw~%#+reference: {{{redact(R-1)}}}~%Text~%")
                                          :file file)
                                         "")
                      (error (e) (princ-to-string e)))))
      ;; a template with no Word half: Tuatara's own look, and said
      (true (find-if (lambda (n) (search "has no Word half" n))
                     (nth-value 2
                                (tuatara.defaults::org-docx-document (format nil "#+template: nosuch~%Text~%")
                                                                     :file file)))))))

(define-test (latex-export docx-template-without-a-page)
  ;; a template whose body has no w:sectPr (Word's own page) still makes the document, columns and all
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))))
      (write-docx-template (merge-pathnames "plain/" dir) "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>" :section nil)
      (let ((all (docx-text (tuatara.defaults::org-docx-document
                             (format nil "#+template: ./plain~%* One~%:EXPORT:~%columns: 2~%:END:~%Plain text.~%")
                             :file file))))
        (true (search ">Plain text.</w:t>" all))))))

(define-test (latex-export docx-template-pages)
  ;; the note's contents begin a page when their paragraph did; with sections of columns in the
  ;; text, the first page (its own header and footer) stays the first section's
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))))
      (write-docx-template (merge-pathnames "pages/" dir)
                           "<w:p><w:r><w:t>Cover</w:t></w:r></w:p><w:p><w:pPr><w:pageBreakBefore/></w:pPr><w:r><w:t>{{{contents}}}</w:t></w:r></w:p><w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>"
                           :title-page t)
      (let ((all (docx-text (tuatara.defaults::org-docx-document
                             (format nil
                                     "#+template: ./pages~%* One~%:EXPORT:~%columns: 2~%:END:~%Text in two columns.~%")
                             :file file))))
        (true (< (search "<w:br w:type=\"page\"/>" all) (search "TOCHeading" all)))
        (let ((first-break (search "<w:sectPr>" all)) (last (search "<w:sectPr>" all :from-end t)))
          (true (search "<w:titlePg/>" all :start2 first-break :end2 (search "</w:sectPr>" all :start2 first-break)))
          (false (search "<w:titlePg/>" all :start2 last))
          ;; the text after the columns on their page, the columns balanced
          (true (search "<w:type w:val=\"continuous\"/><w:pgSz" all :start2 last)))))))

(define-test (latex-export docx-template-tables)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir)))
          (note (format nil
                        "#+template: ./left~%| ~a | ~a |~%"
                        (make-string 50 :initial-element #\a)
                        (make-string 30 :initial-element #\b))))
      (write-docx-template (merge-pathnames "left/" dir) "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>" :size 20)
      ;; centred, as the template's LaTeX half sets tables
      (alexandria:write-string-into-file "\\documentclass{article}\\begin{document}{{{body}}}\\end{document}"
                                         (merge-pathnames "left.tex" dir))
      (true (search "<w:jc w:val=\"center\"/>" (docx-text (tuatara.defaults::org-docx-document note :file file))))
      ;; against the left margin, as its LaTeX half sets them
      (alexandria:write-string-into-file "\\documentclass{article}\\setlength{\\LTleft}{0pt}\\begin{document}{{{body}}}\\end{document}"
                                         (merge-pathnames "left.tex" dir) :if-exists :supersede)
      (let ((all (docx-text (tuatara.defaults::org-docx-document note :file file))))
        (true (search "<w:jc w:val=\"left\"/>" all))
        ;; the template's text 10 points: the table too wide at 10 set in 10/11 of it, 9 points
        (true (search "<w:sz w:val=\"18\"/>" all)))
      ;; a table's own position before the template's
      (true (search "<w:jc w:val=\"center\"/>"
                    (docx-text (tuatara.defaults::org-docx-document
                                (format nil "#+template: ./left~%:EXPORT:~%position: center~%:END:~%| a | b |~%")
                                :file file)))))))

(define-test (latex-export docx-font-width)
  ;; a font not installed: none measured (Courier New's 0.6 taken); a monospaced one installed: its width
  (false (tuatara.defaults::font-character-ratio "No Such Font Tuatara"))
  (let* ((listed (tuatara.defaults::fontconfig-output "fc-list" ":spacing=mono" "family"))
         (family (and listed
                      (first (uiop:split-string (first (uiop:split-string listed :separator '(#\Newline)))
                                                :separator ",")))))
    (when (and family (plusp (length family)))
      (let ((ratio (tuatara.defaults::font-character-ratio family)))
        (true (and ratio (< 2/5 ratio 7/10)) "~a measured ~a" family ratio)))))

(define-test (latex-export redactions-as-exported)
  ;; what the check calls hidden is what the export hides: protect:t in a setup file counts, redact:nil too
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+options: protect:t~%") (merge-pathnames "setup.org" dir))
    (let ((directory (namestring dir)))
      (flet ((hidden (text) (mapcar #'fourth (tuatara.export::hidden-spans text :org directory))))
        (is equal '("redact") (hidden (format nil "{{{R(Ann)}}} and {{{P(Bo)}}}~%")))
        (is equal '("redact" "protect") (hidden (format nil "#+setupfile: setup.org~%{{{R(Ann)}}} and {{{P(Bo)}}}~%")))
        (is equal '("protect")
            (hidden (format nil "#+setupfile: setup.org~%#+options: redact:nil~%{{{R(Ann)}}} and {{{P(Bo)}}}~%")))
        (is equal '() (hidden (format nil "#+options: redact:nil~%{{{R(Ann)}}} and {{{P(Bo)}}}~%")))))))

(define-test (latex-export table-width-and-position)
  ;; full: margin to margin, the columns sharing it as their text does; right: against the right margin
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (lambda (drawer)
                   (format nil ":EXPORT:~%~a~%:END:~%| name | a longer column |~%|-~%| x | y |~%" drawer))))
      (let ((latex (org-latex-of (funcall note "width: full") :file file :enhanced t)))
        (true (search "\\begin{xltabular}{\\textwidth}" latex))
        (true (search "\\hsize=0.421\\hsize}X" latex))
        (true (search "\\hsize=1.579\\hsize}X" latex)))
      (let ((latex (org-latex-of (funcall note (format nil "width: 80%~%position: right"))
                                 :file file
                                 :enhanced t)))
        (true (search "\\begin{xltabular}{0.800\\linewidth}" latex))
        (true (search "\\setlength{\\LTleft}{\\fill}\\setlength{\\LTright}{0pt}" latex)))
      (let* ((all (docx-text (tuatara.defaults::org-docx-document (funcall note "width: full") :file file)))
             (columns (mapcar #'parse-integer (cl-ppcre:all-matches-as-strings "(?<=<w:gridCol w:w=\")\\d+" all)))
             (table (parse-integer (first (cl-ppcre:all-matches-as-strings "(?<=<w:tblW w:w=\")\\d+" all)))))
        (is = table (reduce #'+ columns))
        (true (< (first columns) (second columns)))
        (true (> table 8000)))
      (let ((all (docx-text (tuatara.defaults::org-docx-document (funcall note "position: right") :file file))))
        (true (search "<w:jc w:val=\"right\"/>" all))))))

(define-test (latex-export digests-within-their-columns)
  ;; a long digest goes on to the next line every *LATEX-CODE-RUN-LIMIT* characters
  (is = 16 (tuatara.defaults::org-export-longest-piece (format nil "=~a=" (make-string 64 :initial-element #\a))))
  (true (search "\\texttt{d41d8cd98f00b204\\codebreak{}e9800998ecf8427e}"
                (org-latex-of (format nil "=d41d8cd98f00b204e9800998ecf8427e=~%") :enhanced t)))
  ;; a table of five columns of code and prose, too wide for its longest parts at the normal
  ;; size, is printed smaller, and no column is narrower than its longest part
  (let* ((row "| =[[:sha1:]]= | a SHA-1 digest, 40 hex digits (FIPS 180-4) | =[[:sha1:]]= | =da39a3ee5e6b4b0d3255bfef95601890afd80709 and more= | =da39a3ee5e6b4b0d3255bfef95601890afd80709= |")
         (latex (org-latex-of
                 (format nil "| Written | Means | Pattern | In | Finds |~%|-~%~a~%~a~%" row row) :enhanced t))
         (shares (mapcar (lambda (s) (let ((*read-eval* nil)) (read-from-string s)))
                         (cl-ppcre:all-matches-as-strings "(?<=\\\\hsize=)[0-9.]+(?=\\\\hsize)" latex))))
    (true (search (format nil "{\\footnotesize~%\\begin{xltabular}") latex))
    (true shares "the wrapping columns' shares: ~s" shares)
    (true (every (lambda (share) (> share 0.6)) shares) "shares ~s" shares)))

(define-test (latex-export code-within-the-margins)
  (let ((text (format nil "Run =M-x org-export-latex-pdf=, then =C-x= and =10.25=.~%"))
        (enhanced (lambda (text) (org-latex-of text :enhanced t))))
    ;; long names may go on to the next line, keys and numbers are kept whole
    (let ((latex (funcall enhanced text)))
      (true (search "\\texttt{M-x org-\\codebreak{}export-\\codebreak{}latex-\\codebreak{}pdf}" latex))
      (true (search "\\texttt{C-x}" latex))
      (true (search "\\texttt{10.25}" latex))
      ;; the line after the break begins with an arrow, as a code block's lines do
      (true (search "\\DeclareRobustCommand{\\codebreak}{\\discretionary{}{\\breakmark}{}}" latex))
      (true (search "\\fvset{breaksymbolleft=\\breakmark}" latex))
      ;; the arrow is drawn, not a character: copying the text leaves it out
      (true (search "\\DeclareRobustCommand{\\breakmark}{\\hbox{\\setlength{\\unitlength}{0.07em}" latex))
      (false (search "hookrightarrow" latex))
      (true (search "\\setlength{\\emergencystretch}{3em}" latex)))
    ;; the export as Org makes it: as Org writes it
    (let ((latex (org-latex-of text)))
      (true (search "\\texttt{M-x org-export-latex-pdf}" latex))
      (false (search "codebreak" latex))
      (false (search "emergencystretch" latex)))
    ;; a pattern breaks after | and @, its \ and ( kept with what follows
    (true (search "\\texttt{\\textbackslash{}d\\{4\\}|\\codebreak{}\\textbackslash{}bhello}"
                  (funcall enhanced (format nil "=\\d{4}|\\bhello=~%"))))
    ;; a repeat count is kept whole
    (true (search "\\texttt{\\textbackslash{}d\\{1,2\\}\\textbackslash{}/\\codebreak{}"
                  (funcall enhanced (format nil "=\\d{1,2}\\/\\d{4}=~%")))))
  ;; the longest part of a cell that cannot go on to the next line
  (is = 7 (tuatara.defaults::org-export-longest-piece "=org-export-latex-pdf= C-x"))
  (is = 0 (tuatara.defaults::org-export-longest-piece ""))
  ;; wrapping columns share in proportion to their text, each at least as wide as its longest part
  (is equal '(1/2 3/2) (tuatara.defaults::org-latex-column-shares '(1 3) '(1 1) 100))
  (is equal '(2/5 8/5) (tuatara.defaults::org-latex-column-shares '(5 95) '(10 10) 50))
  (is equal '(6/5 4/5) (tuatara.defaults::org-latex-column-shares '(1 1) '(60 40) 50))
  ;; a column of short values beside one of sentences is never narrower than its values
  (let* ((latex (org-latex-of
                 (format nil "| Setting | Standard | What it does |~%|-~%~
                              | *lsp-languages* | '(rust go python typescriptreact) | The languages whose servers are used, every language with a server installed, or a list of those alone |~%~
                              | *lsp-idle-delay* | 0.5 | Seconds the cursor rests before the parameters of the call are shown in the echo row |~%")
                 :enhanced t))
         (share (let ((*read-eval* nil))
                  (read-from-string (cl-ppcre:scan-to-strings "(?<=hsize=)[0-9.]+(?=\\\\hsize}X >)" latex)))))
    (true (< 0.5 share))))

(define-test (latex-export table-columns-alike)
  ;; one table, the same columns wrapping and the same shares in the PDF and the Word document
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (lambda (key &optional drawer)
                   (format nil "~@[:EXPORT:~%~a~%:END:~%~]| Key | Command | Description |~%|-~%~
                                | ~a | switch-to-buffer | Switch to another buffer, chosen from the list of buffers open, the last used first in the list |~%~
                                | ~a | scratch-buffer | Open or return to the scratch buffer, where Lisp can be tried out and notes taken |~%"
                           drawer key key)))
           (latex (lambda (text) (org-latex-of text :file file :enhanced t)))
           (columns (lambda (text)
                      (mapcar #'parse-integer
                              (cl-ppcre:all-matches-as-strings "(?<=<w:gridCol w:w=\")\\d+"
                                                               (docx-text (tuatara.defaults::org-docx-document text :file file)))))))
      ;; a narrow column with a space in its cells wraps in neither: as wide as its text, as without the space
      (dolist (key '("a b" "a-b"))
        (true (search "{@{}l l >{\\raggedright\\arraybackslash\\hsize=1.000\\hsize}X@{}}"
                      (funcall latex (funcall note key)))))
      (is = (first (funcall columns (funcall note "a-b"))) (first (funcall columns (funcall note "a b"))))
      ;; widths: a length and two equal shares of what is left, in both
      (let ((given (funcall latex (funcall note "a b" "widths: 2cm * *"))))
        (true (search "p{2cm}" given))
        (is = 2 (count-matches ">{\\raggedright\\arraybackslash}X" given)))
      (destructuring-bind (given one other) (funcall columns (funcall note "a b" "widths: 2cm * *"))
        (is = 1134 given)
        (is = one other)))))

(define-test (latex-export table-lines)
  ;; lines: the lines printed, the same in the PDF and the Word document
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (lambda (drawer) (format nil "~@[:EXPORT:~%lines: ~a~%:END:~%~]| name | n |~%|-~%| x | 1 |~%| y | 2 |~%|-~%| z | 3 |~%" drawer)))
           (latex (lambda (drawer) (org-latex-of (funcall note drawer) :file file :enhanced t)))
           (docx (lambda (drawer) (docx-text (tuatara.defaults::org-docx-document (funcall note drawer) :file file))))
           (table-rule (lambda (all) (count-matches "<w:tcBorders><w:bottom w:val=\"single\"" all))))
      ;; as standard: booktabs' rules above, under the header, at the table's own rule and under it
      (let ((standard (funcall latex nil)))
        (true (search "{@{}l r@{}}" standard))
        (is = 1 (count-matches "\\toprule" standard))
        (is = 2 (count-matches "\\midrule" standard))
        (is = 1 (count-matches "\\bottomrule" standard)))
      (let ((standard (funcall docx nil)))
        (true (search "<w:top w:val=\"single\" w:sz=\"12\"" standard))
        (true (search "<w:left w:val=\"nil\"/>" standard))
        (is = 4 (funcall table-rule standard)))
      ;; none: not a line
      (let ((none (funcall latex "none")))
        (false (cl-ppcre:scan "\\\\(?:top|mid|bottom)rule|\\\\hline" none))
        (true (search "\\endhead" none)))
      (let ((none (funcall docx "none")))
        (false (search "w:val=\"single\"" none)))
      ;; top and bottom only
      (let ((ends (funcall latex "top bottom")))
        (is = 1 (count-matches "\\toprule" ends))
        (is = 0 (count-matches "\\midrule" ends))
        (is = 1 (count-matches "\\bottomrule" ends)))
      (is = 0 (funcall table-rule (funcall docx "top bottom")))
      ;; under the header only: the table's own rule not printed
      (let ((header (funcall latex "header")))
        (is = 1 (count-matches "\\midrule" header))
        (false (search "\\toprule" header)))
      (is = 2 (funcall table-rule (funcall docx "header")))
      ;; lines down the table: rules that meet them, a line between the columns
      (let ((all (funcall latex "all")))
        (true (search "{|l | r|}" all))
        (false (search "\\toprule" all))
        ;; above, under the header, between each row and the next, under it
        (is = 5 (count-matches "\\hline" all)))
      (let ((all (funcall docx "all")))
        (true (search "<w:insideV w:val=\"single\"" all))
        (true (search "<w:insideH w:val=\"single\"" all))
        (true (search "<w:right w:val=\"single\"" all)))
      (true (search "{|l r|}" (funcall latex "box header")))
      ;; a word it does not take, said
      (true (find-if (lambda (n) (search "lines: dotted is none of top" n))
                     (nth-value 2
                                (org-latex-of (funcall note "top dotted")
                                              :file file
                                              :enhanced t))))))
  ;; the tips: what works in both exports, what only in the PDF
  (let ((f (run-keys "M-x d e s c r i b e - e x p o r t - s e t t i n g s RET" :width 160 :height 60)))
    (declare (ignore f))
    (let ((help (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
      (true (search "lines: box header" help))
      (true (search "A block (code, example, quote)" help))
      (true (search "M-x org-insert-export-drawer" help))
      (false (search "\\[org-insert-export-drawer]" help))
      (true (search "In the PDF, Word and OpenDocument alike" help))
      (true (search "  \\\\ at the end of a line" help))
      (true (search "  \\newline" help))
      ;; every line within 72 columns
      (is equal '()
          (remove-if (lambda (line) (<= (length line) 72)) (uiop:split-string help :separator '(#\Newline)))))))

(define-test (latex-export more-export-settings)
  ;; a new page, space around, the space between lines, a paragraph's alignment, a picture's position,
  ;; a heading out of the contents: the same in the PDF and the Word document
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                            (merge-pathnames "pic.png" dir))
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (note (format nil "#+options: toc:t~%* Shown~%Text.~%* Hidden~%:EXPORT:~%contents: no~%new page: before~%:END:~%Intro.~%~%~
                              :EXPORT:~%align: right~%spacing: double~%space before: 1cm~%:END:~%Right words.~%~%~
                              :EXPORT:~%new page: after~%space after: 12pt~%:END:~%| a |~%~%~
                              :EXPORT:~%position: left~%:END:~%[[file:pic.png]]~%~%~
                              :EXPORT:~%align: justify~%spacing: 1.15~%:END:~%Even words.~%"))
           (latex (org-latex-of note :file file :enhanced t))
           (docx (docx-text (tuatara.defaults::org-docx-document note :file file))))
      ;; the PDF
      (true (cl-ppcre:scan "(?s)\\\\clearpage\\s*(?:%[^\\n]*\\n)*\\{\\\\expandafter\\\\let\\\\expandafter\\\\addcontentsline\\\\csname @gobblethree\\\\endcsname\\s*\\\\section\\{Hidden\\}" latex))
      (true (search "{\\raggedleft" latex))
      (true (search "\\linespread{1.618}\\selectfont" latex))
      (true (search "\\par\\vspace{1cm}" latex))
      (true (search "\\par\\vspace{12pt}" latex))
      (true (cl-ppcre:scan "(?s)\\\\end\\{longtable\\}.*?\\\\clearpage" latex))
      (true (search "\\begin{flushleft}" latex))
      (true (search "\\linespread{1.064}\\selectfont" latex))
      ;; the Word document
      (is = 2 (count-matches "<w:br w:type=\"page\"/>" docx))
      (true (search "<w:spacing w:line=\"480\" w:lineRule=\"auto\"/><w:jc w:val=\"right\"/>" docx))
      (true (search "<w:spacing w:line=\"276\" w:lineRule=\"auto\"/><w:jc w:val=\"both\"/>" docx))
      (true (search "w:line=\"567\" w:lineRule=\"exact\"" docx))
      (true (search "w:line=\"240\" w:lineRule=\"exact\"" docx))
      (true (cl-ppcre:scan "<w:jc w:val=\"left\"/></w:pPr><w:r><w:drawing>" docx))
      ;; out of the contents, still a numbered heading
      (true (search ">1  Shown<" (cl-ppcre:regex-replace-all "</w:t></w:r><w:r><w:t[^>]*>" docx "")))
      (false (search "PAGEREF" (subseq docx (or (search "Hidden" docx) 0) (+ 400 (or (search "Hidden" docx) 0)))))
      (is = 1 (count-matches "PAGEREF" docx))))
  ;; a length that is none goes nowhere into the LaTeX, and is said
  (multiple-value-bind (latex a notes)
      (org-latex-of (format nil ":EXPORT:~%space before: 0pt}\\input{x}\\vspace{0pt~%:END:~%Text.~%") :enhanced t)
    (declare (ignore a))
    (false (search "\\input{x}" latex))
    (true (find-if (lambda (n) (search "is no length" n)) notes))))

(define-test (latex-export pages-sideways)
  ;; page: landscape on a heading (it and all under it) and on elements side by side (one run of pages)
  (let ((note (format nil "* One~%Upright.~%* Wide~%:EXPORT:~%page: landscape~%:END:~%Sideways.~%* Two~%Upright before.~%~%:EXPORT:~%page: landscape~%:END:~%| a |~%~%:EXPORT:~%page: landscape~%:END:~%| b |~%~%After.~%")))
    (let ((latex (org-latex-of note :enhanced t)))
      ;; the paper turned for them and back after, headers and footers with it
      (true (search "\\newenvironment{tuataralandscape}" latex))
      (is = 2 (count-matches "\\begin{tuataralandscape}" latex))
      (true (< (search "\\begin{tuataralandscape}" latex)
               (search "\\section{Wide}" latex)
               (search "\\end{tuataralandscape}" latex)))
      ;; the two tables share their run
      (true (cl-ppcre:scan "(?s)\\\\begin\\{tuataralandscape\\}\\s*\\\\begin\\{longtable\\}.*?a.*?\\\\end\\{longtable\\}\\s*\\\\begin\\{longtable\\}.*?b.*?\\\\end\\{longtable\\}\\s*\\\\end\\{tuataralandscape\\}" latex)))
    (with-test-directory (dir)
      (let* ((all (docx-text (tuatara.defaults::org-docx-document note
                                                                  :file (namestring (merge-pathnames "n.org" dir)))))
             (sections (let ((o '()))
                         (cl-ppcre:do-register-groups (type size) ("<w:sectPr>.*?(?:<w:type w:val=\"(\\w+)\"/>)?<w:pgSz([^>]*)/>" all)
                           (push (list (or type "nextPage") (if (search "landscape" size) :sideways :upright)) o))
                         (nreverse o))))
        ;; each turn on a page of its own; the section after pages turned sideways too; the last upright, the text after
        (is equal '(("continuous" :upright)
                    ("nextPage" :sideways)
                    ("nextPage" :upright)
                    ("nextPage" :sideways)
                    ("nextPage" :upright)) sections
            "~s" sections)
        ;; tables on sideways pages as wide as those pages let them be
        (true (search "<w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/>" all))))
    ;; Org's own export, which reads no :EXPORT: drawers, turns nothing
    (false (search "tuataralandscape}" (org-latex-of note))))
  ;; within a heading turned sideways, a table turned too stays sideways: turned once, in both
  (let ((note (format nil
                      "* Wide~%:EXPORT:~%page: landscape~%:END:~%Text.~%~%:EXPORT:~%page: landscape~%:END:~%| a |~%")))
    (let ((latex (org-latex-of note :enhanced t)))
      (is = 1 (count-matches "\\begin{tuataralandscape}" latex))
      (is = 1 (count-matches "\\end{tuataralandscape}" latex)))
    (let ((all (docx-text (tuatara.defaults::org-docx-document note))))
      (is = 1 (count-matches "w:orient=\"landscape\"" all)))))

(define-test (latex-export redactions-checked-at-once)
  ;; hundreds of hidden names in a long note: looked through at once, each place found once
  (let* ((names (loop for i below 400 collect (format nil "Person~d Surname~d" i i)))
         (text (with-output-to-string (s)
                 (dolist (name names) (format s "Met {{{redact(~a)}}} today.~%" name))
                 (loop repeat 2000 do (format s "Plain words of a long note with nothing hidden in them at all.~%"))
                 (format s "Later Person7 Surname7 wrote, and person12 again.~%")))
         (start (thread-cpu-time))
         (findings (tuatara.export::redaction-findings text :org)))
    (is equal '("Person7 Surname7" "person12") (mapcar #'second findings))
    (true (< (- (thread-cpu-time) start) (* 2 internal-time-units-per-second))
          "~,2f s" (/ (- (thread-cpu-time) start) internal-time-units-per-second))))

(define-test (latex-export docx-hidden-heading-in-contents)
  ;; a heading hiding a name: in the contents as [redacted], never its markup nor the name
  (let ((all (docx-text (tuatara.defaults::org-docx-document
                         (format nil "#+title: T~%#+options: toc:t~%* Interview {{{redact(John)}}}~%Text.~%")))))
    (false (search "@@" all))
    (false (search "John" all))
    (true (search "Interview [redacted]" all) "~a" (subseq all 0 (min 3000 (length all))))))

(define-modal-test (latex-export export-file-name-elsewhere)
  ;; #+EXPORT_FILE_NAME keeps the export's own ending, and writing over a file outside the note's
  ;; directory is asked first: no leaves it as it was, yes writes it
  (is string= "/tmp/x.tex"
      (tuatara.defaults::org-export-file-name (format nil "#+export_file_name: /tmp/x.conf~%") "/tmp/n.org"))
  ;; a name ending in / is a directory: the export goes there under the note's own name
  (is string= "/tmp/out/20261210T1200--report__work.tex"
      (tuatara.defaults::org-export-file-name (format nil "#+export_file_name: /tmp/out/~%")
                                              "/home/x/20261210T1200--report__work.org"))
  (is string= "/home/x/out/n.tex"
      (tuatara.defaults::org-export-file-name (format nil "#+export_file_name: out/~%") "/home/x/n.org"))
  (with-test-directory (dir)
    (let ((other (merge-pathnames "other/report.docx" dir))
          (file (merge-pathnames "notes/note.org" dir)))
      (ensure-directories-exist other)
      (ensure-directories-exist file)
      (alexandria:write-string-into-file "the real report" other)
      (alexandria:write-string-into-file (format nil "#+export_file_name: ../other/report~%Text.~%") file)
      (let ((f (export-session file (list (export-command "org-export-docx") "n o RET") :width (width-for dir))))
        (true (tuatara.frontend.fake:fake-frame-showing f "writes over "))
        (is string= "the real report" (alexandria:read-file-into-string other)))
      (export-session file (list (export-command "org-export-docx") "y e s RET"))
      (false (string= "the real report" (alexandria:read-file-into-string other :external-format :latin-1))))
    ;; a new file outside the directory is asked about too; inside a directory of the note's, not
    (let ((file (merge-pathnames "notes/new.org" dir)) (made (merge-pathnames "elsewhere/new.docx" dir)))
      (ensure-directories-exist made)
      (alexandria:write-string-into-file (format nil "#+export_file_name: ../elsewhere/new~%Text.~%") file)
      (export-session file (list (export-command "org-export-docx") "n o RET"))
      (false (probe-file made)))
    (let ((file (merge-pathnames "notes/kept.org" dir)) (made (merge-pathnames "notes/exports/kept.docx" dir)))
      (ensure-directories-exist made)
      (alexandria:write-string-into-file (format nil "#+export_file_name: exports/kept~%Text.~%") file)
      (export-session file (list (export-command "org-export-docx")))
      (true (probe-file made)))
    ;; a file #+EXPORT_FILE_NAME names in the note's directory or below is written over unasked, marked by an
    ;; export or not: naming it is saying to
    (let ((file (merge-pathnames "notes/mine.org" dir)) (other (merge-pathnames "notes/theirs.docx" dir))
          (below (merge-pathnames "notes/out/below.docx" dir)))
      (alexandria:write-string-into-file "their report" other)
      (alexandria:write-string-into-file (format nil "#+export_file_name: theirs~%Text.~%") file)
      (export-session file (list (export-command "org-export-docx")))
      (false (string= "their report" (alexandria:read-file-into-string other :external-format :latin-1)))
      (ensure-directories-exist below)
      (alexandria:write-string-into-file "below before" below)
      (let ((deep (merge-pathnames "notes/deep.org" dir)))
        (alexandria:write-string-into-file (format nil "#+export_file_name: out/below~%Text.~%") deep)
        (export-session deep (list (export-command "org-export-docx"))))
      (false (string= "below before" (alexandria:read-file-into-string below :external-format :latin-1)))
      ;; a symbolic link there leading out of the note's directory is outside: asked, what it leads to left
      (let ((target (merge-pathnames "elsewhere/target.docx" dir)))
        (ensure-directories-exist target)
        (alexandria:write-string-into-file "led to" target)
        (delete-file other)
        (sb-posix:symlink (namestring target) (namestring other))
        (export-session file (list (export-command "org-export-docx") "n o RET"))
        (is string= "led to" (alexandria:read-file-into-string target))
        ;; an absolute name elsewhere is asked about too
        (let ((whole (merge-pathnames "notes/whole.org" dir)))
          (alexandria:write-string-into-file
           (format nil "#+export_file_name: ~a~%Text.~%" (namestring (merge-pathnames "elsewhere/target" dir))) whole)
          (export-session whole (list (export-command "org-export-docx") "n o RET")))
        (is string= "led to" (alexandria:read-file-into-string target)))
      ;; a directory below the note's that is an evidence directory is never written in, though a name inside
      ;; the note's directory is otherwise written over unasked: only the evidence refusal stops this one
      (let ((evidence tuatara-user:*evidence-directories*)
            (held (merge-pathnames "notes/case/theirs.docx" dir)))
        (ensure-directories-exist held)
        (alexandria:write-string-into-file "kept as evidence" held)
        (alexandria:write-string-into-file (format nil "#+export_file_name: case/theirs~%Text.~%")
                                           (merge-pathnames "notes/held.org" dir))
        (setf tuatara-user:*evidence-directories* (list (namestring (merge-pathnames "notes/case/" dir))))
        (unwind-protect
             (progn
               ;; refused before any job starts, with the words saying why
               (let ((buffer (tuatara.io:visit-file (namestring (merge-pathnames "notes/held.org" dir)))))
                 (unwind-protect
                      (multiple-value-bind (allowed why) (tuatara.export::export-target-allowed-p buffer '("docx"))
                        (false allowed)
                        (true (search "evidence" why)))
                   (tuatara.buffer:kill-buffer buffer)))
               ;; and in a session too, where the job checks again where it writes
               (export-session (merge-pathnames "notes/held.org" dir) (list (export-command "org-export-docx"))))
          (setf tuatara-user:*evidence-directories* evidence))
        (is string= "kept as evidence" (alexandria:read-file-into-string held))))
    (let ((file (merge-pathnames "notes/own.org" dir)) (own (merge-pathnames "notes/own.docx" dir)))
      (alexandria:write-string-into-file "the export before" own)
      (alexandria:write-string-into-file (format nil "#+export_file_name: own~%Text.~%") file)
      (export-session file (list (export-command "org-export-docx")))
      (false (string= "the export before" (alexandria:read-file-into-string own :external-format :latin-1))))
    ;; a subtree exported alone, its headline's EXPORT_FILE_NAME outside: asked too
    (let ((file (merge-pathnames "notes/part.org" dir)) (made (merge-pathnames "elsewhere/part.tex" dir)))
      (alexandria:write-string-into-file
       (format nil
               "#+title: Part~%* Findings~%:PROPERTIES:~%:EXPORT_FILE_NAME: ../elsewhere/part~%:END:~%Text.~%") file)
      (let ((f (export-session file
                               (list (concatenate 'string "j C-u " (export-command "org-export-latex-enhanced"))
                                     "n o RET")
                               :width (width-for dir))))
        (true (tuatara.frontend.fake:fake-frame-showing f "writes "))
        (false (probe-file made))))))

(define-test (latex-export tables-in-columns)
  ;; a table in columns is kept whole (longtable cannot be in columns): a float of its own, as wide as its column
  (let ((latex (org-latex-of
                (format nil "* Two~%:EXPORT:~%columns: 2~%:END:~%#+caption: Counts~%| a | b |~%|---+---|~%| 1 | 2 |~%~%* After~%| c |~%")
                :enhanced t)))
    (true (cl-ppcre:scan "(?s)\\\\begin\\{multicols\\}.*\\\\begin\\{table\\}\\[H\\].*\\\\caption\\{Counts\\}.*\\\\begin\\{tabular" latex) "~a" latex)
    (false (cl-ppcre:scan "(?s)\\\\begin\\{multicols\\}.*\\\\begin\\{(?:long|xl)tab.*\\\\end\\{multicols\\}" latex))
    ;; outside the columns, as before
    (true (cl-ppcre:scan "(?s)\\\\end\\{multicols\\}.*\\\\begin\\{(?:longtable|xltabular)\\}" latex)))
  (true (tuatara.defaults::latex-template-body-in-columns-p "\\begin{multicols}{2}{{{body}}}\\end{multicols}"))
  (false (tuatara.defaults::latex-template-body-in-columns-p "\\begin{multicols}{2}x\\end{multicols}{{{body}}}")))

(define-test (latex-export names-with-brackets)
  ;; a note named with [ ] * ?, as files from elsewhere are: its PDF and Word document made all the same
  (is string= "survey [1]" (tuatara.io:native-file-stem "/x/survey [1].org"))
  (is string= "org" (tuatara.io:native-file-type "/x/survey [1].org"))
  (false (tuatara.io:native-file-type "/x/.bashrc"))
  (with-test-directory (dir)
    (let ((file (merge-pathnames "notes/" dir)))
      (ensure-directories-exist file)
      (let ((note (concatenate 'string (namestring file) "survey [1].org")))
        (with-open-file (o (uiop:parse-native-namestring note) :direction :output) (format o "#+title: T~%Text.~%"))
        (export-session note (list (export-command "org-export-docx")))
        (true (tuatara.io:path-stamp (concatenate 'string (namestring file) "survey [1].docx")))
        (when (tuatara.export::latex-engines-found)
          (export-session note (list (export-command "org-export-latex-pdf")))
          (true (tuatara.io:path-stamp (concatenate 'string (namestring file) "survey [1].pdf"))))))))

(define-test (latex-export lengths-read-alike)
  ;; one reading of a setting's length for both exports: a share with a point, a number alone in points
  (is string= "0.333\\linewidth" (tuatara.defaults::org-latex-length "33.3%"))
  (is string= "8pt" (tuatara.defaults::org-latex-length "8"))
  (is string= "2.5cm" (tuatara.defaults::org-latex-length "2.5cm"))
  (is string= "0.5\\textwidth" (tuatara.defaults::org-latex-length "0.5\\textwidth"))
  (is equal '(333/10 :share) (multiple-value-list (tuatara.defaults::setting-length "33.3%")))
  (is equal '(8 :pt) (multiple-value-list (tuatara.defaults::setting-length "8"))))

(define-test (latex-export number-columns-read-alike)
  ;; a column the editor sets to the right is set to the right in the export too: hex, NaN and inf are numbers
  (let ((table (format nil "| Name | Mask | Value |~%| a | 0xff | inf |~%| b | 0x1F | NaN |~%")))
    (is equal '(:left :right :right)
        (tuatara.defaults::org-table-alignments '(#("Name" "Mask" "Value") #("a" "0xff" "inf") #("b" "0x1F" "NaN")) 3))
    (true (search "\\begin{tabular}{lrr}" (org-latex-of table)))))

(define-test (latex-export character-ranges-found-by-halves)
  ;; a charset read as ranges in order, a character found among them by halves
  (let ((ranges (tuatara.defaults::charset-ranges "a0-17f 20-7e 2000-206f zz")))
    (is equalp #((#x20 . #x7e) (#xa0 . #x17f) (#x2000 . #x206f)) ranges)
    (true (tuatara.defaults::characters-have-p ranges #x41))
    (true (tuatara.defaults::characters-have-p ranges #x17f))
    (false (tuatara.defaults::characters-have-p ranges #x9f))
    (false (tuatara.defaults::characters-have-p ranges #x3000))
    (false (tuatara.defaults::characters-have-p #() #x41))))

(define-test (latex-export code-indentation-as-tangled)
  ;; a tab reaches the next eighth column, so a line indented by a tab and one by eight spaces share it all
  (let ((text (format nil "#+begin_src sh~%~cfoo~%        bar~%#+end_src~%" #\Tab)))
    (true (search (format nil "\\begin{verbatim}~%foo~%bar~%\\end{verbatim}")
                  (org-latex-of text)))
    (is string= (format nil "foo~%bar~%")
        (tuatara.defaults::org-block-code
         (tuatara.defaults::org-node-of-type-at (tuatara.defaults::org-parse text) 16 'tuatara.defaults::src-block)))))

(define-test (latex-export template-places-read-alike)
  ;; both halves read a place the same way: :text given, a picture's size the Word half's alone
  (flet ((field (name way) (format nil "~a/~(~a~)" name way)))
    (is string= "A logo/path B reference/text C reference/raw"
        (tuatara.defaults::fill-latex-template "A {{{logo:path:height=1.8cm}}} B {{{reference:text}}} C {{{reference:raw}}}" #'field)))
  (is equal '(:name "logo" :condition nil :way :path :date nil :size (:height "1.8cm") :end 28)
      (tuatara.defaults::template-place "{{{logo:path:height=1.8cm}}} rest"))
  (is eq :text (nth-value 1 (tuatara.defaults::office-place "{{{reference:text}}}")))
  (is equal '("copy_to" "logo" "reference")
      (tuatara.defaults::template-places "{{{logo:path:width=3cm}}} {{{#copy_to}}}x{{{/copy_to}}} {{{reference:text}}}")))

(define-test (latex-export docx-built-in-as-a-template)
  ;; Tuatara's own look is a template filled as one of yours is: what the note gives, and nothing for what it does not
  (let ((with (docx-text (tuatara.defaults::org-docx-document
                          (format nil "#+title: T~%#+subtitle: S~%#+author: A~%#+date: 2026-10-07~%* H~%Text.~%"))))
        (without (docx-parts-text (tuatara.defaults::org-docx-document
                                   (format nil "#+options: toc:nil author:nil~%Text.~%")))))
    (true (search "<w:pStyle w:val=\"Title\"/>" with))
    (true (search ">S</w:t>" with))
    (true (search "<w:pStyle w:val=\"Date\"/>" with))
    (true (search "<w:pStyle w:val=\"TOCHeading\"/>" with))
    ;; no title, author or contents asked: no paragraph of theirs, no place left in the text
    (false (search "<w:pStyle w:val=\"Title\"/>" without))
    (false (search "<w:pStyle w:val=\"Author\"/>" without))
    (false (search "<w:pStyle w:val=\"TOCHeading\"/>" without))
    (false (search "{{{" without))
    ;; its parts' relations written whole, no stray characters between them
    (false (search "~" without)))
  ;; a keyword's value is words alone: A. is no list's bullet, * no heading
  (let ((text (docx-text (tuatara.defaults::org-docx-document (format nil "#+title: * Star~%#+author: A. Writer~%Text.~%")))))
    (true (search ">A. Writer<" text))
    (true (search ">* Star<" text)))
  (let ((latex (org-latex-of (format nil "#+title: * Star~%#+author: A. Writer~%Text.~%")
                             :enhanced t)))
    (true (search "A. Writer" latex))))

(define-test (latex-export files-from-the-note-directory)
  ;; an untrusted note (*untrusted-directories*) takes setup files and pictures from its directory and
  ;; those in it alone; one elsewhere, a link leading out too, is left out and said; a trusted note
  ;; takes them from anywhere
  (with-test-directory (dir)
    (let ((note-directory (merge-pathnames "survey/" dir))
          (outside (merge-pathnames "private/" dir)))
      (ensure-directories-exist (merge-pathnames "sub/" note-directory))
      (ensure-directories-exist outside)
      (dolist (directory (list (merge-pathnames "sub/" note-directory) outside))
        (alexandria:write-string-into-file (format nil
                                                   "#+latex_header: \\usepackage{~amark}~%"
                                                   (if (eq directory outside) "outside" "inside"))
                                           (merge-pathnames "setup.org" directory))
        (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                                (merge-pathnames "pic.png" directory)))
      (sb-posix:symlink (namestring (merge-pathnames "pic.png" outside))
                        (namestring (merge-pathnames "link.png" note-directory)))
      (sb-posix:symlink (namestring outside) (namestring (merge-pathnames "linked" note-directory)))
      ;; a .. or a directory that is a link, leading out, is not in the note's directory (clock tables and archives ask so too)
      (let ((case (namestring note-directory)))
        (true (tuatara.defaults::org-path-beside-p (concatenate 'string case "sub/setup.org") case))
        (true (tuatara.defaults::org-path-beside-p (concatenate 'string case "sub/not-there.org") case))
        (false (tuatara.defaults::org-path-beside-p (concatenate 'string case "../private/setup.org") case))
        (false (tuatara.defaults::org-path-beside-p (concatenate 'string case "sub/../../private/setup.org") case))
        (false (tuatara.defaults::org-path-beside-p (concatenate 'string case "linked/setup.org") case))
        (false (tuatara.defaults::org-path-beside-p (concatenate 'string case "linked/not-there.org") case)))
      (let ((file (namestring (merge-pathnames "note.org" note-directory)))
            (text (format nil "#+setupfile: sub/setup.org~%#+setupfile: ../private/setup.org~%~%[[file:sub/pic.png]]~%~%[[file:../private/pic.png]]~%~%[[file:link.png]]~%")))
        (let ((tuatara-user:*untrusted-directories* (list (namestring note-directory))))
          (multiple-value-bind (latex named notes) (org-latex-of text :file file)
            (declare (ignore named))
            (true (search "insidemark" latex))
            (false (search "outsidemark" latex))
            (true (search "sub/pic.png}" latex))
            (false (search "private/pic.png}" latex))
            (false (cl-ppcre:scan "includegraphics\\[[^]]*\\]\\{[^}]*link\\.png\\}" latex))
            (true (search "\\fbox{\\texttt{link.png}}" latex))
            (is = 1 (count-matches "\\includegraphics" latex))
            (is = 3 (count-if (lambda (n) (search "outside the note's directory" n)) notes) "~s" notes))
          (multiple-value-bind (octets named notes) (tuatara.defaults::org-docx-document text :file file)
            (declare (ignore named))
            (is = 1 (count-if (lambda (e) (search "media/" (getf e :name)))
                              (tuatara.defaults::zip-entries (coerce octets '(simple-array (unsigned-byte 8) (*))))))
            (is = 3 (count-if (lambda (n) (search "outside the note's directory" n)) notes) "~s" notes)))
        ;; a trusted note: taken in from elsewhere too
        (let ((tuatara-user:*untrusted-directories* '()))
          (multiple-value-bind (latex named notes) (org-latex-of text :file file)
            (declare (ignore named))
            (true (search "outsidemark" latex))
            (true (search "private/pic.png}" latex))
            (false (find-if (lambda (n) (search "outside the note's directory" n)) notes))))))))

(define-test (latex-export note-trusted-by-where-it-really-is)
  ;; a note reached by a link from a trusted directory into an untrusted one is untrusted; a trusted note
  ;; leaves out a picture in an evidence directory, and says so
  (with-test-directory (dir)
    (let* ((fetched (ensure-directories-exist (merge-pathnames "fetched/" dir)))
           (notes (ensure-directories-exist (merge-pathnames "notes/" dir)))
           (case (ensure-directories-exist (merge-pathnames "case/" dir)))
           (private (ensure-directories-exist (merge-pathnames "private/" dir)))
           (link (namestring (merge-pathnames "evil.org" notes)))
           (text (format nil "[[file:~a]]~%" (namestring (merge-pathnames "pic.png" private))))
           (tuatara-user:*untrusted-directories* (list (namestring fetched)))
           (evidence tuatara-user:*evidence-directories*))
      (dolist (directory (list private case))
        (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                                (merge-pathnames "pic.png" directory)))
      (alexandria:write-string-into-file text (merge-pathnames "evil.org" fetched))
      (sb-posix:symlink (namestring (merge-pathnames "evil.org" fetched)) link)
      (multiple-value-bind (latex named notes) (org-latex-of text :file link)
        (declare (ignore named))
        (false (search "private/pic.png}" latex))
        (true (find-if (lambda (n) (search "outside the note's directory" n)) notes) "~s" notes))
      (unwind-protect
           (progn
             (setf tuatara-user:*evidence-directories* (list (namestring case)))
             (multiple-value-bind (latex named notes)
                 (org-latex-of (format nil "[[file:~a]]~%" (namestring (merge-pathnames "pic.png" case)))
                               :file (namestring (merge-pathnames "mine.org" notes)))
               (declare (ignore named))
               (false (search "case/pic.png}" latex))
               (true (find-if (lambda (n) (search "in an evidence directory, so left out" n)) notes) "~s" notes)))
        (setf tuatara-user:*evidence-directories* evidence)))))

(define-test (latex-export templates-from-the-note-directory)
  ;; a template named by its path is taken from an untrusted note's directory, not from elsewhere;
  ;; a trusted note takes it from anywhere
  (with-test-directory (dir)
    (let* ((notes (namestring (merge-pathnames "notes/" dir)))
           (tuatara-user:*untrusted-directories* (list notes))
           (inside (merge-pathnames "notes/mine.tex" dir))
           (outside (merge-pathnames "elsewhere/theirs.tex" dir)))
      (ensure-directories-exist inside)
      (ensure-directories-exist outside)
      (alexandria:write-string-into-file "inside template" inside)
      (alexandria:write-string-into-file "outside template" outside)
      (is string= "inside template" (tuatara.defaults::latex-template-for "./mine" notes))
      (fail (tuatara.defaults::latex-template-for "../elsewhere/theirs" notes))
      (let ((tuatara-user:*untrusted-directories* '()))
        (is string= "outside template" (tuatara.defaults::latex-template-for "../elsewhere/theirs" notes)))
      ;; your own templates' directory, named by its full path, and a link out of the note's directory
      (let ((own (concatenate 'string (tuatara.defaults::latex-templates-directory) "tuatara-test-own.tex")))
        (ensure-directories-exist own)
        (unwind-protect
             (progn
               (alexandria:write-string-into-file "own template" own :if-exists :supersede)
               (is string= "own template" (tuatara.defaults::latex-template-for own notes)))
          (delete-file own)))
      (sb-posix:symlink (namestring outside) (namestring (merge-pathnames "notes/link.tex" dir)))
      (fail (tuatara.defaults::latex-template-for "./link" notes)))))

(define-test (latex-export unconfined-asked-first)
  ;; with no sandbox, the export asks before LaTeX runs with your rights: n runs nothing, y runs it and says so
  (without-landlock
    (with-test-directory (dir)
      (let* ((file (merge-pathnames "notes.org" dir))
             (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex")))
             (tuatara-user:*sandbox* nil))
        (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%") file)
        (pdf-forget)
        (let ((f (export-session file (list (export-command "org-export-latex-pdf") "n RET") :width 200)))
          (true (tuatara.frontend.fake:fake-frame-showing f "LaTeX would run without the sandbox"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Not exported: LaTeX runs only shut in the sandbox unless you say yes")))
        (false (probe-file (merge-pathnames "notes.pdf" dir)))
        (false (probe-file (merge-pathnames "notes.tex" dir)))
        (let ((f (export-session file (list (export-command "org-export-latex-pdf") "y RET") :width 200)))
          (true (tuatara.frontend.fake:fake-frame-showing f "LaTeX ran without the sandbox")))
        (true (probe-file (merge-pathnames "notes.pdf" dir)))
        ;; writing the LaTeX alone runs no LaTeX program, so nothing is asked
        (let ((f (export-session file (export-command "org-export-latex") :width 200)))
          (false (tuatara.frontend.fake:fake-frame-showing f "would run without the sandbox")))))))

(define-test (latex-export unconfined-refused-for-outside-notes)
  ;; with no sandbox, a note from outside is not exported, and nothing is asked: LaTeX never runs with your
  ;; rights for it
  (without-landlock
    (with-test-directory (dir)
      (let* ((file (merge-pathnames "notes.org" dir))
             (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex")))
             (tuatara-user:*sandbox* nil)
             (tuatara-user:*untrusted-directories* (list (namestring dir))))
        (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%") file)
        (pdf-forget)
        ;; opened safely, as a file from outside is, then opened as usual: exported only shut in all the same
        (let ((f (export-session file (list "M-x e n d - s a f e - v i s i t RET" (export-command "org-export-latex-pdf"))
                                 :width 200)))
          (true (message-says f "notes.org came from outside: it is exported only shut in"))
          (false (tuatara.frontend.fake:fake-frame-showing f "Run LaTeX without the sandbox?")))
        (false (probe-file (merge-pathnames "notes.pdf" dir)))
        (false (probe-file (merge-pathnames "notes.tex" dir)))))))

(define-test (latex-export unconfined-refused-for-outside-setup-file)
  ;; with no sandbox, a note of your own taking in a setup file from outside is not run with your rights, though
  ;; you said yes: what that file says would reach LaTeX unconfined
  (without-landlock
    (with-test-directory (dir)
      (let* ((outside (merge-pathnames "outside/" dir))
             (file (merge-pathnames "notes.org" dir))
             (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex")))
             (tuatara-user:*sandbox* nil)
             (tuatara-user:*untrusted-directories* (list (namestring outside))))
        (ensure-directories-exist outside)
        (alexandria:write-string-into-file (format nil "#+latex_header: \\usepackage{xcolor}~%")
                                           (merge-pathnames "setup.org" outside))
        (alexandria:write-string-into-file (format nil "#+title: Notes~%#+setupfile: ~asetup.org~%* One~%Text~%"
                                                   (namestring outside))
                                           file)
        (pdf-forget)
        (let ((f (export-session file (list (export-command "org-export-latex-pdf") "y RET") :width 200)))
          (true (message-says f "setup.org came from outside: it is exported only shut in")))
        (false (probe-file (merge-pathnames "notes.pdf" dir)))))))

(define-test (latex-export held-by-landlock-without-sandbox)
  ;; with no sandbox but Landlock to be had, LaTeX is held by it to the places it would be shown, nothing asked
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "notes.org" dir))
           (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex")))
           (tuatara-user:*sandbox* nil)
           (held '()))
      (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%") file)
      (pdf-forget)
      (sb-int:encapsulate 'tuatara.io:sandbox-run 'held
                          (lambda (old program arguments &rest keys &key landlock &allow-other-keys)
                            (if (search "xelatex" program)
                                (progn (push landlock held)
                                       (values (make-array 0 :element-type '(unsigned-byte 8)) :failed "stand-in"))
                                (apply old program arguments keys))))
      (unwind-protect
           (call-with-landlock-as
            t (lambda ()
                (let ((f (export-session file (export-command "org-export-latex-pdf") :width 200)))
                  (false (tuatara.frontend.fake:fake-frame-showing f "Run LaTeX without the sandbox?")))))
        (sb-int:unencapsulate 'tuatara.io:sandbox-run 'held))
      (true held)
      (true (every #'identity held)))))

(define-test (latex-export directory-not-shown-is-said)
  ;; a note beside your private keys: LaTeX is shown the note alone, and that is said once, with why, whether the PDF
  ;; is made or not
  (with-test-home (home)
    (let ((there (namestring home)))
      (ensure-directories-exist (format nil "~adotfiles/ssh/" there))
      (sb-posix:symlink "dotfiles/ssh" (format nil "~a.ssh" there))
      (let* ((tex (namestring (put-file (merge-pathnames "dotfiles/note.tex" home) "x")))
             (job (tuatara.export::make-pdf-export nil tex :latex :file nil nil nil))
             (words "dotfiles/ is not shown to TeX, shut in: your private keys are kept there"))
        (setf (tuatara.export::pdf-export-engines job) '(("lualatex" . "/bin/false")))
        (dotimes (time 2)
          (let ((directories (getf (tuatara.export::latex-sandbox-places job tex "/bin/false" "/build/") :directories)))
            (true (member tex directories :test #'equal))
            (false (find (format nil "~adotfiles" there) directories
                         :test (lambda (a b) (string= a (string-right-trim "/" (if (consp b) (car b) b))))))))
        (is = 1 (length (tuatara.export::pdf-export-notes job)))
        (true (search words (or (tuatara.export::missing-characters-words job) "")))
        (is equal (tuatara.export::pdf-export-notes job) (tuatara.export::latex-places-unshown job tex))
        ;; in the echo area, no program making the PDF
        (let* ((programs (ensure-directories-exist (merge-pathnames "bin/" home)))
               (tuatara-user:*latex-engines* (list (stand-in-latex programs "xelatex-broken" :fail t)))
               (f (export-session tex (export-command "latex-export-pdf") :width 400)))
          (true (tuatara.frontend.fake:fake-frame-showing f "xelatex-broken failed"))
          (true (tuatara.frontend.fake:fake-frame-showing f words)))))))

(define-test (latex-export unconfined-question-is-short)
  ;; the question asked before LaTeX runs with your rights is short; why, and what each answer does, is in its details
  (let ((asked nil))
    (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'record
                        (lambda (function prompt &rest arguments)
                          (declare (ignore function))
                          (setf asked (cons prompt arguments))
                          nil))
    (unwind-protect
         (let ((tuatara-user:*sandbox* nil))
           (call-with-landlock-as nil #'tuatara.export::latex-unconfined-allowed-p))
      (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'record))
    (true (< (length (first asked)) 60) "~a" (first asked))
    (true (search "Run LaTeX without the sandbox" (first asked)))
    (let ((details (details-text (getf (rest asked) :details))))
      (true (search "could read any of your files (it writes only in its working directory)" details) "~a" details)
      (true (search "n  nothing is exported" details)))))

(define-test (latex-export engine-shut-in)
  ;; LaTeX's own Lua, run by lualatex for a document, reads only the document's directory and TeX's own,
  ;; writes nowhere in it, and the PDF is made all the same; without a sandbox it runs as before, and that is said
  (let ((tuatara-user:*latex-engines* '("lualatex")))
    (when (and (tuatara.export::latex-engines-found) (eq :ready (tuatara.io:sandbox-status)))
      (with-test-directory (dir)
        (let* ((directory (merge-pathnames "survey/" dir))
               (home (merge-pathnames "home/" dir))
               (private (namestring (merge-pathnames ".bashrc" home)))
               (tex (namestring (merge-pathnames "probe.tex" directory))))
          (ensure-directories-exist directory)
          (ensure-directories-exist home)
          (alexandria:write-string-into-file "private words" private)
          (alexandria:write-string-into-file
           (format nil "\\documentclass{article}
\\begin{document}
\\directlua{
local f = io.open('~awritten.txt', 'w')
texio.write_nl('PROBE-WRITE:' .. tostring(not (f == nil)))
if f then f:write('x') f:close() end
local g = io.open('~a', 'r')
texio.write_nl('PROBE-READ:' .. tostring(not (g == nil)))
if g then texio.write_nl('PROBE-TEXT:' .. g:read('*l')) g:close() end
}
\\IfFileExists{~a}{\\typeout{PROBE-TEX-READ:true}}{\\typeout{PROBE-TEX-READ:false}}
Shut in.
\\end{document}
" (namestring directory) private private)
           tex)
          (flet ((said ()
                   (alexandria:read-file-into-string
                    (concatenate 'string (tuatara.export::latex-build-directory tex "lualatex") "probe.log"))))
            (let ((f (export-session tex (export-command "latex-export-pdf") :width 200)))
              (true (tuatara.frontend.fake:fake-frame-showing f "probe.pdf (lualatex)"))
              (false (tuatara.frontend.fake:fake-frame-showing f "without the sandbox")))
            (true (probe-file (merge-pathnames "probe.pdf" directory)))
            (false (probe-file (merge-pathnames "written.txt" directory)))
            (let ((log (said)))
              (true (search "PROBE-WRITE:false" log) "~a" log)
              (true (search "PROBE-READ:false" log) "~a" log)
              (true (search "PROBE-TEX-READ:false" log) "~a" log)
              (false (search "private words" log)))
            ;; no sandbox here: asked first; refused, nothing is run; said yes to, made, said, and the
            ;; file outside read, as LaTeX alone allows
            (delete-file (merge-pathnames "probe.pdf" directory))
            (without-landlock
              (let ((tuatara-user:*sandbox* nil))
                (let ((f (export-session tex (list (export-command "latex-export-pdf") "n RET") :width 200)))
                  (true (tuatara.frontend.fake:fake-frame-showing f "LaTeX would run without the sandbox (turned off"))
                  (true (tuatara.frontend.fake:fake-frame-showing f "Not exported: LaTeX runs only shut in the sandbox unless you say yes")))
                (false (probe-file (merge-pathnames "probe.pdf" directory)))
                (let ((f (export-session tex (list (export-command "latex-export-pdf") "y RET") :width 200)))
                  (true (tuatara.frontend.fake:fake-frame-showing f "LaTeX ran without the sandbox (turned off")))))
            (true (probe-file (merge-pathnames "probe.pdf" directory)))
            (false (probe-file (merge-pathnames "written.txt" directory)))
            (true (search "PROBE-TEXT:private words" (said)))
            (is eq :ready (tuatara.io:sandbox-status))))))))

(define-test (latex-export error-lines-found-quickly)
  ;; the line of each missing character is found without counting the note's lines again each time
  (flet ((seconds (lines)
           (let* ((text (with-output-to-string (out) (dotimes (k lines) (format out "line ~d~%" k))))
                  (job (tuatara.export::make-pdf-export nil "/notes/kea.org" :org :file nil nil nil)))
             (setf (tuatara.export::pdf-export-tex job) "/notes/kea.tex"
                   (tuatara.export::pdf-export-text job) text
                   (tuatara.export::pdf-export-map job) (list (list 1 (- (length text) 20) (1- (length text)))))
             (let ((start (monotonic-seconds)))
               (dotimes (k 300) (tuatara.export::error-place job (list :line (+ 1 (mod k 3)))))
               (- (monotonic-seconds) start)))))
    (let ((small (seconds 20000)) (large (seconds 320000)))
      (true (< large (+ 0.2 (* 4 small))) "20,000 lines in ~,3f s, 320,000 in ~,3f s" small large))))

(define-test (latex-export sockets-never-shown-whole)
  ;; /tmp and the runtime directory hold other programs' sockets: never shown whole to LaTeX shut in
  (false (tuatara.io:shown-place-p "/tmp/"))
  (let ((runtime (tuatara.runtime:own-variable "XDG_RUNTIME_DIR")))
    (when (and runtime (plusp (length runtime)))
      (false (tuatara.io:shown-place-p runtime)))))

(define-test (latex-export places-the-sandbox-refuses-never-shown-whole)
  ;; what the sandbox will not show a program is not offered it whole either: one of its own
  ;; directories, a directory holding your programs' sockets
  (false (tuatara.io:shown-place-p "/usr"))
  (false (tuatara.io:shown-place-p "/run"))
  (true (tuatara.io:shown-place-p "/opt/texlive"))
  (false (tuatara.io:shown-place-p "/etc/")))

(define-test (latex-export pictures-from-elsewhere)
  ;; a picture the document includes from a directory it does not see: shown to LaTeX, that file alone, read
  ;; only, once its contents say it is a picture; a file named as one that is not, never
  (with-test-directory (dir)
    (let* ((elsewhere (ensure-directories-exist (merge-pathnames "Pictures/Misc/" dir)))
           (logo (namestring (merge-pathnames "logo.png" elsewhere)))
           (fake (namestring (merge-pathnames "secret.png" elsewhere)))
           (directory (ensure-directories-exist (merge-pathnames "notes/" dir)))
           (tex (namestring (merge-pathnames "report.tex" directory))))
      (alexandria:write-byte-vector-into-file *one-pixel-png* logo)
      (alexandria:write-string-into-file "private words" fake)
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\usepackage{graphicx}~%\\begin{document}~%\\includegraphics[width=1cm]{~a}~%\\includegraphics{~a}~%\\includegraphics{local.png}~%\\end{document}~%" logo fake)
       tex)
      ;; only when one's own template or setup file names it: never from the note's own text
      (is equal (list logo)
          (tuatara.export::latex-picture-files tex (list (format nil "\\includegraphics{~a}" logo) fake)))
      (false (tuatara.export::latex-picture-files tex '()))
      (false (tuatara.export::latex-picture-files tex (list "an unrelated template")))
      ;; a name the trusted text has only as a piece of a longer name, or in words, is not its picture
      (false (tuatara.export::latex-picture-files
              tex (list (format nil "\\includegraphics{~a.bak}" logo) (format nil "% the logo is ~a" logo))))
      (let ((job (tuatara.export::make-pdf-export nil tex :org :file nil nil nil)))
        (setf (tuatara.export::pdf-export-trusted job)
              (list (format nil "\\includegraphics{~a}" logo) (format nil "\\includegraphics{~a}" fake)))
        (is equal '() (tuatara.export::latex-places-unshown job tex))
        (destructuring-bind (&key directories &allow-other-keys)
            (tuatara.export::latex-sandbox-places job tex (stand-in-latex dir "xelatex") "/build/")
          (true (member logo directories :test #'string=))
          (false (member fake directories :test #'string=))
          (false (member (string-right-trim "/" (namestring elsewhere)) directories :test #'string=))))
      ;; a LaTeX file exported as it is: its pictures from elsewhere only when it is trusted
      (let ((job (tuatara.export::make-pdf-export nil tex :latex :file nil nil nil)))
        (let ((tuatara-user:*untrusted-directories* (list (namestring directory))))
          (destructuring-bind (&key directories &allow-other-keys)
              (tuatara.export::latex-sandbox-places job tex (stand-in-latex dir "xelatex") "/build/")
            (false (member logo directories :test #'string=))))
        (let ((tuatara-user:*untrusted-directories* '()))
          (destructuring-bind (&key directories &allow-other-keys)
              (tuatara.export::latex-sandbox-places job tex (stand-in-latex dir "xelatex") "/build/")
            (true (member logo directories :test #'string=)))))
      ;; made into a PDF by a LaTeX program shut in, where there is one
      (let ((tuatara-user:*latex-engines* '("lualatex"))
            (tuatara-user:*untrusted-directories* '()))
        (when (and (tuatara.export::latex-engines-found) (eq :ready (tuatara.io:sandbox-status)))
          (alexandria:write-string-into-file
           (format nil "\\documentclass{article}~%\\usepackage{graphicx}~%\\begin{document}~%\\includegraphics[width=1cm]{~a}~%\\end{document}~%" logo)
           tex :if-exists :supersede)
          (let ((f (export-session tex (export-command "latex-export-pdf") :width 200)))
            (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf (lualatex)")))
          (true (probe-file (merge-pathnames "report.pdf" directory))))))))

(define-test (latex-export engine-shown-its-directories)
  ;; what a LaTeX program shut in is shown: the document's directory, TeX's own and
  ;; your fonts, read only; its working directory to write in; TeX's own cache written apart
  (with-test-directory (dir)
    (let* ((directory (namestring (ensure-directories-exist (merge-pathnames "survey/" dir))))
           (engine (stand-in-latex dir "xelatex"))
           (tex (concatenate 'string directory "notes.tex"))
           (job (tuatara.export::make-pdf-export nil tex :latex :file nil nil nil)))
      (destructuring-bind (&key directories writable overlays)
          (tuatara.export::latex-sandbox-places job tex engine "/build/")
        (true (member directory directories :test #'string=))
        (is equal '("/build/") writable)
        (is equal '() overlays)
        ;; the pictures an export draws are never shown as a directory
        (false (find-if (lambda (d) (search "latex/pictures" d)) directories)))
      ;; never the root, the home directory nor a directory holding it, whole: a note there shows only its LaTeX
      ;; and the files its pictures are drawn from (nothing is written: the paths are only worked out)
      (let* ((home (tuatara.export::latex-home)))
        (false (tuatara.io:shown-place-p "/"))
        (false (tuatara.io:shown-place-p home))
        (false (tuatara.io:shown-place-p (tuatara.io:parent-path home)))
        (true (tuatara.io:shown-place-p directory))
        (let* ((given (concatenate 'string home "/given.tex"))
               (job (tuatara.export::make-pdf-export nil (concatenate 'string home "/given.org") :org :file nil nil nil))
               (picture (concatenate 'string directory "drawn.png")))
          (setf (tuatara.export::pdf-export-pictures job) (list picture))
          (let ((directories (getf (tuatara.export::latex-sandbox-places job given engine "/build/") :directories)))
            (true (member given directories :test #'string=))
            (true (member picture directories :test #'string=))
            (false (find-if (lambda (d)
                              (member (string-right-trim "/" d)
                                      (list home (string-right-trim "/" (tuatara.io:parent-path home)))
                                      :test #'string=))
                            directories)
                   "~s" directories))))
      ;; the directories texmf.cnf is looked for in (TEXMFCNF) shown too: a TeX Live in a hidden directory of
      ;; home, its settings found there, and the TEXMFCNF your shell may set
      (let* ((bin (namestring (ensure-directories-exist (merge-pathnames "texlive/bin/" dir))))
             (tex-engine (stand-in-latex bin "xelatex"))
             (kpsewhich (concatenate 'string bin "kpsewhich")))
        (put-program
         kpsewhich
         (format nil "#!/bin/sh~%printf '%s\\n' '{~a.texlive/web2c,/usr/share/texmf/web2c,~a,/}' '~atexlive' '~atexlive/texmf-dist' '' '' '' '' '' '{}' '~atexlive/texmf-var'~%"
                 (namestring dir) (tuatara.export::latex-home) (namestring dir) (namestring dir) (namestring dir)))
        (multiple-value-bind (trees var) (tuatara.export::tex-trees tex-engine)
          (true (member (format nil "~a.texlive/web2c" (namestring dir)) trees :test #'string=) "~s" trees)
          (false (member "/usr/share/texmf/web2c" trees :test #'string=))
          ;; never the whole home or the root, whatever a setting says
          (false (member (tuatara.export::latex-home) trees :test #'string=))
          (false (member "" trees :test #'string=))
          (true (member (format nil "~atexlive/texmf-dist" (namestring dir)) trees :test #'string=))
          (is string= (format nil "~atexlive/texmf-var" (namestring dir)) var)))
      ;; TeX Live's directories as kpsewhich beside it tells them; its cache seen, written apart
      (let ((real (cdr (first (let ((tuatara-user:*latex-engines* '("lualatex")))
                                (tuatara.export::latex-engines-found))))))
        (when (and real (tuatara.io:find-program (concatenate 'string (tuatara.io:parent-path real) "kpsewhich")))
          (multiple-value-bind (trees var) (tuatara.export::tex-trees real)
            (true (member (string-right-trim "/" (tuatara.io:parent-path real)) trees :test #'string=))
            (true (some (lambda (tree) (search "texmf-dist" tree)) trees) "~s" trees)
            (when var
              (destructuring-bind (&key overlays writable &allow-other-keys)
                  (tuatara.export::latex-sandbox-places job tex real "/build/")
                (true (or (find var overlays :key #'first :test #'string=)
                          (find var writable :key (lambda (w) (and (consp w) (cdr w))) :test #'equal)))
                (false (find var (getf (tuatara.export::latex-sandbox-places job tex real "/build/") :directories)
                             :test #'string=))))))))))

(define-test (latex-export pictures-only-from-own-templates)
  ;; a note's own raw LaTeX cannot have a file from elsewhere shown to LaTeX: only its template's text is trusted
  (let ((trusted (getf (tuatara.defaults::org-latex-parts
                             (format nil "#+latex: \\includegraphics{/elsewhere/passport.pdf}~%Words.~%")
                             :enhanced t)
                            :trusted)))
    (true trusted)
    (false (some (lambda (text) (search "/elsewhere/passport.pdf" text)) trusted))))

(define-test (latex-export template-logo-shown-to-the-sandbox)
  ;; the logo a template asks the note for ({{{logo:path}}}) from your logos directory is shown to LaTeX shut
  ;; in, that file alone and read only, as the template's own pictures are
  (with-test-directory (dir)
    (with-test-directory (logos)
      (let* ((tuatara-user:*logos-directory* (namestring logos))
             (tuatara-user:*untrusted-directories* '())
             (logo (namestring (merge-pathnames "logo.png" logos)))
             (note (namestring (merge-pathnames "note.org" dir)))
             (tex (namestring (merge-pathnames "note.tex" dir))))
        (alexandria:write-byte-vector-into-file *one-pixel-png* logo)
        (alexandria:write-string-into-file
         (format nil "\\documentclass{article}~%\\usepackage{graphicx}~%\\begin{document}~%~
                      \\includegraphics[height=1cm]{{{{logo:path}}}}~%{{{body}}}~%\\end{document}~%")
         (merge-pathnames "report.tex" dir))
        (let ((parts (tuatara.defaults::org-latex-parts (format nil "#+template: ./report~%#+logo: logo.png~%Text.~%")
                                                        :file note :enhanced t))
              (job (tuatara.export::make-pdf-export nil note :org :file nil nil nil)))
          (true (search logo (getf parts :latex)))
          (alexandria:write-string-into-file (getf parts :latex) tex)
          (setf (tuatara.export::pdf-export-trusted job) (getf parts :trusted)
                (tuatara.export::pdf-export-pictures job) (getf parts :pictures))
          (destructuring-bind (&key directories &allow-other-keys)
              (tuatara.export::latex-sandbox-places job tex (stand-in-latex dir "xelatex") "/build/")
            (true (member logo directories :test #'string=) "~s" directories)
            (false (member (string-right-trim "/" (namestring logos)) directories :test #'string=))))))))

(define-test (latex-export logos-from-several-directories)
  ;; *logos-directory* as a list: a name alone is looked for in each in order, the first that has it giving
  ;; it; a picture an untrusted note names by its path is let in from any of them, never from elsewhere
  (with-test-directory (dir)
    (with-test-directory (first)
      (with-test-directory (second)
        (with-test-directory (elsewhere)
          (let ((tuatara-user:*logos-directory* (list (namestring first) (namestring second)))
                (tuatara-user:*untrusted-directories* (list (namestring dir))))
            (dolist (path (list (merge-pathnames "both.png" first) (merge-pathnames "both.png" second)
                                (merge-pathnames "later.png" second) (merge-pathnames "stray.png" elsewhere)))
              (alexandria:write-byte-vector-into-file *one-pixel-png* path))
            (is equal (list (namestring first) (namestring second)) (tuatara.defaults::logos-directories))
            (flet ((picture (value)
                     (let ((tuatara.defaults::*org-export*
                             (tuatara.defaults::make-org-export "" (namestring dir)
                                                                (namestring (merge-pathnames "note.org" dir)))))
                       (tuatara.defaults::template-picture-path value))))
              (is string= (namestring (merge-pathnames "both.png" first)) (picture "both.png"))
              (is string= (namestring (merge-pathnames "later.png" second)) (picture "later.png"))
              (is string= (namestring (merge-pathnames "later.png" second))
                  (picture (namestring (merge-pathnames "later.png" second))))
              (false (picture "missing.png"))
              (false (picture (namestring (merge-pathnames "stray.png" elsewhere)))))
            ;; an export never writes in any of them unasked
            (let ((kept (tuatara.export::export-kept-places)))
              (true (member (namestring first) kept :test #'string=))
              (true (member (namestring second) kept :test #'string=)))))))))

(define-test (latex-export docx-footnote-style)
  ;; a footnote's paragraphs take the footnotes' own style
  (let ((text (docx-text (tuatara.defaults::org-docx-document (format nil
                                                                      "Seen there.[fn:1]~%~%[fn:1] On the log.~%")))))
    (let* ((at (search "On the log." text))
           (paragraph (search "<w:p>" text :from-end t :end2 at)))
      (true (search "<w:pStyle w:val=\"FootnoteText\"/>" text :start2 paragraph :end2 at)))))

(define-test (latex-export brackets-after-a-break)
  ;; a line after a line break, or a table's first cell, beginning with [ is
  ;; text, never the length LaTeX's \\ can take: the break ends with \relax, the
  ;; cell begins with an empty group
  (let ((latex (org-latex-of (format nil "P — Period\\\\~%[nD] — Days\\\\~%[nH] — Hours~%~%| [x] | y |~%| z | w |~%"))))
    (true (search (format nil "Period\\\\\\relax~%[nD] — Days\\\\\\relax~%[nH]") latex))
    (true (search "{}[x] & y\\\\" latex))
    (true (search "z & w\\\\" latex))))

(define-test (latex-export setting-words-read-once)
  ;; one reading of the words a setting takes, for both exports
  (is eq :left (tuatara.defaults::export-side "Left"))
  (is eq :centre (tuatara.defaults::export-side "center"))
  (is eq :centre (tuatara.defaults::export-side "centre"))
  (is eq :justify (tuatara.defaults::export-side "justify"))
  (false (tuatara.defaults::export-side "sideways"))
  (false (tuatara.defaults::export-side nil))
  ;; a value a setting does not take is said; one it takes is not
  (true (search "spacing: wibble is none of" (tuatara.defaults::export-setting-fault "spacing" "wibble")))
  (false (tuatara.defaults::export-setting-fault "spacing" "1.15"))
  (true (search "align: sideways is none of" (tuatara.defaults::export-setting-fault "align" "left sideways right")))
  (false (tuatara.defaults::export-setting-fault "align" "left Center auto"))
  (false (tuatara.defaults::export-setting-fault "style" "Roman"))
  (false (tuatara.defaults::export-setting-fault "font" "\\small"))
  (true (tuatara.defaults::export-setting-fault "columns" "two"))
  (false (tuatara.defaults::export-setting-fault "width" "anything, read where it is used")))

(define-test (latex-export setting-faults-said)
  ;; spacing: wibble and align: sideways said after both exports, with the drawer's line
  (let* ((text (format nil "Intro.~%~%:EXPORT:~%spacing: wibble~%align: sideways~%:END:~%Words.~%"))
         (latex-notes (nth-value 2 (org-latex-of text :enhanced t)))
         (docx-notes (nth-value 2 (tuatara.defaults::org-docx-document text))))
    (dolist (notes (list latex-notes docx-notes))
      (true (find-if (lambda (n) (search "Line 3, an :EXPORT: drawer: spacing: wibble is none of" n)) notes) "~s" notes)
      (true (find-if (lambda (n)
                       (search "Line 3, an :EXPORT: drawer: align: sideways is none of" n)) notes) "~s" notes))))

(define-test (latex-export table-header-and-alignment)
  ;; the header is the rows above the first rule when rows follow it, in both exports
  (let* ((tuatara.defaults::*org-export-text* (format nil "| a | 1 |~%|---+---|~%| b | 22 |~%"))
         (table (let ((found nil))
                  (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse tuatara.defaults::*org-export-text*)
                                                    (lambda (node)
                                                      (when (eq (tuatara.defaults::org-node-type node)
                                                                'tuatara.defaults::table)
                                                        (setf found (or found node)))))
                  found)))
    (multiple-value-bind (rows special standard cookies) (tuatara.defaults::org-export-table-shape table)
      (is = 1 (tuatara.defaults::export-table-header rows))
      (false (tuatara.defaults::export-table-header (list (first rows) (second rows))))
      (is equalp #(:left :right) (tuatara.defaults::table-column-alignments 2 0 standard cookies))
      (false special))))

(define-test (latex-export picture-caption-at-its-side)
  ;; a picture against a margin has its caption under it, at that side, as the Word document has it
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                            (merge-pathnames "pic.png" dir))
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (text (format nil ":EXPORT:~%position: right~%width: 30%~%:END:~%#+caption: A red box~%[[file:pic.png]]~%"))
           (latex (org-latex-of text :file file :enhanced t))
           (docx (docx-text (tuatara.defaults::org-docx-document text :file file))))
      (true (search (format nil "\\raggedleft~%\\sbox0{\\includegraphics") latex) "~a" latex)
      (true (< (search "\\begin{minipage}{\\wd0}" latex)
               (search "\\caption{A red box}" latex)
               (search "\\end{minipage}" latex)))
      (true (search "<w:pStyle w:val=\"Caption\"/><w:jc w:val=\"right\"/>" docx)))))

(define-test (latex-export annexes-on-a-page-of-their-own)
  ;; the annexes begin on a new page in the PDF and in the Word document
  (let* ((text (format nil "* Main~%Text.~%* Logs :appendix:~%Logged.~%* Tools~%:EXPORT:~%annex: yes~%:END:~%More.~%"))
         (latex (org-latex-of text :enhanced t))
         (docx (docx-text (tuatara.defaults::org-docx-document text))))
    (true (search (format nil "\\clearpage~%\\appendix~%") latex))
    (is = 1 (count-matches "\\appendix" latex))
    (let* ((at (search "Logs</w:t></w:r><w:bookmarkEnd" docx))
           (paragraph (search "<w:p>" docx :from-end t :end2 at)))
      (true (search "<w:pageBreakBefore/>" docx :start2 paragraph :end2 at)))
    (is = 1 (count-matches "<w:pageBreakBefore/>" docx))))

(define-test (latex-export program-by-its-real-directory)
  ;; a LaTeX program found through a link to its directory is run from the real directory, by the name it was found by
  (with-test-directory (dir)
    (let* ((real (namestring (merge-pathnames "real/bin/" dir)))
           (linked (namestring (merge-pathnames "linked" dir))))
      (ensure-directories-exist real)
      (alexandria:write-string-into-file "" (concatenate 'string real "xetex"))
      (sb-posix:symlink "xetex" (concatenate 'string real "xelatex"))
      (sb-posix:symlink (string-right-trim "/" real) linked)
      (is string= (concatenate 'string (tuatara.io:real-path real) "/xelatex")
          (tuatara.export::latex-program-place (concatenate 'string linked "/xelatex")))
      (is string= "/nowhere/xelatex" (tuatara.export::latex-program-place "/nowhere/xelatex")))))

(define-test (latex-export hidden-text-with-groups-inside)
  ;; a LaTeX call's argument holding groups of its own hides all of it, its words looked for as it shows
  ;; them; a call in a comment, or after \\ (a line break), hides nothing; one never closed hides the rest of
  ;; its paragraph
  (flet ((found (text) (mapcar #'second (tuatara.export::redaction-findings text :latex)))
         (inside (text) (mapcar #'third (tuatara.export::hidden-spans text :latex))))
    (is equal '("John Otago") (inside "\\R{John \\textbf{Otago}} met him."))
    (is equal '("Otago") (found (format nil "\\R{John \\textbf{Otago}} met him.~%Later Otago wrote.~%")))
    (is equal '("John~Otago") (found "\\R{John \\textbf{Otago}}; John~Otago"))
    ;; nothing given away: none found, the hidden text known
    (is equal '() (found "\\R{John \\textbf{Otago}} wrote."))
    (is = 1 (length (tuatara.export::hidden-spans "\\R{John \\textbf{Otago}} wrote." :latex)))
    ;; a call inside another is part of it
    (is equal '("Hone Raglan") (inside "\\R{Hone \\D{Raglan}} said"))
    (is equal '("Raglan") (found "\\R{Hone \\D{Raglan}} and Raglan"))
    ;; groups deeper still, a brace written as itself, a brace in a comment
    (is equal '("Hemi") (found "\\redact{Tama {b {c \\emph{Hemi}}}} then Hemi"))
    (is equal '("Kahu") (found "\\R{Rewi\\}y Kahu} and Kahu"))
    (is equal '("Tane") (found (format nil "\\R{Mere % }~%Tane} saw Tane")))
    ;; a space or a line break before the brace, a paragraph inside, the argument at the end of the text
    (is equal '("Rua") (found "\\R {Rua} Rua"))
    (is equal '("Rua") (found (format nil "\\R~%{Rua} Rua")))
    (is equal '("Pita") (found (format nil "\\R{Wiremu~%~%Pita} and Pita")))
    (is equal '("Pita") (found "Pita \\R{Pita}"))
    ;; never closed: hidden to the blank line, shown after it
    (is equal '("Aroha") (found (format nil "\\R{Aroha {more~%~%Aroha later")))
    (is equal '("Aroha") (found (format nil "\\R{Aroha {more~c~%~c~%Aroha later" #\Return #\Return)))
    ;; a line break, then letters; a call in a comment
    (is equal '() (inside "\\\\R{Kahu} Kahu"))
    (is equal '() (inside (format nil "% \\R{Kahu}~%Kahu")))
    (is equal '("Kahu") (inside "\\\\\\R{Kahu}"))))

(define-test (latex-export redactions-named-in-looked-text)
  ;; the places found before an export are named in the text looked through, though the buffer changed since
  (with-test-directory (dir)
    (let ((file (merge-pathnames "leak.org" dir))
          (asked nil))
      (alexandria:write-string-into-file
       (format nil "* Survey~%Subject {{{redact(Bo Raglan)}}}.~%Later Bo Raglan wrote.~%") file)
      (export-session file (list (lambda ()
                                   (let* ((b (tuatara.buffer:find-buffer "leak.org"))
                                          (job (tuatara.export::make-note-export
                                               b (tuatara.buffer:buffer-text b) (namestring file) :file
                                               (first tuatara.export::*note-export-formats*))))
                                     (setf (tuatara.export::export-job-looked job) (tuatara.buffer:buffer-text b)
                                           (tuatara.export::export-job-again job) #'identity)
                                     (tuatara.export::export-looked-through-p job :org)
                                     (false (tuatara.export::export-openly-agreed-p job '() '() '()))
                                     (tuatara.buffer:buffer-delete b 0 (tuatara.buffer:buffer-size b))
                                     (tuatara.buffer:buffer-insert b 0 (format nil "Gone.~%"))
                                     ;; asked, and answered no
                                     (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answered
                                                         (lambda (f prompt &rest how)
                                                           (declare (ignore f how))
                                                           (push prompt asked)
                                                           nil))
                                     (unwind-protect
                                          (true (tuatara.export::export-asked-again job "the document"))
                                       (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answered))
                                     ;; C-g is no
                                     (tuatara.command:message "asked again")
                                     (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'quit
                                                         (lambda (f &rest how)
                                                           (declare (ignore f how))
                                                           (error 'tuatara.runtime:quit)))
                                     (unwind-protect
                                          (progn (true (tuatara.export::export-asked-again job "the document"))
                                                 (true (search "Not exported" (tuatara.command:editor-message
                                                                               tuatara.command:*editor*))))
                                       (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'quit)))))
                      :width 200)
      (is equal '("Make the document anyway?") asked)
      (let ((said (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Redactions*"))))
        (true (search "leak.org:3  Bo Raglan" said) "~a" said)
        (true (search "| Later Bo Raglan wrote." said) "~a" said)))))

(define-test (latex-export redactions-each-text-once)
  ;; the same name hidden twice, in another case too: looked for once, given away to the first hiding it
  (let ((findings (tuatara.export::redaction-findings
                   (format nil "{{{R(Ann Nelson)}}} then {{{R(ann nelson)}}}; Ann Nelson and NELSON.~%") :org)))
    (is equal '("Ann Nelson" "NELSON") (mapcar #'second findings))
    (is equal '("Ann Nelson" "Ann Nelson") (mapcar #'third findings))))

(define-test (latex-export log-read-from-its-end)
  ;; a LaTeX program's log made huge by its document: only its end read, where what went wrong is said
  (with-test-directory (dir)
    (let ((log (namestring (merge-pathnames "big.log" dir))))
      (with-open-file (out log :direction :output :if-exists :supersede)
        (loop repeat 100000 do (write-line "Overfull \\hbox in paragraph at lines 1--2" out))
        (write-line "! Undefined control sequence." out)
        (write-line "l.12 \\foo" out))
      (let ((text (tuatara.export::latex-log-text log)))
        (true (<= (length text) tuatara.export::*latex-log-tail*))
        (true (search "! Undefined control sequence." text))
        (is = 1 (length (tuatara.export::latex-errors text))))
      (is string= "" (tuatara.export::latex-log-text (namestring (merge-pathnames "none.log" dir)))))))

(define-test (latex-export first-problems-kept)
  ;; more errors than are kept: the first ones, the cause, are those kept, of LaTeX and of its helpers
  (let ((log (format nil "~{! Error ~d.~%l.~:*~d x~%~}" (loop for i from 1 to 70 collect i))))
    (let ((errors (tuatara.export::latex-errors log)))
      (is = tuatara.export::*latex-error-lines* (length errors))
      (is string= "Error 1." (getf (first errors) :message))))
  (let ((problems (tuatara.export::helper-problems
                   "makeindex" (format nil "~{!! Problem ~d~%~%~}" (loop for i from 1 to 70 collect i)) "/nowhere/" '())))
    (is = tuatara.export::*latex-error-lines* (length problems))
    (is string= "Problem 1" (getf (first problems) :message))))

(define-test (latex-export declared-macro-keeps-commas)
  ;; text wrapped in a macro declared with #+macro: keeps its commas, which would split its arguments; R takes it whole
  (let ((written (tuatara.export::macro-argument-text "Otago, John" "name")))
    (is equal '("Otago, John")
        (mapcar (lambda (a) (cl-ppcre:regex-replace-all "\\\\," a ","))
                (tuatara.defaults::org-macro-arguments written))))
  (is string= "Otago, John" (tuatara.export::macro-argument-text "Otago, John" "R"))
  ;; and what is wrapped comes back as it was, a backslash before a comma too, from either kind
  (dolist (text '("Otago, John" "12\\,50" "a\\\\,b" "," "\\"))
    (dolist (name '("name" "R" "protect"))
      (is string= text (tuatara.export::org-macro-commas (tuatara.export::macro-argument-text text name))
          "~a in ~a" text name))))

(define-test (latex-export picture-names-read-in-linear-time)
  ;; a line of \includegraphics{ left open, from a note not trusted, is read in time that grows with it alone
  (is equal '("a.png" "b c.pdf" "d.jpg")
      (tuatara.export::included-picture-names
       (format nil "\\includegraphics[width=3cm]{a.png} \\includegraphics {b c.pdf}~%\\includegraphics{~%c} ~
                    \\includegraphics[~%a=b~%] {d.jpg}\\includegraphicsx{e}\\includegraphics{}")))
  (let ((text (format nil "~{~a~}~%}]" (loop repeat 8000 collect "\\includegraphics{\\includegraphics[")))
        (start (monotonic-seconds)))
    (false (tuatara.export::included-picture-names text))
    (true (< (- (monotonic-seconds) start) 2))))

(define-test (latex-export picture-names-no-longer-than-text)
  ;; \includegraphics{ said many times before one closing brace gives one name, and reading goes on after that
  ;; brace: the names together are never longer than the text they come from
  (let* ((text (format nil "~{~a~}a.png}" (loop repeat 4000 collect "\\includegraphics{")))
         (names (tuatara.export::included-picture-names text)))
    (is = 1 (length names))
    (true (<= (reduce #'+ names :key #'length) (length text))))
  (is equal '("a" "b")
      (tuatara.export::included-picture-names "\\includegraphics{a}\\includegraphics{b}")))

(define-test (latex-export biber-copy-names-in-linear-time)
  ;; biber's copy of a bibliography is named as the bibliography, in time that grows with the line alone
  (let ((problems (tuatara.export::helper-problems
                   "biber" (format nil "ERROR - BibTeX subsystem: /tmp/biber_tmp_1/refs.bib_12.utf8, line 4, oops~%")
                   "/nowhere/" '())))
    (is string= "BibTeX subsystem: refs.bib, line 4, oops" (getf (first problems) :message)))
  (let ((log (format nil "ERROR - ~a /x/y.bib_1.utf8~%" (make-string 40000 :initial-element #\a)))
        (start (monotonic-seconds)))
    (tuatara.export::helper-problems "biber" log "/nowhere/" '())
    (true (< (- (monotonic-seconds) start) 2))))

(define-test (latex-export stopped-while-waiting-for-its-save)
  ;; an export waiting for a save that does not end (a drive not answering) ends when asked to stop
  (let* ((gate (sb-thread:make-semaphore))
         (save (tuatara.io::%make-save-job :thread (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore gate))
                                                                           :name "tuatara test save")))
         (job (tuatara.export::make-pdf-export nil "/nowhere/plan.tex" :latex :file save nil nil))
         (worker (sb-thread:make-thread (lambda ()
                                          (let ((tuatara.runtime::*job* job))
                                            (handler-case (progn (tuatara.export::export-work job) :ended)
                                              (tuatara.runtime::job-stopped () :stopped)
                                              (error () :failed))))
                                        :name "tuatara test export")))
    (setf (car (tuatara.runtime:job-cancel job)) t)
    (unwind-protect
         (is eq :stopped (sb-thread:join-thread worker :timeout 3 :default :waiting))
      (sb-thread:signal-semaphore gate)
      (sb-thread:join-thread worker :timeout 5 :default nil))))

(define-test (latex-export link-to-a-part-left-out)
  ;; a link to a heading left out of the export is written as its words, never a reference to no label
  (let ((latex (org-latex-of
                (format nil
                        "* Kept~%See [[*Hidden][the hidden part]] and [[*Kept]].~%* Hidden :noexport:~%Secret.~%"))))
    (true (search "the hidden part" latex))
    (false (search "Secret" latex))
    (false (cl-ppcre:scan "hyperref\\[[^]]*\\]\\{the hidden part\\}" latex))
    (true (search "\\ref{" latex))))

(define-test (latex-export docx-makes-no-directories)
  ;; a Word export, as a LaTeX one, never makes the directory #+export_file_name names: it says so
  (with-test-directory (dir)
    (let ((file (merge-pathnames "survey.org" dir)))
      (alexandria:write-string-into-file (format nil "#+export_file_name: missing/survey~%Text.~%") file)
      (let ((f (export-session file (export-command "org-export-docx") :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing f "does not exist"))
        (false (probe-file (merge-pathnames "missing/" dir)))))))

(define-test (latex-export macros-held-to-a-limit)
  ;; macros calling ten of another, five deep, would grow the note 100,000-fold: the calls past the limit left as written
  (let* ((tuatara.defaults::*org-macro-limit* 10000)
         (text (with-output-to-string (s)
                 (loop for (name next) on '("a" "b" "c" "d" "e")
                       do (format s "#+macro: ~a ~{~a~}~%" name
                                  (make-list 10 :initial-element (if next (format nil "{{{~a}}}" next) "word "))))
                 (format s "{{{a}}}~%"))))
    (multiple-value-bind (latex named notes) (org-latex-of text)
      (declare (ignore named))
      (true (< (length latex) 30000) "~:d characters" (length latex))
      (true (find-if (lambda (n) (search "left as written" n)) notes) "~s" notes))
    ;; one call whose value alone is past the limit: left as it is
    (let ((latex (org-latex-of
                  (format nil
                          "#+macro: m ~{~a~}~%{{{m(~a)}}}~%"
                          (make-list 100 :initial-element "$1")
                          (make-string 200 :initial-element #\x)))))
      (true (< (length latex) 30000) "~:d characters" (length latex))
      (true (search "m(xxxx" latex)))
    ;; within the limit, macros are put in place as before
    (true (search "word word"
                  (org-latex-of (format nil "#+macro: e word~%{{{e}}} {{{e}}}~%"))))))

(define-test (latex-export setup-file-read-within-a-limit)
  ;; a setup file larger than the limit is not read, and that is said
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))))
      (with-open-file (out (merge-pathnames "setup.org" dir) :direction :output)
        (format out "#+title: Big setup~%~a~%" (make-string 5000 :initial-element #\x)))
      (let ((text (format nil "#+setupfile: setup.org~%Text.~%")))
        (let ((tuatara.defaults::*org-file-read-limit* 1000))
          (multiple-value-bind (latex named notes) (org-latex-of text :file file)
            (declare (ignore named))
            (false (search "Big setup" latex))
            (true (find-if (lambda (n) (search "setup file larger than" n)) notes) "~s" notes)))
        (true (search "Big setup" (org-latex-of text :file file)))))))

(define-test (latex-export templates-read-within-a-limit)
  ;; a template named by its path, LaTeX or Word, larger than the limit is refused rather than read whole
  (with-test-directory (dir)
    (let ((directory (namestring dir)))
      (with-open-file (out (merge-pathnames "big.tex" dir) :direction :output)
        (write-string (make-string 5000 :initial-element #\%) out))
      (ensure-directories-exist (merge-pathnames "big/word/" dir))
      (with-open-file (out (merge-pathnames "big/word/document.xml" dir) :direction :output)
        (write-string (make-string 5000 :initial-element #\x) out))
      (let ((tuatara.defaults::*org-file-read-limit* 1000)
            (tuatara.defaults::*office-largest-unpacked* 1000))
        (fail (tuatara.defaults::latex-template-for "./big.tex" directory) 'tuatara.io:file-system-error)
        (fail (tuatara.defaults::template-read-directory (concatenate 'string directory "big/"))
              'tuatara.io:file-system-error))
      (is = 5000 (length (tuatara.defaults::latex-template-for "./big.tex" directory)))
      (is = 1 (length (tuatara.defaults::template-read-directory (concatenate 'string directory "big/")))))))

(define-test (latex-export font-names-never-options)
  ;; a family a note or a template names, beginning with -, is given to fc-match as a name, never as an option
  (let ((calls '()))
    (sb-int:encapsulate 'tuatara.defaults::fontconfig-output 'record
                        (lambda (function program &rest arguments)
                          (declare (ignore function))
                          (push (cons program arguments) calls)
                          nil))
    (unwind-protect
         (progn (tuatara.defaults::font-characters "-V")
                (tuatara.defaults::font-character-ratio "-V"))
      (sb-int:unencapsulate 'tuatara.defaults::fontconfig-output 'record))
    (is = 2 (length calls))
    (dolist (call calls)
      (is equal "fc-match" (first call))
      (is equal '("--" "-V") (last call 2) "~s" call))))

(define-test (latex-export word-template-named-within-its-directory)
  ;; #+template: . or .. names no directory of the Word templates' directory, a template's name does
  (with-test-directory (dir)
    (let ((templates (concatenate 'string (namestring dir) "docx-templates/")))
      (dolist (directory (list (namestring dir) templates (concatenate 'string templates "report/")))
        (ensure-directories-exist (concatenate 'string directory "word/"))
        (with-open-file (out (concatenate 'string directory "word/document.xml") :direction :output)
          (write-string "<w:document/>" out)))
      (sb-int:encapsulate 'tuatara.defaults::docx-templates-directory 'test (lambda (function) (declare (ignore function)) templates))
      (unwind-protect
           (progn (false (tuatara.defaults::docx-template-directory ".." nil))
                  (false (tuatara.defaults::docx-template-directory "." nil))
                  (is equal (concatenate 'string templates "report/")
                      (tuatara.defaults::docx-template-directory "report" nil)))
        (sb-int:unencapsulate 'tuatara.defaults::docx-templates-directory 'test)))))

(define-modal-test (latex-export export-drawer-written-crlf)
  ;; in a note whose lines end with CR LF: the option goes before the line's end, a new line ends as the others do
  (flet ((after (keys text)
           (session-text (nth-value 1 (run-keys-in-turns (list keys) :text text :width 160 :height 10 :crlf t
                                                                     :mode 'tuatara.defaults::org-mode))))
         (crlf (text) (cl-ppcre:regex-replace-all "\\n" text (format nil "~C~%" #\Return))))
    (let ((text (after "j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                       (crlf (format nil "#+options: toc:nil~%* Head~%Text~%")))))
      (true (search (crlf (format nil "#+options: toc:nil d:(not \"EXPORT\" \"LOGBOOK\")~%* Head~%:EXPORT:~%")) text) "~s" text))
    (let ((text (after "j j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                       (crlf (format nil "#+title: T~%* Head~%| a | b |~%")))))
      (true (search (crlf (format nil
                                  "#+title: T~%#+options: d:(not \"EXPORT\" \"LOGBOOK\")~%* Head~%")) text) "~s" text)
      (false (cl-ppcre:scan "[^\\r]\\n" text) "~s" text))))

(define-test (latex-export docx-in-the-note-language)
  ;; the Word document marked in the language #+LANGUAGE: names, British English when it names none or no code
  (flet ((language (note)
           (let ((text (docx-text (tuatara.defaults::org-docx-document note))))
             (aref (nth-value 1 (cl-ppcre:scan-to-strings "<w:rPrDefault><w:rPr>.*?<w:lang w:val=\"([^\"]*)\"" text)) 0))))
    (is string= "de-CH" (language (format nil "#+language: de-CH~%Grüezi.~%")))
    (is string= "mi" (language (format nil "#+language: mi~%Kia ora.~%")))
    (is string= "en-GB" (language (format nil "Hello.~%")))
    (is string= "en-GB" (language (format nil "#+language: \"><w:x/>~%Hello.~%")))))

(define-test (latex-export png-written-once-in-place)
  ;; a picture's PNG: its rows read back as they were, and written compressed
  (flet ((picture (side)
           (let ((pixels (make-array (* side side 4) :element-type '(unsigned-byte 8))))
             (dotimes (i (length pixels)) (setf (aref pixels i) (mod (* i 7) 256)))
             (tuatara.frontend:make-image side side 4 pixels))))
    (let* ((image (picture 200))
           (png (tuatara.defaults::png-octets image))
           (idat (search (map 'vector #'char-code "IDAT") png))
           (length (tuatara.text:octets-integer png (- idat 4) 4 :big-endian t))
           (raw (tuatara.io:inflate png :start (+ idat 6) :end (+ idat 4 length -4))))
      (is = (* 200 (1+ (* 200 4))) (length raw))
      (true (loop for y below 200
                  always (and (zerop (aref raw (* y 801)))
                              (equalp (subseq raw (1+ (* y 801)) (* (1+ y) 801))
                                      (subseq (tuatara.frontend:image-pixels image) (* y 800) (* (1+ y) 800))))))
      (is = (tuatara.defaults::crc32 png idat (+ idat 4 length))
            (tuatara.text:octets-integer png (+ idat 4 length) 4 :big-endian t))
      (is = (+ idat 4 length 4 12) (length png)))
    ;; the rows come back through the picture reader as they went in
    (let* ((image (picture 40))
           (back (tuatara:decode-picture (tuatara.defaults::png-octets image) :png 64 64)))
      (true back)
      (is = 40 (tuatara.frontend:image-width back))
      (is = 4 (tuatara.frontend:image-channels back))
      (true (equalp (tuatara.frontend:image-pixels image) (tuatara.frontend:image-pixels back))))
    ;; a plain picture is written smaller than its rows stored as they are
    (let* ((side 300)
           (pixels (make-array (* side side 3) :element-type '(unsigned-byte 8) :initial-element 200))
           (png (tuatara.defaults::png-octets (tuatara.frontend:make-image side side 3 pixels))))
      (true (< (* 20 (length png)) (* side side 3)) "~d octets" (length png)))))

(define-test (latex-export sixteen-bit-png-made-eight-bit)
  ;; a PNG of 16 bits a colour, which some PDF readers draw blank: made a PNG of 8 bits for the export; one of 8 taken as it is
  (with-test-directory (dir)
    (let* ((pixels (let ((p (make-array (* 4 2 4) :element-type '(unsigned-byte 8))))
                     (dotimes (i (length p) p) (setf (aref p i) (mod (* 37 i) 256)))))
           (eight (tuatara.defaults::png-octets (tuatara.frontend:make-image 4 2 4 pixels)))
           ;; the same rows read as 2 by 2 pixels of 16 bits a channel: its header changed, its check made again
           (sixteen (copy-seq eight))
           (deep (namestring (merge-pathnames "deep.png" dir)))
           (plain (namestring (merge-pathnames "plain.png" dir))))
      (tuatara.text:octets-put-integer sixteen 2 4 :at 16 :big-endian t)
      (setf (aref sixteen 24) 16)
      (tuatara.text:octets-put-integer sixteen (tuatara.defaults::crc32 sixteen 12 29) 4 :at 29 :big-endian t)
      (alexandria:write-byte-vector-into-file sixteen deep)
      (alexandria:write-byte-vector-into-file eight plain)
      (true (tuatara.defaults::png-sixteen-bit-p deep))
      (false (tuatara.defaults::png-sixteen-bit-p plain))
      (is string= plain (tuatara.defaults::latex-picture plain))
      (let ((made (tuatara.defaults::latex-picture deep)))
        (true (and made (string/= made deep)) "~s" made)
        (false (tuatara.defaults::png-sixteen-bit-p made))))))

(define-test (latex-export window-font-family-with-its-style)
  ;; the window's font named with a weight or style before its size: its family found, the
  ;; longest installed that begins its name; the fonts installed asked for once for the three parts
  (let ((installed (make-hash-table :test 'equalp)))
    (dolist (family '("Cascadia Code" "Cascadia Code NF" "Kauri Mono")) (setf (gethash family installed) family))
    (let ((tuatara.defaults::*latex-mono-font* nil) (tuatara.defaults::*latex-font-choices* '((:mono "Kauri Mono"))))
      (progv '(tuatara-user:*gui-font*) '("Cascadia Code NF Medium 12")
        (is equal "Cascadia Code NF" (tuatara.defaults::chosen-font :mono installed)))
      (progv '(tuatara-user:*gui-font*) '("Cascadia Code 11")
        (is equal "Cascadia Code" (tuatara.defaults::chosen-font :mono installed)))
      (progv '(tuatara-user:*gui-font*) '("Cascadia Codex 11")
        (is equal "Kauri Mono" (tuatara.defaults::chosen-font :mono installed)))))
  (let ((asked 0))
    (sb-int:encapsulate 'tuatara.defaults::installed-font-families 'count-asked
                        (lambda (function &rest arguments) (incf asked) (apply function arguments)))
    (unwind-protect (is = 3 (length (tuatara.defaults::chosen-fonts)))
      (sb-int:unencapsulate 'tuatara.defaults::installed-font-families 'count-asked))
    (is = 1 asked)))

(define-test (latex-export png-made-whole)
  ;; a picture made into PNG of more than 65,535 octets of rows: each row its filter octet then its pixels, the
  ;; Adler-32 sum of them all at the end of the zlib data
  (let* ((width 301) (height 250) (channels 3)
         (pixels (let ((p (make-array (* width height channels) :element-type '(unsigned-byte 8))))
                   (dotimes (i (length p) p) (setf (aref p i) (mod (* i 7) 256)))))
         (png (tuatara.defaults::png-octets (tuatara.frontend:make-image width height channels pixels)))
         (idat (+ 8 25 8))
         (end (+ idat (tuatara.text:octets-integer png (- idat 8) 4 :big-endian t)))
         (wanted (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (a 1) (b 0))
    (dotimes (y height)
      (vector-push-extend 0 wanted)
      (dotimes (x (* width channels)) (vector-push-extend (aref pixels (+ (* y width channels) x)) wanted)))
    (true (equalp wanted (tuatara.io:inflate png :start (+ idat 2) :end (- end 4))))
    (loop for octet across wanted do (setf a (mod (+ a octet) 65521) b (mod (+ b a) 65521)))
    (is = (logior (ash b 16) a) (tuatara.text:octets-integer png (- end 4) 4 :big-endian t))))

(define-test (latex-export docx-picture-stored-once)
  ;; a picture shown twice is stored in the Word document once, each showing its own drawing
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                            (merge-pathnames "pic.png" dir))
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (text (docx-text (tuatara.defaults::org-docx-document (format nil "[[file:pic.png]]~%~%Text.~%~%[[file:pic.png]]~%") :file file))))
      (true (search "media/image1.png" text))
      (false (search "image2" text))
      (is = 2 (length (cl-ppcre:all-matches-as-strings "<a:blip r:embed=" text)))
      (true (search "<wp:docPr id=\"2\" name=\"Picture 2\"/>" text)))))

(defun latex-without-breaks (latex)
  "LATEX with the places a line may break in code taken out, as copying from the PDF leaves them."
  (cl-ppcre:regex-replace-all "\\\\codebreak\\{\\}|\\\\discretionary\\{\\}\\{\\}\\{\\}" latex ""))

(defun latex-longest-between-breaks (latex)
  "The most characters of LATEX between two places a line may break in code."
  (loop for piece in (cl-ppcre:split "\\\\codebreak\\{\\}|\\\\discretionary\\{\\}\\{\\}\\{\\}|\\\\texttt\\{|\\}|[ \\n&]|\\\\\\\\" latex)
        maximize (length piece)))

(define-test (latex-export long-code-breaks)
  (let ((enhanced (lambda (text) (org-latex-of text :enhanced t)))
        (digest "d41d8cd98f00b2040000e9800998ecf8427e0000da39a3ee5e6b4b0d3255bfef95601890"))
    ;; a long span: places to break in a path and a message, and in a digest with none; with
    ;; them taken out, the span is what was written
    (dolist (span '("~/Documents/hand.pdf"
                    "Wrote ~/Documents/hand.pdf: 434 octets"
                    "tuatara-user:*org-latex-text-characters*"
                    "d41d8cd98f00b2040000e9800998ecf8427e0000da39a3ee5e6b4b0d"))
      (let ((latex (funcall enhanced (format nil "See =~a= here.~%" span))))
        (true (search "\\codebreak{}" latex) "no place to break in ~a" span)
        (true (search (format nil "\\texttt{~a}" (tuatara.defaults::latex-escape span :special-strings nil))
                      (latex-without-breaks latex))
              "the copied text differs for ~a" span)))
    ;; a long line of a block: its digest may break, and the line is what was written
    (let* ((line (format nil "SHA-256     ~a" digest))
           (latex (funcall enhanced (format nil "#+begin_example~%~a~%#+end_example~%" line))))
      (true (search "breakautoindent=false,breakindent=1em" latex))
      (true (search "\\discretionary{}{}{}" latex))
      (true (< (latex-longest-between-breaks (subseq latex (search "SHA-256" latex))) 17))
      (true (search line (latex-without-breaks latex))))))

(define-test (latex-export long-table-cells-break)
  ;; a long cell of a table of columns too many for the text: the pieces are shorter than in
  ;; running text, and with the places to break taken out, the cell is what was written
  (let* ((digest "d41d8cd98f00b2040000e9800998ecf8427e0000da39a3ee5e6b4b0d3255bfef95601890")
         (row (format nil "| =[[:sha1:]]= | a digest, 40 hex digits | =[[:sha1:]]= | =~a and more= | =~a= |" digest digest))
         (latex (org-latex-of
                 (format nil "| Written | Means | Pattern | In | Finds |~%|-~%~a~%~a~%" row row) :enhanced t)))
    (true (search (format nil "\\texttt{~a and more}" digest) (latex-without-breaks latex)))
    (true (< (latex-longest-between-breaks (subseq latex
                                                   (search "\\midrule" latex)
                                                   (search "\\bottomrule" latex))) 11))))

(define-test (latex-export text-width-from-the-template)
  ;; the enhanced export's own A4 page is the standard; a narrower page has fewer characters across
  (is = 78 (tuatara.defaults::latex-template-text-characters
            (tuatara.defaults::find-latex-template "article" :built-in t)))
  (is = 64 (tuatara.defaults::latex-template-text-characters
            "\\usepackage[a5paper, top=12mm, bottom=14mm, left=11mm, right=11mm]{geometry}"))
  (is = 64 (tuatara.defaults::latex-template-text-characters
            (format nil "\\usepackage[paperwidth=14.8cm, paperheight=21cm, margin=1.1cm]{geometry}~%")))
  (is = 39 (tuatara.defaults::latex-template-text-characters "\\usepackage[textwidth=77mm]{geometry}"))
  ;; a template that says too little leaves the standard
  (false (tuatara.defaults::latex-template-text-characters "\\documentclass{article}"))
  (false (tuatara.defaults::latex-template-text-characters "\\usepackage[a4paper]{geometry}")))

(define-test (latex-export enhanced-quotes)
  (flet ((latex-in (language text &key enhanced)
           (org-latex-of (format nil "#+language: ~a~%* One~%~a~%" language text) :enhanced enhanced)))
    (let* ((text (format nil "He said \"hello there\" and 'quoted' it's (\"paren\") \"*bold*\" *\"x\"* \"=k=\" ~~\"c\"~~ ok.~%#+begin_example~%echo \"x\" 'y'~%#+end_example"))
           (english (latex-in "en" text :enhanced t))
           (swedish (latex-in "sv" text :enhanced t))
           (plain (latex-in "en" text)))
      (true (search "He said “hello there” and ‘quoted’ it’s (“paren”) “\\textbf{bold}” \\textbf{“x”} “\\texttt{k}” \\texttt{\"c\"} ok." english))
      (true (search "He said ”hello there” and ’quoted’ it’s (”paren”) ”\\textbf{bold}” \\textbf{”x”} ”\\texttt{k}” \\texttt{\"c\"} ok." swedish))
      ;; code blocks keep their straight quotes; so does the compatible export
      (true (search "echo \"x\" 'y'" english))
      (true (search "echo \"x\" 'y'" swedish))
      (true (search "He said \"hello there\" and 'quoted'" plain))
      ;; an apostrophe before a digit or a common elision is not an opening mark
      (let ((latex (latex-in "en" "In '90s and 'tis, 'twas 'em, rock 'n' roll, said 'yes' to 'tisane'." :enhanced t)))
        (true (search "In ’90s and ’tis, ’twas ’em, rock ’n’ roll, said ‘yes’ to ‘tisane’." latex))))))

(define-test (latex-export docx-quotes)
  (flet ((xml-in (language text)
           (docx-text (tuatara.defaults::org-docx-document
                       (format nil "#+language: ~a~%* One~%~a~%" language text)))))
    (let* ((text (format nil "He said \"hello there\" and 'quoted' it's (\"paren\") \"*bold*\" =\"c\"= ok in '90s.~%#+begin_example~%echo \"x\" 'y'~%#+end_example"))
           (english (xml-in "en" text))
           (swedish (xml-in "sv" text)))
      (true (search "He said “hello there” and ‘quoted’ it’s (“paren”) “" english))
      (true (search "He said ”hello there” and ’quoted’ it’s (”paren”) ”" swedish))
      (true (search "“</w:t></w:r><w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">bold</w:t></w:r><w:r><w:t xml:space=\"preserve\">” </w:t>" english))
      (true (search "ok in ’90s." english))
      ;; code and examples keep their straight quotes
      (true (search ">&quot;c&quot;<" english))
      (true (search ">&quot;c&quot;<" swedish))
      (true (search "echo &quot;x&quot; 'y'" english))
      (true (search "echo &quot;x&quot; 'y'" swedish)))))

(define-test (latex-export secret-words-left-out)
  ;; while a secret is at hand, what an export refuses with says nothing the note says
  (let ((tuatara.runtime:*secret-at-hand* t))
    (flet ((words (thunk)
             (let ((condition (nth-value 1 (ignore-errors (funcall thunk)))))
               (true condition)
               (princ-to-string condition))))
      (let ((text (words (lambda () (tuatara.export::check-export-directory "/nowhere-kiwi/x.pdf")))))
        (false (search "kiwi" text) "~a" text)
        (true (search "#+export_file_name" text) "~a" text))
      (let ((text (words (lambda () (tuatara.defaults::latex-template-for "./kiwi-template" "/tmp/")))))
        (false (search "kiwi" text) "~a" text))
      (let ((text (words (lambda () (tuatara.defaults::latex-template-for "kiwi-template" "/tmp/")))))
        (false (search "kiwi" text) "~a" text))))
  ;; the first LaTeX error is told by its place alone
  (sb-int:encapsulate 'tuatara.export::error-place 'test-place
                      (lambda (function job problem)
                        (declare (ignore function job problem))
                        (values "/tmp/note.org" 3)))
  (unwind-protect
       (progn
         (let ((tuatara.runtime:*secret-at-hand* t))
           (is string= "note.org:3" (tuatara.export::error-words nil '(:message "Undefined kiwi words"))))
         ;; lines counted from 0 when so set, as the list of errors counts them
         (let ((tuatara-user:*line-number-start* 0))
           (is string= "note.org:2: Undefined kiwi words"
               (tuatara.export::error-words nil '(:message "Undefined kiwi words")))))
    (sb-int:unencapsulate 'tuatara.export::error-place 'test-place)))

(define-test (latex-export hyphenation-asked-shut-in)
  ;; kpsewhich is asked for the hyphenation files shut in, and a stop of the job asking ends it
  (let ((runs '()) (unconfined '())
        (tuatara.runtime:*job* (tuatara.export::make-pdf-export nil nil :org nil nil "" nil)))
    (sb-int:encapsulate 'tuatara.io:sandbox-run 'hyphenation-seen
                        (lambda (function program arguments &rest keys)
                          (declare (ignore function))
                          (push (list program arguments keys) runs)
                          (values (tuatara.text:string-octets
                                   (format nil "/usr/share/texmf/tex/generic/hyph-utf8/loadhyph-de-1996.tex~%"))
                                  :done "")))
    (sb-int:encapsulate 'tuatara.io:program-output 'hyphenation-seen
                        (lambda (function command &rest keys)
                          (push command unconfined) (apply function command keys)))
    (unwind-protect
         (is equal '("de-1996")
             (tuatara.export::hyphenation-files-found "/nonexistent/bin/kpsewhich" '("de-1996" "sv")))
      (sb-int:unencapsulate 'tuatara.io:sandbox-run 'hyphenation-seen)
      (sb-int:unencapsulate 'tuatara.io:program-output 'hyphenation-seen))
    (is equal '() unconfined)
    (is = 1 (length runs))
    (destructuring-bind (program arguments keys) (first runs)
      (is string= "/nonexistent/bin/kpsewhich" program)
      (is equal '("loadhyph-de-1996.tex" "loadhyph-sv.tex") arguments)
      (is eq (tuatara.runtime:job-cancel tuatara.runtime:*job*) (getf keys :cancel)))))

(define-test (latex-export tex-directories-asked-shut-in)
  ;; kpsewhich is asked for TeX's directories shut in, shown TeX Live's own; with no sandbox, only the program's
  ;; directory
  (with-test-directory (dir)
    (let* ((root (concatenate 'string (tuatara.io:native dir) "texlive/2025/"))
           (bin (concatenate 'string root "bin/x86_64-linux/"))
           (engine (concatenate 'string bin "lualatex"))
           (runs '()) (unconfined '()) (outcome :done))
      (ensure-directories-exist bin)
      (dolist (name '("lualatex" "kpsewhich"))
        (put-program (concatenate 'string bin name) (format nil "#!/bin/sh~%exit 1~%")))
      (sb-int:encapsulate 'tuatara.io:sandbox-run 'tex-directories-seen
                          (lambda (function program arguments &rest keys)
                            (declare (ignore function))
                            (push (list program arguments keys) runs)
                            (values (tuatara.text:string-octets
                                     (format nil "~{~a~%~}"
                                             (loop for variable in tuatara.export::*tex-tree-variables*
                                                   collect (format nil "~atexmf-~(~a~)" root variable))))
                                    outcome "")))
      (sb-int:encapsulate 'tuatara.io:program-output 'tex-directories-seen
                          (lambda (function command &rest keys)
                            (push command unconfined) (apply function command keys)))
      (flet ((trees ()
               (remhash (list engine (sb-posix:getenv "HOME")) tuatara.export::*tex-trees*)
               (multiple-value-list (tuatara.export::tex-trees engine))))
        (unwind-protect
             (progn
               (destructuring-bind (directories var) (trees)
                 (is string= (string-right-trim "/" bin) (first directories))
                 (true (member (format nil "~atexmf-texmfdist" root) directories :test #'string=))
                 (is string= (format nil "~atexmf-texmfvar" root) var))
               (is equal '() unconfined)
               (destructuring-bind (program arguments keys) (first runs)
                 (is string= (concatenate 'string bin "kpsewhich") program)
                 (true (uiop:string-prefix-p "-expand-var=" (first arguments)))
                 (true (member (string-right-trim "/" root) (getf keys :directories) :test #'string=)
                       "~s" (getf keys :directories)))
               (setf outcome :unavailable)
               (is equal (list (cons (string-right-trim "/" bin) (tuatara.export::tex-system-places)) nil)
                   (trees)))
          (sb-int:unencapsulate 'tuatara.io:sandbox-run 'tex-directories-seen)
          (sb-int:unencapsulate 'tuatara.io:program-output 'tex-directories-seen)
          (remhash (list engine (sb-posix:getenv "HOME")) tuatara.export::*tex-trees*))))))

(define-test (latex-export tex-of-the-system-shown)
  ;; a distribution keeps texmf.cnf and the formats outside /usr, linked to from there: shown to kpsewhich and to the
  ;; LaTeX program, those that are here, before kpsewhich has said anything
  (with-test-directory (dir)
    (let* ((base (string-right-trim "/" (tuatara.io:native dir)))
           (settings (concatenate 'string base "/etc-texlive")) (paper (concatenate 'string base "/paperspecs"))
           (engine (concatenate 'string base "/bin/xelatex"))
           (tuatara.export::*tex-system-places* (list settings paper (concatenate 'string base "/not-here")))
           (shown '()))
      (dolist (name '("etc-texlive/" "bin/")) (ensure-directories-exist (merge-pathnames name dir)))
      (put-file paper "a4 210 297 mm")
      (dolist (name '("bin/xelatex" "bin/kpsewhich"))
        (put-program (merge-pathnames name dir) (format nil "#!/bin/sh~%exit 1~%")))
      (with-functions-replaced ((tuatara.io:sandbox-run (lambda (program arguments &key directories &allow-other-keys)
                                                          (declare (ignore program arguments))
                                                          (push directories shown)
                                                          (values nil :unavailable ""))))
        (let ((directories (getf (tuatara.export::tex-program-places engine (concatenate 'string base "/build"))
                                 :directories)))
          (is = 1 (length shown))
          (dolist (list (cons directories shown))
            (true (subsetp (list settings paper) list :test #'string=) "~s" list)
            (false (find-if (lambda (d) (search "not-here" d)) list) "~s" list)))))))

(define-test (latex-export fallback-font-has-a-space)
  ;; a font xelatex loads without a space glyph says so on every run: a font that has the
  ;; character and a space is chosen over one that has only the character, whatever the order
  (let ((fonts '(("Droid Sans Japanese" "a.ttf" #((#x6F22 . #x6F22)))
                 ("Droid Sans Fallback" "b.ttf" #((32 . 32) (#x6F22 . #x6F22))))))
    (is equal "Droid Sans Fallback" (tuatara.defaults::font-for-character #x6F22 fonts))
    (is equal "Droid Sans Japanese" (tuatara.defaults::font-for-character #x6F22 (subseq fonts 0 1)))
    (is equal nil (tuatara.defaults::font-for-character #x6F23 fonts))))

(define-test (latex-export hiding-calls-found-as-before)
  (flet ((insides (text) (mapcar #'third (tuatara.export::hidden-spans text :org))))
    (is equal '("a b") (insides "{{{{R(a b)}}}"))
    (is equal (list (format nil "a~%b") "two") (insides (format nil "{{{redact(a~%b)}}} {{{r(two)}}}")))
    (is equal '() (insides "{{{rx(y)}}} {{{p(z)}}} {{{r(no closer"))
    (is equal '("z") (insides (format nil "#+options: protect:t~%{{{P(z)}}}")))
    (is equal '("") (insides "{{{r()}}}"))))

(define-test (latex-export hiding-calls-with-no-closer-are-quick)
  (let ((openings (format nil "~{~a~}" (loop repeat 20000 collect "{{{r("))))
    (flet ((quickly (function)
             (true (< (nth-value 1 (measuring (funcall function))) 2) "one pass through the text")))
      (quickly (lambda () (is equal '() (tuatara.export::hidden-spans openings :org))))
      (let ((text (format nil "#+title: ~a)}}}~%" openings)))
        (tuatara.defaults::with-org-note-keywords (text nil)
          (tuatara.defaults::org-export-read-options tuatara.defaults::*org-export*)
          (dolist (text (list openings text (format nil "#+caption: ~a)}}}~%| a |~%" openings)))
            (let ((tree (tuatara.defaults::org-parse text)))
              (quickly (lambda () (tuatara.defaults::org-export-check-hidden tree text text))))))))))

(defun stand-in-tex-helpers (directory &key (engine "xelatex") also)
  "Stand-ins in DIRECTORY for a LaTeX program, ENGINE, and for biber, bibtex and
makeindex, each saying it ran in runs.txt where it runs. A LaTeX run leaves a
.bcf naming refs.bib for biber when the file says biblatex, an .aux naming
refs.bib and the \bibliographystyle for bibtex when it says \bibliography, and
an .idx for makeindex when it says makeindex; ALSO, shell lines it runs first.
biber, given its .bcf by its full name (else it says so in runs.txt), copies
refs.bib of the first directory of BIBINPUTS as the .bbl and counts its runs in
$PAR_GLOBAL_TMPDIR/runs; when refs.bib holds the word broken it says an error
at its line 3 in its .blg, as biber does, and ends 2. bibtex copies refs.bib
as the .bbl. Returns the stand-in LaTeX program's full name."
  (put-program (merge-pathnames "biber" directory)
               "#!/bin/sh
echo biber >> runs.txt
bcf=\"$1\"
case \"$bcf\" in /*) ;; *) echo \"biber given $bcf\" >> runs.txt;; esac
[ -n \"$PAR_GLOBAL_TMPDIR\" ] && echo ran >> \"$PAR_GLOBAL_TMPDIR/runs\"
stem=$(basename \"$bcf\" .bcf)
bib=\"${BIBINPUTS%%:*}refs.bib\"
if grep -q broken \"$bib\"; then
  printf '[1] Utils.pm:1> ERROR - BibTeX subsystem: /tmp/biber_tmp_1/refs.bib_42.utf8, line 3, syntax error: found \"broken\"\\n' > \"$stem.blg\"
  exit 2
fi
cat \"$bib\" > \"$stem.bbl\"
echo 'INFO - done' > \"$stem.blg\"
")
  (put-program (merge-pathnames "bibtex" directory)
               "#!/bin/sh
echo bibtex >> runs.txt
stem=$(basename \"$1\")
cat \"${BIBINPUTS%%:*}refs.bib\" > \"$stem.bbl\"
: > \"$stem.blg\"
")
  (put-program (merge-pathnames "makeindex" directory)
               "#!/bin/sh
echo makeindex >> runs.txt
stem=$(basename \"$1\" .idx)
echo '\\item kiwi' > \"$stem.ind\"
: > \"$stem.ilg\"
")
  (stand-in-latex directory engine
                  :also (format nil "~@[~a~%~]echo ~a >> runs.txt
if grep -q biblatex \"$tex\"; then
  printf '<bcf:datasource type=\"file\" datatype=\"bibtex\">refs.bib</bcf:datasource>\\n' > \"$out/$stem.bcf\"
fi
if grep -q 'bibliography{' \"$tex\"; then
  printf '\\\\citation{kiwi}\\n\\\\bibdata{refs}\\n\\\\bibstyle{%s}\\n' \"$(sed -n 's/.*bibliographystyle{\\([^}]*\\)}.*/\\1/p' \"$tex\")\" > \"$out/$stem.aux\"
fi
if grep -q makeindex \"$tex\"; then
  printf '\\\\indexentry{kiwi}{1}\\n' > \"$out/$stem.idx\"
fi" also engine)))

(defun helper-session (tex &key (width 400))
  "Make a PDF of the LaTeX file TEX by M-x latex-export-pdf in a session of its own; what the programs
said they ran, in runs.txt of its working directory for xelatex, each a line, read and deleted, and the frontend."
  (let ((runs (merge-pathnames "runs.txt" (tuatara.export::latex-build-directory tex "xelatex"))))
    (when (probe-file runs) (delete-file runs))
    (let ((f (export-session tex (export-command "latex-export-pdf") :width width)))
      (values (prog1 (and (probe-file runs) (uiop:read-file-lines runs))
                (when (probe-file runs) (delete-file runs)))
              f))))

(defmacro with-helper-paper ((tex bin directory &key (engine "xelatex") also) &body body)
  "Run BODY with TEX the full name of paper.tex in DIRECTORY, a new directory of a test directory, beside refs.bib,
and *LATEX-ENGINES* the stand-in ENGINE with its programs in BIN (STAND-IN-TEX-HELPERS, with ALSO)."
  `(with-test-directory (dir)
     (let* ((,bin (merge-pathnames "bin/" dir))
            (,directory (merge-pathnames "paper/" dir))
            (,tex (namestring (merge-pathnames "paper.tex" ,directory))))
       (declare (ignorable ,bin))
       (ensure-directories-exist ,bin)
       (ensure-directories-exist ,directory)
       (alexandria:write-string-into-file (format nil "@book{kiwi,~%  title = {Kiwi},~%  year = 2020~%}~%")
                                          (merge-pathnames "refs.bib" ,directory))
       (let ((tuatara-user:*latex-engines* (list (stand-in-tex-helpers ,bin :engine ,engine :also ,also))))
         ,@body))))

(defun write-paper (tex &rest lines)
  "Write LINES as the body of TEX, a LaTeX file, in place of what it held."
  (alexandria:write-string-into-file
   (format nil "\\documentclass{article}~%~{~a~%~}\\begin{document}~%\\cite{kiwi}~%\\end{document}~%" lines)
   tex :if-exists :supersede))

(define-test (latex-export bibliography-and-index-made)
  ;; biber and makeindex run after LaTeX when it leaves them work, then LaTeX again; not again until
  ;; what they read changes; biber's errors are in *LaTeX errors*, at the line of refs.bib M-g n shows
  (with-helper-paper (tex bin directory)
    (let ((bib (merge-pathnames "refs.bib" directory))
          (build (tuatara.export::latex-build-directory tex "xelatex")))
      (write-paper tex "\\usepackage{biblatex}" "\\makeindex")
      (is equal '("xelatex" "biber" "makeindex" "xelatex") (helper-session tex))
      (true (search "title = {Kiwi}" (alexandria:read-file-into-string (merge-pathnames "paper.bbl" build))))
      ;; nothing they read has changed: LaTeX once
      (is equal '("xelatex") (helper-session tex))
      ;; the bibliography changed: biber again, and LaTeX after it
      (alexandria:write-string-into-file (format nil "@book{kiwi,~%  title = {Kiwi birds},~%  year = 2021~%}~%") bib
                                         :if-exists :supersede)
      (is equal '("xelatex" "biber" "xelatex") (helper-session tex))
      ;; biber unpacks itself once, in a directory of its own kept beside the working directory
      (is = 2 (length (uiop:read-file-lines (concatenate 'string (string-right-trim "/" build) ".par/runs"))))
      ;; biber failing: the PDF is made, and what it said is a list of places
      (alexandria:write-string-into-file (format nil "@book{kiwi,~%  title = {Kiwi},~%  broken~%}~%") bib
                                         :if-exists :supersede)
      (multiple-value-bind (f editor)
          (export-session tex (list (export-command "latex-export-pdf") "M-g n") :width 400)
        (true (tuatara.frontend.fake:fake-frame-showing f "biber failed: *LaTeX errors* has what it said"))
        (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*LaTeX errors*"))))
          (true (search "biber failed:" text))
          (true (search "  refs.bib:3: BibTeX subsystem: refs.bib, line 3, syntax error" text) "~a" text))
        (is string= "refs.bib" (current-name editor))
        (is = 2 (tuatara.buffer:buffer-line-number (tuatara.buffer:find-buffer "refs.bib")
                                                   (session-point editor))))
      ;; a program not installed is said, the PDF made all the same
      (delete-file (merge-pathnames "makeindex" bin))
      (delete-file (merge-pathnames "paper.ind" build))
      (unless (tuatara.io:find-program "makeindex")
        (let ((directories tuatara.export::*tex-live-directories*))
          (unwind-protect
               (progn
                 (setf tuatara.export::*tex-live-directories* '())
                 (true (tuatara.frontend.fake:fake-frame-showing
                        (nth-value 1 (helper-session tex)) "makeindex is not installed, so the index is not made")))
            (setf tuatara.export::*tex-live-directories* directories)))))))

(define-test (latex-export bibliography-way-changed)
  ;; a document gone from biblatex to \bibliography has bibtex make its bibliography, not biber from a
  ;; .bcf an earlier run left
  (with-helper-paper (tex bin directory)
    (write-paper tex "\\usepackage{biblatex}")
    (is equal '("xelatex" "biber" "xelatex") (helper-session tex))
    (alexandria:write-string-into-file (format nil "@misc{plain,~%}~%") (merge-pathnames "mine.bst" directory))
    (write-paper tex "\\bibliographystyle{mine}" "\\bibliography{refs}")
    (is equal '("xelatex" "bibtex" "xelatex") (helper-session tex))
    (is equal '("xelatex") (helper-session tex))
    ;; the style beside the document changed: bibtex again
    (alexandria:write-string-into-file (format nil "@misc{changed,~%}~%") (merge-pathnames "mine.bst" directory)
                                       :if-exists :supersede)
    (is equal '("xelatex" "bibtex" "xelatex") (helper-session tex))))

(define-test (latex-export bibliography-unknown-made-again)
  ;; a style or bibliography that cannot be looked for (no kpsewhich) has bibtex run on every export
  (with-helper-paper (tex bin directory)
    (write-paper tex "\\bibliographystyle{plain}" "\\bibliography{refs}")
    (without-tex-live
      (is equal '("xelatex" "bibtex" "xelatex") (helper-session tex))
      (is equal '("xelatex" "bibtex" "xelatex") (helper-session tex)))))

(define-test (latex-export helper-after-the-last-run)
  ;; a bibliography made after the last run LaTeX may have is taken in by one more
  (with-helper-paper (tex bin directory)
    (write-paper tex "\\usepackage{biblatex}" "\\makeindex")
    (let ((tuatara.export::*latex-runs* 1))
      (is equal '("xelatex" "biber" "makeindex" "xelatex") (helper-session tex)))))

(define-test (latex-export helper-failures-said-once)
  ;; biber failing in every try of a program that then fails, and with the next that makes the PDF: said
  ;; once, from the try that made it
  (with-helper-paper (tex bin directory :engine "xelatex-flaky" :also "[ -f \"$out/$stem.blg\" ] && exit 1")
    (alexandria:write-string-into-file (format nil "@book{kiwi,~%  broken~%}~%") (merge-pathnames "refs.bib" directory)
                                       :if-exists :supersede)
    (write-paper tex "\\usepackage{biblatex}")
    (let ((tuatara-user:*latex-engines* (append tuatara-user:*latex-engines* (list (stand-in-tex-helpers bin)))))
      (let ((f (export-session tex (export-command "latex-export-pdf") :width 400)))
        (true (tuatara.frontend.fake:fake-frame-showing f "(xelatex; xelatex-flaky failed)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "; biber failed: *LaTeX errors* has what it said"))
        (false (tuatara.frontend.fake:fake-frame-showing f "biber and biber")))
      (is = 1 (count-matches "biber failed:"
                             (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*LaTeX errors*")))))))

(define-test (latex-export biber-error-places)
  ;; biber's errors name the copy it reads: taken back to the bibliography of that name it read last,
  ;; in its own directory
  (with-test-directory (dir)
    (let ((directory (namestring dir))
          (nested (namestring (merge-pathnames "bib/refs.bib" dir))))
      (ensure-directories-exist nested)
      (alexandria:write-string-into-file "@book{a,}" nested)
      (alexandria:write-string-into-file "@book{b,}" (merge-pathnames "refs.bib" dir))
      (let ((problems (tuatara.export::helper-problems
                       "biber"
                       (format nil "[1] Biber.pm:1> INFO - Found BibTeX data source '~a'~%~
                                    [2] Utils.pm:1> ERROR - BibTeX subsystem: /tmp/biber_tmp_1/refs.bib_42.utf8, line 3, syntax error~%"
                               nested)
                       directory '())))
        (is equal nested (getf (first problems) :path))
        (is = 3 (getf (first problems) :line))))))

(define-test (latex-export errors-as-places)
  ;; *LaTeX errors* is the list M-g n and M-g p go through from anywhere, each error at its place
  (with-test-directory (dir)
    (let ((tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex-broken" :fail t)))
          (file (merge-pathnames "broken.org" dir)))
      (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%Some \\nonsense here~%") file)
      (multiple-value-bind (f editor)
          (export-session file (list (export-command "org-export-latex-pdf") "M-g n") :width 200)
        (declare (ignore f))
        (is string= "broken.org" (current-name editor))
        (is = 3 (tuatara.buffer:buffer-line-number (tuatara.buffer:find-buffer "broken.org") (session-point editor)))
        (true (typep tuatara.defaults::*places-in-force* 'tuatara.defaults::entry-places)))
      (multiple-value-bind (f)
          (export-session file (list (export-command "org-export-latex-pdf") "M-g n" "M-g n" "M-g p") :width 200)
        (true (tuatara.frontend.fake:fake-frame-showing f "No more places in *LaTeX errors*"))
        (true (tuatara.frontend.fake:fake-frame-showing f "No place before this one in *LaTeX errors*"))))))

(define-test (latex-export org-citations)
  ;; #+cite_export: biblatex, natbib and bibtex write citations, the packages and the bibliography as Org does
  (with-test-directory (dir)
    (let ((note (namestring (merge-pathnames "note.org" dir)))
          (bib (namestring (merge-pathnames "refs.bib" dir))))
      (alexandria:write-string-into-file "" bib)
      (flet ((latex (way &optional (citations "As [cite:@kiwi] and [cite/t:see @kiwi p. 4] and [cite:@kiwi;@weka] say."))
               (org-latex-of (format nil "#+cite_export: ~a~%#+bibliography: refs.bib~%* One~%~a~%~%#+print_bibliography:~%"
                                     way citations)
                             :file note)))
        (let ((text (latex "biblatex authoryear")))
          (true (search "\\usepackage[style=authoryear]{biblatex}" text))
          (true (search (format nil "\\addbibresource{~a}" bib) text) "~a" text)
          (true (search "As \\autocite{kiwi} and \\textcite[see][p. 4]{kiwi} and \\autocite{kiwi,weka} say." text)
                "~a" text)
          (true (search "\\printbibliography" text)))
        (true (search "\\usepackage[bibstyle=authoryear,citestyle=numeric]{biblatex}" (latex "biblatex authoryear/numeric")))
        (true (search "\\usepackage[bibstyle=authoryear,citestyle=numeric]{biblatex}" (latex "biblatex authoryear numeric")))
        ;; the global notes and those of every reference; the caps variant
        (let ((text (latex "biblatex" "[cite:see;first @kiwi p. 1;@weka p. 2;and more] [cite/t/c:@kiwi] [cite//c:@kiwi]")))
          (true (search "\\autocites(see)(and more)[first][p. 1]{kiwi}[p. 2]{weka}" text) "~a" text)
          (true (search "\\Textcite{kiwi} \\Autocite{kiwi}" text) "~a" text))
        (let ((text (latex "natbib")))
          (true (search "\\usepackage{natbib}" text))
          (true (search "\\citep{kiwi}" text))
          (true (search "\\citet[see][p. 4]{kiwi}" text))
          (true (search (format nil "\\bibliographystyle{plainnat}~%\\bibliography{~a}"
                                (subseq bib 0 (- (length bib) 4)))
                        text)))
        (true (search "\\Citet{kiwi} \\citep[see][more]{kiwi,weka}"
                      (latex "natbib" "[cite/t/c:@kiwi] [cite:see;@kiwi;@weka;more]")))
        (let ((text (latex "bibtex alpha")))
          (false (search "biblatex" text))
          (true (search "\\cite{kiwi}" text))
          (true (search "\\cite[p. 4]{kiwi}" text))
          (true (search "\\bibliographystyle{alpha}" text)))
        ;; no way named: as written, as before
        (true (search "[cite:@kiwi]" (org-latex-of (format nil "* One~%As [cite:@kiwi] says.~%"))))))))

(defun real-tex-helper (name)
  "The program NAME of the TeX Live xelatex belongs to here, when xelatex, it and the sandbox are all here
and it runs (biber and bibtex asked their version: a biber built for other libraries does not); else NIL."
  (let* ((engine (cdr (assoc "xelatex" (let ((tuatara-user:*latex-engines* '("xelatex")))
                                           (tuatara.export::latex-engines-found))
                             :test #'string=)))
         (path (and engine (eq :ready (tuatara.io:sandbox-status)) (tuatara.export::tex-program-beside engine name))))
    (and path
         (or (string= name "makeindex")
             (zerop (nth-value 2 (uiop:run-program (list path "--version") :ignore-error-status t
                                                                             :output nil :error-output nil))))
         path)))

(define-test (latex-export real-bibliography-and-index)
  ;; with TeX Live here: biber, bibtex and makeindex really run shut in, read the document's directory, and
  ;; make what the PDF shows; skipped, and said, where they are not
  (dolist (case '(("biber" "\\usepackage[backend=biber]{biblatex}~%\\addbibresource{refs.bib}" "\\printbibliography")
                  ("bibtex" "" "\\bibliographystyle{plain}~%\\bibliography{refs}")
                  ("makeindex" "\\usepackage{makeidx}~%\\makeindex" "\\printindex")))
    (destructuring-bind (program preamble end) case
      (if (null (real-tex-helper program))
          (skip "this program, xelatex or the sandbox is not here" (true nil))
          (with-test-directory (dir)
            (let* ((tex (namestring (merge-pathnames "paper.tex" dir)))
                   (tuatara-user:*latex-engines* '("xelatex"))
                   (build (tuatara.export::latex-build-directory tex "xelatex")))
              (alexandria:write-string-into-file
               (format nil "@book{kiwi,~%  author = {Ann Weka},~%  title = {Kiwi Birds of the South},~%  year = 2020~%}~%")
               (merge-pathnames "refs.bib" dir))
              (alexandria:write-string-into-file
               (format nil "\\documentclass{article}~%~@?~%\\begin{document}~%Birds \\cite{kiwi}\\index{kiwi}.~%~@?~%\\end{document}~%"
                       preamble end)
               tex)
              (let ((f (export-session tex (export-command "latex-export-pdf") :width 250)))
                (true (tuatara.frontend.fake:fake-frame-showing f "paper.pdf (xelatex)"))
                (let ((errors (tuatara.buffer:find-buffer "*LaTeX errors*")))
                  (false errors "~a" (and errors (tuatara.buffer:buffer-string errors)))))
              (let ((made (alexandria:read-file-into-string
                           (concatenate 'string build (if (string= program "makeindex") "paper.ind" "paper.bbl")))))
                (true (search (if (string= program "makeindex") "kiwi" "Kiwi Birds of the South") made) "~a" made))
              (true (probe-file (merge-pathnames "paper.pdf" dir)))
              (false (probe-file (merge-pathnames "paper.bbl" dir)))
              ;; again, nothing changed: the program not run again
              (let ((log (concatenate 'string build (if (string= program "makeindex") "paper.ilg" "paper.blg"))))
                (delete-file log)
                (export-session tex (export-command "latex-export-pdf") :width 250)
                (false (probe-file log)))))))))

(define-test (latex-export error-place-of-a-long-name)
  ;; TeX breaks its log at max_print_line columns, 79 unless told otherwise: the error of a file with a long name
  ;; keeps its line when the program is given a width no line reaches
  (with-test-directory (dir)
    (let* ((name "20261124T212524--a-long-note-name-that-the-log-would-break-in-two__project_tuatara.tex")
           (tex (namestring (merge-pathnames name dir)))
           (tuatara-user:*latex-engines*
             (list (stand-in-latex dir "xelatex-folding"
                                   :also "line=\"$tex:4: Undefined control sequence.\"
if [ \"${max_print_line:-79}\" -lt ${#line} ]; then
  printf '%s\\n%s\\n' \"$(printf %s \"$line\" | cut -c1-79)\" \"$(printf %s \"$line\" | cut -c80-)\" > \"$out/$stem.log\"
else printf '%s\\n' \"$line\" > \"$out/$stem.log\"; fi
exit 1"))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%Birds.~%\\nonsense~%\\end{document}~%") tex)
      (export-session tex (export-command "latex-export-pdf") :width 400)
      (let ((errors (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*LaTeX errors*"))))
        (true (search (format nil "~a:4: Undefined control sequence." name) errors) "~a" errors)))))

(define-test (latex-export included-file-in-a-subdirectory)
  ;; \include of a file in a subdirectory writes its .aux in that subdirectory of the working files, made for it
  ;; there; one outside them is not made
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "thesis.tex" dir)))
          (tuatara-user:*latex-engines*
            (list (stand-in-latex dir "xelatex-including"
                                  :also "for part in $(sed -n 's/.*include{\\([^}]*\\)}.*/\\1/p' \"$tex\"); do
  if [ ! -d \"$(dirname \"$out/$part\")\" ]; then
    printf '%s:3: I can'\"'\"'t write on file `%s.aux'\"'\"'.\\n' \"$tex\" \"$part\" > \"$out/$stem.log\"; exit 1
  fi
  : > \"$out/$part.aux\"
done"))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\include{chapters/one}~%~
                    \\include{chapters/deep/two}~%\\end{document}~%")
       tex)
      (let ((f (export-session tex (export-command "latex-export-pdf") :width 250))
            (build (tuatara.export::latex-build-directory tex "xelatex-including")))
        (false (tuatara.buffer:find-buffer "*LaTeX errors*"))
        (true (tuatara.frontend.fake:fake-frame-showing f "thesis.pdf (xelatex-including)"))
        (true (probe-file (concatenate 'string build "chapters/deep/two.aux"))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\include{../outside/one}~%\\end{document}~%")
       tex :if-exists :supersede)
      (export-session tex (export-command "latex-export-pdf") :width 250)
      (true (tuatara.buffer:find-buffer "*LaTeX errors*"))
      (false (probe-file (merge-pathnames "outside/" (tuatara.export::latex-build-place tex)))))))

(define-test (latex-export bibtex-reads-included-aux-in-a-subdirectory)
  ;; the citations of a file \include takes in from a subdirectory reach bibtex; those of a place outside do not
  (with-test-directory (dir)
    (let ((directory (namestring dir)))
      (ensure-directories-exist (merge-pathnames "chapters/" dir))
      (alexandria:write-string-into-file
       ;; the second leads back to this directory by its parent: refused all the same
       (format nil "\\relax~%\\@input{chapters/one.aux}~%\\@input{../~a/two.aux}~%\\bibdata{refs}~%"
               (car (last (pathname-directory dir))))
       (merge-pathnames "thesis.aux" dir))
      (alexandria:write-string-into-file (format nil "\\citation{kiwi}~%") (merge-pathnames "chapters/one.aux" dir))
      (alexandria:write-string-into-file (format nil "\\citation{weka}~%") (merge-pathnames "two.aux" dir))
      (let ((lines (tuatara.export::bibtex-lines directory (concatenate 'string directory "thesis.aux"))))
        (true (search "\\citation{kiwi}" lines) "~a" lines)
        (false (search "weka" lines))))))

(define-test (latex-export private-characters-exported)
  ;; a note's own private-use characters, those Nerd Fonts draw, never read as the export's marks
  (let* ((text (format nil "* Head~%Glyphs ~c and ~c5~c here.~%" (code-char #xE000) (code-char #xE000) (code-char #xE001)))
         (latex (org-latex-of text)))
    (true (search (format nil "~c and ~c5~c here" (code-char #xE000) (code-char #xE000) (code-char #xE001)) latex)
          "~a" latex)))

(define-test (latex-export file-names-latex-cannot-take)
  ;; braces and backslashes in a web address are encoded; a picture whose name LaTeX reads as markup is left out, said
  (is string= "https://example.org/a\\%7Bb\\%7D\\%5Cc\\%20d\\#e"
      (tuatara.defaults::latex-url "https://example.org/a{b}\\c%20d#e"))
  (with-test-directory (dir)
    (let ((note (namestring (merge-pathnames "note.org" dir))))
      (with-open-file (out (merge-pathnames "100%.png" dir) :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (png-octets 4 4) out))
      (multiple-value-bind (latex a notes)
          (org-latex-of (format nil "Text~%~%[[file:100%.png]]~%") :file note)
        (declare (ignore a))
        (false (search "includegraphics" latex) "~a" latex)
        (true (find-if (lambda (n) (search "LaTeX cannot take a file named" n)) notes) "~s" notes)))))

(define-test (latex-export picture-cache-cleaned-when-one-is-made)
  ;; asking where converted pictures are kept does not look through them all
  (let ((calls 0))
    (sb-int:encapsulate 'tuatara.defaults::forget-old-copies 'counting
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect (dotimes (i 3) (tuatara.defaults::latex-pictures-directory))
      (sb-int:unencapsulate 'tuatara.defaults::forget-old-copies 'counting))
    (is = 0 calls)))

(define-test (latex-export fontconfig-asked-once)
  ;; what fontconfig says of the fonts installed is asked once while they are unchanged
  (let ((calls 0))
    (sb-int:encapsulate 'tuatara.io:find-program 'counting
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect
         (dotimes (i 3) (tuatara.defaults::fontconfig-output "fc-list" ":" "-f" "%{family}\\n"))
      (sb-int:unencapsulate 'tuatara.io:find-program 'counting))
    (true (<= calls 1) "~d calls" calls)))

(define-test (latex-export docx-empty-list-item)
  ;; an item with nothing in it is an empty paragraph of the list, not a failed export
  (let ((text (docx-text (tuatara.defaults::org-docx-document (format nil "+~%+ empty item above~%")))))
    (true (search "empty item above" text))))

(define-test (latex-export orgs-own-tag-keywords)
  ;; #+exclude_tags: and #+select_tags: are read as the export_ spellings are
  (let ((excluded (org-latex-of
                   (format nil "#+exclude_tags: private~%* Kept~%Open.~%* Hidden :private:~%Secret.~%* Plain :noexport:~%Shown.~%")))
        (selected (org-latex-of
                   (format nil "#+select_tags: pick~%* Left~%Out.~%* Chosen :pick:~%In.~%"))))
    (true (search "Open." excluded))
    (false (search "Secret." excluded))
    (true (search "Shown." excluded) "a tag list of the note replaces the default")
    (true (search "In." selected))
    (false (search "Out." selected))))

(define-test (latex-export drawer-list-in-options)
  ;; #+options: d: takes a list as one value; another drawer named in it is left out
  (flet ((latex-with (options)
           (org-latex-of
            (format nil "~a~%* A~%:NOTES:~%Private note.~%:END:~%:LOGBOOK:~%Logged.~%:END:~%:OTHER:~%Other text.~%:END:~%"
                    options))))
    (let ((latex (latex-with "#+options: d:(not \"EXPORT\" \"LOGBOOK\" \"NOTES\")")))
      (false (search "Private note." latex))
      (false (search "Logged." latex))
      (true (search "Other text." latex)))
    (let ((latex (latex-with "#+options: d:(\"NOTES\") toc:nil")))
      (true (search "Private note." latex))
      (false (search "Other text." latex)))))

(define-test (latex-export empty-caption-is-no-caption)
  ;; an empty #+caption: gives no caption, as in Org: no empty "Figure N:" or table title
  (let ((latex (org-latex-of
                (format nil "#+caption:~%| a | b |~%~%#+caption: Named~%| c | d |~%"))))
    (is = 1 (length (cl-ppcre:all-matches-as-strings "\\\\caption\\{" latex)))
    (true (search "Named" latex))))

(define-test (latex-export hidden-text-looked-for-in-the-job)
  ;; a hidden text shown elsewhere is looked for in the export's own thread, never on the editor's, and
  ;; asked about once it is taken in
  (with-test-directory (dir)
    (let ((file (merge-pathnames "leak.org" dir))
          (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex")))
          (threads '()))
      (alexandria:write-string-into-file
       (format nil "* Survey~%Subject {{{redact(Bo Raglan)}}}.~%Later Bo Raglan wrote.~%") file)
      (sb-int:encapsulate 'tuatara.export::redaction-findings 'thread
                          (lambda (function &rest arguments)
                            (push sb-thread:*current-thread* threads)
                            (apply function arguments)))
      (unwind-protect
           (let ((f (export-session file (list (export-command "org-export-latex-pdf-enhanced") "n RET") :width 200)))
             (true (tuatara.frontend.fake:fake-frame-showing f "Make the PDF anyway?"))
             (false (probe-file (merge-pathnames "leak.pdf" dir))))
        (sb-int:unencapsulate 'tuatara.export::redaction-findings 'thread))
      (true threads)
      (false (member sb-thread:*current-thread* threads)))))

(define-test (latex-export links-among-working-files-not-read)
  ;; what the shut-in LaTeX program leaves among its working files is read only when it is a file of its own:
  ;; a link it made there to a file of yours is never followed
  (with-test-directory (dir)
    (let ((secret (merge-pathnames "secret.txt" dir))
          (log (merge-pathnames "notes.log" dir)))
      (alexandria:write-string-into-file "the words of a private file" secret)
      (sb-posix:symlink (namestring secret) (namestring log))
      (is string= "" (tuatara.export::latex-log-text (namestring log)))
      (false (tuatara.export::export-file-text (namestring log) :build t))
      (true (tuatara.export::export-file-text (namestring log))))))

(define-test (latex-export sandbox-not-tried-on-the-editor-thread)
  ;; asking for an export never tries the sandbox on the editor's thread: not yet tried, it counts as there,
  ;; and the export's thread refuses to run LaTeX unconfined unless you said so
  (let ((tried nil))
    (sb-int:encapsulate 'tuatara.io:sandbox-status-now 'unknown
                        (lambda (function &rest arguments) (declare (ignore function arguments)) :unknown))
    (sb-int:encapsulate 'tuatara.io:sandbox-status 'tried
                        (lambda (function &rest arguments) (setf tried t) (apply function arguments)))
    (unwind-protect (is eq :shut-in (tuatara.export::latex-unconfined-allowed-p))
      (sb-int:unencapsulate 'tuatara.io:sandbox-status-now 'unknown)
      (sb-int:unencapsulate 'tuatara.io:sandbox-status 'tried))
    (false tried)))

(define-test (latex-export formulas-copied-once)
  ;; the formulas' PDF is copied into memory once, however many pages it has
  (let ((copies 0) (pages '())
        ;; asking kpsewhich would make files in memory of its own
        (stood-in '(tuatara.export::run-shut-in tuatara.export::tex-program-places tuatara.io:file-octets
                    tuatara.defaults::pdf-page-boxes tuatara.io:memory-file tuatara.defaults::decode-pdf-page)))
    (flet ((stand-in (name function)
             (sb-int:encapsulate name 'stand-in (lambda (old &rest arguments)
                                                  (declare (ignore old))
                                                  (apply function arguments)))))
      (stand-in 'tuatara.export::run-shut-in
                (lambda (job tex path arguments directory &rest more)
                  (declare (ignore job tex path arguments more))
                  (tuatara.io:replace-file (tuatara.io:path-join directory "formulas.pdf") "%PDF-")
                  t))
      (stand-in 'tuatara.export::tex-program-places (constantly '()))
      (stand-in 'tuatara.io:file-octets (lambda (&rest arguments) (declare (ignore arguments))
                                          (coerce #(1 2 3) '(simple-array (unsigned-byte 8) (*)))))
      (stand-in 'tuatara.defaults::pdf-page-boxes
                (lambda (&rest arguments) (declare (ignore arguments))
                  (vector (list nil '(0 0 10 10)) (list nil '(0 0 10 10)) (list nil '(0 0 10 10)))))
      (stand-in 'tuatara.io:memory-file (lambda (&rest arguments) (declare (ignore arguments))
                                          (incf copies) (sb-posix:open "/dev/null" sb-posix:o-rdonly)))
      (stand-in 'tuatara.defaults::decode-pdf-page (lambda (fd page &rest more) (declare (ignore fd more))
                                                     (push page pages) :image))
      (unwind-protect
           (let ((tuatara.runtime:*job* nil))
             (is equal '(:image :image :image)
                 (tuatara.export::formula-pages (tuatara.export::make-pdf-export nil nil :org nil nil "" nil)
                                                "/bin/true" "stand-in" "" (list "a" "b" "c") 20)))
        (dolist (name stood-in) (sb-int:unencapsulate name 'stand-in))))
    (is = 1 copies)
    (is equal '(3 2 1) pages)))

(define-test (latex-export formulas-pdf-not-read-through-link)
  ;; a formulas.pdf the program shut in left as a symbolic link is not read: it could lead to any file
  (with-test-directory (dir)
    (let ((target (write-test-octets-file (merge-pathnames "elsewhere.pdf" dir) (octets-of "%PDF-1.4")))
          (read nil))
      (flet ((stand-in (name function)
               (sb-int:encapsulate name 'stand-in (lambda (old &rest arguments)
                                                    (declare (ignore old))
                                                    (apply function arguments)))))
        (stand-in 'tuatara.export::run-shut-in
                  (lambda (job tex path arguments directory &rest more)
                    (declare (ignore job tex path arguments more))
                    (sb-posix:symlink (namestring target) (tuatara.io:path-join directory "formulas.pdf"))
                    t))
        (stand-in 'tuatara.defaults::pdf-page-boxes (lambda (&rest arguments) (declare (ignore arguments))
                                                      (setf read t)
                                                      (vector (list nil '(0 0 10 10)))))
        (stand-in 'tuatara.defaults::decode-pdf-page (lambda (&rest arguments) (declare (ignore arguments)) :image))
        (unwind-protect
             (let ((tuatara.runtime:*job* nil))
               (false (tuatara.export::formula-pages (tuatara.export::make-pdf-export nil nil :org nil nil "" nil)
                                                     "/bin/true" "stand-in" "" (list "a") 20)))
          (dolist (name '(tuatara.export::run-shut-in tuatara.defaults::pdf-page-boxes
                          tuatara.defaults::decode-pdf-page))
            (sb-int:unencapsulate name 'stand-in))))
      (false read))))

(define-test (latex-export redaction-commands-said-as-written)
  ;; a LaTeX command named in help shows one backslash, as it is written in a file
  (let ((said (tuatara.command:substitute-command-keys
               (documentation 'tuatara-user:*latex-redaction-commands* 'variable))))
    (true (search "\\R{John" said))
    (false (search "\\\\R" said))))

(define-test (latex-export code-points-labelled-alike)
  ;; a character's code is written one way wherever it is shown
  (is string= "U+00E9" (tuatara.defaults::code-point-label #\LATIN_SMALL_LETTER_E_WITH_ACUTE))
  (is string= "U+1F600" (tuatara.defaults::code-point-label #x1F600)))

(define-test (latex-export latex-file-looked-through-as-on-disk)
  ;; a LaTeX file is looked through as the program reads it, on disk; made again after the question, it is
  ;; refused when the file no longer holds what was looked through; a working file is never read through a link
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "notes.tex" dir)))
          (link (namestring (merge-pathnames "notes.synctex" dir))))
      (alexandria:write-string-into-file "\\R{Bo} and Bo" tex)
      (let ((job (tuatara.export::make-pdf-export nil tex :latex :file nil nil nil)))
        (setf (tuatara.export::export-job-looked job) "\\R{Bo} and nothing else"
              (tuatara.export::export-job-agreed job) '())
        (true (handler-case (progn (tuatara.export::export-looked-through-p job :latex tex) nil)
                (error (e) (search "changed since it was looked through" (princ-to-string e))))))
      (sb-posix:symlink tex link)
      (fail (tuatara.io:file-octets link :follow nil) tuatara.io:file-system-error))))

(defun latex-counter (name latex)
  "The values LATEX sets the counter NAME to (\\setcounter{NAME}{N}), in order."
  (let ((found '()))
    (cl-ppcre:do-register-groups ((#'parse-integer value)) ((format nil "\\\\setcounter\\{~a\\}\\{(-?\\d+)\\}" name) latex)
      (push value found))
    (nreverse found)))

(define-test (latex-export contents-depth-in-org-levels)
  ;; toc:N, #+TOC: headlines N and num:N each reach headlines of 1 to N stars, whatever
  ;; LaTeX's numbering of the class's sections: part -1, chapter 0, section 1
  (flet ((latex (class options &optional (more ""))
           (org-latex-of (format nil "~@[#+latex_class: ~a~%~]#+options: ~a~%~a* One~%** Two~%*** Three~%"
                                 class options more))))
    (is equal '(2) (latex-counter "tocdepth" (latex nil "toc:2 tags:nil")))
    (is equal '(0) (latex-counter "tocdepth" (latex "report" "toc:2 tags:nil")))
    (is equal '(1) (latex-counter "tocdepth" (latex "book" "toc:3")))
    (is equal '(0) (latex-counter "secnumdepth" (latex "report" "num:2")))
    ;; toc:t lists as many levels as are sections, as H says
    (is equal '(3) (latex-counter "tocdepth" (latex nil "toc:t")))
    (is equal '(2) (latex-counter "tocdepth" (latex "report" "toc:t H:4")))
    (is equal '() (latex-counter "tocdepth" (latex "report" "toc:nil")))))

(define-test (latex-export each-table-of-contents-its-own-depth)
  ;; toc:4 sets the depth of the table at the top; each #+toc: headlines N sets only its own, the
  ;; package etoc loaded for it, so that no table's depth reaches a later one or the bookmarks
  (let* ((note (format nil "#+latex_class: report~%#+options: toc:4~%* One~%#+toc: headlines 2~%** Two~%~
                            #+toc: headlines 3~%*** Three~%#+toc: headlines~%"))
         (latex (org-latex-of note))
         (html (html-body-of note)))
    (is equal '(2) (latex-counter "tocdepth" latex))
    (true (search "\\usepackage{etoc}" latex))
    (is equal '("0" "1" "1")
        (let ((depths '()))
          (cl-ppcre:do-register-groups (depth) ("\\\\etocsetnexttocdepth\\{(-?\\d+)\\}\\s*\\\\tableofcontents" latex)
            (push depth depths))
          (nreverse depths)))
    (false (search "etoc" (org-latex-of (format nil "#+options: toc:4~%* One~%"))))
    ;; the web page's tables: the top one and that of the first #+toc: line, the only one it writes
    (is equal '(3 2)
        (let ((counts '()))
          (cl-ppcre:do-register-groups (nav) ("<nav class=\"contents\">(.*?)</nav>" html)
            (push (cl-ppcre:count-matches "<a " nav) counts))
          (nreverse counts)))))

(define-test (latex-export docx-contents-depth-follows-h)
  ;; a Word document's contents with toc:t list as many levels as H makes sections
  (let ((text (docx-text (tuatara.defaults::org-docx-document
                          (format nil "#+options: toc:t H:4~%* One~%** Two~%*** Three~%**** Four~%***** Five~%")))))
    (is equal '("1" "2" "3" "4")
        (let ((levels '()))
          (cl-ppcre:do-register-groups (level) ("pStyle w:val=\"TOC(\\d)\"" text) (push level levels))
          (nreverse levels)))))

(define-test (latex-export entity-with-no-latex-writes-nothing)
  ;; \zwj, \lrm and \rlm have no LaTeX: they write nothing, never a failed export
  (let ((latex (org-latex-of (format nil "Words\\zwj{} and \\lrm{}more\\rlm{} here.~%"))))
    (true (search "Words and more here." latex) "~a" latex)))

(define-test (latex-export annexes-begun-once)
  ;; a headline under the first annex, tagged as one too, does not begin the annexes again
  (let ((latex (org-latex-of (format nil "* Body~%Text.~%* Notes :appendix:~%** More :appendix:~%Words.~%") :enhanced t)))
    (is = 1 (count-line-matches "\\\\appendix$" latex) "~a" latex)
    (true (< (search "\\appendix" latex) (search "Notes" latex)) "~a" latex)))

(define-test (latex-export headline-item-keeps-its-bracket)
  ;; past the deepest level sections go to, a title beginning with [ is not taken for the item's label
  (let ((latex (org-latex-of (format nil "#+OPTIONS: H:1~%* Top~%** [Draft] Plan of work~%"))))
    (true (search "\\item {}[Draft] Plan of work" latex) "~a" latex)))

(define-modal-test (latex-export export-drawer-option-never-in-a-block)
  ;; the d: option goes on the note's own #+options:, never on one shown in a block before it
  (let ((text (session-text (nth-value 1 (run-keys "M-x o r g - m o d e RET G M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                                                   :text (format nil "#+begin_example~%#+options: toc:nil~%#+end_example~%#+options: num:nil~%* Head~%Text~%")
                                                   :width 160 :height 10)))))
    (true (search (format nil "#+begin_example~%#+options: toc:nil~%#+end_example") text) "~a" text)
    (true (search "#+options: num:nil d:(not \"EXPORT\" \"LOGBOOK\")" text) "~a" text)))

;; the LaTeX written beside a note replaces a symbolic link at its name, nothing made where a link to no
;; file led; a picture made into a PNG in the cache does the same
(define-test (latex-export latex-never-through-a-link)
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "notes.org" dir))
           (tex (namestring (merge-pathnames "notes.tex" dir)))
           (gone (namestring (merge-pathnames "gone.tex" dir)))
           (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file (format nil "#+title: Notes~%* One~%Text~%") file)
      (sb-posix:symlink gone tex)
      (pdf-forget)
      (export-session file (export-command "org-export-latex-pdf"))
      (false (probe-file gone))
      (is eq :regular (tuatara.io:path-kind tex :follow nil))
      (true (search "\\section{One}" (file-text tex))))
    (let* ((drawing (namestring (merge-pathnames "drawing.svg" dir)))
           (gone (namestring (merge-pathnames "gone.png" dir))))
      (alexandria:write-string-into-file
       "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\"><rect width=\"40\" height=\"20\"/></svg>"
       drawing)
      (let ((png (tuatara.defaults::latex-picture drawing)))
        (delete-file png)
        (sb-posix:symlink gone png)
        (is equal png (tuatara.defaults::latex-picture drawing))
        (false (probe-file gone))
        (is eq :regular (tuatara.io:path-kind png :follow nil))))))

(define-test (latex-export longtable-without-caption-keeps-its-rows)
  ;; a table set as a longtable with no caption keeps its rows, and its type stays within it
  (let ((latex (org-latex-of (format nil "#+attr_latex: :environment longtable :font \\small~%| a | b |~%~%After.~%"))))
    (true (search "a & b" latex) "~a" latex)
    (true (search (format nil "{\\small~%\\begin{longtable}") latex) "~a" latex)
    (true (search (format nil "\\end{longtable}~%}") latex) "~a" latex))
  (let ((latex (org-latex-of (format nil "#+caption: Pairs~%#+attr_latex: :environment longtable~%| a | b |~%"))))
    (true (search "\\caption{Pairs}" latex) "~a" latex)
    (true (search "a & b" latex) "~a" latex)))

(define-test (latex-export nested-list-levels-counted-by-kind)
  ;; a numbered list in a bulleted one is LaTeX's first numbered level, and a bulleted one in a numbered list its
  ;; first bulleted level: counters and labels are set at those
  (let ((latex (org-latex-of (format nil "- outer~%  1. [@5] inner~%"))))
    (is equal '(4) (latex-counter "enumi" latex))
    (false (search "enumii" latex)))
  (let ((latex (org-latex-of (format nil "1. outer~%   a) inner~%") :enhanced t)))
    (true (search "\\renewcommand{\\labelenumii}{\\alph{enumii})}" latex) "~a" latex))
  (let ((latex (org-latex-of (format nil "1. outer~%   - inner~%   - [@3] more~%") :enhanced t)))
    (false (search "labelenumii" latex) "~a" latex)))

(define-test (latex-export captioned-block-floats-where-the-export-can)
  ;; a captioned code block is held where it stands in the enhanced export, which loads float; in the plain export,
  ;; which does not, it floats as a figure does
  (let ((note (format nil "#+caption: Code~%#+begin_example~%x~%#+end_example~%")))
    (true (search "\\begin{figure}[htbp]" (org-latex-of note)))
    (false (search "\\begin{figure}[H]" (org-latex-of note)))
    (true (search "\\begin{figure}[H]" (org-latex-of note :enhanced t)))))

(define-test (latex-export code-tabs-stop-across-colours)
  ;; a tab after a change of colour in code reaches the next stop of the line, not a whole tab from the change
  (let* ((latex (org-latex-of (format nil "#+begin_src sh~%echo hi~c# comment~%#+end_src~%" #\Tab) :enhanced t))
         (body (subseq latex (search "\\begin{Verbatim}" latex) (search "\\end{Verbatim}" latex)))
         (words (cl-ppcre:regex-replace-all "\\\\[a-zA-Z]+(?:\\[[^]]*\\])?(?:\\{[^}]*\\})?" body "")))
    (true (search "\\color[HTML]" body) "coloured: ~a" body)
    (true (search "echo hi # comment" words) "~a" words)))

(define-modal-test (latex-export options-line-after-a-mode-line)
  ;; the #+options: line an :EXPORT: drawer brings goes after a first line saying the file's mode, which stays first
  (multiple-value-bind (f editor)
      (run-keys "M-x o r g - m o d e RET j j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                :text (format nil "# -*- mode: org -*-~%#+title: T~%* Head~%Text~%") :width 160 :height 10)
    (declare (ignore f))
    (let ((text (session-text editor)))
      (true (uiop:string-prefix-p
             (format nil "# -*- mode: org -*-~%#+title: T~%#+options: d:(not \"EXPORT\" \"LOGBOOK\")~%") text)
            "~a" text)))
  (multiple-value-bind (f editor)
      (run-keys "M-x o r g - m o d e RET j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                :text (format nil "# -*- mode: org -*-~%* Head~%Text~%") :width 160 :height 10)
    (declare (ignore f))
    (let ((text (session-text editor)))
      (true (uiop:string-prefix-p (format nil "# -*- mode: org -*-~%#+options: d:(not \"EXPORT\" \"LOGBOOK\")~%* Head")
                                  text)
            "~a" text))))

(define-test (latex-export logos-only-for-words)
  ;; LaTeX and TeX are set as logos when they stand alone, not inside ConTeXt or XeLaTeX
  (is string= "\\LaTeX{} and \\TeX{}" (tuatara.defaults::latex-escape "LaTeX and TeX"))
  (is string= "(\\TeX{}), \\TeX{}." (tuatara.defaults::latex-escape "(TeX), TeX."))
  (is string= "ConTeXt TeXworks XeLaTeX" (tuatara.defaults::latex-escape "ConTeXt TeXworks XeLaTeX")))

(define-test (latex-export code-columns-held-to-the-most)
  ;; a code block's columns are two up to what the format takes, as the columns setting is; more is one column
  (flet ((latex (columns)
           (org-latex-of (format nil "#+attr_latex: :columns ~a~%#+begin_example~%a~%#+end_example~%" columns)
                         :enhanced t)))
    (true (search "\\begin{multicols}{2}" (latex 2)))
    (false (search "multicols" (latex 999999999)))
    (false (search "multicols" (latex 12)))
    (false (search "multicols" (latex 1)))))

(define-test (latex-export footnote-picture-left-out-with-f-nil)
  ;; a picture only in a footnote is not given to LaTeX when the footnotes are left out
  (with-test-directory (dir)
    (alexandria:write-byte-vector-into-file *tiny-png* (merge-pathnames "photo.png" dir) :if-exists :supersede)
    (let ((file (namestring (merge-pathnames "notes.org" dir)))
          (text (format nil "Body[fn:1] text.~%~%[fn:1] See [[file:photo.png]]~%")))
      (true (getf (tuatara.defaults::org-latex-parts text :file file :enhanced t) :pictures))
      (false (getf (tuatara.defaults::org-latex-parts (format nil "#+options: f:nil~%~a" text)
                                                      :file file :enhanced t)
                   :pictures)))))
(define-test (latex-export hidden-text-with-commas-found)
  ;; a comma written \, in a hidden text is a comma, in the check as in what the export hides and prints
  (flet ((found (text) (mapcar #'second (tuatara.export::redaction-findings text :org))))
    (is equal '("12,50") (found (format nil "Paid {{{R(12\\,50)}}} then.~%It was 12,50 kr.~%")))
    (is equal '("12,50") (found (format nil "Paid {{{R(12,50)}}} then.~%It was 12,50 kr.~%"))))
  ;; printed as it is written, no blank put after a comma, the box as wide as it
  (let ((note (format nil "Paid {{{R(12,50)}}} or {{{R(1\\,000)}}}.~%")))
    (true (search "Paid 12,50 or 1,000." (org-latex-of (format nil "#+options: redact:nil~%~a" note) :enhanced t)))
    (true (search "redactedbox{nnnnn}" (org-latex-of note :enhanced t)))))

(define-test (latex-export names-without-a-caption-are-places)
  ;; a link to an element with a name leads to a label the document has, its caption left out or not printed
  (let ((note (format nil "See [[blk]], [[tab]], [[say]] and [[cap]].~%~%#+name: blk~%#+begin_src sh~%ls~%#+end_src~%~%~
                           #+name: tab~%| a |~%~%#+name: say~%#+caption: Said~%#+begin_quote~%Hm~%#+end_quote~%~%~
                           #+name: cap~%#+caption: Two~%| b |~%")))
    (dolist (enhanced '(nil t))
      (let ((latex (org-latex-of note :enhanced enhanced)) (labels '()) (links '()))
        (cl-ppcre:do-register-groups (name) ("\\\\label\\{(org\\d+)\\}" latex) (push name labels))
        (cl-ppcre:do-register-groups (name) ("\\\\(?:ref|autoref)\\{(org\\d+)\\}" latex) (push name links))
        (cl-ppcre:do-register-groups (name) ("\\\\hyperref\\[(org\\d+)\\]" latex) (push name links))
        (is = 4 (length labels))
        (is equal (sort (copy-list labels) #'string<) (sort links #'string<) "~a" latex)
        (is = 3 (cl-ppcre:count-matches "\\\\phantomsection\\\\label\\{org" latex))))))

(define-test (latex-export words-of-a-note-are-no-latex)
  ;; a block's name that LaTeX could not have and a size of type that is more than commands' names write no LaTeX
  (multiple-value-bind (latex output notes)
      (org-latex-of (format nil "#+begin_~a~%Words~%#+end_~:*~a~%" "x}\\input{/etc/hostname}\\begin{x"))
    (declare (ignore output))
    (false (search "/etc/hostname" latex))
    (true (search (format nil "~%Words~%") latex))
    (true (find-if (lambda (note) (search "is no name of a LaTeX environment" note)) notes)))
  (true (search "\\begin{theorem*}" (org-latex-of (format nil "#+begin_theorem*~%Words~%#+end_theorem*~%"))))
  (flet ((font (value) (multiple-value-list
                        (org-latex-of (format nil ":EXPORT:~%font: ~a~%:END:~%Words~%" value) :enhanced t))))
    (destructuring-bind (latex output notes) (font "\\input{/etc/hostname}")
      (declare (ignore output))
      (false (search "/etc/hostname" latex))
      (true (search "font: " (first notes))))
    (true (search (format nil "{\\small~%") (first (font "\\small"))))))

(define-test (latex-export setting-refused-has-no-effect)
  ;; a value a setting does not take is said and has no effect: the picture is not set beside the text
  (multiple-value-bind (latex output notes)
      (org-latex-of (format nil ":EXPORT:~%beside: below~%:END:~%[[file:/x/x.png]]~%~%Words~%") :enhanced t)
    (declare (ignore output))
    (false (search "minipage" latex))
    (true (find-if (lambda (note) (search "below is none of" note)) notes))))

(define-test (latex-export redactions-after-a-crlf)
  ;; a call whose brace stands after a line end of CR LF hides its text as after a bare newline
  (dolist (line-end (list (string #\Newline) (coerce '(#\Return #\Newline) 'string)))
    (is equal '("Otago")
        (mapcar #'second (tuatara.export::redaction-findings (format nil "\\R~a{Otago} met Otago." line-end) :latex)))))

(define-test (latex-export redaction-places-of-a-long-line)
  ;; a place in a long line is listed with the text around it, not with the whole of the line, and a short line whole
  (let* ((blank (make-string 5000 :initial-element #\.))
         (text (format nil "first~%  ~aOtago~a~%a short Otago line" blank blank))
         (cut (tuatara.export::redaction-line-around text (search "Otago" text) 5)))
    (true (< (length cut) 300))
    (true (search "Otago" cut))
    (is char= #\… (char cut 0))
    (is char= #\… (char cut (1- (length cut))))
    (is string= "a short Otago line"
        (tuatara.export::redaction-line-around text (search "Otago" text :from-end t) 5))))

(define-test (latex-export nothing-hidden-said-of-latex)
  ;; a LaTeX file that hides nothing: the commands looked for are named, not Org's options
  (with-test-directory (dir)
    (let ((file (merge-pathnames "plain.tex" dir)))
      (alexandria:write-string-into-file (format nil "Nothing here.~%") file)
      (let ((f (export-session file (list (export-command "export-check-redactions") #'take-in-redactions-looks)
                               :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing in plain.tex is hidden (looked for: \\"))
        (false (tuatara.frontend.fake:fake-frame-showing f "redact:nil"))))))

(define-test (latex-export copy-put-keeps-its-place)
  ;; a file put over another keeps that one's permissions; a copy failing part way leaves the old file and
  ;; nothing beside it; a link where the made file was is never followed
  (with-test-directory (dir)
    (let ((made (namestring (merge-pathnames "made.pdf" dir)))
          (target (namestring (merge-pathnames "case.pdf" dir))))
      (alexandria:write-string-into-file "%PDF-1.7 new" made)
      (alexandria:write-string-into-file "%PDF-1.7 old" target)
      (sb-posix:chmod made #o644)
      (sb-posix:chmod target #o600)
      (tuatara.export::put-copy made target)
      (is string= "%PDF-1.7 new" (alexandria:read-file-into-string target))
      (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat target))))
      (alexandria:write-string-into-file "%PDF-1.7 old" target :if-exists :supersede)
      (sb-int:encapsulate 'tuatara.io:copy-fd-contents 'failing
                          (lambda (old &rest r) (declare (ignore old r)) (error "No room left on the disk")))
      (unwind-protect (fail (tuatara.export::put-copy made target))
        (sb-int:unencapsulate 'tuatara.io:copy-fd-contents 'failing))
      (is string= "%PDF-1.7 old" (alexandria:read-file-into-string target))
      (is equal '("case.pdf" "made.pdf")
          (sort (mapcar #'file-namestring (uiop:directory-files dir)) #'string<))
      (let ((link (namestring (merge-pathnames "link.pdf" dir))))
        (sb-posix:symlink target link)
        (fail (tuatara.export::put-copy link (namestring (merge-pathnames "other.pdf" dir))))
        (false (probe-file (merge-pathnames "other.pdf" dir)))))))

(define-test (latex-export log-names-run-latex-a-few-times)
  ;; a document whose log names a new directory on every run is run again only a few times; the directories its
  ;; own \include lines name are made before the first run, so that many of them need no run again
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "noisy.tex" dir)))
          (tuatara-user:*latex-engines*
            (list (stand-in-latex dir "xelatex-noisy"
                                  :also "echo run >> \"$out/runs.txt\"; n=$(wc -l < \"$out/runs.txt\")
printf '%s:3: I can'\"'\"'t write on file `d%s/x.aux'\"'\"'.\\n' \"$tex\" \"$n\" > \"$out/$stem.log\"; exit 1"))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%x~%\\end{document}~%") tex)
      (let ((runs 0))
        (sb-int:encapsulate 'tuatara.export::run-tex-program 'counted
                            (lambda (old &rest arguments) (incf runs) (apply old arguments)))
        (unwind-protect (export-session tex (export-command "latex-export-pdf") :width 250)
          (sb-int:unencapsulate 'tuatara.export::run-tex-program 'counted))
        (true (tuatara.buffer:find-buffer "*LaTeX errors*"))
        ;; the first run and at most four more
        (true (<= 2 runs 5) "~d runs" runs))))
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "thesis.tex" dir)))
          (tuatara-user:*latex-engines*
            (list (stand-in-latex dir "xelatex-chapters"
                                  :also "echo run >> \"$out/runs.txt\"
for part in $(sed -n 's/.*include{\\([^}]*\\)}.*/\\1/p' \"$tex\"); do
  if [ ! -d \"$(dirname \"$out/$part\")\" ]; then
    printf '%s:3: I can'\"'\"'t write on file `%s.aux'\"'\"'.\\n' \"$tex\" \"$part\" > \"$out/$stem.log\"; exit 1
  fi
done"))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%~{\\include{~a/one}~%~}\\end{document}~%"
               '("a" "b" "c" "d" "e" "f"))
       tex)
      (let ((f (export-session tex (export-command "latex-export-pdf") :width 250)))
        (true (tuatara.frontend.fake:fake-frame-showing f "thesis.pdf (xelatex-chapters)")))
      (is = 1 (length (uiop:read-file-lines (concatenate 'string (tuatara.export::latex-build-directory
                                                                   tex "xelatex-chapters")
                                                                  "runs.txt")))))))

(define-test (latex-export included-names-held-to-the-most)
  ;; the names a LaTeX file takes in by \include are held to the most, and how many more is told
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "many.tex" dir)))
          (tuatara.export::*latex-included-most* 2))
      (alexandria:write-string-into-file
       (format nil "\\include{a/one}~%\\include{b/two}~%\\include{a/one}~%\\include{c/three}~%") tex)
      (is equal '(("a/one" "b/two") 1) (multiple-value-list (tuatara.export::included-names tex))))))

(define-test (latex-export command-arguments-read-in-time)
  ;; many \include left open on a line, a brace after them all: read once through, not once for each
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "open.tex" dir))))
      (alexandria:write-string-into-file
       (with-output-to-string (out)
         (loop repeat 40000 do (write-string "\\include{" out))
         (format out "~%\\include {a/one}~%}~%"))
       tex)
      (let ((start (get-internal-real-time)))
        (is equal '("a/one") (tuatara.export::included-names tex))
        (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))))
  ;; the starred form is a picture's too
  (is equal '("a.png" "b.png")
      (tuatara.export::included-picture-names "\\includegraphics*{a.png} \\includegraphics* [width=2cm] {b.png}")))

(define-test (latex-export aux-files-read-once)
  ;; an .aux file naming itself is read once, and those past the most characters are counted, not read
  (with-test-directory (dir)
    (let ((directory (namestring dir)) (reads 0))
      (flet ((put (name format &rest arguments)
               (alexandria:write-string-into-file (apply #'format nil format arguments) (merge-pathnames name dir)
                                                  :if-exists :supersede)))
        (put "a.aux" "\\citation{kiwi}~%~{\\@input{~a.aux}~%~}" (make-list 30 :initial-element "a"))
        (sb-int:encapsulate 'tuatara.export::export-file-text 'counted
                            (lambda (f &rest arguments) (incf reads) (apply f arguments)))
        (unwind-protect
             (is string= (format nil "\\citation{kiwi}~%")
                 (tuatara.export::bibtex-lines directory (concatenate 'string directory "a.aux")))
          (sb-int:unencapsulate 'tuatara.export::export-file-text 'counted))
        (is = 1 reads)
        (put "b.aux" "\\citation{weka}~%\\@input{c.aux}~%\\@input{d.aux}~%")
        (put "c.aux" "\\citation{c}~%")
        (put "d.aux" "\\citation{d}~%")
        (let ((tuatara.export::*bibtex-lines-most* 10))
          (is equal (list (format nil "\\citation{weka}~%") 2)
              (multiple-value-list
               (tuatara.export::bibtex-lines directory (concatenate 'string directory "b.aux")))))))))

(defmacro with-stand-in-tex-run ((job tex run &key (engines ''(("one" . "/x/one") ("two" . "/x/two")))) &body body)
  "Run BODY with JOB, an export of the LaTeX file TEX by ENGINES, each run of a TeX program being a call of RUN, a
function of the program's path and its working directory, giving what RUN-TEX-PROGRAM does."
  `(let ((,job (tuatara.export::make-pdf-export nil ,tex :latex :file nil nil nil)))
     (setf (tuatara.export::pdf-export-engines ,job) ,engines)
     (with-functions-replaced ((tuatara.export::latex-run-mode (constantly t))
                               (tuatara.export::latex-program-place #'identity)
                               (tuatara.export::run-tex-program
                                (lambda (job tex path arguments directory &rest more)
                                  (declare (ignore job tex arguments more))
                                  (funcall ,run path directory))))
       ,@body)))

(define-test (latex-export out-of-time-tried-once)
  ;; a document that never ends: said after the first program ran out of time, not begun again without its
  ;; working files, nor by the next program, which is said to be untried, and how to have it tried
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "loop.tex" dir))) (runs '()))
      (alexandria:write-string-into-file "\\documentclass{article}" tex)
      (with-stand-in-tex-run (job tex (lambda (path directory)
                                        (declare (ignore directory))
                                        (push path runs)
                                        (values nil "one was stopped after 60 seconds" :timeout)))
        (handler-case (progn (tuatara.export::export-work job) (fail "it went on"))
          (error (e)
            (let ((words (princ-to-string e)))
              (true (search "one was stopped after 60 seconds" words) "~a" words)
              (false (search "wrote no log" words) "~a" words)
              (true (search "two was not tried" words) "~a" words)
              (true (search "%!TEX program = two" words) "~a" words)))))
      (is equal '("/x/one") runs))))

(define-test (latex-export untried-programs-named-as-each-kind-names-them)
  ;; a LaTeX file names its program in its first line, an Org note on a line of its own
  (let ((words (tuatara.export::not-tried-words "xelatex" '("lualatex") :org)))
    (true (search "the line #+latex_compiler: lualatex has lualatex tried first" words) "~a" words)
    (false (search "%!TEX" words)))
  (true (search "the first line %!TEX program = lualatex" (tuatara.export::not-tried-words "xelatex" '("lualatex")
                                                                                          :latex)))
  ;; a log begun and left empty, as on a full drive, is not said not to be there
  (flet ((said (begun) (getf (first (tuatara.export::latex-run-problems "" "one failed" nil begun)) :message)))
    (is string= "one failed and its log is empty" (said t))
    (is string= "one failed and wrote no log" (said nil))))

(define-test (latex-export copy-refused-names-the-file-written)
  (with-test-directory (dir)
    (let ((made (namestring (merge-pathnames "made.pdf" dir))) (target (namestring (merge-pathnames "case.pdf" dir))))
      (alexandria:write-string-into-file "%PDF-1.7 new" made)
      (sb-int:encapsulate 'tuatara.io:copy-fd-contents 'full
                          (lambda (old in out size &key path)
                            (declare (ignore old in out size))
                            (error 'tuatara.io:file-system-error :operation "write" :path path
                                                                 :reason "No space left on device")))
      (unwind-protect (handler-case (progn (tuatara.export::put-copy made target) (true nil "it was written"))
                        (error (e) (true (search "case.pdf" (princ-to-string e)) "~a" e)
                          (false (search "made.pdf" (princ-to-string e)) "~a" e)))
        (sb-int:unencapsulate 'tuatara.io:copy-fd-contents 'full)))))

(define-test (latex-export nothing-kept-of-a-run-that-failed)
  ;; an export that ran out of time leaves nothing the next one reads; one that ended well leaves its working
  ;; files, but not once they were there when one ran out of time
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "aux.tex" dir))) (outcome :timeout) (met '()))
      (alexandria:write-string-into-file "\\documentclass{article}" tex)
      (flet ((made-again ()
               (setf met '())
               (with-stand-in-tex-run (job tex (lambda (path directory)
                                                 (declare (ignore path))
                                                 (let ((aux (concatenate 'string directory "aux.aux")))
                                                   (push (and (probe-file aux) t) met)
                                                   (alexandria:write-string-into-file "x" aux :if-exists :supersede)
                                                   (when (eq outcome :done)
                                                     (alexandria:write-string-into-file
                                                      "%PDF" (concatenate 'string directory "aux.pdf")
                                                      :if-exists :supersede))
                                                   (values (eq outcome :done) "stopped" outcome)))
                                       :engines '(("one" . "/x/one")))
                 (handler-case (tuatara.export::export-work job) (error (e) (princ-to-string e))))
               (first (last met))))
        (false (made-again))
        (setf outcome :done)
        (false (made-again) "what the run stopped left was read")
        (true (made-again) "what the run that ended well left was not")
        (true (probe-file (merge-pathnames "aux.pdf" dir)))
        (setf outcome :timeout)
        (true (made-again))
        (setf outcome :done)
        (false (made-again) "what was there when a run was stopped was read again")
        ;; no working directory of an export is left
        (is equal '("one") (mapcar #'first (remove :directory (tuatara.io:directory-entries
                                                               (tuatara.export::latex-build-place tex))
                                                   :key #'second :test-not #'eq)))))))

(define-test (latex-export two-exports-at-once-apart)
  ;; two exports of one file at once each write in a directory of their own
  (with-test-directory (dir)
    (let ((tex (namestring (merge-pathnames "both.tex" dir))) (directories '())
          (lock (sb-thread:make-mutex)) (both (sb-thread:make-semaphore)))
      (alexandria:write-string-into-file "\\documentclass{article}" tex)
      (flet ((run (path directory)
               (declare (ignore path))
               (when (sb-thread:with-mutex (lock) (pushnew directory directories :test #'string=)
                       (= 2 (length directories)))
                 (sb-thread:signal-semaphore both 2))
               (sb-thread:wait-on-semaphore both :timeout 5)
               (sb-thread:signal-semaphore both)
               (alexandria:write-string-into-file "%PDF" (concatenate 'string directory "both.pdf")
                                                  :if-exists :supersede)
               (values t nil :done)))
        (with-stand-in-tex-run (one tex #'run :engines '(("one" . "/x/one")))
          (let* ((two (tuatara.export::make-pdf-export nil tex :latex :file nil nil nil))
                 (thread (progn (setf (tuatara.export::pdf-export-engines two) '(("one" . "/x/one")))
                                (sb-thread:make-thread (lambda () (tuatara.export::export-work two))))))
            (tuatara.export::export-work one)
            (sb-thread:join-thread thread :timeout 20 :default nil)
            (is = 2 (length directories))
            (true (tuatara.export::pdf-export-pdf one))
            (true (tuatara.export::pdf-export-pdf two))))))))

(define-test (latex-export no-program-named-said)
  (let ((tuatara-user:*latex-engines* '()))
    (true (search "*latex-engines* names no program" (tuatara.export:latex-export-words)))))

(define-test (latex-export files-with-no-document-to-trust-are-refused)
  ;; with no document being exported nothing says that it is trusted: only a file of the templates' is taken
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "kea.png" dir))) (tuatara.defaults::*org-export* nil))
      (alexandria:write-string-into-file "x" file)
      (false (tuatara.defaults::org-export-directory-p file)))))
