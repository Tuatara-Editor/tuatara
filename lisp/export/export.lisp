;;;; lisp/export/export.lisp --- Org and LaTeX files made into PDFs, in the background.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In an Org buffer M-x org-export-latex-pdf makes the file into a PDF beside
;;;; it, as Org's own export makes it; org-export-latex-pdf-buffer shows the PDF
;;;; too, beside the file when the screen is wide enough, org-export-latex-pdf-externally
;;;; opens it in the desktop's program, and the -enhanced ones add Tuatara's own
;;;; improvements. In a LaTeX buffer latex-export-pdf, -buffer and -externally do the
;;;; same for the LaTeX file. An Org buffer is first written as LaTeX, as it is
;;;; in the buffer, by ORG-LATEX-PARTS; a LaTeX file is saved first. The
;;;; LaTeX is then run through the first of *LATEX-ENGINES*, xelatex as
;;;; standard, and through the next when that fails, as often as it takes for
;;;; its cross-references to settle. Their working files (.aux, .toc, .log)
;;;; are kept in the cache, one directory for each file and program, so the
;;;; directory of the file gets only its .tex and .pdf, and making the PDF
;;;; again after a change usually takes one run. All of it runs as a job of
;;;; the buffer: P is lit in its mode line, C-x J (stop-job) stops it. A
;;;; view of the PDF already open is read again when the PDF is written.
;;;;
;;;; Exporting runs what the file says (LaTeX's programming), so it is refused
;;;; for a file opened safely. Org's code blocks are never evaluated, and LaTeX
;;;; may not run programs (no shell escape). The LaTeX program is shut in by
;;;; the sandbox (src/io/sandbox.lisp): it reads the document's directory, the
;;;; trusted ones and TeX's own, writes in its working directory alone, and
;;;; reaches no network. Without a sandbox it runs all the same, and the
;;;; export says so.

(in-package #:tuatara.export)

(define-setting *latex-engines* '("xelatex" "lualatex")
  "The programs that make a PDF of LaTeX, tried in this order: when one fails,
the next is tried. A file that names the program it is meant for, by a first
line such as \"% Intended LaTeX compiler: lualatex\" (which an Org file's
#+latex_compiler gives) or \"%!TEX program = lualatex\", has that one tried
first when it is in the list.
- a list of texts, \"xelatex\" and \"lualatex\" as standard. Each is a
  program's name, looked for on the PATH and then in TeX Live's own directories
  (~/.texlive/2026/bin/x86_64-linux/ and the like, the newest release
  first), or its full path, which may begin with ~ (\"~/texlive/bin/xelatex\"),
  for one installed elsewhere."
  :values (list-of string))

(defparameter *latex-runs* 4
  "The most times a LaTeX program is run on a file for one PDF: again only
while its cross-references, contents and outline are still changing.")

(defparameter *latex-error-lines* 60
  "The most lines of a LaTeX program's errors shown in *LaTeX errors*.")

(defparameter *latex-carried-settings*
  (append tuatara.io:*sandbox-carried-settings*
          '(*latex-engines* *latex-runs* *latex-error-lines* *untrusted-directories*))
  "The settings an export reads as it works, carried to the thread it works on
as they are on the editor's when it starts (TUATARA.RUNTIME:CARRY-SETTINGS):
the sandbox's, and those of the export.")

;;; The programs

(defun setting-program (name)
  "The full path of the program NAME, a name looked for on the PATH or a path
\(a leading ~ the home directory); NIL when there is no such program."
  (and (stringp name) (plusp (length name))
       (tuatara.io:find-program (if (char= #\~ (char name 0))
                                    (tuatara.io:native (tuatara.io:expand-path name))
                                    name))))

(defun latex-engine-names ()
  "The programs *LATEX-ENGINES* names, as a list however it was set."
  (if (listp *latex-engines*) *latex-engines* (list *latex-engines*)))

(defparameter *tex-live-directories* '("~/.texlive/" "~/texlive/" "/usr/local/texlive/" "/opt/texlive/")
  "Where TeX Live is installed, each holding a directory for each year's
release, YEAR/bin/PLATFORM/ holding its programs: looked in, the newest
release first, for a program of *LATEX-ENGINES* the PATH does not have.")

(defun tex-live-program (name)
  "The full path of the program NAME in the newest TeX Live release under
*TEX-LIVE-DIRECTORIES* that has it, or NIL."
  (dolist (root *tex-live-directories*)
    (let ((root (ignoring-errors-reported ("expanding ~a" root) (tuatara.io:native (tuatara.io:expand-path root)))))
      (when root
        (dolist (release (sort (loop for (entry kind) in (tuatara.io:directory-entries root)
                                     when (and (eq kind :directory)
                                               (tuatara.text:whole-number entry :digits-only t :most-digits 9))
                                       collect entry)
                               #'string>))
          (let ((bin (tuatara.io:path-join (tuatara.io:path-join root release) "bin/")))
            (dolist (platform (tuatara.io:directory-entries bin))
              (when (eq (second platform) :directory)
                (let* ((directory (tuatara.io:path-join bin (concatenate 'string (first platform) "/")))
                       (found (tuatara.io:find-program (tuatara.io:path-join directory name))))
                  (when found (return-from tex-live-program found)))))))))))

(defun latex-engines-found ()
  "The programs of *LATEX-ENGINES* found here, each (NAME . PATH), in order: a
name on the PATH, else in TeX Live's own directories (*TEX-LIVE-DIRECTORIES*),
for a desktop whose PATH does not have them; a path as it is."
  (loop for name in (latex-engine-names)
        for path = (or (setting-program name)
                       (and (stringp name) (plusp (length name)) (not (find #\/ name)) (tex-live-program name)))
        when path collect (cons (tuatara.io:native-file-name name) path)))

(defun latex-export-words ()
  "What makes PDFs of Org and LaTeX files here, as M-x self-check says it:
the programs found, and whether they run shut in by the sandbox."
  (let ((engines (latex-engines-found)))
    (if engines
        (multiple-value-bind (status detail) (tuatara.io:sandbox-status)
          (format nil "PDFs of Org and LaTeX by ~{~a~^, then ~}, ~a"
                  (mapcar #'cdr engines)
                  (cond ((eq status :ready) "shut in by the sandbox")
                        ((latex-landlock-p) (format nil "held by Landlock (~a): less than the sandbox" detail))
                        (t (format nil "unconfined (~a): a document could read any of your files" detail)))))
        (format nil "PDFs of Org and LaTeX by none~:[: *latex-engines* names no program~;~:* of ~{~a~^, ~}, on the ~
                     PATH or in TeX Live's directories: ~a, or give their paths in *latex-engines*~]"
                (latex-engine-names) (outside-program-install-words :latex)))))

(defun tex-program-beside (path name)
  "The full path of the program NAME of the TeX the program at PATH belongs to:
the one beside it, else the one on the PATH, else the one in TeX Live's own
directories (TEX-LIVE-PROGRAM); NIL when there is none. PATH may be NIL."
  (or (and path (tuatara.io:find-program (tuatara.io:path-join (tuatara.io:parent-path path) name)))
      (tuatara.io:find-program name)
      (tex-live-program name)))

(defun kpsewhich-for (path)
  "The kpsewhich of the TeX the LaTeX program at PATH (as LATEX-ENGINES-FOUND
gives it) belongs to (TEX-PROGRAM-BESIDE); NIL when there is none."
  (tex-program-beside path "kpsewhich"))

(defun hyphenation-files-found (kpsewhich patterns)
  "The names among PATTERNS, endings of hyphenation files (loadhyph-NAME.tex),
that the TeX KPSEWHICH belongs to has, or :UNKNOWN when it cannot be asked.
KPSEWHICH is asked shut in by the sandbox, as the LaTeX programs are, shown
TeX's own directories (TEX-TREES), for ten seconds at most, and ended at once when
the job asking is stopped; where there is no sandbox it is not asked."
  (multiple-value-bind (output outcome)
      (if kpsewhich
          (tuatara.io:sandbox-run kpsewhich (mapcar (lambda (name) (format nil "loadhyph-~a.tex" name)) patterns)
                                  :seconds 10 :ended-well '(0 1)
                                  :cancel (tuatara.runtime:current-job-cancel)
                                  :directories (tex-trees kpsewhich)
                                  :environment (latex-sandbox-environment kpsewhich))
          (values nil :unavailable))
    (if (eq outcome :done)
        (let ((said (tuatara.text:lenient-string output)))
          (remove-if-not (lambda (name) (search (format nil "/loadhyph-~a.tex" name) said)) patterns))
        :unknown)))

(defun latex-language-patterns-note (engine code)
  "What to say when the hyphenation patterns of the language CODE (a row of
*EXPORT-LANGUAGES*) are not in the TeX Live the LaTeX program ENGINE belongs to,
so that words of the PDF are not broken at the line ends in it; NIL when they
are there or cannot be asked."
  (let* ((row (export-language code))
         (path (cdr (assoc engine (latex-engines-found) :test #'string-equal)))
         (found (and row (hyphenation-files-found (kpsewhich-for path) (list (export-language-fact row :patterns))))))
    (when (and row (listp found) (null found))
      (format nil "TeX Live has no hyphenation patterns for ~a, so its words are not broken at line ends: ~
                   install ~a (tlmgr install ~:*~a, or your system's TeX Live language packages)"
              (export-language-fact row :name) (export-language-fact row :package)))))

(defun latex-language-words ()
  "Which languages' hyphenation patterns are installed for the PDFs of Org and
LaTeX, as M-x self-check says it; NIL when TeX Live cannot be asked."
  (let* ((engine (first (latex-engines-found)))
         (patterns (remove-duplicates (mapcar (lambda (row) (export-language-fact row :patterns)) *export-languages*)
                                      :test #'string= :from-end t))
         (found (and engine (hyphenation-files-found (kpsewhich-for (cdr engine)) patterns))))
    (when (listp found)
      (flet ((names (present)
               (format nil "~{~a~^, ~}"
                       (loop for row in *export-languages*
                             when (eq present
                                      (and (member (export-language-fact row :patterns) found :test #'string=) t))
                             collect (export-language-fact row :code)))))
        (format nil "Hyphenation in PDFs by #+language: ~a~@[; patterns missing for ~a~]"
                (names t) (let ((missing (names nil))) (and (plusp (length missing)) missing)))))))

(defun intended-engine (tex)
  "The LaTeX program the file TEX says it is meant for, by its first lines, as
a name in lower case; NIL when it says none."
  (let ((head (tuatara.io:file-head tex 4096)))
    (when head
      (let ((text (tuatara.text:lenient-string head)))
        (dolist (mark '("% Intended LaTeX compiler: " "%!TEX TS-program = " "%!TEX program = "))
          (let ((at (search mark text :test #'char-equal)))
            (when at
              (let* ((start (+ at (length mark)))
                     (end (or (position-if (lambda (c) (member c '(#\Newline #\Return #\Space #\Tab))) text
                                           :start start)
                              (length text))))
                (return (string-downcase (subseq text start end)))))))))))

(defun engines-for (tex engines)
  "Those of ENGINES, the programs found here (LATEX-ENGINES-FOUND), to make a
PDF of the file TEX with, each (NAME . PATH), the one TEX says it is meant for
first."
  (let* ((intended (intended-engine tex))
         (first (and intended (find intended engines :key #'car :test #'string-equal))))
    (if first (cons first (remove first engines)) engines)))

;;; The job

(define-record (export-job (:include tuatara.runtime:job) (:constructor nil) (:copier nil))
  "An export of an Org note or a LaTeX file, a job (TUATARA.RUNTIME:JOB),
which looks through the text it was asked for, LOOKED, in its own thread
before it makes anything: for the macros only the enhanced export knows, and,
when AGAIN is set, for a text the file hides that you wrote openly elsewhere in it;
and of an Org note through the document made too, for that and for marked texts
printed, before it is written. What is found, FOUND or SHOWN, is asked about once
the job is taken in (EXPORT-ASKED-AGAIN).
For a file on another machine, what it makes goes to DELIVERY once made, and
DELIVERED is where it went (DELIVER-EXPORT)."
  (looked nil
          :documentation "The text of the buffer an EXPORT-JOB was asked for, a rope or a string, looked through in
its own thread before anything is made; NIL when nothing is looked for.")
  (directory nil :documentation "The directory of the file an EXPORT-JOB exports, where its setup files are read.")
  (delivery nil
            :documentation "Where what an EXPORT-JOB of a file on another machine makes goes once made: a directory
here, or one there as /ssh:HOST:/path/; NIL for a file here, whose export stays beside it.")
  (delivered '() :documentation "The places what an EXPORT-JOB made went to (DELIVERY), as it made them.")
  (of nil
      :documentation "The name of the file an EXPORT-JOB exports as you know it (EXPORT-NOTE-NAME), which the
files it makes are marked as made of (MARK-EXPORT-OF).")
  (again nil
         :documentation "NIL, or a function starting the same export again with what you said yes to, its AGREED:
while it is set, an EXPORT-JOB looks for a hidden text shown elsewhere first.")
  (agreed :unasked
          :documentation "The places an EXPORT-JOB may show a hidden text at, since you said yes to them
\(WRITTEN-OPENLY); :UNASKED until you were asked.")
  (shown '()
         :documentation "Where the document an EXPORT-JOB made shows a hidden text openly (WRITTEN-OPENLY),
what looks like a mark and hides nothing (ORG-EXPORT-TWIN-UNHIDDEN), or how many marked texts it prints
\(MARKED-TEXTS-PRINTED), and you have not said yes to it.")
  (spans '() :documentation "What the whole file of an EXPORT-JOB hides (HIDDEN-SPANS), once looked through.")
  (found nil
         :documentation "What an EXPORT-JOB found before making anything, a list of the text looked through, its
REDACTION-FINDINGS, the text as a rope and those in its setup files (LOOK-FOR-REDACTIONS); NIL when it found
nothing."))

(define-record (pdf-request (:include export-job) (:constructor nil) (:copier nil) (:predicate nil)
                            (:conc-name pdf-export-))
  "What a PDF of an Org note or a LaTeX file was asked for with, the part of a PDF-EXPORT that is
settled before the job begins."
  (source nil :documentation "The file of the buffer PDF-EXPORT makes a PDF of.")
  (kind nil :documentation "The kind of the source, :ORG or :LATEX.")
  (then nil
        :documentation "What is done with the PDF: :FILE (nothing), :VIEW (shown beside), :OUTSIDE (opened in the
desktop's program) or :LATEX-ONLY.")
  (save nil :documentation "The save of the buffer PDF-EXPORT waits for first, or NIL.")
  (copy nil
        :documentation "For a file on another machine, the copy here read from there, which its buffer visits; a
LaTeX file's is copied to the source once the save is done (EXPORT-PLACE). NIL otherwise.")
  (rope nil :documentation "The text of an Org buffer as it was when the export was asked for.")
  (enhanced nil :documentation "True for Tuatara's own improvements on Org's LaTeX.")
  (part nil :documentation "The words for a part exported alone, as the subtree \"Findings\", or NIL.")
  (origins nil :documentation "The line of the file each line of the text of a part comes from, a vector.")
  (lines nil :documentation "The lines of the file, a vector, for what is said of them.")
  (after nil :documentation "A function of the job called once the PDF is made and THEN done, or NIL.")
  (engines '()
           :documentation "The LaTeX programs found when PDF-EXPORT was asked for, as LATEX-ENGINES-FOUND gives
them.")
  (unconfined nil :documentation "True when you said the LaTeX programs of PDF-EXPORT may run without the sandbox."))

(define-record (pdf-export (:include pdf-request)
                          (:constructor make-pdf-export (buffer source kind then save rope enhanced))
                          (:copier nil))
  "A PDF being made of an Org note or a LaTeX file, a job
(TUATARA.RUNTIME:JOB): what it was asked for (PDF-REQUEST), and here what it is doing, the LaTeX
written, the programs run and what they said. Each slot says what it holds."
  (step "starting" :documentation "What PDF-EXPORT does now, in words.")
  (tex nil :documentation "The LaTeX file PDF-EXPORT writes.")
  (text nil :documentation "The Org text written as LaTeX.")
  (map nil :documentation "Which place in the text of PDF-EXPORT each of its lines comes from (ORG-LATEX-PARTS).")
  (pdf nil :documentation "The PDF made by PDF-EXPORT.")
  (engine nil :documentation "The program that made the PDF.")
  (failed '() :documentation "The programs that failed before.")
  (errors nil :documentation "What each failed program said, (PROGRAM . ERRORS) (LATEX-ERRORS), for *LaTeX errors*.")
  (missing '()
           :documentation "The characters no font here has, each (CHARACTER . LINE) by the LaTeX line it is first on.")
  (notes '() :documentation "What else to say of PDF-EXPORT.")
  (trusted '() :documentation "The texts of the template and setup files that are your own.")
  (pictures '() :documentation "The files the pictures of PDF-EXPORT are drawn from (ORG-LATEX-PARTS).")
  (bibliographies '() :documentation "The bibliography files the note of PDF-EXPORT names (ORG-LATEX-PARTS).")
  (untrusted :unknown
             :documentation "Whether the file PDF-EXPORT makes a PDF of is untrusted (EXPORT-JOB-UNTRUSTED-P),
:UNKNOWN until asked.")
  (line-starts nil :documentation "Where each line of the text of PDF-EXPORT begins (TEXT-LINE-STARTS), once asked.")
  (untrusted-files '()
                   :documentation "The setup files and template the note of PDF-EXPORT took in from directories not
trusted (ORG-LATEX-PARTS), by path."))

(defun export-name (job)
  "The name of the file JOB makes a PDF of."
  (tuatara.io:native-file-name (pdf-export-source job)))

(defun export-doing (kind)
  "What making a PDF of a file of KIND is called: an Org file is exported, a LaTeX file compiled."
  (if (eq kind :latex) "Compiling" "Exporting"))

(tuatara.runtime:define-job-words pdf-export
    :doing (export-doing (pdf-export-kind job))
    :description (format nil "~a ~@[~a of ~]~a to ~a" (export-doing (pdf-export-kind job)) (pdf-export-part job)
                         (export-name job) (export-target-words job))
    :verb (format nil "~(~a~) ~a to ~a" (if (eq (pdf-export-kind job) :latex) "compile" "export") (export-name job)
                  (export-target-words job))
    :left-words "the PDF is as it was")

(defmethod tuatara.runtime:job-state-words ((job pdf-export))
  "What an export is doing now, and at which step, in words."
  (format nil "~a: ~a" (export-doing (pdf-export-kind job)) (pdf-export-step job)))

(defun export-target-words (job)
  "What JOB makes, in a word: LaTeX for an export that stops at the LaTeX file, else PDF."
  (if (eq (pdf-export-then job) :latex-only) "LaTeX" "PDF"))

(defmethod tuatara.runtime:job-holds-queue-p ((job pdf-export))
  "An export holds back no other work on its buffer: it only reads the note."
  nil)

(defun run-for-export (job program arguments &key directory environment)
  "Run PROGRAM with ARGUMENTS for JOB, in DIRECTORY, with ENVIRONMENT when
given, its input empty and what it prints dropped, and wait for it; never
through a shell. Returns its exit code. JOB stopping ends it."
  (tuatara.runtime:job-check-stop)
  (unwind-protect
       (apply #'tuatara.io:call-with-program (cons program arguments)
              (lambda (process)
                (tuatara.io:wait-for-program process)
                (tuatara.runtime:job-check-stop)
                (sb-ext:process-exit-code process))
              :job job :directory directory
              (and environment (list :environment environment)))
    (setf (pdf-export-process job) nil)))

;;; LaTeX shut in

(defparameter *latex-sandbox-seconds* 600
  "The seconds one run of a LaTeX program may take, shut in, before it is
ended, and the processor time it may take: ten minutes, for a long document
with many pictures, or the first run after TeX was installed, when LuaLaTeX
makes its list of the fonts there are.")

(defparameter *latex-sandbox-memory* (* 2 1024 1024 1024)
  "The octets of memory a LaTeX program may take, shut in (2 GB).")

(defparameter *latex-sandbox-file-limit* (* 4 1024 1024 1024)
  "The octets a LaTeX program, shut in, may write to one file (4 GB): its PDF
and working files.")

(defparameter *latex-passed-environment* '("TEXMF" "OSFONTDIR" "SOURCE_DATE_EPOCH" "FORCE_SOURCE_DATE"
                                           "XDG_CONFIG_HOME" "XDG_DATA_HOME" "XDG_CACHE_HOME")
  "The names, or beginnings of names (TEXMF for TEXMFHOME and the rest), of
what in the editor's environment a LaTeX program shut in is given as it is:
where TeX and the fonts are, and the date a PDF is said to be made.")

(defparameter *tex-tree-variables* '("TEXMFCNF" "TEXMFROOT" "TEXMFDIST" "TEXMFLOCAL" "TEXMFSYSVAR" "TEXMFSYSCONFIG"
                                     "TEXMFHOME" "TEXMFCONFIG" "TEXMFAUXTREES" "TEXMFVAR")
  "TeX's own names of the directories it reads its settings (texmf.cnf), packages
and fonts from, as kpsewhich tells them; the last, TEXMFVAR, is where it keeps
what it makes for itself.")

(defparameter *tex-system-places*
  '("/etc/texlive" "/etc/texmf" "/var/lib/texmf" "/etc/paperspecs" "/etc/papersize")
  "What the TeX of a Linux distribution's own packages reads outside /usr: the
directories of its settings (texmf.cnf, the maps of its fonts) and of the formats
made as it is installed, without which none of its programs starts; and the sizes
of paper by name, without which the PDF is not written (xdvipdfmx).")

(defun tex-system-places ()
  "Those of *TEX-SYSTEM-PLACES* that are here, shown read only to a TeX program shut in."
  (remove-if-not #'tuatara.io:path-kind *tex-system-places*))

(defvar *tex-trees* (make-hash-table :test 'equal :synchronized t)
  "The directories of TeX found for each LaTeX program (TEX-TREES), by its path and the home directory.")

(defun tex-tree-paths (value)
  "The directories VALUE, one of TeX's own settings as kpsewhich expands it,
names: each beginning with /, the {a,b} lists, : and ; between, and !! before
them taken apart."
  (loop for part in (uiop:split-string value :separator '(#\: #\; #\, #\{ #\}))
        for path = (string-right-trim "/" (string-left-trim "!" (string-trim " " part)))
        when (and (plusp (length path)) (char= #\/ (char path 0)))
        collect path))

(defun tex-settings-said (path)
  "What the kpsewhich beside the LaTeX program at PATH says TeX's directories
\(*TEX-TREE-VARIABLES*) are, one to a line, asked shut in by the sandbox, shown
the program's own directory and the one two above it, where TeX Live keeps its
settings, and those of the system's own TeX (TEX-SYSTEM-PLACES), for ten
seconds at most, and ended at once when the job asking is stopped. NIL when
there is no kpsewhich there, no sandbox, or it failed. True as a second value
when the answer is to be kept: not when the asking was stopped or ran out of
time."
  (let ((kpsewhich (tuatara.io:find-program (tuatara.io:path-join (tuatara.io:parent-path path) "kpsewhich"))))
    (if (null kpsewhich)
        (values nil t)
        (let* ((own (string-right-trim "/" (tuatara.io:parent-path kpsewhich)))
               (root (string-right-trim "/" (tuatara.io:parent-path (tuatara.io:parent-path own)))))
          (multiple-value-bind (output outcome)
              (tuatara.io:sandbox-run kpsewhich (list (format nil "-expand-var=~{$~a~^~%~}" *tex-tree-variables*))
                                      :seconds 10
                                      :cancel (tuatara.runtime:current-job-cancel)
                                      :directories (append (remove-if-not #'tuatara.io:shown-place-p
                                                                          (remove "" (list own root) :test #'string=))
                                                           (tex-system-places))
                                      :environment (latex-sandbox-environment kpsewhich))
            (values (and (eq outcome :done) (tuatara.text:lenient-string output))
                    (member outcome '(:done :failed :unavailable))))))))

(defun tex-trees (path)
  "The directories of TeX that the LaTeX program at PATH reads, as two values: a
list of them, its own directory first, then those of the system's own TeX
\(TEX-SYSTEM-PLACES, among which are files); and the directory it keeps what it
makes for itself in (TEXMFVAR), or NIL. The others are as kpsewhich beside it
tells them, asked once (TEX-SETTINGS-SAID) and kept; none of them when there is no
kpsewhich there, or no sandbox to ask it in. Directories under /usr, which a
program shut in sees already, are left out, and so are those not to be shown
whole (TUATARA.IO:SHOWN-PLACE-P), which a setting may name."
  (let* ((own (string-right-trim "/" (tuatara.io:parent-path path)))
         (key (list path (tuatara.runtime:own-variable "HOME")))
         (found (or (gethash key *tex-trees*)
                    (multiple-value-bind (said kept) (tex-settings-said path)
                      (let* ((lines (and said (text-lines said)))
                             (found (if (= (length lines) (length *tex-tree-variables*))
                                        (list (loop for line in (butlast lines) append (tex-tree-paths line))
                                              (first (tex-tree-paths (car (last lines)))))
                                        (list '() nil))))
                        (if kept (setf (gethash key *tex-trees*) found) found))))))
    (flet ((system-p (directory) (or (string= directory "/usr") (uiop:string-prefix-p "/usr/" directory)
                                     (not (tuatara.io:shown-place-p directory)))))
      (values (remove-duplicates (cons own (append (tex-system-places) (remove-if #'system-p (first found))))
                                 :test #'string= :from-end t)
              (let ((var (second found))) (and var (not (system-p var)) var))))))

(defun tex-cache-overlay (var)
  "How TeX's directory VAR, where it keeps what it makes for itself (its fonts'
list, its formats), is shown to a LaTeX program shut in. What is there is read
as it is, what it writes kept in a directory of the editor's own in the cache,
latex-texmf-var/, never in VAR, so that a document cannot leave there what a
LaTeX program run outside the sandbox would then read. As two values, the
entries for SANDBOX-RUN's OVERLAYS and WRITABLE (VAR made in the editor's
directory where VAR is not there yet)."
  (let* ((mine (private-cache-directory (format nil "latex-texmf-var/~a-~a/" (tuatara.io:native-file-name var)
                                                (text-digest-name (tuatara.io:native var)))))
         (upper (string-right-trim "/" (tuatara.io:ensure-private-directory (tuatara.io:path-join mine "upper"))))
         (work (string-right-trim "/" (tuatara.io:ensure-private-directory (tuatara.io:path-join mine "work")))))
    (if (eq :directory (tuatara.io:path-kind var))
        (values (list (list var upper work)) '())
        (values '() (list (cons upper var))))))

(defun latex-home ()
  "Your home directory as a LaTeX program is told it, shut in: as the editor has
it in its environment, so that TeX and the fonts find your own where they
always do."
  (string-right-trim "/" (or (tuatara.runtime:own-variable "HOME") (tuatara.io:home-directory))))

(defparameter *latex-picture-file-kinds* '(:png :jpeg :pdf :postscript)
  "The kinds of file, by their contents, a LaTeX program shut in is shown when
the document includes them as pictures from outside the directories it sees.")

(defun build-file-p (path)
  "True when PATH, among the working files a LaTeX program wrote
\(LATEX-BUILD-DIRECTORY), is a regular file of its own, not a symbolic link:
a program shut in there could make a link lead to any file of yours, which
the export, reading with your rights, never reads for it."
  (eq :regular (tuatara.io:path-kind path :follow nil)))

(defun export-file-text (path &key build)
  "The text of the file at PATH an export reads (a LaTeX file, or with BUILD a
working file of its program's, never read through a symbolic link,
TUATARA.IO:FILE-OCTETS), up to 64 MB of it; NIL when it is not there or cannot be
read."
  (if build
      (and (build-file-p path)
           (ignoring-errors-reported ("reading ~a" path)
             (tuatara.text:lenient-string (tuatara.io:file-octets path :limit (* 64 1024 1024) :follow nil))))
      (and (eq :regular (tuatara.io:path-kind path))
           (ignoring-errors-reported ("reading ~a" path)
             (tuatara.io:file-text path :limit (* 64 1024 1024))))))

(defun command-arguments (text command)
  "What TEXT, LaTeX, gives COMMAND (\\includegraphics, \\include), in order: what
is in the braces after it, on one line, a star and its options in brackets
before them passed over, and the text read on after its closing brace. Read in
time that grows with TEXT alone, however many of COMMAND are left open, and
the arguments together are never longer than TEXT."
  (let ((names '()) (n (length text)))
    (flet ((finder (test)
             ;; the first place at or after AT whose character passes TEST, else N; the last answer is reused for
             ;; a place between where it was looked for from and it, so that no stretch is looked through twice
             (let ((from n) (end n))
               (lambda (at)
                 (if (<= from at end)
                     end
                     (setf from at end (or (position-if test text :start at) n)))))))
      (let ((word (finder (lambda (c) (not (tuatara.text:blank-char-p c)))))
            (bracket (finder (lambda (c) (char= c #\]))))
            (brace (finder (lambda (c) (or (char= c #\}) (char= c #\Newline))))))
        (loop with next = 0
              for start = (search command text :start2 next)
              while start
              do (setf next (+ start (length command)))
                 (let ((at (funcall word next)))
                   (when (and (< at n) (char= (char text at) #\*))
                     (setf at (funcall word (1+ at))))
                   (when (and (< at n) (char= (char text at) #\[))
                     (let ((close (funcall bracket (1+ at))))
                       (setf at (if (< close n) (funcall word (1+ close)) n))))
                   (when (and (< at n) (char= (char text at) #\{))
                     (let ((close (funcall brace (1+ at))))
                       (when (and (< close n) (char= (char text close) #\}) (< (1+ at) close))
                         (setf next (1+ close))
                         (push (subseq text (1+ at) close) names))))))))
    (nreverse names)))

(defun included-picture-names (text)
  "The names TEXT, LaTeX, includes pictures by (\\includegraphics), in order (COMMAND-ARGUMENTS)."
  (command-arguments text "\\includegraphics"))

(defun latex-picture-files (tex trusted)
  "The files the LaTeX document TEX includes as pictures (\\includegraphics) by
a full name or one from your home directory (~/), which one of TRUSTED, the
texts of its template and setup files that are your own, includes as a
picture by a name for the same file, and which are pictures or PDFs by their
contents (*LATEX-PICTURE-FILE-KINDS*). Those are the files a LaTeX program
shut in is shown, each alone and read only, wherever they are. A note's own
text, or a file that came with it, cannot have a file of yours from elsewhere
shown, however it writes its name."
  (flet ((native (name)
           (and (or (uiop:string-prefix-p "/" name) (uiop:string-prefix-p "~/" name))
                (ignoring-errors-reported ("expanding ~a" name)
                  (tuatara.io:native (tuatara.io:expand-path name))))))
    (let ((text (export-file-text tex))
          (own (remove nil (mapcar #'native (mapcan #'included-picture-names trusted))))
          (files '()))
      (when text
        (dolist (name (included-picture-names text))
          (let ((native (native name)))
            (when (and native (member native own :test #'string=)
                       (member (nth-value 1 (ignoring-errors-reported ("reading ~a" native) (file-kind native)))
                               *latex-picture-file-kinds*))
              (pushnew native files :test #'string=)))))
      (nreverse files))))

(defun tex-program-places (path directory)
  "What the TeX program at PATH, working in DIRECTORY, is shown, shut in,
whatever it makes, as a plist of SANDBOX-RUN's :DIRECTORIES, :WRITABLE and
:OVERLAYS: TeX's own directories (TEX-TREES) and your fonts and their
settings, read only; to write in, DIRECTORY alone, and TeX's own cache
\(TEX-CACHE-OVERLAY)."
  (multiple-value-bind (trees var) (tex-trees path)
    (multiple-value-bind (overlays var-writable) (if var (tex-cache-overlay var) (values '() '()))
      (let* ((home (latex-home))
             (config (string-right-trim "/" (tuatara.io:native (tuatara.io:config-home home))))
             (cache (string-right-trim "/" (tuatara.io:native (tuatara.io:cache-home home)))))
        (list :directories (append trees
                                   (list (format nil "~a/fontconfig" config) (format nil "~a/fontconfig" cache))
                                   (tuatara.io:user-font-directories home))
              :writable (cons directory var-writable)
              :overlays overlays)))))

(defun latex-places-unshown (job tex)
  "Words saying which of the directories of TEX and of the file JOB exports no
LaTeX program shut in is shown, and why (TUATARA.IO:PLACE-UNSHOWN-WORDS), a
string each; NIL when both are shown."
  (loop for dir in (remove-duplicates (list (tuatara.io:parent-path tex)
                                            (tuatara.io:parent-path (pdf-export-source job)))
                                      :test #'string=)
        for words = (tuatara.io:place-unshown-words dir "TeX")
        when words collect words))

(defun latex-sandbox-places (job tex path directory)
  "What the LaTeX program at PATH, making a PDF of TEX for JOB in DIRECTORY,
is shown, shut in, as a plist of SANDBOX-RUN's :DIRECTORIES, :WRITABLE and
:OVERLAYS: what any TeX program is shown (TEX-PROGRAM-PLACES), and read only
the directory of TEX and that of the file exported, each when it may be shown
whole (TUATARA.IO:SHOWN-PLACE-P); else TEX alone, and JOB's notes say why
\(LATEX-PLACES-UNSHOWN). The files the note's pictures are drawn from (those an
export draws in latex/pictures/ among them), the pictures your own template and
setup files have TEX include from elsewhere
\(LATEX-PICTURE-FILES), or a LaTeX file exported as it is when it stands in
a trusted directory (EXPORT-TRUSTED-PATH-P), are shown too, each file
alone, read only."
  (let ((places (tex-program-places path directory)))
    (list :directories (append (let ((unshown (latex-places-unshown job tex)))
                                 (dolist (words unshown) (pushnew words (pdf-export-notes job) :test #'string=))
                                 (if unshown
                                     (list tex)
                                     (list (tuatara.io:parent-path tex)
                                           (tuatara.io:parent-path (pdf-export-source job)))))
                               (pdf-export-pictures job)
                               (pdf-export-bibliographies job)
                               (latex-picture-files tex (if (eq (pdf-export-kind job) :latex)
                                                            ;; a LaTeX file of your own, in your own directories
                                                            (let ((text (and (export-trusted-path-p tex)
                                                                             (export-file-text tex))))
                                                              (and text (list text)))
                                                            (pdf-export-trusted job)))
                               (getf places :directories))
          :writable (getf places :writable)
          :overlays (getf places :overlays))))

(defun tex-search-environment (tex)
  "What a TeX program making a PDF of TEX has in its environment, each (NAME
VALUE), however it runs: TEX's directory searched first for the files the
document names (TEXINPUTS), its bibliographies and their styles (BIBINPUTS, BSTINPUTS)
and the styles of its index (INDEXSTYLE), when TEX is given; what it writes
kept to where it runs, never a parent directory or a full name elsewhere
\(openout_any); and lines of its log never broken, so that an error's file,
line and message are read whole however long the file's name (max_print_line)."
  (append (and tex (let ((directory (format nil "~a:" (tuatara.io:parent-path tex))))
                     (mapcar (lambda (name) (list name directory))
                             '("TEXINPUTS" "BIBINPUTS" "BSTINPUTS" "INDEXSTYLE"))))
          (list (list "openout_any" "p") (list "max_print_line" "10000"))))

(defun latex-sandbox-environment (path &optional tex)
  "What the TeX program at PATH, making a PDF of TEX, has in its environment,
shut in, each (NAME VALUE): its own directory first on the PATH, for the programs
it runs in turn (xdvipdfmx). Your home directory, where TeX and the fonts find your
own; TEX-SEARCH-ENVIRONMENT. And *LATEX-PASSED-ENVIRONMENT* as the editor has it."
  (let ((searched (tex-search-environment tex)))
    (append (list (list "PATH" (format nil "~a:~a" (string-right-trim "/" (tuatara.io:parent-path path))
                                       tuatara.io:*sandbox-path*))
                  (list "HOME" (latex-home)))
            searched
            (loop for setting in (tuatara.io:program-environment)
                  for at = (position #\= setting)
                  for name = (and at (subseq setting 0 at))
                  when (and name (not (assoc name searched :test #'string=))
                            (some (lambda (passed) (uiop:string-prefix-p passed name)) *latex-passed-environment*))
                  collect (list name (subseq setting (1+ at)))))))

(defun run-shut-in (job tex path arguments directory &key (ended-well '(0)) scratch places landlock)
  "Run the TeX program at PATH (a LaTeX program, or one making its bibliography
or index) with ARGUMENTS for JOB, making a PDF of TEX in DIRECTORY, shut in
\(TUATARA.IO:SANDBOX-RUN): it sees what PLACES shows it (a plist as
LATEX-SANDBOX-PLACES gives, which it is unless given), read only but for
DIRECTORY and TeX's own cache, has no network, and is held to
*LATEX-SANDBOX-SECONDS*, *LATEX-SANDBOX-MEMORY* and *LATEX-SANDBOX-FILE-LIMIT*;
what it prints is let go. Returns three values: true when it ended well, with
an exit code among ENDED-WELL, else how it ended, as a sentence naming it
\(SANDBOX-OUTCOME-WORDS), and how it ended as TUATARA.IO:SANDBOX-RUN gives it
\(:DONE, :TIMEOUT, :CANCELLED and the rest). JOB stopping ends it. SCRATCH, a directory of the
editor's own, it may write in too and finds again on its next run, its
temporary directory (SCRATCH-ENVIRONMENT). With LANDLOCK, it is held by
Landlock to those places in place of bwrap (TUATARA.IO:SANDBOX-RUN-STATUS),
which is less than the sandbox."
  (tuatara.runtime:job-check-stop)
  (multiple-value-bind (output outcome said)
      (let* ((places (or places (latex-sandbox-places job tex path directory)))
             (overlays (getf places :overlays))
             (writable (append (and scratch (list (string-right-trim "/" scratch))) (getf places :writable))))
        ;; where it writes, TeX's own cache among them, not cleared from the cache meanwhile
        (call-with-work-held
         (append (mapcar (lambda (place) (if (consp place) (car place) place)) writable) (mapcar #'second overlays))
         (lambda ()
           (tuatara.io:sandbox-run path arguments
                                   :seconds *latex-sandbox-seconds* :memory *latex-sandbox-memory*
                                   :file-limit *latex-sandbox-file-limit* :output-limit nil
                                   :cancel (tuatara.runtime:job-cancel job) :directory directory
                                   :ended-well ended-well :landlock landlock
                                   :environment (append (scratch-environment scratch)
                                                        (latex-sandbox-environment path tex))
                                   :directories (getf places :directories) :overlays overlays :writable writable))
         :cancel (tuatara.runtime:job-cancel job)))
    (declare (ignore output))
    (tuatara.runtime:job-check-stop)
    (values (eq outcome :done)
            (sandbox-outcome-words outcome said :label (tuatara.io:native-file-name path)
                                   :seconds-setting '*latex-sandbox-seconds*)
            outcome)))

(defun run-unconfined (job path arguments directory environment &key (ended-well '(0)))
  "Run the TeX program at PATH with ARGUMENTS for JOB in DIRECTORY, with
ENVIRONMENT (each NAME=VALUE) in place of the editor's own of those names,
not shut in (RUN-FOR-EXPORT). Returns two values: true when it ended well,
with an exit code among ENDED-WELL, and else how it ended, as a sentence
naming it (NIL when it ended well)."
  (let* ((names (mapcar (lambda (setting) (subseq setting 0 (1+ (position #\= setting)))) environment))
         (code (run-for-export job path arguments
                               :directory directory
                               :environment (append environment
                                                    (remove-if (lambda (v)
                                                                 (some (lambda (name) (uiop:string-prefix-p name v))
                                                                       names))
                                                               (tuatara.io:program-environment))))))
    (if (member code ended-well)
        (values t nil)
        (values nil (format nil "~a ended with exit code ~a" (tuatara.io:native-file-name path) code)))))

(defun scratch-environment (scratch)
  "What a TeX program given the directory SCRATCH to keep its own files in between
runs has in its environment for it, each (NAME VALUE): SCRATCH as its temporary
directory (TMPDIR, and PAR_GLOBAL_TMPDIR, where biber, a program packed with what
it needs, unpacks itself once rather than on every run). NIL without SCRATCH."
  (and scratch (let ((directory (string-right-trim "/" scratch)))
                 (list (list "TMPDIR" directory) (list "PAR_GLOBAL_TMPDIR" directory)))))

(defun run-tex-program (job tex path arguments directory shut-in &key (ended-well '(0)) scratch)
  "Run the TeX program at PATH with ARGUMENTS for JOB, making a PDF of TEX in
DIRECTORY: with SHUT-IN shut in by the sandbox (RUN-SHUT-IN), held by
Landlock when SHUT-IN is :LANDLOCK, else with your rights (RUN-UNCONFINED),
its own directory first on the PATH, for the programs it runs in turn
\(xdvipdfmx), and TEX-SEARCH-ENVIRONMENT. Returns three values: true
when it ended well, with an exit code among ENDED-WELL, else how it ended, as
a sentence naming it, and with SHUT-IN how it ended as RUN-SHUT-IN gives it
\(:TIMEOUT when it ran out of time). JOB stopping ends it. SCRATCH, a directory of the
editor's own, it may also write in and find again on its next run
\(SCRATCH-ENVIRONMENT)."
  (if shut-in
      (run-shut-in job tex path arguments directory :ended-well ended-well :scratch scratch
                                                   :landlock (eq shut-in :landlock))
      (run-unconfined job path arguments directory
                      (cons (format nil "PATH=~a:~a" (string-right-trim "/" (tuatara.io:parent-path path))
                                    (tuatara.io:program-search-path))
                            (loop for (name value) in (append (scratch-environment scratch)
                                                              (tex-search-environment tex))
                                  collect (format nil "~a=~a" name value)))
                      :ended-well ended-well)))

(defun latex-landlock-p (&key now)
  "True when a TeX program can be held by Landlock here, where the sandbox
cannot shut it in (TUATARA.IO:SANDBOX-RUN-STATUS); with NOW, without waiting,
for the editor's own thread, :UNKNOWN while that is not tried yet."
  (if now
      (tuatara.io:landlock-status-now)
      (eq (tuatara.io:sandbox-run-status t) :ready)))

(defun latex-unconfined-allowed-p (&optional source)
  "Whether a LaTeX program, and the programs making the document's
bibliography and index, may run for an export of the file SOURCE now, as far
as the editor knows without waiting (TUATARA.IO:SANDBOX-STATUS-NOW): :SHUT-IN
when they run shut in by the sandbox, or held by Landlock where there is none
\(LATEX-LANDLOCK-P), or either is not tried yet (the export's thread then
refuses to run them unconfined); where neither can hold them (bwrap missing,
or turned off by *sandbox*, and no Landlock), :UNCONFINED when you say yes to
running them with your rights, as what the document says could then read any
of your files; else NIL, and a second value saying why. A SOURCE
from outside or evidence (UNTRUSTED-PATH-P) is refused without asking."
  (case (tuatara.io:sandbox-status-now)
    ((:ready :unknown) :shut-in)
    (t (let ((words (and (not (latex-landlock-p :now t))
                         (latex-unconfined-words (nth-value 1 (tuatara.io:sandbox-status)) :would t))))
         (cond ((null words) :shut-in)
               ((and source (untrusted-path-p source))
                (values nil (latex-untrusted-refusal words source)))
               ((yes-or-no-p* "Run LaTeX without the sandbox?"
                              :details (list (format nil "~a." words)
                                             '(:answer "y" "it runs with your rights, and the export says so when done")
                                             '(:answer "n" "nothing is exported")))
                :unconfined)
               (t (values nil "LaTeX runs only shut in the sandbox unless you say yes")))))))

(defun latex-untrusted-refusal (words path)
  "Why LaTeX is not run without the sandbox for the file at PATH, which came
from outside, WORDS saying it would run so."
  (format nil "~a, and ~a came from outside: it is exported only shut in the sandbox"
          words (tuatara.io:native-file-name path)))

(defun latex-landlock-words (detail)
  "What an export says when its LaTeX program was held by Landlock where the
sandbox could not shut it in, DETAIL saying why."
  (format nil "LaTeX was held by Landlock, not shut in by the sandbox (~a): it read only the directories it was ~
               shown and wrote only in its working directory, with no network"
          detail))

(defun latex-unconfined-words (detail &key would)
  "What an export says when its LaTeX program ran without the sandbox, DETAIL
saying why; with WOULD, what it asks before it runs so."
  (format nil "LaTeX ~:[ran~;would run~] without the sandbox (~a), so what the document says could read any of ~
               your files (it writes only in its working directory)"
          would detail))

(defun check-export-directory (path)
  "Signal an error saying so when the directory an export is to write PATH in
does not exist: an export never makes directories, wherever #+EXPORT_FILE_NAME
points."
  (unless (tuatara.io:path-stamp (tuatara.io:parent-path path))
    (if *secret-at-hand*
        (refuse "The directory #+export_file_name names does not exist")
        (refuse "~a does not exist (#+export_file_name)" (tuatara.io:parent-path path)))))

(defun org-to-latex (job engine)
  "Write the Org text of JOB as LaTeX for the program ENGINE (ORG-LATEX-PARTS),
beside its file or where its #+export_file_name says; returns the LaTeX
file's full name, or NIL when it is to be asked about first
\(EXPORT-OPENLY-AGREED-P). Refused when a text the note hides would be in it
\(MADE-WITHOUT-HIDDEN-TEXT)."
  (setf (pdf-export-step job) "writing LaTeX")
  (let ((source (pdf-export-source job))
        (text (let ((rope (pdf-export-rope job))) (if (stringp rope) rope (tuatara.text:rope-string rope)))))
    (let* ((parts (or (made-without-hidden-text
                       (lambda (text)
                         (org-latex-parts text :file source :engine engine :enhanced (pdf-export-enhanced job)
                                               :lines (pdf-export-origins job)))
                       text "tex" :written (lambda (parts) (getf parts :latex))
                                  :hidden (mapcar #'third (export-job-spans job))
                                  :openly (lambda (&rest shown) (apply #'export-openly-agreed-p job shown)))
                      (return-from org-to-latex nil)))
           (language (getf parts :language))
           (note (and language (latex-language-patterns-note engine language)))
           (tex (or (getf parts :output) (replaced-type source "tex"))))
      (setf (pdf-export-text job) text
            (pdf-export-map job) (getf parts :map)
            (pdf-export-missing job) (getf parts :missing)
            (pdf-export-notes job) (append (getf parts :notes) (and note (list note)))
            (pdf-export-trusted job) (getf parts :trusted)
            (pdf-export-untrusted-files job) (getf parts :untrusted-files)
            (pdf-export-pictures job) (getf parts :pictures)
            (pdf-export-bibliographies job) (getf parts :bibliographies))
      (check-export-directory tex)
      (tuatara.runtime:job-check-stop)
      (tuatara.io:replace-file tex (getf parts :latex))
      tex)))

(defun latex-build-place (tex)
  "The directory under latex/ in the cache directory that holds the working
files of the LaTeX file TEX, a directory in it for each program: the same
for every name leading to the file, links followed."
  (let ((real (tuatara.io:real-path-or-parent tex)))
    (tuatara.io:path-join (private-cache-directory "latex/")
                          (format nil "~a-~a/" (tuatara.io:native-file-name real)
                                  (text-digest-name (tuatara.io:native real))))))

(defun latex-build-directory (tex engine)
  "Where the working files of the last export of the LaTeX file TEX that ENGINE
ended well are kept for the next (CALL-WITH-LATEX-WORK): latex/ in the cache
directory, a directory for each file and program, for you alone. Those not used
for a day are deleted."
  (forget-old-copies (private-cache-directory "latex/"))
  (tuatara.io:ensure-private-directory (tuatara.io:path-join (latex-build-place tex) (format nil "~a/" engine))))

(sb-ext:defglobal **latex-kept-lock** (sb-thread:make-mutex :name "LaTeX's kept working files")
  "Held while the working files kept for a LaTeX file are taken or put back, so
that two exports of it at once never see half of them.")

(defun copy-kept-files (from to &optional (depth 0))
  "Copy the working files a LaTeX program left in the directory FROM into TO, a
new directory: its regular files and its directories, no link followed, but for
the PDF, the SyncTeX file and the logs, which each run writes anew."
  (dolist (entry (tuatara.io:directory-entries from))
    (let ((path (tuatara.io:path-join from (first entry))) (copy (tuatara.io:path-join to (first entry))))
      (case (tuatara.io:path-kind path :follow nil)
        (:directory
         (when (< depth 16)
           (tuatara.io:make-directory copy #o700)
           (copy-kept-files (tuatara.io:slash-ended path) (tuatara.io:slash-ended copy) (1+ depth))))
        (:regular
         (unless (member (tuatara.io:native-file-type (first entry)) '("pdf" "synctex" "log") :test #'equal)
           (tuatara.io:copy-regular-file path copy)))))))

(defun take-kept-files (kept directory)
  "Give DIRECTORY, the new working directory of one export, what is KEPT of the
last that ended well: its working files, copied, and beside it what its
bibliography was made from and the directory biber keeps itself in, which is
moved (MADE-FROM-FILE). What cannot be taken is made anew."
  (sb-thread:with-mutex (**latex-kept-lock**)
    (ignoring-errors-reported ("taking the working files kept in ~a" kept)
      (copy-kept-files kept directory)
      (when (build-file-p (made-from-file kept))
        (tuatara.io:copy-regular-file (made-from-file kept) (made-from-file directory)))
      (when (eq :directory (tuatara.io:path-kind (made-from-file kept "par") :follow nil))
        (tuatara.io:rename-path (made-from-file kept "par") (made-from-file directory "par"))))))

(defun keep-files (directory kept)
  "Put the working files in DIRECTORY, of an export that ended well, and what is
beside it (MADE-FROM-FILE), in place of what was KEPT, which goes to where they
were."
  (sb-thread:with-mutex (**latex-kept-lock**)
    (ignoring-errors-reported ("keeping the working files in ~a" kept)
      (let ((directory (string-right-trim "/" directory)) (kept (string-right-trim "/" kept)))
        (handler-case (tuatara.io:rename-path directory kept :replace :exchange)
          ;; a file system that cannot swap the two
          (tuatara.io:file-system-error ()
            (tuatara.io:delete-tree kept)
            (tuatara.io:rename-path directory kept)))
        (tuatara.io:remove-file-if-there (made-from-file kept))
        (when (build-file-p (made-from-file directory))
          (tuatara.io:rename-path (made-from-file directory) (made-from-file kept)))
        (when (and (eq :directory (tuatara.io:path-kind (made-from-file directory "par") :follow nil))
                   (null (tuatara.io:path-kind (made-from-file kept "par") :follow nil)))
          (tuatara.io:rename-path (made-from-file directory "par") (made-from-file kept "par")))))))

(defun forget-kept-files (kept)
  "Delete the working files KEPT of the last export that ended well, but for its
PDF and its SyncTeX file, which the view of the PDF beside the document still
reads (LATEX-SYNCTEX-FILE): they may be what the next one never ends for."
  (sb-thread:with-mutex (**latex-kept-lock**)
    (delete-working-files kept :but '("pdf" "synctex"))
    (ignoring-errors-reported ("deleting ~a" (made-from-file kept))
      (tuatara.io:remove-file-if-there (made-from-file kept)))))

(defun call-with-latex-work (tex engine function)
  "Call FUNCTION with a new directory for the working files of one export of
the LaTeX file TEX by ENGINE, of its own, so that nothing an export leaves
half done, or another one writes meanwhile, is read by it. What is kept of the
last that ended well is in it (TAKE-KEPT-FILES), which saves runs. FUNCTION
returns :KEEP when it ended well: its files are then kept in place of those;
:FORGET when those are not to be used again; else they stay as they were. The
directory is deleted after, however FUNCTION ends."
  (let* ((kept (latex-build-directory tex engine))
         (work (new-private-directory (latex-build-place tex))))
    (unwind-protect
         (let ((directory (tuatara.io:ensure-private-directory
                           (tuatara.io:path-join work (format nil "~a/" engine)))))
           (take-kept-files kept directory)
           (ecase (funcall function directory)
             (:keep (keep-files directory kept))
             (:forget (forget-kept-files kept))
             ((nil))))
      (delete-private-directory work))))

(defun latex-synctex-file (tex)
  "The SyncTeX file of the PDF beside the LaTeX file TEX, where the program
that made it left it among its working files (LATEX-BUILD-DIRECTORY): the
one whose PDF there is the size of the PDF beside TEX and not newer than it
\(the PDF beside is its copy), the newest when more than one is. NIL when
there is none, as for a PDF made elsewhere."
  (let* ((stem (tuatara.io:native-file-stem tex))
         (pdf (tuatara.io:path-stamp (replaced-type tex "pdf")))
         (place (latex-build-place tex))
         (best nil) (best-time 0))
    (when pdf
      ;; no working files yet is as normal as none of the right size
      (dolist (entry (handler-case (tuatara.io:directory-entries place) (tuatara.io:file-system-error () nil)))
        (when (eq (second entry) :directory)
          (let* ((directory (tuatara.io:path-join place (concatenate 'string (first entry) "/")))
                 (synctex (tuatara.io:path-join directory (concatenate 'string stem ".synctex")))
                 (made (tuatara.io:path-stamp (tuatara.io:path-join directory (concatenate 'string stem ".pdf"))
                                              :follow nil)))
            (when (and made (eq (tuatara.io:stamp-kind made) :regular)
                       (= (tuatara.io:stamp-size made) (tuatara.io:stamp-size pdf))
                       (<= (tuatara.io:stamp-mtime made) (tuatara.io:stamp-mtime pdf))
                       (build-file-p synctex) (> (tuatara.io:stamp-mtime made) best-time))
              (setf best synctex best-time (tuatara.io:stamp-mtime made)))))))
    best))

(defparameter *latex-cross-reference-types* '("aux" "toc" "out" "lof" "lot" "nav" "snm")
  "The kinds of working file whose change after a LaTeX run calls for another.")

(defun cross-references (directory stem)
  "The working files of the LaTeX file STEM in DIRECTORY that a run changes
until its cross-references settle, each as its size and its SHA-256 sum
\(FILE-SHA256), so that two runs' are compared without holding them; NIL for
one not there, or not a file of its own (BUILD-FILE-P)."
  (mapcar (lambda (type)
            (let* ((path (tuatara.io:path-join directory (format nil "~a.~a" stem type)))
                   (stamp (tuatara.io:path-stamp path :follow nil)))
              (and stamp (eq (tuatara.io:stamp-kind stamp) :regular)
                   (cons (tuatara.io:stamp-size stamp) (file-sha256 path)))))
          *latex-cross-reference-types*))

(defparameter *latex-log-tail* (* 1024 1024)
  "The most octets of a LaTeX program's log read after a run: its last ones,
where it says what went wrong and whether to run it again.")

(defun latex-log-text (log)
  "The end of LOG, a LaTeX program's log, as text: its last *LATEX-LOG-TAIL*
octets, from the first line that begins within them; an empty string when
there is none, or it is not a file of its own (BUILD-FILE-P)."
  (or (and (build-file-p log)
           (ignoring-errors-reported ("reading ~a" log)
             (tuatara.io:call-with-file
              log
              (lambda (fd path size)
                (let* ((from (max 0 (- size *latex-log-tail*)))
                       (octets (make-array (- size from) :element-type '(unsigned-byte 8)))
                       (read (tuatara.io:read-fd-at fd octets from :path path))
                       (text (tuatara.text:lenient-string octets :end read)))
                  (if (plusp from)
                      (subseq text (1+ (or (position #\Newline text) (1- (length text)))))
                      text)))
              :follow nil)))
      ""))

(defun latex-errors (log)
  "The errors in LOG, a LaTeX program's log, in order, at most
*LATEX-ERROR-LINES* of them: each a plist of its :MESSAGE, the :FILE and
:LINE it names (FILE:LINE: lines, or an l.LINE line after a ! line, for the
file being made), and the two lines after it, :CONTEXT; not those that only
say it stopped (Emergency stop)."
  (let* ((lines (coerce (uiop:split-string log :separator '(#\Newline)) 'vector))
         (found '()))
    (loop for i from 0 below (length lines)
          for line = (aref lines i)
          for context = (loop for j from (1+ i) below (min (length lines) (+ i 3)) collect (aref lines j))
          do (multiple-value-bind (match parts)
                 (cl-ppcre:scan-to-strings "^(.*?\\.(?:tex|sty|cls|def|cfg)):([0-9]+): (.*)$" line)
               (cond (match
                      (push (list :file (aref parts 0)
                                  :line (parse-integer (aref parts 1))
                                  :message (aref parts 2)
                                  :context context)
                            found))
                     ((and (plusp (length line)) (char= #\! (char line 0)))
                      (let ((at (loop for j from (1+ i) below (min (length lines) (+ i 12))
                                      for l = (aref lines j)
                                      when (cl-ppcre:scan "^l\\.[0-9]+" l)
                                      return (parse-integer l :start 2 :junk-allowed t))))
                        (push (list :file nil :line at :message (string-left-trim "! " line) :context context)
                              found))))))
    ;; what only says that it stopped, after an error said already
    (first-problems (remove-if (lambda (problem)
                                 (cl-ppcre:scan "^\\s*(?:==> Fatal error occurred|Emergency stop)"
                                                (getf problem :message)))
                               (nreverse found)))))

(defun first-problems (problems)
  "The first *LATEX-ERROR-LINES* of PROBLEMS, a list in the order met: the
first is the cause, those after it often follow from it."
  (subseq problems 0 (min (length problems) *latex-error-lines*)))

(defun rerun-asked-p (log)
  "True when LOG, a LaTeX program's log, says it should be run again."
  (some (lambda (words) (search words log))
        '("Rerun to get" "Please rerun" "Label(s) may have changed" "Rerun LaTeX")))

;;; Bibliographies and indexes

(defun export-job-untrusted-p (job)
  "True when the file JOB, a PDF-EXPORT, makes a PDF of is untrusted
\(UNTRUSTED-PATH-P), links followed: what the LaTeX file it writes names is
then held to the directories of an untrusted note, wherever that LaTeX file
is written. Decided once for each job."
  (let ((known (pdf-export-untrusted job)))
    (if (eq known :unknown)
        (setf (pdf-export-untrusted job) (untrusted-path-p (pdf-export-source job)))
        known)))

(defun bibliography-directories (engine)
  "The directories the programs making a bibliography and index, of the TeX the
LaTeX program at ENGINE belongs to, read shut in, besides the directory of the
LaTeX file: TeX's own (TEX-TREES), and each bibliography file the note being
exported names (the job's BIBLIOGRAPHIES), shown alone."
  (let ((job tuatara.runtime:*job*))
    (append (tex-trees engine) (and (pdf-export-p job) (pdf-export-bibliographies job)))))

(defun document-file (name base directories)
  "The full name of the file NAME, as a document or a program working for it
names it, taken from BASE (the directory of the LaTeX file) unless it is a
full name (ORG-EXPORT-PATH); NIL when no such file is there, or when it is
outside BASE and DIRECTORIES (EXPORT-DIRECTORY-P): a file a program shut in
for the document could not read is never read for it either."
  (let ((path (ignoring-errors-reported ("expanding ~a" name) (org-export-path name base))))
    (and path (eq :regular (tuatara.io:path-kind path))
         (export-directory-p path base directories (let ((job tuatara.runtime:*job*))
                                                     (if (pdf-export-p job)
                                                         (export-job-untrusted-p job)
                                                         (untrusted-path-p base))))
         path)))

(defun tex-files-found (engine tex names format directory)
  "The full names of the files NAMES (with their types: refs.bib, plain.bst) as
the TeX the LaTeX program at ENGINE finds them for TEX, by its kpsewhich with
-format=FORMAT (bib, bst), each (NAME . PATH), PATH NIL for one not found.
Asked shut in by the sandbox, shown what the programs making the
bibliography are (BIBLIOGRAPHY-DIRECTORIES), in DIRECTORY, for ten seconds at
most, so that only a file they could read is found. :UNKNOWN when it cannot be
asked: no kpsewhich, no sandbox, or it failed."
  (let ((kpsewhich (tex-program-beside engine "kpsewhich")))
    (multiple-value-bind (output outcome)
        (if (and kpsewhich names)
            (tuatara.io:sandbox-run kpsewhich (list* (format nil "-format=~a" format) "--" names)
                                    :seconds 10 :ended-well '(0 1) :directory directory
                                    :cancel (tuatara.runtime:current-job-cancel)
                                    :directories (cons (tuatara.io:parent-path tex) (bibliography-directories engine))
                                    :environment (latex-sandbox-environment kpsewhich tex))
            (values nil (if names :unavailable :done)))
      (if (eq outcome :done)
          (let ((found (and output (text-lines (tuatara.text:lenient-string output)))))
            (mapcar (lambda (name)
                      (cons name (find (tuatara.io:native-file-name name) found
                                       :key #'tuatara.io:native-file-name :test #'string=)))
                    names))
          :unknown))))

(defun inputs-sum (engine tex directory text files)
  "What a program making the bibliography or index of TEX reads, as one
text to keep and compare: the SHA-256 sums of TEXT, its part of a working file,
and of each of FILES, each (NAME . FORMAT) as the working file names it (the
TeX of the LaTeX program at ENGINE finds those not in the directory of TEX,
TEX-FILES-FOUND, in DIRECTORY). NIL when one of them cannot be told, so that
the program is run: the sums then say nothing of whether it has anything new."
  (let* ((dir (tuatara.io:parent-path tex))
         (dirs (bibliography-directories engine))
         (local (mapcar (lambda (file) (document-file (car file) dir dirs)) files))
         (sums (list (octets-sha256 (tuatara.text:string-octets text)))))
    (loop for format in (remove-duplicates (mapcar #'cdr files) :test #'string=)
          for wanted = (loop for file in files for path in local
                             when (and (null path) (string= format (cdr file))) collect (car file))
          for found = (tex-files-found engine tex wanted format directory)
          do (when (eq found :unknown) (return-from inputs-sum nil))
          (tuatara.runtime:job-check-stop)
          (loop for (nil . path) in found
                do (push (or (and path (file-sha256 path)) "-") sums)))
    (dolist (path local)
      (when path (push (or (file-sha256 path) "-") sums)))
    (format nil "~{~a~^ ~}" (nreverse sums))))

(defun within-working-files-p (name)
  "True when NAME, a file a LaTeX run's working files name, is within their
directory: not a name from the root, and no part of it empty or beginning with
a full stop (., .. or a hidden file)."
  (and (plusp (length name)) (char/= #\/ (char name 0))
       (notany (lambda (part) (or (zerop (length part)) (char= #\. (char part 0))))
               (uiop:split-string name :separator "/"))))

(defparameter *bibtex-lines-most* (* 64 1024 1024)
  "The most characters of a LaTeX run's .aux files read together for the
citations in them (BIBTEX-LINES): no further file is begun past it.")

(defun bibtex-lines (directory aux)
  "The lines of the .aux file AUX in DIRECTORY that bibtex reads, \\citation,
\\bibdata and \\bibstyle, with those of the .aux files it takes in
\(\\@input, one for each file \\include takes in, in a subdirectory too
when it is within DIRECTORY: WITHIN-WORKING-FILES-P), as one text, each file
read once however often it is named. As a second value, how many files were
not read for being past *BIBTEX-LINES-MOST* characters in all."
  (let ((seen (make-hash-table :test 'equal)) (left *bibtex-lines-most*) (unread 0))
    (values
     (with-output-to-string (out)
       (labels ((read-aux (path depth)
                  (unless (gethash path seen)
                    (setf (gethash path seen) t)
                    (tuatara.runtime:job-check-stop)
                    (if (plusp left)
                        (let ((text (or (export-file-text path :build t) "")))
                          (decf left (length text))
                          (dolist (line (text-lines text))
                            (cond ((some (lambda (start) (uiop:string-prefix-p start line))
                                         '("\\citation{" "\\bibdata{" "\\bibstyle{"))
                                   (write-line line out))
                                  ((and (< depth 2) (uiop:string-prefix-p "\\@input{" line))
                                   (let ((name (string-right-trim "}" (subseq line 8))))
                                     (when (within-working-files-p name)
                                       (read-aux (tuatara.io:path-join directory name) (1+ depth))))))))
                        (incf unread)))))
         (read-aux aux 0)))
     unread)))

(defun with-type (name type)
  "NAME, a file a working file names, ending in .TYPE, which is added when it does not."
  (if (uiop:string-suffix-p name (concatenate 'string "." type)) name (format nil "~a.~a" name type)))

(defun latex-helpers (tex engine directory stem)
  "The programs the last LaTeX run on TEX (its file STEM in DIRECTORY, by the
LaTeX program at ENGINE) left work for, each a plist: biber when the
run wrote a .bcf, else bibtex when its .aux names a bibliography (\\bibdata),
and makeindex when it wrote an .idx. :NAME is the program's, :MAKES what it
makes in words, :ARGUMENTS what it is given; :SUM what it reads, its part of
the working file and the bibliographies and styles that names (INPUTS-SUM);
:MADE the type of the file it makes and :LOG that of the file it says what
went wrong in; :ENDED-WELL its exit codes for a run that went well; :SCRATCH
true for one that keeps files of its own between runs (biber unpacks itself).
As a second value, how many .aux files were too much to read (BIBTEX-LINES)."
  (flet ((file (type) (tuatara.io:path-join directory (format nil "~a.~a" stem type)))
         (names (regex text &optional (type "bib"))
           (let ((names '()))
             (cl-ppcre:do-register-groups (list) (regex text)
               (dolist (name (uiop:split-string list :separator ","))
                 (let ((name (string-trim " " name)))
                   (when (plusp (length name))
                     (push (cons (with-type name type) type) names)))))
             (nreverse names))))
    (multiple-value-bind (bibtex unread) (bibtex-lines directory (file "aux"))
      (let ((bcf (export-file-text (file "bcf") :build t))
            (idx (file "idx")))
        (values
         (append (cond (bcf
                        ;; its full name: given a name alone, biber may take one beside the document
                        (list (list :name "biber" :makes "bibliography" :made "bbl" :log "blg" :ended-well '(0)
                                    :scratch t :arguments (list (file "bcf"))
                                    :sum (inputs-sum engine tex directory bcf
                                                     (names "<bcf:datasource[^>]*>([^<]+)</bcf:datasource>" bcf)))))
                       ((search "\\bibdata{" bibtex)
                        (list (list :name "bibtex" :makes "bibliography" :made "bbl" :log "blg" :ended-well '(0 1)
                                    :arguments (list (format nil "./~a" stem))
                                    :sum (inputs-sum engine tex directory bibtex
                                                     (append (names "\\\\bibdata\\{([^}]*)\\}" bibtex)
                                                             (names "\\\\bibstyle\\{([^}]*)\\}" bibtex "bst")))))))
                 (and (build-file-p idx)
                      (list (list :name "makeindex" :makes "index" :made "ind" :log "ilg" :ended-well '(0)
                                  :arguments (list (format nil "./~a.idx" stem))
                                  :sum (inputs-sum engine tex directory (or (export-file-text idx :build t) "")
                                                   '())))))
         unread)))))

(defun biber-copies-named (message)
  "MESSAGE, a line biber wrote, with each name of the copy it made of a
bibliography (/tmp/biber_tmp_1/refs.bib_12.utf8), and whatever of its word is
before it, given as the bibliography's own name (refs.bib). Read in time that
grows with MESSAGE alone."
  (let ((found '()) (from 0))
    ;; each (WORD END NAME): the copy's name ends at END, its word begins at WORD; one word, one name, its last
    (cl-ppcre:do-scans (start end starts ends "/([^/\\s]{1,255}\\.bib)_[0-9]{1,20}\\.utf8" message)
      (let ((word (let ((blank (position-if #'tuatara.text:blank-char-p message :start from :end start :from-end t)))
                    (if blank (1+ blank) from)))
            (name (subseq message (aref starts 0) (aref ends 0))))
        (if (and found (null (position-if #'tuatara.text:blank-char-p message :start from :end start)))
            (setf (second (first found)) end (third (first found)) name)
            (push (list word end name) found))
        (setf from end)))
    (with-output-to-string (out)
      (let ((at 0))
        (loop for (word end name) in (reverse found)
              do (write-string message out :start at :end word)
                 (write-string name out)
                 (setf at end))
        (write-string message out :start at)))))

(defun helper-problems (name log base directories)
  "What the program NAME (biber, bibtex or makeindex) wrote in LOG, its log's
text, of what went wrong, in order, at most *LATEX-ERROR-LINES* of them: each
a plist of its :MESSAGE, and when it names a bibliography and a line of it,
the :PATH of that file and the :LINE, for a file in BASE (the directory of the
LaTeX file, from which a name is taken) or DIRECTORIES."
  (let ((lines (coerce (uiop:split-string log :separator '(#\Newline)) 'vector))
        (sources '())
        (found '()))
    (flet ((put (message &optional file line)
             (let ((path (and file (uiop:string-suffix-p file ".bib") (document-file file base directories))))
               (push (list* :message (string-trim " " message) (and path (list :path path :line line))) found))))
      (loop for i from 0 below (length lines)
            for line = (aref lines i)
            for before = (if (plusp i) (aref lines (1- i)) "")
            do (cond ((string= name "biber")
                      ;; biber says each bibliography it reads by its full name, then reads a copy of it made in
                      ;; a directory of its own: its errors name the copy, taken back to the last read of that name
                      (cl-ppcre:register-groups-bind (source) ("Found BibTeX data source '([^']+)'" line)
                        (push source sources))
                      (let ((at (search "ERROR - " line)))
                        (when at
                          (let ((message (biber-copies-named (subseq line (+ at 8)))))
                            (multiple-value-bind (match parts)
                                (cl-ppcre:scan-to-strings "(?<![^\\s,])([^\\s,]{1,255}\\.bib), line ([0-9]{1,9})"
                                                          message)
                              (put message
                                   (and match (or (find (aref parts 0) sources :key #'tuatara.io:native-file-name
                                                        :test #'string=)
                                                  (aref parts 0)))
                                   (and match (parse-integer (aref parts 1)))))))))
                     ((string= name "bibtex")
                      (multiple-value-bind (match parts)
                          (cl-ppcre:scan-to-strings "^(.*)---line ([0-9]+) of file (.*)$" line)
                        (if match
                            (put (if (plusp (length (aref parts 0))) (aref parts 0) before)
                                 (aref parts 2) (parse-integer (aref parts 1)))
                            (multiple-value-bind (match parts)
                                (cl-ppcre:scan-to-strings "^(.*)---while reading file (.*)$" line)
                              (when match
                                (put (format nil "~a (~a)" (if (plusp (length (aref parts 0))) (aref parts 0) before)
                                             (aref parts 1))))))))
                     ((uiop:string-prefix-p "!! " line)
                      (put (format nil "~a~@[: ~a~]" (subseq line 3)
                                   (and (< (1+ i) (length lines))
                                        (let ((next (string-trim " -" (aref lines (1+ i)))))
                                          (and (plusp (length next)) next)))))))))
    (first-problems (nreverse found))))

(defun recorded-sums (record)
  "What RECORD, the file kept beside a PDF's working directory, says each program
making its bibliography or index last read when it went well, an alist of
\(NAME . SUM)."
  (loop for line in (text-lines (or (export-file-text record) ""))
        for at = (position #\Space line)
        when at collect (cons (subseq line 0 at) (subseq line (1+ at)))))

(define-record (helper-runs (:constructor make-helper-runs ()) (:copier nil))
  "What the programs making a PDF's bibliography and index did for one try at
making it (RUN-LATEX): TRIED, each (NAME . SUM) run; FAILURES, the last
failure of each that has not gone well since, (NAME . PROBLEMS) as
HELPER-PROBLEMS gives them, in order."
  (tried '() :documentation "The programs a HELPER-RUNS has run, each (NAME . SUM).")
  (failures '()
            :documentation "The last failure of each program of a HELPER-RUNS not
gone well since, each (NAME . PROBLEMS)."))

(defun made-from-file (directory &optional (type "made-from"))
  "The file of the editor's own beside the working directory DIRECTORY of a PDF,
named after it with TYPE, out of sight of the programs shut in there:
made-from, what its bibliography and index were last made from; par, the
directory biber keeps itself unpacked in."
  (let ((build (string-right-trim "/" directory)))
    (tuatara.io:path-join (tuatara.io:parent-path build)
                          (concatenate 'string (tuatara.io:native-file-name build) "." type))))

(defun make-bibliography-and-index (job tex engine directory stem shut-in runs)
  "Run the programs the last LaTeX run on TEX (by the LaTeX program at ENGINE,
in DIRECTORY, its file STEM there) left work for (LATEX-HELPERS), as JOB, each
of the TeX ENGINE belongs to (TEX-PROGRAM-BESIDE), as the LaTeX program runs
\(RUN-TEX-PROGRAM, shut in with SHUT-IN), in DIRECTORY. Each is run only when
what it reads has changed since it last went well there (kept in a file
beside DIRECTORY, MADE-FROM-FILE), cannot be told, or what it makes is not
there; and not when it has run on the same already in this try (RUNS, a
HELPER-RUNS, which keeps what went wrong). A program not installed is said in
JOB's notes. True when any ran."
  (let* ((record (made-from-file directory))
         (sums (recorded-sums record))
         (dir (tuatara.io:parent-path tex))
         (ran nil))
    (dolist (helper (multiple-value-bind (helpers unread) (latex-helpers tex engine directory stem)
                      (when (plusp unread)
                        (pushnew (format nil "~:d .aux file~:p not looked through for citations: more than ~:d ~
                                              characters of them (*bibtex-lines-most*)"
                                         unread *bibtex-lines-most*)
                                 (pdf-export-notes job) :test #'string=))
                      helpers))
      (destructuring-bind (&key name makes arguments sum made log ended-well scratch) helper
        (let ((made (tuatara.io:path-join directory (format nil "~a.~a" stem made))))
          (unless (or (member (cons name sum) (helper-runs-tried runs) :test #'equal)
                      (and sum (equal sum (cdr (assoc name sums :test #'string=)))
                           (eq :regular (tuatara.io:path-kind made))))
            (let ((program (tex-program-beside engine name)))
              (if (null program)
                  (pushnew (format nil "~a is not installed, so the ~a is not made" name makes) (pdf-export-notes job)
                           :test #'string=)
                  (progn
                    (push (cons name sum) (helper-runs-tried runs))
                    (setf (pdf-export-step job) (format nil "running ~a" name) ran t)
                    (multiple-value-bind (ended how)
                        (run-tex-program job tex program arguments directory shut-in
                                         :ended-well ended-well
                                         :scratch (and scratch
                                                       (tuatara.io:ensure-private-directory
                                                        (concatenate 'string (made-from-file directory "par") "/"))))
                      (let ((problems (helper-problems
                                       name
                                       (latex-log-text (tuatara.io:path-join directory (format nil "~a.~a" stem log)))
                                       dir (bibliography-directories engine))))
                        (setf (helper-runs-failures runs) (remove name (helper-runs-failures runs)
                                                                  :key #'car :test #'string=))
                        (cond ((not (and ended (null problems)))
                               (setf (helper-runs-failures runs)
                                     (append (helper-runs-failures runs)
                                             (list (cons name (or problems (list (list :message how))))))))
                              (sum
                               (setf sums (acons name sum (remove name sums :key #'car :test #'string=)))
                               (tuatara.io:replace-file record (format nil "~:{~a ~a~%~}"
                                                                       (mapcar (lambda (entry)
                                                                                 (list (car entry) (cdr entry)))
                                                                               sums))))))))))))))
    ran))

(defun latex-program-place (path)
  "The LaTeX program at PATH named by where its directory really is, every link
to the directory followed, under the name it was found by (xelatex, which may
itself be a link to another program that reads its name): so that it, its
directory and the directories of TeX kpsewhich names agree. PATH as it is when its
directory is not there."
  (let ((directory (ignoring-errors-reported ("finding where ~a is" path)
                     (tuatara.io:real-path (tuatara.io:parent-path path)))))
    (if directory (tuatara.io:path-join directory (tuatara.io:native-file-name path)) path)))

(defun latex-run-mode (job tex)
  "How the TeX programs making a PDF of TEX for JOB run: T shut in by the
sandbox (RUN-SHUT-IN), where what a document says, in LaTeX or in Lua, can
read only the directories it is shown and write only in its working
directory, with no network. Where there is no sandbox (bwrap missing, or
turned off by *sandbox*), :LANDLOCK, held by Landlock to the same places, when
that can be had (LATEX-LANDLOCK-P). Where neither, NIL, not shut in, only when
you have said yes (LATEX-UNCONFINED-ALLOWED-P), never for a note or a LaTeX
file from outside (UNTRUSTED-PATH-P), nor for a note taking in a setup file or
template from outside (PDF-EXPORT-UNTRUSTED-FILES): it then has your rights,
but for TeX's own limits (no programs run, nothing written outside that
directory). Else an error saying why nothing was run is signalled. What is
not shut in is said in JOB's notes (LATEX-LANDLOCK-WORDS,
LATEX-UNCONFINED-WORDS)."
  (multiple-value-bind (status detail) (tuatara.io:sandbox-status)
    (cond ((eq status :ready) t)
          ((latex-landlock-p)
           (pushnew (latex-landlock-words detail) (pdf-export-notes job) :test #'string=)
           :landlock)
          ((not (pdf-export-unconfined job))
           (refuse "~a: nothing was run; make it again to be asked" (latex-unconfined-words detail :would t)))
          ((or (export-job-untrusted-p job) (untrusted-path-p tex) (pdf-export-untrusted-files job))
           (refuse "~a; nothing was run"
                   (latex-untrusted-refusal (latex-unconfined-words detail :would t)
                                            (cond ((export-job-untrusted-p job) (pdf-export-source job))
                                                  ((untrusted-path-p tex) tex)
                                                  (t (first (pdf-export-untrusted-files job)))))))
          (t (pushnew (latex-unconfined-words detail) (pdf-export-notes job) :test #'string=)
             nil))))

(defparameter *latex-directory-runs* 4
  "How many times a LaTeX program is run again after its run made a directory
an included file needed among its working files (MAKE-INCLUDED-DIRECTORY): a
document naming more directories than that in its log is stopped there.")

(defparameter *latex-included-most* 256
  "The most files a LaTeX file takes in by \\include whose directories are made
before it is run (INCLUDED-NAMES): those of the others only as its runs ask
for them (*LATEX-DIRECTORY-RUNS*).")

(defun latex-run-problems (log how out-of-time &optional begun)
  "What went wrong in a LaTeX run that made no PDF: the errors its LOG tells of
\(LATEX-ERRORS), else HOW it ended, in words. One OUT-OF-TIME has that said
first, before the errors its log had by then; what it had not yet written to its
log says nothing. An empty LOG is said to be so when it was BEGUN, else that none
was written."
  (let ((errors (latex-errors log)))
    (if (and errors (not out-of-time))
        errors
        (cons (list :message (format nil "~a~:[ and ~:[wrote no log~;its log is empty~]~;~]" how
                                     (or out-of-time (plusp (length log))) begun))
              errors))))

(defun delete-working-files (directory &key but)
  "Delete what is in DIRECTORY, a LaTeX file's working files, one after the
other, but for the files of a type in BUT; one that cannot be deleted stays."
  (dolist (entry (ignoring-errors-reported ("listing ~a" directory) (tuatara.io:directory-entries directory)))
    (unless (member (tuatara.io:native-file-type (first entry)) but :test #'equal)
      (let ((path (tuatara.io:path-join directory (first entry))))
        (ignoring-errors-reported ("deleting ~a" path)
          (tuatara.io:delete-tree path))))))

(defun run-latex (job tex engine path directory)
  "Make a PDF of the LaTeX file TEX with the program ENGINE at PATH (by where
its directory really is, LATEX-PROGRAM-PLACE), for JOB, running it until its
cross-references settle, at most *LATEX-RUNS* times, in DIRECTORY, where its
working files go (CALL-WITH-LATEX-WORK); after each run the bibliography and
the index it left to make are made (MAKE-BIBLIOGRAPHY-AND-INDEX), and it is run
again when they were, once past the most when they were made after the last. The
files TEX names (its pictures, files it takes in) are found in TEX's directory,
which it may not write in, so that a document cannot change the files beside
it. Tried once more without its working files when it fails with some there,
since those of an earlier version can trip it, but not when it ran out of time.
Returns the PDF made, in that directory, or NIL and what went wrong, as
LATEX-ERRORS gives it; as a third value, with the PDF, what the programs making
its bibliography and index said went wrong in the try that made it, each
\(PROGRAM . PROBLEMS); as a fourth, with no PDF, true when the program ran out
of time. The program runs shut in, held by
Landlock or, after a yes, with your rights, as LATEX-RUN-MODE decides. The
caller holds LATEX-BUILD-PLACE in use (CALL-WITH-WORK-HELD), till it has taken
the PDF from there."
  (let* ((path (latex-program-place path))
         (stem (tuatara.io:native-file-stem tex))
         (log (tuatara.io:path-join directory (concatenate 'string stem ".log")))
         (pdf (tuatara.io:path-join directory (concatenate 'string stem ".pdf")))
         (shut-in (latex-run-mode job tex))
         (included (multiple-value-bind (names more) (included-names tex)
                     (when (plusp more)
                       (pushnew (format nil "~:d more files taken in by \\include than the ~:d whose directories ~
are made first (*latex-included-most*)" more *latex-included-most*)
                                (pdf-export-notes job) :test #'string=))
                     names))
         ;; -synctex=-1: where each line went on the pages, unpacked, for the PDF's view (LATEX-SYNCTEX-FILE)
         (arguments (list "-interaction=nonstopmode" "-halt-on-error" "-file-line-error" "-no-shell-escape"
                          "-synctex=-1"
                          (concatenate 'string "-output-directory=" directory)
                          ;; its full name, which a name beginning with - cannot be taken for an option in
                          tex)))
    (labels ((run-once ()
               ;; a file taken in from a subdirectory: that directory made among the working files, then again
               (dolist (name included)
                 (make-included-directory directory name))
               (loop for made from 0
                     do (multiple-value-bind (ended how outcome)
                            (run-tex-program job tex path arguments directory shut-in)
                          (let* ((said (latex-log-text log))
                                 (unwritten (and (not ended) (not (eq outcome :timeout))
                                                 (< made *latex-directory-runs*) (unwritten-file said))))
                            (unless (and unwritten (make-included-directory directory unwritten))
                              (return (values ended how said outcome)))))))
             (attempt (&aux (runs (make-helper-runs)) (last *latex-runs*))
               ;; what says which bibliography and index to make counts only when this try writes it
               (dolist (file (list pdf (tuatara.io:path-join directory (concatenate 'string stem ".bcf"))
                                   (tuatara.io:path-join directory (concatenate 'string stem ".idx"))))
                 (ignoring-errors-reported ("deleting ~a" file) (tuatara.io:remove-file-if-there file)))
               (loop for run from 1
                     while (<= run last)
                     do (setf (pdf-export-step job) (format nil "running ~a~:[~*~; (~:r time)~]" engine (> run 1) run))
                     (let ((before (cross-references directory stem)))
                       (multiple-value-bind (ended how said outcome) (run-once)
                         (unless (and ended (tuatara.io:path-stamp pdf))
                           (let ((out-of-time (eq outcome :timeout)))
                             (return (values nil (latex-run-problems said (or how (format nil "~a made no PDF" engine))
                                                                     out-of-time (tuatara.io:path-stamp log))
                                             nil out-of-time))))
                         (let ((helped (make-bibliography-and-index job tex path directory stem shut-in runs)))
                           ;; what they made is taken in by one more run, past the most if need be
                           (when (and helped (= run last *latex-runs*))
                             (incf last))
                           (unless (or helped (rerun-asked-p said)
                                       (not (equalp before (cross-references directory stem))))
                             (return (values pdf nil (helper-runs-failures runs)))))))
                     finally (return (values pdf nil (helper-runs-failures runs))))))
      (let ((had-files (some #'identity (cross-references directory stem))))
        (multiple-value-bind (made why failures out-of-time) (attempt)
          (if (or made (not had-files) out-of-time)
              (values made why failures out-of-time)
              (progn (delete-working-files directory) (attempt))))))))

(defun make-included-directory (directory name)
  "Make the directory of NAME, a file a LaTeX program writes among its
working files in DIRECTORY (\\include of a file in a subdirectory writes the
file's .aux in that subdirectory there). Each part of it is made a directory
of its own where it is not there, no link followed. True when one was made;
NIL when NAME is outside DIRECTORY, or all of it is there already, or
something else is in the way."
  (let ((slash (position #\/ name :from-end t))
        (made nil))
    (when (and slash (within-working-files-p name))
      (let ((at directory))
        (dolist (part (uiop:split-string (subseq name 0 slash) :separator "/") made)
          (setf at (tuatara.io:path-join at (concatenate 'string part "/")))
          (case (tuatara.io:path-kind at :follow nil)
            (:directory)
            ((nil) (ignoring-errors-reported ("making ~a" at)
                     (tuatara.io:make-directory at #o700)
                     (setf made t)))
            (t (return nil))))))))

(defun included-names (tex)
  "The names of the files TEX, a LaTeX file, takes in by \\include, as its
own text writes them, read and never run: at most *LATEX-INCLUDED-MOST*, and
as a second value how many more it names."
  (let ((text (export-file-text tex))
        (names (make-hash-table :test 'equal))
        (kept '())
        (more 0))
    (when text
      (dolist (name (command-arguments text "\\include"))
        (let ((name (string-trim " " name)))
          (unless (gethash name names)
            (setf (gethash name names) t)
            (if (<= (hash-table-count names) *latex-included-most*) (push name kept) (incf more))))))
    (values (nreverse kept) more)))

(defun unwritten-file (log)
  "The name of the file LOG, a LaTeX program's, says it could not write, or NIL."
  (multiple-value-bind (match parts) (cl-ppcre:scan-to-strings "I can't write on file `([^'\\n]+)'" log)
    (and match (aref parts 0))))

(defun put-copy (made target)
  "Put a copy of the file MADE, one an export made (a PDF among a LaTeX
program's working files), at TARGET, in place of what is there in one step
\(TUATARA.IO:REPLACE-FILE): a view of TARGET reads either the old file or the
new, never half of one, and a file already there keeps its permissions. MADE
is copied by the system, never read whole into memory. Refused when MADE is
not a file of its own, a symbolic link among them never followed
\(BUILD-FILE-P), or TARGET cannot be written; nothing is left beside TARGET
then."
  (unless (build-file-p made)
    (refuse "~a is not a file of its own: nothing put at ~a" made target))
  (tuatara.io:call-with-file
   made (lambda (in name size)
          (declare (ignore name))
          ;; what fails names TARGET: a full drive is that one, not the one MADE is read from
          (tuatara.io:replace-file target (lambda (out) (tuatara.io:copy-fd-contents in out size :path target))))
   :operation "copy" :follow nil))

(defun text-line-starts (text)
  "Where each line of TEXT begins, a vector of positions, the first 0."
  (let ((starts (make-array 64 :adjustable t :fill-pointer 0)))
    (vector-push-extend 0 starts)
    (loop for at = (position #\Newline text) then (position #\Newline text :start (1+ at))
          while at
          do (vector-push-extend (1+ at) starts))
    starts))

(defun error-place (job problem)
  "Where PROBLEM, one of LATEX-ERRORS, is in what JOB was asked to make a PDF
of, as two values, the file and the line. For an Org file it is the line its
LaTeX came from (its MAP: the element's first line, counted on as far as the
error is past the element's first line in the LaTeX, never past its last), or
line 1 for the preamble. For a LaTeX file, its own; for a problem of a
bibliography's, its :PATH (HELPER-PROBLEMS); NIL for one in another file, or
with no line. A file the log names from the root is compared whole, so that
an error in sub/note.tex is not put in note.tex; one named from where the
program runs, by its name."
  (let* ((line (getf problem :line))
         (file (getf problem :file))
         (tex (pdf-export-tex job))
         (ours (and line tex (or (null file)
                                 (if (uiop:string-prefix-p "/" file)
                                     (equal (tuatara.io:clean-path file) (tuatara.io:clean-path tex))
                                     (string= (tuatara.io:native-file-name file)
                                              (tuatara.io:native-file-name tex)))))))
    (cond ((getf problem :path) (values (getf problem :path) line))
          ((not ours) nil)
          ((and (eq (pdf-export-kind job) :org) (pdf-export-map job))
           (values (pdf-export-source job)
                   (org-source-line (pdf-export-map job) (pdf-export-origins job)
                                    (or (pdf-export-line-starts job)
                                        (setf (pdf-export-line-starts job) (text-line-starts (pdf-export-text job))))
                                    line)))
          (t (values tex line)))))

(defun org-source-line (map origins starts line)
  "The line of an Org file that LINE of the LaTeX its export wrote came from:
by MAP, where each element's LaTeX begins, the element's first line, counted
on as far as LINE is past the element's first line in the LaTeX, never past
its last; line 1 for the preamble. STARTS are where each line of the Org text
written begins (TEXT-LINE-STARTS); ORIGINS, for a part exported alone, the
line of the file each of its lines comes from."
  (let ((entry (find-if (lambda (e) (<= (first e) line)) map :from-end t)))
    (flet ((line-at (position) (1+ (tuatara.runtime:last-index-at-or-before starts position))))
      (let ((at (if entry
                    ;; an element's lines go to LaTeX one for one, as near as can be told: counted on, within it
                    (destructuring-bind (marked begin end) entry
                      (min (line-at end) (+ (line-at begin) (- line marked))))
                    1)))
        ;; a part exported alone: the line of the file its line comes from
        (if origins (aref origins (min (1- (length origins)) (max 0 (1- at)))) at)))))

(defun missing-characters-words (job)
  "What to say of what JOB made besides that it is written: the characters no
font here has, in words with the place of each in the file written
\(ERROR-PLACE), and its notes (a picture not shown); NIL when there is none."
  (let ((missing (pdf-export-missing job))
        (notes (pdf-export-notes job)))
    (when (or missing notes)
      (format nil "~:[~*~;no font here has ~{~a~^, ~}~]~:[~;; ~]~{~a~^; ~}" missing
              (loop for (c . line) in missing
                    collect (multiple-value-bind (file at) (error-place job (list :line line))
                              (format nil "~c (~a~@[, ~a~]~@[:~d~])" c (code-point-label c)
                                      (and file (tuatara.io:native-file-name file))
                                      (and file at (user-count-number (1- at) :line)))))
              (and missing notes) notes))))

(defun error-words (job problem)
  "PROBLEM, one of LATEX-ERRORS, in a line: where it is (ERROR-PLACE), its
line counted as *LINE-NUMBER-START* says, then its message; only where it is
while a secret is at hand, the message quoting the text."
  (multiple-value-bind (file at) (error-place job problem)
    (let ((name (and file (tuatara.io:native-file-name file)))
          (line (and file at (user-count-number (1- at) :line))))
      (if *secret-at-hand*
          (format nil "~:[a place not told~;~:*~a~]~@[:~d~]" name line)
          (format nil "~@[~a~]~@[:~d~]~:[~;: ~]~a" name line file (getf problem :message))))))

(defparameter *enhanced-commands*
  '((:file . org-export-latex-pdf-enhanced) (:view . org-export-latex-pdf-enhanced-buffer)
    (:outside . org-export-latex-pdf-enhanced-externally) (:latex-only . org-export-latex-enhanced))
  "The enhanced export's command for each THEN of START-LATEX-EXPORT.")

(defun export-looked-through-p (job kind &optional file)
  "In the thread of JOB, an EXPORT-JOB of a file of KIND, :ORG or :LATEX,
before it makes anything: look through the text it was asked for (its LOOKED)
for the texts the file hides shown elsewhere in it, when it is to (its AGAIN
and AGREED).
LOOKED :FILE stands for the text of FILE on disk, which a LaTeX program
reads, read here and kept in LOOKED. For a part exported alone the texts its
note hides anywhere are looked for in the part (FINDINGS-ON-LINES). A job
made again after the question (its AGREED) with that text kept refuses when
FILE no longer holds it. What was found is kept in its FOUND, to be
asked about once it is taken in (EXPORT-ASKED-AGAIN). True when it may go on: when
nothing was found, and for an Org note always, as the document made is looked through
as well before anything is asked (EXPORT-OPENLY-AGREED-P)."
  (when (eq (export-job-looked job) :file)
    (setf (export-job-looked job) (or (export-file-text file) "")))
  (let ((looked (export-job-looked job)))
    (when (and file (stringp looked) (listp (export-job-agreed job))
               (not (equal looked (export-file-text file))))
      (refuse "~a changed since it was looked through for hidden text: make it again"
              (tuatara.io:native-file-name file)))
    (or (null looked) (null (export-job-again job)) (listp (export-job-agreed job))
        (multiple-value-bind (text spans all rope beside) (look-for-redactions looked kind (export-job-directory job))
          (setf (export-job-spans job) spans)
          (tuatara.runtime:job-check-stop)
          (let ((findings (let ((lines (and (pdf-export-p job) (pdf-export-origins job))))
                            (if lines (findings-on-lines all text lines) all))))
            (when (or findings beside)
              (setf (export-job-found job) (list text findings rope beside)))
            (or (eq kind :org) (and (null findings) (null beside))))))))

(defun export-openly-agreed-p (job entries unhidden printed)
  "True when JOB, an EXPORT-JOB of an Org note, may keep the document it made, which
shows hidden texts openly at ENTRIES (WRITTEN-OPENLY) and prints UNHIDDEN, what looks
like marks and hides nothing (ORG-EXPORT-TWIN-UNHIDDEN), and PRINTED, the marked texts
its options let through (MARKED-TEXTS-PRINTED): when you said yes to each of them, or
there is none and nothing was found in the note either. Those you did not are kept in its
SHOWN otherwise, to be asked about once it is taken in (EXPORT-ASKED-AGAIN), and nothing
is written. One that asks nothing (no AGAIN) may, but one with marked texts is refused
\(REFUSE-MARKS-PRINTED)."
  (if (null (export-job-again job))
      (refuse-marks-printed entries unhidden printed)
      (let ((agreed (export-job-agreed job)) (entries (append printed unhidden entries)))
        (setf (export-job-shown job) (if (consp agreed)
                                         (let ((yes (alexandria:alist-hash-table
                                                     (mapcar (lambda (entry) (cons entry t)) agreed) :test 'equal)))
                                           (remove-if (lambda (entry) (gethash entry yes)) entries))
                                         entries))
        (and (null (export-job-shown job)) (null (export-job-found job))))))

(defun findings-on-lines (findings text lines)
  "Those of FINDINGS (REDACTION-FINDINGS of TEXT) on LINES of TEXT, a vector
of line numbers from 1, as the ORIGINS of a part exported alone give them:
the texts a note hides elsewhere are looked for in the part alone."
  (let ((starts (text-line-starts text))
        (wanted (make-hash-table)))
    (loop for line across lines
          do (setf (gethash line wanted) t))
    (remove-if-not (lambda (finding)
                     (gethash (1+ (tuatara.runtime:last-index-at-or-before starts (first finding))) wanted))
                   findings)))

(defparameter *findings-named* 8
  "How many places where a hidden text is written openly the question about them
names; *Redactions* lists all of the file's own.")

(defun shown-beside (shown text findings beside lines)
  "What the question about hidden texts names besides FINDINGS (REDACTION-FINDINGS of
TEXT), a list of words: BESIDE, those in the note's setup files, and those of SHOWN
\(WRITTEN-OPENLY) neither these nor FINDINGS name; the ones that stand in no line of the
note first. LINES, for a part exported alone, are the lines of the file its lines are."
  (let ((named (make-hash-table :test 'equal)) (line 1) (at 0) (outside '()) (inside '()))
    (loop for (position needle) in findings
          do (incf line (count #\Newline text :start at :end position))
             (setf at position)
             (let ((words (bare-words needle)))
               (dolist (word (cons words (tuatara.text:split-words words '(#\Space))))
                 (setf (gethash (cons line word) named) t))))
    (loop for (needle . place) in shown
          for here = (if (and lines (integerp place)) (aref lines (min (1- (length lines)) (1- place))) place)
          do (if (integerp here)
                 (unless (gethash (cons here (bare-words needle)) named)
                   (push (cons here (shown-on-line needle here)) inside))
                 (push (format nil "\"~a\" ~a" (tuatara.display:shorten-told needle 60) here) outside)))
    (distinct-texts (append (nreverse outside) beside
                            (mapcar #'cdr (stable-sort (nreverse inside) #'< :key #'car))))))

(defun shown-on-line (needle line)
  "The words naming NEEDLE, a hidden text shown on LINE, counted from 1, of its file."
  (format nil "\"~a\" on line ~d" (tuatara.display:shorten-told needle 60)
          (user-count-number (1- line) :line)))

(defun findings-words (text findings beside)
  "The lines naming BESIDE, places in words (SHOWN-BESIDE), and then FINDINGS
\(REDACTION-FINDINGS of TEXT), the texts the file hides and has openly elsewhere, each
with its line, *FINDINGS-NAMED* at most and how many more there are."
  (let* ((line 1) (at 0)
         (named (append beside
                        (loop for (position needle) in findings
                              repeat *findings-named*
                              do (incf line (count #\Newline text :start at :end position))
                                 (setf at position)
                              collect (shown-on-line needle line))))
         (more (- (+ (length findings) (length beside)) *findings-named*)))
    (format nil "~{~a~^~%~}~@[~%and ~d more~]"
            (subseq named 0 (min (length named) *findings-named*)) (and (plusp more) more))))

(defun unhidden-words (unhidden)
  "The lines saying of UNHIDDEN, what looks like marks and hides nothing
\(ORG-EXPORT-TWIN-UNHIDDEN), that it will be printed, *FINDINGS-NAMED* of them named;
empty when there is none."
  (let ((more (- (length unhidden) *findings-named*)))
    (format nil "~@[These look like marks but hide nothing, and will be printed:~%~:{~a ~a ~a~%~}~]~@[and ~d more~%~]"
            (subseq unhidden 0 (min (length unhidden) *findings-named*)) (and (plusp more) more))))

(defun export-asked-again (job words)
  "When JOB, an EXPORT-JOB, found a text its file hides that you wrote openly elsewhere,
marks it would print or what only looks like one (EXPORT-LOOKED-THROUGH-P,
EXPORT-OPENLY-AGREED-P), before it wrote anything: list the places in *Redactions*, ask
whether to make WORDS (the PDF) anyway, naming each with its line, or where else it
comes from, and when you say yes start it again. A yes lets through what was named and
nothing else: what the document then shows besides is asked about again. The places are
named in the text looked through. True when it had found any, NIL otherwise."
  (destructuring-bind (&optional text findings rope beside) (export-job-found job)
    (let* ((buffer (tuatara.runtime:job-buffer job))
           (agreed (export-job-agreed job))
           (shown (export-job-shown job))
           (printed (remove-if-not (lambda (how) (eq how :printed)) shown :key #'car))
           (unhidden (remove :printed (remove-if-not #'consp shown :key #'cdr) :key #'car))
           (beside (shown-beside (remove-if #'consp shown :key #'cdr) text findings beside
                                 (and (pdf-export-p job) (pdf-export-origins job))))
           (count (+ (length findings) (length beside))))
      (when (or (plusp count) printed unhidden)
        (when (live-buffer-p buffer)
          ;; the places named in the text looked through, whatever the buffer holds now
          (when findings (show-redaction-findings buffer text findings rope))
          ;; C-g is no
          (if (undone-said ()
                (yes-or-no-p*
                 (format nil "Make ~a anyway?" words)
                 :details (concatenate
                           'string
                           (if (plusp count)
                               (format nil "~d place~:p show~:*~[~;s~:;~] text hidden elsewhere in the note~:[~; ~
                                            (see *Redactions*)~]:~%~a~%"
                                       count findings (findings-words text findings beside))
                               "")
                           (printed-words printed)
                           (unhidden-words unhidden))))
              (funcall (export-job-again job) (if (listp agreed) (append shown agreed) shown))
              (message "Not exported~:[~;: *Redactions* lists where hidden text shows~]" findings)))
        t))))

(defun not-tried-words (engine others kind)
  "Why, with ENGINE out of time, the programs OTHERS were not tried, and how to
have one of them tried, in words; NIL when there are none. KIND is that of what
is exported (PDF-EXPORT-KIND): an Org note names its program in another way than
a LaTeX file does."
  (when others
    (format nil "~{~a~^ and ~} ~:[was~;were~] not tried, as a document ~a never ends would take ~:[it~;them~] as long: ~
                 the ~:[first line %!TEX program =~;line #+latex_compiler:~] ~a has ~a tried first, and ~
                 *latex-sandbox-seconds* gives each program longer"
            others (rest others) engine (rest others) (eq kind :org) (first others) (first others))))

(defun make-pdf-by (job tex engine path target)
  "Make the PDF of the LaTeX file TEX for JOB with ENGINE at PATH (RUN-LATEX), and
put it at TARGET. True when it was made; else what went wrong is in JOB, and a
second value is true when the program ran out of time."
  (let ((result nil) (late nil))
    (call-with-latex-work
     tex engine
     (lambda (directory)
       (multiple-value-bind (made errors failures out-of-time) (run-latex job tex engine path directory)
         (cond (made
                (setf (pdf-export-errors job) (append (pdf-export-errors job) failures))
                (setf (pdf-export-step job) "writing the PDF")
                (put-copy made target)
                (mark-export-of target job)
                (setf (pdf-export-pdf job) target (pdf-export-engine job) engine result t)
                :keep)
               (t (push engine (pdf-export-failed job))
                  (setf (pdf-export-errors job) (append (pdf-export-errors job) (list (cons engine errors))))
                  (setf late out-of-time)
                  (and out-of-time :forget))))))
    (values result late)))

(defun export-work (job)
  "What JOB's thread does: wait for the save of its buffer (stopped meanwhile
when asked), look through the text asked for first (a macro only the enhanced
export knows refused, EXPORT-LOOKED-THROUGH-P), write an Org buffer as LaTeX,
and make the PDF of the LaTeX with each of the programs for it in turn until
one does, put beside the LaTeX file. One that runs out of time is the last: a
document that never ends would take the next as long."
  (let ((save (pdf-export-save job)))
    (when save
      (setf (pdf-export-step job) "waiting for the save")
      (unless (tuatara.io:await-save save)
        (refuse "~a was not saved" (export-name job)))))
  ;; a LaTeX file is read from disk: the copy read from there, as saved, goes with the export
  (when (and (eq (pdf-export-kind job) :latex) (pdf-export-copy job))
    (tuatara.io:replace-file (pdf-export-source job)
                             (tuatara.io:call-with-file
                              (pdf-export-copy job)
                              (lambda (fd name size)
                                (tuatara.io:read-fd-octets fd :path name :size-hint size
                                                              :cancel (tuatara.runtime:current-job-cancel))))
                             :private t))
  (setf (pdf-export-step job) "looking through the text")
  ;; names to hide, which the export as Org makes would not hide: refused before anything is written
  (when (and (eq (pdf-export-kind job) :org) (not (pdf-export-enhanced job)) (export-job-looked job))
    ;; in a part exported alone, only its calls: its rope is the part's text
    (let ((macro (only-enhanced-macro (let ((text (if (pdf-export-origins job)
                                                      (pdf-export-rope job)
                                                      (export-job-looked job))))
                                        (if (stringp text) text (tuatara.text:rope-string text)))
                                      (export-job-directory job))))
      (when macro
        (refuse "~a hides text with {{{~a(...)}}}, which only the enhanced export does: M-x ~(~a~)"
                (export-name job) macro (cdr (assoc (pdf-export-then job) *enhanced-commands*))))))
  (unless (export-looked-through-p job (pdf-export-kind job)
                                   (and (eq (pdf-export-kind job) :latex) (pdf-export-source job)))
    (return-from export-work))
  (let* ((tex (if (eq (pdf-export-kind job) :org)
                  (org-to-latex job (or (car (first (pdf-export-engines job))) "xelatex"))
                  (pdf-export-source job)))
         (target (replaced-type (or tex (return-from export-work)) "pdf"))
         (not-tried nil))
    (setf (pdf-export-tex job) tex)
    (when (eq (pdf-export-kind job) :org)
      (mark-export-of tex job))
    (when (eq (pdf-export-then job) :latex-only)
      (return-from export-work))
    ;; the working files held in use till the PDF is copied from among them
    (call-with-work-held
     (list (latex-build-place tex))
     (lambda ()
       (loop for ((engine . path) . others) on (engines-for tex (pdf-export-engines job))
             do (multiple-value-bind (made out-of-time) (make-pdf-by job tex engine path target)
                  (when made (return-from export-work))
                  (when out-of-time
                    (setf not-tried (not-tried-words engine (mapcar #'car others)
                                                    (pdf-export-kind job)))
                    (when not-tried (push not-tried (pdf-export-notes job)))
                    (return)))))
     :cancel (tuatara.runtime:job-cancel job))
    ;; the first problem the first program met, where it is in what was written
    (let ((first (first (cdr (assoc (car (last (pdf-export-failed job))) (pdf-export-errors job) :test #'string=)))))
      (refuse "~{~a~^ and ~} failed~@[ (~a)~]~@[; ~a~]~{; ~a~}; *LaTeX errors* has what they said"
              (reverse (pdf-export-failed job)) (and first (error-words job first)) not-tried
              (latex-places-unshown job tex)))))

(defun helpers-failed (job)
  "The names of the programs making JOB's bibliography or index that failed, in order."
  (loop for (program) in (pdf-export-errors job)
        unless (member program (pdf-export-failed job) :test #'string=)
        collect program))

(defun show-latex-errors (job)
  "Show what the programs of JOB that failed said, in *LaTeX errors*, a list
of the problems under the name of the program that met them: each where it
is in the file written (ERROR-PLACE), with the line's text, then the lines
LaTeX printed with it; JOB's notes (a program not installed) above them. The
list is made the list of places \\[next-place] and \\[previous-place] go
through, each problem with a place one of them."
  (let ((org-lines (or (pdf-export-lines job)
                       (coerce (and (pdf-export-text job)
                                    (uiop:split-string (pdf-export-text job) :separator '(#\Newline)))
                               'vector))))
    (multiple-value-bind (pieces entries)
        (entry-lines
         (lambda (put)
           (loop for (engine . errors) in (pdf-export-errors job)
                 do (funcall put "")
                 (funcall put (format nil "~a failed:" engine) :heading (list :engine engine))
                 (dolist (problem errors)
                   (multiple-value-bind (file line) (error-place job problem)
                     ;; one entry, the problem, on each of its lines
                     (let ((entry (list :error file line)))
                       (funcall put
                                (format nil
                                        "  ~@[~a: ~]~a"
                                        (and file (format nil "~a:~d" (tuatara.io:native-file-name file)
                                                          (user-count-number (1- line) :line)))
                                        (getf problem :message))
                                nil entry)
                       ;; the Org line it came from, as written
                       (when (and file (eq (pdf-export-kind job) :org) (equal file (pdf-export-source job)))
                         (funcall put (format nil "    | ~a"
                                              (if (<= 1 line (length org-lines)) (aref org-lines (1- line)) ""))
                                  nil entry))
                       (dolist (context (getf problem :context))
                         (funcall put (format nil "    ~a" context) nil entry))))))))
      (let ((list (set-search-filtering (buffer-in-mode "*LaTeX errors*" 'latex-errors-mode)
                                        :nouns "errors" :heading (lambda (entry) (eq (first entry) :engine)))))
        ;; the lines the errors are on are quoted
        (tuatara.io:keep-text-as list (tuatara.runtime:job-buffer job))
        (render-pieces list (cons (format nil "Making a PDF of ~a~@[, written as LaTeX in ~a~]~%~{~a~%~}"
                                          (abbreviated-path (pdf-export-source job))
                                          (and (eq (pdf-export-kind job) :org) (pdf-export-tex job)
                                               (abbreviated-path (pdf-export-tex job)))
                                          (pdf-export-notes job))
                                  pieces)
                       :entries entries :first-line (1+ (length (pdf-export-notes job))) :point :start)
        (use-places (entry-places list))
        (display-buffer list)))))

(defun show-exported-pdf (pdf)
  "Show PDF in its view where the rule for :exported buffers puts it (beside,
or alone on a narrow screen), the focus staying where it is."
  (pdf-view-visit pdf (lambda (buffer)
                        (setf (buffer-kind buffer) :exported)
                        (display-buffer buffer))))

(defun pdf-written-words (job)
  "What is said once JOB has made its PDF: where it is, the program that made
it and those that failed before it, how long it took, the characters no font
has, the bibliography or index programs that failed, and where the PDF went."
  (let ((helpers (helpers-failed job)))
    (format nil "Wrote ~a (~a~@[; ~{~a~^ and ~} failed~]) in ~a~@[; ~a~]~:[~*~;; ~:*~{~a~^ and ~} failed: *LaTeX ~
errors* has what ~[~;it~:;they~] said~]~@[~a~]"
            (abbreviated-path (pdf-export-pdf job))
            (pdf-export-engine job)
            (reverse (pdf-export-failed job))
            (duration-words (tuatara.runtime:seconds-since (pdf-export-started job)))
            (missing-characters-words job)
            helpers (length helpers) (delivered-words job))))

(defmethod tuatara.runtime:job-take-in ((job pdf-export))
  "Say how the export went: the LaTeX written for an export to LaTeX alone;
else read again the views of the PDF open, show or open the PDF as asked,
show what the programs said when none made it."
  (let ((pdf (pdf-export-pdf job)))
    ;; a hidden text found shown elsewhere before anything was made: asked about now
    (when (export-asked-again job (if (eq (pdf-export-then job) :latex-only) "the LaTeX" "the PDF"))
      (return-from tuatara.runtime:job-take-in))
    (when (eq (pdf-export-status job) :done)
      (setf (pdf-export-notes job) (kept-pictures-logged (pdf-export-notes job))))
    ;; an export to LaTeX alone is done once the LaTeX is written
    (when (and (eq (pdf-export-status job) :done) (eq (pdf-export-then job) :latex-only))
      (message "Wrote ~a~@[; ~a~]~@[~a~]" (abbreviated-path (pdf-export-tex job)) (missing-characters-words job)
               (delivered-words job))
      (return-from tuatara.runtime:job-take-in))
    (case (pdf-export-status job)
      (:done
       (dolist (buffer (copy-list *pdf-views*))
         (let ((view (pdf-view-of buffer)))
           (when (and view (equal (pdf-view-path view) pdf))
             (pdf-view-reload buffer))))
       (let ((helpers (helpers-failed job)))
         (message "~a" (pdf-written-words job))
         (case (pdf-export-then job)
           (:view (show-exported-pdf pdf))
           (:outside (open-externally-file pdf)))
         (when (pdf-export-after job)
           (funcall (pdf-export-after job) job))
         (when helpers
           (show-latex-errors job))))
      (:stopped (message "~a" (tuatara.runtime:job-ending-words job)))
      (:failed
       (message "~a" (tuatara.runtime:job-ending-words job))
       (when (pdf-export-errors job)
         (show-latex-errors job))))))

;;; The commands

(defun export-kind (buffer)
  "What BUFFER's file is to be exported as, by its major mode: :ORG or :LATEX; NIL for neither."
  (cond ((buffer-mode-named-p buffer 'org-mode) :org)
        ((buffer-mode-named-p buffer 'latex-mode) :latex)))

(defun export-place (buffer)
  "Where the export of BUFFER is made, as three values: the path standing for
its file, beside which the export writes; where what it makes goes once made
\(EXPORT-JOB-DELIVERY); and the copy here of a file on another machine, which a
LaTeX export copies to the first path once the file is saved (PDF-EXPORT-COPY).
For a file here, its own path, NIL and NIL. For a file on another machine it
asks: a directory here, asked for, or beside the file on its machine; the
export is then made in a directory of its own in the cache, never beside the
copy read from there, and what it makes is copied or sent there
\(DELIVER-EXPORT)."
  (let ((file (tuatara.io:native (tuatara.io:expand-path (tuatara.buffer:buffer-file buffer))))
        (there (buffer-remote-name buffer)))
    (if (null there)
        (values file nil)
        (let* ((key (tuatara.command:read-key-choice
                     (format nil "Export ~a to" (tuatara.io:native-file-name there))
                     '(("h" . "a directory here, asked for") ("t" . "beside it, on its machine"))))
               (delivery (if (string= key "t")
                             (tuatara.io:slash-ended (remote-parent-name there))
                             (tuatara.io:slash-ended
                              (tuatara.io:native (tuatara.io:expand-path
                                                  (read-directory-path "Export to directory: " :writing t))))))
               (made (tuatara.io:path-join (new-private-directory (private-cache-directory "export/"))
                                           (tuatara.io:native-file-name there))))
          (values made delivery file)))))

(defun remote-parent-name (name)
  "The directory holding NAME, a file on another machine (/ssh:HOST:/path), as
such a name."
  (subseq name 0 (1+ (position #\/ name :from-end t))))

(defparameter *export-of-mark* "user.tuatara.export-of"
  "The extended attribute a file an export made carries, naming the file it was
made of and the file it is on (EXPORT-MARK), so that the next export of that
file writes over it unasked.")

(defun export-note-name (buffer)
  "The name of the file BUFFER visits as you know it, which what its export
makes is marked as made of (MARK-EXPORT-OF): a native name here, or
/ssh:HOST:/path for a copy of a file on another machine."
  (or (buffer-remote-name buffer) (tuatara.io:native (tuatara.io:expand-path (tuatara.buffer:buffer-file buffer)))))

(defun export-mark (path of)
  "The mark (*EXPORT-OF-MARK*) of the file at PATH, never followed through a
symbolic link, made of the file named OF: OF, then the device and inode of
PATH, so that a mark copied with the file to another place (cp -a, tar
--xattrs, rsync -X) is not taken for one. NIL when nothing is at PATH."
  (let ((stamp (tuatara.io:path-stamp path :follow nil :failure nil)))
    (and stamp (format nil "~a~%~d:~d" of (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)))))

(defun mark-export-of (path job)
  "Mark PATH, a file JOB, an export, made, as made of its file
\(EXPORT-JOB-OF), where the file system allows: a file system with no
extended attributes keeps no mark, and that export is then asked about each
time (EXPORT-TARGET-ALLOWED-P)."
  (let ((mark (export-mark path (export-job-of job))))
    (when mark
      (ignoring-errors-reported ("marking ~a as made of ~a" path (export-job-of job))
        (tuatara.io:set-path-xattr path *export-of-mark* mark)))))

(defun export-of-p (path of)
  "True when PATH, a file here, is one an export of the file named OF made
and marked (MARK-EXPORT-OF), and is still the file it marked. A mark is not
proof: anyone who may write in PATH's directory can put a file marked so
there, as anyone who may write there can write over the file."
  (let ((mark (export-mark path of)))
    (and mark
         (equal (ignoring-errors-reported ("reading the marks of ~a" path)
                  (tuatara.io:path-xattr-value path *export-of-mark*))
                mark))))

(defun delivered-name (delivery path)
  "Where the file at PATH, made by an export, goes when it is delivered to
DELIVERY (EXPORT-JOB-DELIVERY), a directory: there, under the name it has."
  (concatenate 'string delivery (tuatara.io:native-file-name path)))

(defun deliver-export (job paths)
  "Copy each of PATHS, files JOB made, to its DELIVERY (EXPORT-JOB-DELIVERY):
into a directory here, marked as made of JOB's file (MARK-EXPORT-OF), or sent
to the file's machine (REMOTE-SEND-FILE), over a file of that name; nothing
for an export made beside its file. On JOB's own thread. The places they
went are kept (EXPORT-JOB-DELIVERED)."
  (let ((delivery (export-job-delivery job)))
    (when delivery
      (dolist (path paths)
        (when (tuatara.io:path-stamp path)
          (let* ((to (delivered-name delivery path))
                 (refusal (evidence-refusal "export to" to)))
            (when refusal (refuse "~a" refusal))
            (if (remote-name-p delivery)
                (remote-send-file path to)
                (progn (put-copy path to)
                       (mark-export-of to job)))
            (push to (export-job-delivered job))))))))

(defun delivered-words (job)
  "Where what JOB made went (DELIVER-EXPORT), as words to follow what is said
of it, "; sent to /ssh:box:/srv/a.pdf"; NIL when it stays where it was made."
  (let ((delivered (reverse (export-job-delivered job))))
    (and delivered (format nil "; ~:[copied~;sent~] to ~{~a~^ and ~}" (remote-name-p (first delivered))
                           (mapcar #'abbreviated-path delivered)))))

(defun note-directory (buffer)
  "The directory of BUFFER's file (BUFFER-DIRECTORY), or NIL for a buffer of no file."
  (and (tuatara.buffer:buffer-file buffer) (buffer-directory buffer)))

(defun only-enhanced-macro (text &optional directory)
  "The name of a macro of TEXT, an Org document, that only the enhanced export
knows, redact or protect (*ORG-HIDING-MACROS*), used with no #+MACRO: line
for it, its setup files' read too (DIRECTORY the note's directory), as written;
NIL when none."
  (let ((defined nil) (read nil))
    (map-org-hiding-calls (lambda (start end name from to)
                            (declare (ignore start end from to))
                            (unless read
                              (setf defined (with-org-note-keywords (text directory) (org-macro-definitions)) read t))
                            (unless (assoc name defined :test #'string-equal)
                              (return-from only-enhanced-macro name)))
                          text)
    nil))

(defparameter *org-content-keywords*
  '("LATEX" "HTML" "ODT" "DOCX" "ASCII" "BEAMER" "MAN" "MD" "TEXINFO" "TOC" "INCLUDE" "PRINT_BIBLIOGRAPHY")
  "The keywords that write something where they stand, and set nothing for the
rest of the note.")

(defun refuse-cut-mark (text line-of first last)
  "Refuse the export of the lines FIRST to LAST of TEXT, an Org note, alone when a
macro call is begun before them and ended in them, or begun in them and ended after:
cut in two, it would hide nothing. LINE-OF gives the line of a character."
  (map-org-hiding-calls
   (lambda (start end name from to)
     (let ((begins (funcall line-of start)) (ends (funcall line-of (1- end))))
       (when (and (/= begins ends)
                  (or (< begins first (1+ ends)) (< begins (1+ last) (1+ ends)))
                  (not (search "{{{" text :start2 from :end2 to))
                  (not (cl-ppcre:scan "\\n[ \\t]*\\n" text :start from :end to)))
         (refuse "{{{~a(...)}}} on line ~d goes on past the part to export: its text would be printed, not hidden; ~
                  not exported"
                 name (user-count-number begins :line)))))
   text :hiding-p #'identity))

(defun org-export-part (buffer scope)
  "The part of BUFFER, an Org buffer, to export alone for SCOPE, :SELECTION
\(the lines the selection is on) or :SUBTREE (the subtree at point, its headline
the title, its EXPORT_TITLE, EXPORT_FILE_NAME and EXPORT_OPTIONS properties used), as
four values: its text, the document's keyword lines that set something put before it
\(not those of *ORG-CONTENT-KEYWORDS*, whose text is of another place), as whole
lines of the file. The line of the file each of its lines comes from, a vector. The
file's lines. And words for it (the subtree \"Findings\"). NIL when there is no
such part (no headline at point)."
  (let ((parse (org-buffer-parse buffer)))
    (let* ((tree (org-parse-tree parse))
           (text (org-parse-text parse))
           (lines (coerce (uiop:split-string text :separator '(#\Newline)) 'vector))
           (starts (text-line-starts text))
           (line-of (lambda (position) (tuatara.runtime:last-index-at-or-before starts position)))
           ;; at the very end of the text, its last character's headline
           (point (min (org-parse-point parse) (max 0 (1- (length text)))))
           (headline (and (eq scope :subtree) (org-current-headline tree point)))
           (range (ecase scope
                    (:selection (multiple-value-bind (start end) (selection-range)
                                  (and start (cons (org-parse-char parse start)
                                                   (org-parse-char parse (max start (1- end)))))))
                    (:subtree (and headline
                                   (let ((begin (org-node-begin headline)))
                                     (cons begin (max begin (1- (- (org-node-end headline)
                                                                   (org-node-post-blank headline)))))))))))
      (when range
        (let* ((first (funcall line-of (car range)))
               (last (max first (funcall line-of (cdr range))))
               (kept '()) (origins '()))
          (refuse-cut-mark text line-of first last)
          (flet ((keep (line text) (push text kept) (push (1+ line) origins)))
            ;; the document's keywords, but for its title when the subtree gives one
            (org-walk-tree tree (lambda (node)
                                  (when (and (eq (org-node-type node) 'keyword)
                                             (not (and headline (string-equal (org-property node :key) "TITLE")))
                                             (not (member (org-property node :key) *org-content-keywords*
                                                          :test #'string-equal))
                                             (not (<= first (funcall line-of (org-node-begin node)) last)))
                                    (let ((line (funcall line-of (org-node-begin node))))
                                      (keep line (aref lines line))))))
            (when headline
              (let ((line (funcall line-of (org-node-begin headline))))
                (keep line (format nil "#+title: ~a" (or (org-headline-property headline "EXPORT_TITLE")
                                                         (org-property headline :raw-value))))
                (let ((name (org-headline-property headline "EXPORT_FILE_NAME")))
                  (when name (keep line (format nil "#+export_file_name: ~a" name))))
                ;; after the document's own, so that they win
                (let ((options (org-headline-property headline "EXPORT_OPTIONS")))
                  (when options (keep line (format nil "#+options: ~a" options))))))
            (loop for line from first to last do (keep line (aref lines line))))
          (values (format nil "~{~a~%~}" (reverse kept))
                  (coerce (reverse origins) 'simple-vector)
                  lines
                  (if headline
                      (format nil "the subtree \"~a\"" (org-property headline :raw-value))
                      "the selection")))))))

(defun export-refused-p (buffer &key wrong-kind running)
  "True, having said why, when BUFFER is not to be exported now. Looked at in
turn: opened safely; WRONG-KIND, the words to say when it is not of a kind
the export takes; no file yet; RUNNING, the words to say when an export of it
is running already."
  (let ((name (tuatara.buffer:buffer-name buffer)))
    ;; a file opened safely has no major mode: said as what it is, before its kind
    (cond ((tuatara.io:safe-visit-p buffer)
           (message "~a was opened safely: exporting would run what it says (~a)" name (end-safe-visit-words buffer)))
          (wrong-kind (message "~a" wrong-kind))
          ((null (tuatara.buffer:buffer-file buffer)) (message "~a has no file yet: save it first" name))
          (running (message "~a" running))
          (t (return-from export-refused-p nil)))
    t))

(defparameter *export-kept-directories*
  '(latex-templates-directory docx-templates-directory odt-templates-directory note-templates-directory
    logos-directories)
  "Functions giving the directories of yours an export never writes in unasked, each one
or a list of them (EXPORT-KEPT-PLACES).")

(defun export-kept-places ()
  "The directories of yours an export never writes in unasked, as a list: what
each of *EXPORT-KEPT-DIRECTORIES* gives now."
  (mapcan (lambda (f) (copy-list (alexandria:ensure-list (funcall f)))) *export-kept-directories*))

(defun export-target-allowed-p (buffer types &key text source delivery)
  "True when exporting BUFFER's Org note, or TEXT, the part of it exported, may
write its files of TYPES (endings, pdf or docx), made beside SOURCE (BUFFER's
file unless given; for a file on another machine, the path EXPORT-PLACE gives)
and then, with DELIVERY, copied there (EXPORT-JOB-DELIVERY). It asks first when
#+EXPORT_FILE_NAME puts them outside SOURCE's directory and the directories in
it (links followed), or in your templates or logos directories
\(*EXPORT-KEPT-DIRECTORIES*), writing over a file there already or not. A
file it names in that directory or below is written over unasked: naming it
there is saying to. In a DELIVERY here, it asks before a file of that name no
export of the note made (EXPORT-OF-P) is written over. With DELIVERY a
directory on that machine, it asks when #+EXPORT_FILE_NAME gives them another
name than the note's. A note opened from an encrypted file is exported only
when you say so: what the export writes is not encrypted. Never into an
evidence directory (*EVIDENCE-DIRECTORIES*), where it is made or copied to:
NIL then, and as a second value the words saying why (EVIDENCE-REFUSAL)."
  (unless (decrypted-text-allowed-p
           (decrypted-source-name buffer) nil
           :prompt "Export it all the same?"
           :details (list (format nil "~a is encrypted, but its export and what is made for it are not."
                                  (tuatara.buffer:buffer-name buffer))))
    (return-from export-target-allowed-p nil))
  (let* ((file (or source (tuatara.io:native (tuatara.io:expand-path (tuatara.buffer:buffer-file buffer)))))
         (of (export-note-name buffer))
         (named (and (eq (export-kind buffer) :org)
                     (ignoring-errors-reported ("naming the export of ~a" file)
                       (org-export-file-name (or text (tuatara.buffer:buffer-text buffer)) file))))
         ;; where the files are written here, and for a delivery here where they are copied to
         (made (mapcar (lambda (type) (replaced-type (or named file) type)) types))
         (there (and delivery (remote-name-p delivery)))
         (copied (and delivery (not there) (mapcar (lambda (path) (delivered-name delivery path)) made)))
         (kept (export-kept-places))
         ;; links followed: a directory in the note's that is a link to elsewhere is elsewhere
         (outside (and named
                       (notevery (lambda (path)
                                   (and (tuatara.io:really-within-p path (tuatara.io:parent-path file))
                                        (not (tuatara.io:path-in-directories-p path kept))))
                                 made)))
         ;; on another machine nothing is looked at from here: another name than the note's may be another file
         (renamed (and there named (string/= (tuatara.io:native-file-name (replaced-type named "org"))
                                             (tuatara.io:native-file-name (replaced-type file "org")))))
         ;; a file there already: outside, any; in the delivery here, one no export of the note made
         (existing (find-if (lambda (path) (tuatara.io:path-stamp path))
                            (append (and outside made)
                                    (remove-if (lambda (path) (export-of-p path of)) copied))))
         (refusal (some (lambda (path) (evidence-refusal "export to" path)) (append made copied))))
    (when refusal
      (return-from export-target-allowed-p (values nil refusal)))
    (or (not (or outside existing renamed))
        (let ((target (cond (existing (abbreviated-path existing))
                            (outside (abbreviated-path (first made)))
                            (t (delivered-name delivery (first made))))))
          (yes-or-no-p* (format nil "Export to ~a?" target)
                        :details (list (cond (outside
                                              (format nil "#+EXPORT_FILE_NAME writes ~:[~;over ~]~a, outside the ~
                                                           note's directory or in your templates or logos directories."
                                                      existing target))
                                             (renamed
                                              (format nil "#+EXPORT_FILE_NAME sends ~a to the note's machine, over a ~
                                                           file of that name there."
                                                      target))
                                             (t
                                              (format nil "The export is copied over ~a, a file no export of the ~
                                                           note made."
                                                      target)))))))))

(defun export-target-refused-p (buffer types text source delivery)
  "True, having said why, when exporting BUFFER, or TEXT, the part of it
exported, may not write its files of TYPES beside SOURCE, delivered to
DELIVERY (EXPORT-TARGET-ALLOWED-P). For a file on another machine, the
directory EXPORT-PLACE made for its export is taken away then, and when a
question is left with \\[keyboard-quit]."
  (let ((allowed nil) (why nil))
    (unwind-protect
         (setf (values allowed why)
               (handler-case (progn (when (and source (not (remote-name-p source)))
                                      (tuatara.io:ask-before-writing source "export to"))
                                    (export-target-allowed-p buffer types :text text :source source
                                                                          :delivery delivery))
                 (tuatara.io:writing-refused (e) (values nil e))))
      (when (and delivery (not allowed))
        (delete-private-directory (tuatara.io:parent-path source))))
    (unless allowed
      (message "Not exported~@[: ~a~]" why)
      t)))

(defun latex-export-refusal (buffer kind then)
  "Why BUFFER, a file of KIND (EXPORT-KIND), is not to be made into a PDF now
\(or with THEN :LATEX-ONLY, into LaTeX), as EXPORT-REFUSED-P has it, said;
or, saying so, that no program here makes PDFs, or that LaTeX may not run
without the sandbox. Two values: true when refused, and else the LaTeX
programs found (LATEX-ENGINES-FOUND) and how they may run
\(LATEX-UNCONFINED-ALLOWED-P), as a list."
  (let* ((name (tuatara.buffer:buffer-name buffer))
         (running (find-if #'pdf-export-p (jobs-of buffer :running t)))
         (pdf (not (eq then :latex-only))))
    (when (export-refused-p buffer
                            :wrong-kind (and (null kind)
                                             (format nil "~a is neither an Org nor a LaTeX file: nothing to export"
                                                     name))
                            :running (and running (format nil "~a is being ~(~a~) already (~a)" name
                                                          (if (eq kind :latex) "compiled" "exported")
                                                          (pdf-export-step running))))
      (return-from latex-export-refusal t))
    (let ((engines (latex-engines-found)))
      (cond ((and pdf (null engines))
             (message "No program makes PDFs here: none of ~{~a~^, ~} was found on the PATH or in TeX Live's ~
directories (install TeX Live, or give their paths in *latex-engines*)"
                      (latex-engine-names))
             t)
            (t (multiple-value-bind (allowed why)
                   (if pdf (latex-unconfined-allowed-p (tuatara.buffer:buffer-file buffer)) t)
                 (if allowed
                     (values nil (list engines allowed))
                     (progn (message "Not exported: ~a" why)
                            t))))))))

(defun export-scope-part (buffer kind)
  "The part of BUFFER, a file of KIND, exported alone: for an Org note, the
lines the selection is on, or with \\[universal-argument] the subtree at point
\(ORG-EXPORT-PART). Five values: the scope, :SELECTION, :SUBTREE or NIL for
the whole file, then the part's text, its origins, the file's lines (a
vector) and its words, as ORG-EXPORT-PART gives them."
  (let ((scope (and (eq kind :org)
                    (cond ((region-active-p buffer) :selection)
                          ((prefix-argument) :subtree)))))
    (if (null scope)
        (values nil nil nil nil nil)
        (multiple-value-bind (part origins lines words) (org-export-part buffer scope)
          (values scope part origins lines words)))))

(defun latex-export-job (buffer kind then enhanced after engines allowed)
  "The export of BUFFER, a file of KIND, to do THEN with (PDF-EXPORT), ENHANCED
and AFTER as START-LATEX-EXPORT takes them, ENGINES and ALLOWED as
LATEX-EXPORT-REFUSAL gives them; or NIL, having said why: a LaTeX file not
saved, no headline for a subtree asked for, a target refused
\(EXPORT-TARGET-REFUSED-P). A LaTeX file with changes is saved first; the
text of an Org note is taken as it is in the buffer, and looked through in
the job (EXPORT-LOOKED-THROUGH-P)."
  (let ((name (tuatara.buffer:buffer-name buffer)))
    ;; an Org buffer is written as LaTeX as it is; a LaTeX file is read from disk, so saved first
    (when (and (eq kind :latex) (tuatara.buffer:buffer-modified-p buffer))
      (save-buffer-with-care buffer))
    (let ((save (and (eq kind :latex) (tuatara.io:save-of buffer))))
      (if (and (eq kind :latex) (tuatara.buffer:buffer-modified-p buffer) (null save))
          (progn (message "Not exported: ~a has changes not saved" name) nil)
          ;; a part alone: its text, and where each of its lines is in the file
          (multiple-value-bind (scope part origins lines words) (export-scope-part buffer kind)
            (cond ((and scope (null part)) (message "There is no headline here to export the subtree of") nil)
                  (t (multiple-value-bind (source delivery copy) (export-place buffer)
                       ;; where the part says it is written: its headline's EXPORT_FILE_NAME too
                       (unless (export-target-refused-p buffer (if (eq kind :org) '("tex" "pdf") '("pdf")) part
                                                        source delivery)
                         (let* ((text (tuatara.buffer:buffer-text buffer))
                                (job (make-pdf-export buffer source kind then save (and (eq kind :org) text) enhanced)))
                           (setf (export-job-delivery job) delivery
                                 (export-job-of job) (export-note-name buffer)
                                 (pdf-export-copy job) copy
                                 (pdf-export-after job) after
                                 (pdf-export-engines job) engines
                                 (pdf-export-unconfined job) (eq allowed :unconfined)
                                 (export-job-directory job) (note-directory buffer)
                                 ;; a LaTeX file is looked through as the program will read it, on disk
                                 (export-job-looked job) (if (eq kind :latex) :file text))
                           (setf (export-job-again job) (pdf-export-starter job))
                           (when part
                             (setf (pdf-export-rope job) part (pdf-export-origins job) origins
                                   (pdf-export-lines job) lines (pdf-export-part job) words))
                           job))))))))))

(defun pdf-export-starter (job)
  "A function that starts JOB, a PDF-EXPORT, again with what you said yes to (its
AGREED)."
  (lambda (agreed) (launch-pdf-export (pdf-export-anew job agreed))))

(defun pdf-export-anew (job agreed)
  "A PDF-EXPORT to make what JOB was asked to make, AGREED what you said yes to."
  (let ((again (make-pdf-export (tuatara.runtime:job-buffer job) (pdf-export-source job) (pdf-export-kind job)
                                (pdf-export-then job) (pdf-export-save job) (pdf-export-rope job)
                                (pdf-export-enhanced job))))
    (setf (pdf-export-after again) (pdf-export-after job)
          (pdf-export-engines again) (pdf-export-engines job)
          (pdf-export-unconfined again) (pdf-export-unconfined job)
          (pdf-export-origins again) (pdf-export-origins job)
          (pdf-export-lines again) (pdf-export-lines job)
          (pdf-export-part again) (pdf-export-part job)
          (export-job-directory again) (export-job-directory job)
          (export-job-delivery again) (export-job-delivery job)
          (export-job-of again) (export-job-of job)
          (export-job-agreed again) agreed
          (export-job-spans again) (export-job-spans job)
          (export-job-again again) (pdf-export-starter again)
          (pdf-export-copy again) (pdf-export-copy job)
          ;; for a LaTeX file, the text looked through, which the file on disk must still hold
          (export-job-looked again) (and (eq (pdf-export-kind job) :latex) (export-job-looked job)))
    again))

(defun pdf-export-made (job)
  "The files JOB, a PDF-EXPORT, made: the LaTeX written from an Org note and the
PDF, those it has; never the LaTeX file it was asked to make a PDF of."
  (remove nil (list (and (eq (pdf-export-kind job) :org) (pdf-export-tex job)) (pdf-export-pdf job))))

(defun launch-pdf-export (job)
  "Start JOB, a PDF-EXPORT, in the background, and say so."
  (tuatara.runtime:start-job-thread
   job (let ((work (tuatara.runtime:carry-settings *latex-carried-settings* #'export-work)))
         (lambda (job)
           (funcall work job)
           (deliver-export job (pdf-export-made job))))
   :name "tuatara export"
   :details (format nil "~(~a~), then ~(~a~)~:[~;, enhanced~]"
                    (pdf-export-kind job) (pdf-export-then job) (pdf-export-enhanced job)))
  (message "~a ~@[~a of ~]~a to ~a..." (export-doing (pdf-export-kind job)) (pdf-export-part job)
           (tuatara.buffer:buffer-name (tuatara.runtime:job-buffer job)) (export-target-words job)))

(defun start-latex-export (then &key enhanced after)
  "Start making a PDF of the current buffer's Org text, or of its LaTeX file,
saved first when it has changes, and then do THEN with it (PDF-EXPORT), with
ENHANCED Tuatara's own improvements on Org's LaTeX (Org files only), and call
AFTER, when given, with the job once the PDF is made; or say why not."
  (let* ((buffer (current-buffer))
         (kind (export-kind buffer)))
    (multiple-value-bind (refused found) (latex-export-refusal buffer kind then)
      (unless refused
        (let ((job (latex-export-job buffer kind then enhanced after (first found) (second found))))
          (when job (launch-pdf-export job)))))))

(define-command org-export-latex-pdf (:cursors :once)
  "Make the Org file of the current buffer into a PDF beside it, in the
background: the plain export, the note set as standard LaTeX sets it, with
no template or layout of Tuatara's own. The buffer is written as
LaTeX first, as it is in the buffer, beside its file (or where its
#+export_file_name says), with its #+setupfile, #+latex_header, #+options
and the rest; its code blocks are never run. The LaTeX is made into a PDF by
xelatex, or by lualatex when xelatex fails (*latex-engines*), run as often as
its cross-references need. Their working files are kept apart, so the
directory gets only the .tex and the .pdf. When no program makes it,
*LaTeX errors* shows what they said, each error at the line of your file it
comes from, \\<latex-errors-mode>\\[list-visit] there showing that line. A
view of the PDF already open is read again; the PDF is not shown otherwise:
\\[org-export-latex-pdf-buffer] shows it, \\[org-export-latex-pdf-externally] opens it
in the desktop's program. \\[org-export-latex-pdf-enhanced] makes it with
Tuatara's own improvements. With text selected, only the
lines it is on are exported, under the document's keywords; with
\\[universal-argument] first, only the subtree at point, its headline the
title (or its EXPORT_TITLE property), its EXPORT_FILE_NAME property, when it
has one, naming the file."
  (start-latex-export :file))

(define-command org-export-latex-pdf-buffer (:cursors :once)
  "Make the Org file of the current buffer into a PDF beside it, as
\\[org-export-latex-pdf] does, and show the PDF: down the right side of the
screen when it is wide enough (*split-width-threshold* columns), else alone
on it. The focus stays in the file, and making it again reads the PDF shown
again, at the same page. Where it shows is the rule for :exported buffers:
\(place-buffers :exported :right-or-alone) as standard."
  (start-latex-export :view))

(define-command org-export-latex-pdf-externally (:cursors :once)
  "Make the Org file of the current buffer into a PDF beside it, as
\\[org-export-latex-pdf] does, and open the PDF in the desktop's program for
PDFs (xdg-open), or the one *open-externally-programs* gives
\"application/pdf\", as \\[open-externally] opens a file: the PDF itself when
it is trusted, else after asking (*untrusted-directories*)."
  (start-latex-export :outside))

(define-command org-export-latex (:cursors :once)
  "Write the Org file of the current buffer as LaTeX beside it (or where its
#+export_file_name says), the plain export with no template or layout of
Tuatara's own, in the background, without making a PDF: the LaTeX file
\\[org-export-latex-pdf] makes its PDF from. No LaTeX program is needed for
it."
  (start-latex-export :latex-only))

(define-command org-export-latex-enhanced (:cursors :once)
  "Write the Org file of the current buffer as LaTeX as
\\[org-export-latex] does, with Tuatara's own improvements (its
#+template, tables that fit, redaction): the LaTeX file
\\[org-export-latex-pdf-enhanced] makes its PDF from."
  (start-latex-export :latex-only :enhanced t))

(define-command org-export-latex-pdf-enhanced (:cursors :once)
  "Make the Org file of the current buffer into a PDF beside it, as
\\[org-export-latex-pdf] does, with Tuatara's own improvements: its
#+template, tables that fit and redaction (\\[org-export-latex-enhanced])."
  (start-latex-export :file :enhanced t))

(define-command org-export-latex-pdf-enhanced-buffer (:cursors :once)
  "Make the Org file of the current buffer into a PDF as
\\[org-export-latex-pdf-enhanced] does, and show it as
\\[org-export-latex-pdf-buffer] shows its PDF."
  (start-latex-export :view :enhanced t))

(define-command org-export-latex-pdf-enhanced-externally (:cursors :once)
  "Make the Org file of the current buffer into a PDF as
\\[org-export-latex-pdf-enhanced] does, and open it in the desktop's program
as \\[org-export-latex-pdf-externally] opens its PDF."
  (start-latex-export :outside :enhanced t))

(define-command latex-export-pdf (:cursors :once)
  "Make the LaTeX file of the current buffer into a PDF beside it, in the
background, saving it first when it has changes, by xelatex, or by lualatex
when xelatex fails (*latex-engines*), or first by the one its first lines name
\(\"% Intended LaTeX compiler: lualatex\", \"%!TEX program = lualatex\"), run as
often as its cross-references need. Their working files are kept apart, so the
directory gets only the .pdf. When no program makes it, *LaTeX errors* shows
what they said, each error at its line, \\<latex-errors-mode>\\[list-visit]
there showing that line. A view of the PDF already open is read again; the PDF
is not shown otherwise: \\[latex-export-pdf-buffer] shows it,
\\[latex-export-pdf-externally] opens it in the desktop's program."
  (start-latex-export :file))

(define-command latex-export-pdf-buffer (:cursors :once)
  "Make the LaTeX file of the current buffer into a PDF beside it, as
\\[latex-export-pdf] does, and show the PDF where and as
\\[org-export-latex-pdf-buffer] shows an Org file's."
  (start-latex-export :view))

(define-command latex-export-pdf-externally (:cursors :once)
  "Make the LaTeX file of the current buffer into a PDF beside it, as
\\[latex-export-pdf] does, and open the PDF in the desktop's program
as \\[org-export-latex-pdf-externally] opens an Org file's."
  (start-latex-export :outside))

(define-command export-template-copy-latex (:cursors :once)
  "Copy a built-in template of the enhanced export, asked for with completion
\(article, its own look, or org, the plain export's document), into your
own templates, ~/.config/tuatara/latex-templates/NAME.tex, and visit it there
to change: from then on #+template: NAME takes your copy. A copy of yours
already there is visited as it is, never written over. In a template,
{{{KEY}}} is where the value of a note's #+KEY: line goes; the template's
first lines say which it takes. A template of your own for another kind of
document (a report) can start from one of these, kept there or anywhere a
note's #+template: names by its path."
  (copy-chosen-own-file (loop for (name . text) in *built-in-latex-templates*
                              collect (make-candidate name :value (list nil (concatenate 'string name ".tex") text)))
                        (list (latex-templates-directory))
                        "export template"))

;;; Word documents and web pages

(defparameter *note-export-formats*
  '((:type "docx" :name "Word document" :article "a" :writer org-docx-document)
    (:type "odt" :name "OpenDocument text" :article "an" :writer org-odt-document)
    (:type "html" :name "web page" :article "a" :writer org-html-document))
  "What an Org note is written as by Tuatara itself, each a plist: :TYPE, the
ending of the file, :NAME, its name in a sentence after :ARTICLE, and :WRITER,
the function that writes it. The writer takes the note's text and :FILE, its
file, and gives what is written, the file #+EXPORT_FILE_NAME names or NIL, and
what else to say.")

(define-record (note-export (:include export-job) (:constructor make-note-export (buffer text file then format))
                            (:copier nil))
  "An Org note being written as a document for BUFFER, a job (EXPORT-JOB):
TEXT the note's, FILE its file; THEN :FILE or :OUTSIDE (opened in the
desktop's program after); FORMAT, what it is written as; PATH, the file
written; NOTES, what else to say of it."
  (text nil :documentation "The text of the Org note NOTE-EXPORT writes as a document, a rope.")
  (file nil :documentation "The file of the note.")
  (then nil :documentation "What is done after: :FILE or :OUTSIDE (opened in the desktop's program).")
  (format nil :documentation "What the note is written as, one of *NOTE-EXPORT-FORMATS*.")
  (path nil :documentation "The path of the file written.")
  (notes nil :documentation "What else to say of NOTE-EXPORT."))

(defun note-export-words (job)
  "What JOB, a NOTE-EXPORT, writes the note as, with its article: a Word document."
  (format nil "~a ~a" (getf (note-export-format job) :article) (getf (note-export-format job) :name)))

(tuatara.runtime:define-job-words note-export
    :doing (format nil "Writing the ~a" (getf (note-export-format job) :name))
    :description (format nil "Writing ~a as ~a" (tuatara.io:native-file-name (note-export-file job))
                         (note-export-words job))
    :verb (format nil "write the ~a" (getf (note-export-format job) :name))
    :left-words (format nil "no ~a written" (getf (note-export-format job) :name)))

(defmethod tuatara.runtime:job-holds-queue-p ((job note-export))
  "Writing a note as a document holds back no other work on its buffer: it only reads the note."
  nil)

(defmethod tuatara.runtime:job-take-in ((job note-export))
  "Say where the document went and what else there is to say of it; open
it in the desktop's program when asked. A hidden text found shown elsewhere
before it was written is asked about first (EXPORT-ASKED-AGAIN)."
  (case (note-export-status job)
    (:done (let ((path (note-export-path job)))
             (when (export-asked-again job "the document")
               (return-from tuatara.runtime:job-take-in))
             (message "Wrote ~a~{; ~a~}~@[~a~]" (abbreviated-path path)
                      (kept-pictures-logged (note-export-notes job)) (delivered-words job))
             (when (eq (note-export-then job) :outside) (open-externally-file path :also '(:docx :odt)))))
    (t (message "~a" (tuatara.runtime:job-ending-words job)))))

(defun start-note-export (type then)
  "Start writing the current buffer's Org note as a document of TYPE, the ending
of its file (one of *NOTE-EXPORT-FORMATS*), beside it (or where
#+EXPORT_FILE_NAME says), then do THEN with it; or say why not. A text the note
hides shown elsewhere in it is looked for first, in the job
\(EXPORT-LOOKED-THROUGH-P), and nothing is written when one would be in the
document (MADE-WITHOUT-HIDDEN-TEXT)."
  (let* ((buffer (current-buffer))
         (format (find type *note-export-formats* :key (lambda (f) (getf f :type)) :test #'string=))
         (words (format nil "~a ~a" (getf format :article) (getf format :name)))
         (name (tuatara.buffer:buffer-name buffer))
         (org (eq (export-kind buffer) :org)))
    (unless (or (export-refused-p buffer
                                  :wrong-kind (and (not org)
                                                   (format nil "~a is no Org note: nothing to write as ~a" name words))
                                  :running (and (find-if (lambda (job)
                                                           (and (note-export-p job)
                                                                (eq format (note-export-format job))))
                                                         (jobs-of buffer :running t))
                                                (format nil "~a is being written as ~a already" name words))))
      (multiple-value-bind (file delivery) (export-place buffer)
        (unless (export-target-refused-p buffer (list type) nil file delivery)
          (let ((text (tuatara.buffer:buffer-text buffer)))
            (labels ((launch (agreed)
                       (let ((job (make-note-export buffer text file then format)))
                         (setf (export-job-directory job) (note-directory buffer)
                               (export-job-delivery job) delivery
                               (export-job-of job) (export-note-name buffer))
                         (setf (export-job-looked job) text
                               (export-job-agreed job) agreed
                               (export-job-again job) #'launch)
                         (tuatara.runtime:start-job-thread
                          job (lambda (job)
                                (export-looked-through-p job :org)
                                (multiple-value-bind (contents named notes)
                                    (made-without-hidden-text
                                     (lambda (note) (funcall (getf format :writer) note :file (note-export-file job)))
                                     (tuatara.text:rope-string (note-export-text job)) type
                                     :openly (lambda (&rest shown) (apply #'export-openly-agreed-p job shown)))
                                  (when contents
                                    (let ((path (or named (replaced-type (note-export-file job) type))))
                                      (check-export-directory path)
                                      (tuatara.runtime:job-check-stop)
                                      (tuatara.io:replace-file path contents)
                                      (mark-export-of path job)
                                      (setf (note-export-path job) path (note-export-notes job) notes)
                                      (deliver-export job (list path))))))
                          :name (format nil "tuatara ~a export" type))
                         (message "Writing ~a as ~a..." name words))))
              (launch :unasked))))))))

(define-command org-export-docx (:cursors :once)
  "Write the Org note of this buffer as a Word document (.docx) beside it, or
where #+EXPORT_FILE_NAME says (its .docx): read as the enhanced PDF export
reads it, its :EXPORT: drawers' settings and all, what redact hides, and protect
with #+options: protect:t, a black bar, never its text, in the file; in the
background."
  (start-note-export "docx" :file))

(define-command org-export-docx-externally (:cursors :once)
  "Write the Org note of this buffer as a Word document, as \\[org-export-docx]
does, and open it in the desktop's program for Word documents."
  (start-note-export "docx" :outside))

(define-command org-export-odt (:cursors :once)
  "Write the Org note of this buffer as an OpenDocument text (.odt), the kind of
document LibreOffice writes, beside it, or where #+EXPORT_FILE_NAME says (its
.odt): laid out as \\[org-export-docx] lays out a Word document, with the same
numbering, tables, pictures and links, its :EXPORT: drawers' settings and all,
what redact hides, and protect with #+options: protect:t, a black bar, never its
text, in the file. In the look of the OpenDocument half of its #+template:
(~/.config/tuatara/odt-templates/, made by \\[export-template-from-odt]), else
in Tuatara's own. No other program is needed; in the background."
  (start-note-export "odt" :file))

(define-command org-export-odt-externally (:cursors :once)
  "Write the Org note of this buffer as an OpenDocument text, as
\\[org-export-odt] does, and open it in the desktop's program for such texts."
  (start-note-export "odt" :outside))

(define-command org-export-html (:cursors :once)
  "Write the Org note of this buffer as a web page (.html) beside it, or where
#+EXPORT_FILE_NAME says (its .html), one file with its stylesheet inside, in the
Ao theme's colours, light or dark as the reader's system prefers: read as the
enhanced PDF export reads it, what redact hides, and protect with #+options:
protect:t, a black bar, never its text. Every character of the note escaped and
raw HTML left out, so a note from anywhere cannot make the page do anything. In
the background."
  (start-note-export "html" :file))

(define-command org-export-html-externally (:cursors :once)
  "Write the Org note of this buffer as a web page, as \\[org-export-html]
does, and open it in the desktop's program for web pages, after asking when the
file is not trusted (*untrusted-directories*)."
  (start-note-export "html" :outside))

(define-major-mode latex-errors-mode special-mode
  "*LaTeX errors*: what the programs making a PDF said when none made it, or
when the programs making its bibliography or index failed, each error at the
line of your file it comes from, under the name of the program that met it.
\\<latex-errors-mode>\\[list-visit] on an error shows that line in another
window, \\[list-visit-other] the list staying selected; \\[list-next-entry] and
\\[list-previous-entry] go from one error to the next; from anywhere,
\\[next-place] and \\[previous-place] show the next error's line and the one
before; \\[search-filter-regex] narrows the list to the errors whose words
match; \\`q' closes."
  :lighter "LaTeX errors" :interactive nil)

(defmethod entry-place ((mode latex-errors-mode) entry)
  "The file and line the error ENTRY comes from (ERROR-PLACE); NIL for a
line that shows no error, or an error LaTeX said nothing of where it is."
  (destructuring-bind (kind &optional file line) entry
    (and (eq kind :error) file (values file line))))

(defun install-latex-export ()
  "Bind the keys of *LaTeX errors*; offer the commands making PDFs of
Org files in Org buffers, those of LaTeX files in LaTeX buffers; and make
the standard rule of where exported PDFs are shown: down the right side of
the screen when it is wide enough, else alone on it; and offer the checking
and marking of redactions (INSTALL-REDACTIONS), and the showing of a line in
the PDF and back (INSTALL-PDF-SYNC)."
  (entry-list-keys 'latex-errors-mode "*LaTeX errors*")
  (commands-for-mode 'org-mode "Org files" 'org-export-latex 'org-export-latex-enhanced 'org-export-latex-pdf
                     'org-export-latex-pdf-buffer 'org-export-latex-pdf-externally
                     'org-export-latex-pdf-enhanced 'org-export-latex-pdf-enhanced-buffer
                     'org-export-latex-pdf-enhanced-externally 'org-insert-export-drawer 'org-export-docx
                     'org-export-docx-externally 'org-export-odt 'org-export-odt-externally
                     'org-export-html 'org-export-html-externally)
  (commands-for-mode 'latex-mode "LaTeX files" 'latex-export-pdf 'latex-export-pdf-buffer
                     'latex-export-pdf-externally)
  (place-buffers :exported :right-or-alone)
  (install-redactions)
  (install-pdf-sync))
