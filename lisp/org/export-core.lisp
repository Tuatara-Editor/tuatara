;;;; lisp/org/export-core.lisp --- What every export of an Org document shares.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An Org document exported as a PDF (latex.lisp), a Word document
;;;; (docx.lisp) or a web page (html.lisp) is read the same way first. Its
;;;; keywords and options are read, with those of its setup files, which are
;;;; taken only when local and in a directory an export may read. Its macros
;;;; are expanded with what redact and protect hide left out, its drawers kept
;;;; or left out as its options say, and its link targets found. ORG-EXPORT
;;;; records the export in hand. Each export then asks the same questions of
;;;; it here: which headlines are written and numbered, how a table is laid
;;;; out, the text between objects with its quote marks, the title, author
;;;; and the file written. Nothing in the document is run.

(in-package #:tuatara.defaults)

(defvar *org-macro-limit* (* 16 1024 1024)
  "The most characters a note may grow to as its macro calls are put in place
for an export, 16 M: calls that would make a note of a few lines gigabytes
long are past it. The calls past it are left as they are written, and that
is said.")

(define-record (org-export (:constructor make-org-export (text directory file)) (:copier nil))
  "What exporting one Org note knows, as a PDF, a Word document or a web page
alike: the note as parsed, its file, its keywords and options, and what the
export gathers on the way (labels, footnotes, notes to the person, settings)."
  (text nil :documentation "The text of the note ORG-EXPORT exports, as written.")
  (directory nil :documentation "The directory of the file of ORG-EXPORT, or NIL for none.")
  (file nil :documentation "The name of the file of ORG-EXPORT, or NIL for none.")
  (untrusted :unknown
             :documentation "Whether the note of ORG-EXPORT is untrusted (ORG-EXPORT-UNTRUSTED-P), :UNKNOWN until
asked.")
  (keywords '()
            :documentation "The keywords of the note of ORG-EXPORT and of its setup files, each (KEY . VALUE), in
order.")
  (options (make-hash-table :test 'equalp) :documentation "The #+OPTIONS of the note of ORG-EXPORT, as a table.")
  (min-level 1 :documentation "The level of the highest headlines of the note of ORG-EXPORT.")
  (footnotes (make-hash-table :test 'equal)
             :documentation "The footnote definitions of the note of ORG-EXPORT, by label.")
  (labels (make-hash-table :test 'eq)
          :documentation "The label given each node of the note of ORG-EXPORT that is linked to.")
  (counter 0 :documentation "The counter ORG-EXPORT takes new labels from.")
  (kept nil :documentation "The headlines ORG-EXPORT exports when some carry a select tag, NIL for all.")
  (list-ends (make-hash-table :test 'eq)
             :documentation "For each headline whose children ORG-EXPORT writes as a list, the first and the last of
them written, as a cons.")
  (macro-counters (make-hash-table :test 'equal) :documentation "The counters of the n macro of ORG-EXPORT.")
  (tree nil :documentation "The parse tree of the note of ORG-EXPORT.")
  (expansions '()
              :documentation "How each round of macros expanded in ORG-EXPORT moved the text, the last first
\(ORG-EXPORT-ORIGINAL-POSITION).")
  (format :html :documentation "What ORG-EXPORT is written as: :LATEX, :DOCX, :ODT or :HTML.")
  (enhanced nil :documentation "True when ORG-EXPORT applies Tuatara's own improvements on what Org writes.")
  (notes '()
         :documentation "What is said of the note of ORG-EXPORT after it is made, such as a picture not shown, the
latest first.")
  (settings nil :documentation "What the :EXPORT: drawers set in ORG-EXPORT, by node, in the enhanced export.")
  (consumed (make-hash-table :test 'eq)
            :documentation "The nodes ORG-EXPORT has written already as part of another, such as a paragraph beside a
picture.")
  (trusted '()
           :documentation "The texts of the setup files ORG-EXPORT read from trusted directories
\(EXPORT-TRUSTED-PATH-P).")
  (untrusted-files '()
                   :documentation "The paths of the setup files ORG-EXPORT read from directories not trusted
\(EXPORT-TRUSTED-PATH-P), latest first.")
  (refused '()
           :documentation "The names of the pictures the template of ORG-EXPORT asks for that the note names from
where they may not come, left out.")
  (targets nil
           :documentation "What a link inside the note of ORG-EXPORT may lead to, made once (ORG-EXPORT-LINK-TARGETS).")
  (setups (make-hash-table :test 'equal)
          :documentation "The text of each setup file ORG-EXPORT read, by its path, NIL for one that could not be.")
  (hidden '()
          :documentation "Each text ORG-EXPORT wrote a black box for (ORG-EXPORT-REDACTION), the latest first.")
  (lines nil :documentation "The line of the file each line of the text of ORG-EXPORT comes from, a vector, for a
part of a file exported alone; NIL for a whole file.")
  (unread '() :documentation "The setup files the note of ORG-EXPORT names that were not read, as it names them.")
  (macro-room *org-macro-limit*
              :documentation "How many more characters the macro calls of ORG-EXPORT may add, below 0 once they would
pass *ORG-MACRO-LIMIT*.")
  (memos (make-hash-table :test 'eq)
         :documentation "What ORG-EXPORT has worked out from its keywords, by name, each as (KEYWORDS . VALUE),
made again when its keywords change (ORG-EXPORT-PER-KEYWORDS)."))

(defparameter *export-list-styles*
  '(("bullets" :bullet nil nil) ("none" :none nil "no bullets") ("numbers" :decimal "\\arabic{~a}." nil)
    ("letters" :lower-letter "\\alph{~a})" "a") ("Letters" :upper-letter "\\Alph{~a}." "A")
    ("roman" :lower-roman "\\roman{~a}." "i") ("Roman" :upper-roman "\\Roman{~a}." "I"))
  "The styles the style setting of an :EXPORT: drawer gives a list, each
\(WORD KIND LATEX-LABEL SHOWN): the word naming it; how the Word export marks
the items (OFFICE-LIST-KIND); the label LaTeX numbers them with, a format of
the counter's name, NIL for bullets or none; and what the marks look like,
said with the word in help, or NIL.")

(defun export-list-style (word)
  "The entry of *EXPORT-LIST-STYLES* that WORD, a style setting's value, names:
the one written as WORD is, else one in any case (NUMBERS, None); NIL for none."
  (and word (or (assoc word *export-list-styles* :test #'string=)
                (assoc word *export-list-styles* :test #'string-equal))))

(defvar *org-export* nil
  "The ORG-EXPORT of the note being exported: an ORG-LATEX when it is written
as LaTeX.")

(defun org-export-per-keywords (name make &optional (export *org-export*))
  "What MAKE, a function of no arguments, gives for the note EXPORT reads:
worked out once for its keywords and kept under NAME, a symbol, until they
change, so that what the keywords decide is not worked out again for each
headline or character asked about."
  (let ((made (gethash name (org-export-memos export))))
    (if (and made (eq (car made) (org-export-keywords export)))
        (cdr made)
        (cdr (setf (gethash name (org-export-memos export)) (cons (org-export-keywords export) (funcall make)))))))

(defun export-note (format &rest arguments)
  "Say, after the document being exported (*ORG-EXPORT*) is made, FORMAT with
ARGUMENTS, once however often it comes; NIL."
  (when *org-export*
    (let ((said (alexandria:ensure-gethash 'notes-said (org-export-memos *org-export*) (make-hash-table :test 'equal)))
          (words (apply #'format nil format arguments)))
      (unless (gethash words said)
        (setf (gethash words said) t)
        (push words (org-export-notes *org-export*)))))
  nil)

(defun export-note-kept-picture (path shown kinds)
  "Note, once however often the picture is shown (EXPORT-NOTE), that the picture
file at PATH, which the note names as SHOWN, goes into the document or along with it
as it is, when it is one of KINDS and carries data that can tell of a person, a
place or a time (PICTURE-KEPT). Complexity: O(the picture's octets)."
  (let ((looked (alexandria:ensure-gethash 'pictures-looked-at (org-export-memos *org-export*)
                                           (make-hash-table :test 'equal)))
        (name (tuatara.io:native-file-name shown)))
    (unless (gethash path looked)
      (setf (gethash path looked) t)
      (let ((kind (nth-value 1 (file-kind path))) (stamp (tuatara.io:path-stamp path :failure nil)))
        (when (and stamp (member kind kinds))
          (multiple-value-bind (kept words)
              (if (> (tuatara.io:stamp-size stamp) *metadata-largest-read*)
                  (values :unread-pictures (escape-controls name))
                  (picture-kept name (tuatara.io:file-octets path :limit *metadata-largest-read*) kind))
            (when kept (export-note "~a" (kept-name-words kept words)))))))))

(defun kept-pictures-logged (notes)
  "NOTES, what is said of an export (EXPORT-NOTE), with the lines naming the pictures
that carry data of their own put in *Messages*, a line each, and how many there are
said in their place."
  (flet ((kept-p (note) (uiop:string-prefix-p "Kept, " note)))
    (let ((kept (remove-if-not #'kept-p notes)))
      (mapc #'log-message kept)
      (append (remove-if #'kept-p notes)
              (when kept
                (list (format nil "it keeps ~:[~d pictures that may tell of somebody (each~;~
                                   a picture that may tell of somebody (named~] in *Messages*)"
                              (null (rest kept)) (length kept))))))))

(defvar *org-export-text* ""
  "The text whose nodes are being exported: the document's, or a keyword's value.")

(defparameter *org-export-setup-depth* 5
  "How deep setup files may name further setup files.")

;;; Keywords and options

(defun org-export-path (name &optional (directory (and *org-export* (org-export-directory *org-export*))))
  "NAME, a file a note names, as a native path: ~ standing for your home
directory, a relative name taken from DIRECTORY, the directory of the note being
exported when not given, your home directory for a note with no file."
  (tuatara.io:native (tuatara.io:expand-path name :directory (or directory (tuatara.io:home-directory)))))

(defun org-export-found-path (name)
  "NAME, a file a link names, as a native path (ORG-EXPORT-PATH); NAME as it is
written when its place cannot be worked out, said in the debug log."
  (or (ignoring-errors-reported ("finding ~a" name) (org-export-path name))
      name))

(defun org-export-full-name-p (name)
  "True when NAME, a file a link names, is a full name (/..., ~/...) and not
relative to the document."
  (or (uiop:string-prefix-p "/" name) (uiop:string-prefix-p "~" name)))

(defun org-export-file-address (path &key whole)
  "The address a document links to the local file PATH, a link's path, with:
a file:/// address for a full name (ORG-EXPORT-FULL-NAME-P) or with WHOLE,
the name relative to the note taken from its directory (ORG-EXPORT-PATH);
else PATH as it stands, relative to the document, encoded as an address."
  (if (or whole (org-export-full-name-p path))
      (path-uri (org-export-path path))
      (tuatara.io:url-path path)))

(defun org-export-untrusted-p (&optional (export *org-export*))
  "True when the note EXPORT exports is untrusted (UNTRUSTED-PATH-P): its file,
links followed, or for one read by its directory alone that directory; a note
with neither, text of your own, is trusted. Decided once for each export."
  (let ((known (org-export-untrusted export)))
    (if (eq known :unknown)
        (setf (org-export-untrusted export)
              (let ((file (org-export-file export)) (directory (org-export-directory export)))
                (cond (file (untrusted-path-p file))
                      (directory (untrusted-path-p directory)))))
        known)))

(defun export-directory-p (path directory
                           &optional directories (untrusted (and directory (untrusted-path-p directory))))
  "True when the file at PATH (native) stands where an export may take files
from. A trusted document (UNTRUSTED NIL, as standard when DIRECTORY, its
directory, is trusted: UNTRUSTED-PATH-P) may take them from anywhere but an
evidence directory (EVIDENCE-PATH-P), whose files are read only from within
the document's own directory; an untrusted one only from DIRECTORY or a
directory in it, or one of DIRECTORIES, links followed
\(TUATARA.IO:REALLY-WITHIN-P), so that a note given to you cannot have its
export carry your other files into what it makes."
  (or (and directory (tuatara.io:really-within-p path directory))
      (tuatara.io:path-in-directories-p path directories)
      (and (not untrusted) (not (evidence-path-p path :follow t)))))

(defun org-export-directory-p (path)
  "True when PATH (native) stands where the export of the document *ORG-EXPORT*
is writing may take files from: anywhere for a trusted document; for an
untrusted one, its directory or a directory in it, or your note templates'
directory (NOTE-TEMPLATES-DIRECTORY, where the pictures of a template made from
a Word document are), links followed (EXPORT-DIRECTORY-P). With no document
being exported nothing says it is trusted, and it counts as untrusted."
  (export-directory-p path (and *org-export* (org-export-directory *org-export*)) (list (note-templates-directory))
                      (or (null *org-export*) (org-export-untrusted-p))))

(defun org-export-file-allowed-p (path)
  "True when exporting the document *ORG-EXPORT* is writing may take in the
file at PATH (native), it standing where exports take files from
\(ORG-EXPORT-DIRECTORY-P). When it may not, the export says so (ORG-EXPORT-NOTES)
and NIL is returned; a file that does not exist may be named, there being
nothing to take in."
  (or (null (tuatara.io:path-stamp path :failure nil)) ; nothing there to take in
      (org-export-directory-p path)
      (if (and *org-export* (not (org-export-untrusted-p)))
          (export-note "~a: in an evidence directory, so left out of the export" (abbreviated-path path))
          (export-note "~a: outside the note's directory, so left out of the export ~
(the note is untrusted: *untrusted-directories*)"
                       (abbreviated-path path)))))

(define-setting *logos-directory* nil
  "The directory, or directories, of the pictures your templates ask a note for.
This is where the logo a note's #+logo: names is found (LOGOS-DIRECTORIES).
- a directory: that directory.
- a list of directories: those, looked in in order; the first that has the
  picture gives it.
- nil, as standard: logos/ in the configuration directory."
  :values (or (member nil) directory (list-of directory)))

(defun logos-directories ()
  "Where the pictures your templates ask a note for are kept (the logo its
#+logo: names), in the order they are looked in: *LOGOS-DIRECTORY*, or logos/
in the configuration directory (~/.config/tuatara/logos/), each ending in /."
  (if *logos-directory*
      (mapcar (lambda (directory) (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:expand-path directory))))
              (alexandria:ensure-list *logos-directory*))
      (list (tuatara.io:slash-ended (config-path "logos/")))))

(defun logos-picture-path (name)
  "The file NAME, a name alone (logo.png), stands for in your logos directories
\(LOGOS-DIRECTORIES): in the first that has it, else in the first of them."
  (let ((paths (mapcar (lambda (directory) (concatenate 'string directory name)) (logos-directories))))
    (or (find-if #'tuatara.io:path-stamp paths) (first paths))))

(defun template-picture-path (value)
  "The file of the picture a template asks the note for with {{{NAME:path}}},
VALUE what the note's keyword says: a name alone (logo.png) in your logos directories
\(LOGOS-PICTURE-PATH), else a path, read as the note's links are. NIL, said after
the export, for one that is not there, or stands elsewhere than the logos directories
and the directories an export takes files from \(ORG-EXPORT-DIRECTORY-P), so that a
note given to you cannot have your template take in a picture of yours."
  (let* ((name (string-trim " " value))
         (path (if (or (find #\/ name) (uiop:string-prefix-p "~" name))
                   (org-export-path name)
                   (logos-picture-path name))))
    (cond ((not (or (tuatara.io:path-in-directories-p path (logos-directories)) (org-export-directory-p path)))
           (export-note "~a: a picture a template asks for comes from ~{~a~^, ~} or the note's own directory, ~
                         so left out"
                        (abbreviated-path path) (mapcar #'abbreviated-path (logos-directories))))
          ((not (tuatara.io:path-stamp path))
           (export-note "~a: no such picture, so left out" (abbreviated-path path)))
          (t path))))

(defun export-trusted-path-p (path)
  "True when the file at PATH (native) is your own to an export: in your
LaTeX templates' directory, links followed, or trusted (UNTRUSTED-PATH-P)."
  (or (tuatara.io:path-in-directories-p path (list (latex-templates-directory)))
      (not (untrusted-path-p path))))

(defvar *org-files-read* nil
  "While one document is made more than once, to be compared with itself, what was read of
the files it takes in, its setup files and its template, a table: so every making reads
the same, whatever becomes of the files meanwhile. NIL otherwise.")

(defun org-read-once (key read)
  "What READ, a function of no arguments, gives of a file or a directory KEY, a list, says:
as it was read the first time for the document being made (*ORG-FILES-READ*)."
  (if *org-files-read*
      (multiple-value-bind (value known) (gethash key *org-files-read*)
        (if known value (setf (gethash key *org-files-read*) (funcall read))))
      (funcall read)))

(defun org-export-read-setup (value directory)
  "The text of the setup file VALUE names, relative to DIRECTORY, with its
directory as a second value; NIL for one on the network, not readable, or
outside the directories an export may take files from (ORG-EXPORT-FILE-ALLOWED-P)."
  (let ((name (string-trim "\" " value)))
    (unless (or (zerop (length name)) (search "://" name))
      (let ((path (org-read-once
                   (list :setup-path name directory)
                   (lambda ()
                     (let ((path (ignoring-errors-reported ("finding the setup file ~a" name)
                                   (org-export-path name directory))))
                       (and path (eq :regular (tuatara.io:path-kind path)) (org-export-file-allowed-p path) path))))))
        (when path
          (let ((text (org-export-setup-text path)))
            (and text (values text (tuatara.io:parent-path path) path))))))))

(defun org-export-setup-text (path)
  "The text of the setup file at PATH (native), read once for the document
being exported: NIL when it cannot be read, or when it is larger than
*ORG-FILE-READ-LIMIT* octets, which is said."
  (let ((setups (and *org-export* (org-export-setups *org-export*))))
    (multiple-value-bind (text known) (if setups (gethash path setups) (values nil nil))
      (if known
          text
          (let ((text (flet ((too-large (name size)
                               (declare (ignore name size))
                               (export-note "~a: a setup file larger than ~a, so not read"
                                            (abbreviated-path path) (octets-words *org-file-read-limit*))
                               nil))
                        (or (org-export-exchanged-setup path)
                            (org-read-once
                             (list :setup path)
                             (lambda ()
                               (ignoring-errors-reported ("reading the setup file ~a" path)
                                 (tuatara.io:file-text path :limit *org-file-read-limit*
                                                            :too-large #'too-large))))))))
            (when (and text *org-export*)
              (if (export-trusted-path-p path)
                  (push text (org-export-trusted *org-export*))
                  (pushnew path (org-export-untrusted-files *org-export*) :test #'string=)))
            (when setups (setf (gethash path setups) text))
            text)))))

(defun org-export-collect-keywords (tree directory &optional (depth 0) (seen (make-hash-table :test 'equal)))
  "The keywords of TREE, a parsed document whose file is in DIRECTORY, each
(KEY . VALUE) in order, KEY in capitals; a #+SETUPFILE's in its place, the
first time it is named only (SEEN, a table of the setup files taken), so that
setup files naming each other are read once each. One not read is kept among
the UNREAD of *ORG-EXPORT*."
  (let ((found '()))
    (org-walk-tree tree (lambda (node)
                          (when (eq (org-node-type node) 'keyword)
                            (let ((key (org-property node :key)) (value (or (org-property node :value) "")))
                              (if (string-equal key "SETUPFILE")
                                  (multiple-value-bind (text setup-directory path)
                                      (and (< depth *org-export-setup-depth*)
                                           (org-export-read-setup value directory))
                                    (when (and (null text) *org-export*)
                                      (pushnew (string-trim "\" " value) (org-export-unread *org-export*)
                                               :test #'string=))
                                    (when (and text (not (gethash path seen)))
                                      (setf (gethash path seen) t)
                                      (let ((theirs (org-export-collect-keywords (org-parse text) setup-directory
                                                                                 (1+ depth) seen)))
                                        (setf found (revappend theirs found)))))
                                  (push (cons (string-upcase key) value) found))))))
    (nreverse found)))

(defun org-export-keyword (key &optional (export *org-export*))
  "The value of the last #+KEY in the note EXPORT reads, or NIL."
  (cdr (find key (org-export-keywords export) :key #'car :test #'string= :from-end t)))

(defun org-export-keyword-all (key &optional (export *org-export*))
  "The values of every #+KEY in the note EXPORT reads, in order."
  (loop for (k . v) in (org-export-keywords export) when (string= k key) collect v))

(defun org-options-pairs (line)
  "The options an #+OPTIONS: line gives, LINE being what follows the
keyword: each KEY:VALUE as (KEY . VALUE), in order; a value in brackets,
d:(not \"LOGBOOK\"), kept whole."
  (let ((n (length line)) (pairs '()))
    (flet ((word-end (from) (or (position-if #'blank-char-p line :start from) n))
           (list-end (from)
             ;; just past the ) of the list whose ( is at FROM, texts in " " passed over; NIL for none
             (loop with quoted = nil
                   for i from (1+ from) below n
                   for c = (char line i)
                   do (cond ((char= c #\") (setf quoted (not quoted)))
                            (quoted)
                            ((char= c #\() (return nil))
                            ((char= c #\)) (return (1+ i)))))))
      (loop with p = 0
            for start = (position-if-not #'blank-char-p line :start p)
            while start
            do (let* ((end (word-end start))
                      (colon (position #\: line :start start :end end))
                      (from (and colon (< start colon) (< (1+ colon) end) (1+ colon)))
                      (to (and from (or (and (char= (char line from) #\() (list-end from)) end))))
                 (when from (push (cons (subseq line start colon) (subseq line from to)) pairs))
                 (setf p (word-end (or to end))))))
    (nreverse pairs)))

(defun org-export-read-options (export)
  "Fill EXPORT's table of options from its note's #+OPTIONS lines, anew."
  (clrhash (org-export-options export))
  (dolist (line (org-export-keyword-all "OPTIONS" export))
    (loop for (key . value) in (org-options-pairs line)
          do (setf (gethash key (org-export-options export)) value))))

(defparameter *org-option-defaults*
  '(("title" . t) ("author" . t) ("date" . t) ("toc" . t) ("num" . t) ("H" . 3) ("tags" . t) ("todo" . t)
    ("pri" . nil) ("d" . t) ("arch" . headline) ("f" . t) ("e" . t) ("-" . t) ("<" . t) ("\\n" . nil)
    ("^" . "{}") ("redact" . t) ("protect" . nil))
  "What each word of #+OPTIONS: stands for when a note does not give it, each
as (NAME . VALUE): the values ORG-EXPORT-OPTION returns.")

(defparameter *org-default-language* "en"
  "The language of a note with no #+LANGUAGE:, for its PDF and web page.")

(defparameter *docx-default-language* "en-GB"
  "The language a Word document is in when the note's #+LANGUAGE: is not a language's code.")

(defparameter *org-latex-default-class* "article"
  "The LaTeX document class of a note with no #+LATEX_CLASS:.")

(defparameter *org-latex-default-class-options* "[11pt]"
  "The options of the document class of a note with no #+LATEX_CLASS_OPTIONS:.")

(defparameter *org-export-default-exclude-tags* '("noexport")
  "The tags that leave a heading out of an export when the note has no #+EXCLUDE_TAGS:.")

(defun org-option-default (key)
  "What the word KEY of #+OPTIONS: stands for when a note does not give it
\(*ORG-OPTION-DEFAULTS*)."
  (cdr (assoc key *org-option-defaults* :test #'string=)))

(defun org-export-option (key &optional (default (org-option-default key)))
  "The value of the option KEY (#+OPTIONS: KEY:VALUE): T, NIL, a number, or
the word as written; DEFAULT, the option's own (ORG-OPTION-DEFAULT) unless
another is given, when not given."
  (multiple-value-bind (value found) (gethash key (org-export-options *org-export*))
    (if (not found)
        default
        (cond ((string-equal value "t") t)
              ((string-equal value "nil") nil)
              ((whole-number value :digits-only t :most-digits 9))
              (t value)))))

(defun org-export-headline-levels ()
  "How many levels of headlines are written as sections, as #+OPTIONS: H:N
says; 3 when it says nothing. The PDF writes deeper headlines as the items
of a list."
  (let ((h (org-export-option "H")))
    (if (and (integerp h) (plusp h)) h (org-option-default "H"))))

(defun org-export-contents-depth ()
  "How many levels of headlines the table of contents lists, as #+OPTIONS:
toc says: toc:N those of 1 to N stars, counted from the note's highest;
toc:t, or nothing said, as many as are sections (ORG-EXPORT-HEADLINE-LEVELS);
NIL for toc:nil, which leaves the table out."
  (let ((toc (org-export-option "toc")))
    (cond ((null toc) nil)
          ((and (integerp toc) (plusp toc)) toc)
          (t (org-export-headline-levels)))))

;;; Drawers, by #+OPTIONS: d:

(defun org-export-drawer-printed-p (node)
  "True when the export prints the drawer NODE: not an :EXPORT: drawer, which
holds settings; not the :LOGBOOK: unless named; the others as #+OPTIONS: d:
says: t for all, nil for none, a list such as (not \"NOTES\") for all but
those named, (\"NOTES\") for those only."
  (let* ((name (org-property node :drawer-name))
         (value (org-export-option "d"))
         (listed (and (stringp value) (plusp (length value)) (char= (char value 0) #\()
                      (mapcar (lambda (word) (string-trim "\"" word))
                              (tuatara.text:split-words (string-trim "()" value))))))
    (cond ((string-equal name "EXPORT") nil)
          ((null value) nil)
          ((null listed) (not (string-equal name "LOGBOOK")))
          ((string-equal (first listed) "not") (not (member name (rest listed) :test #'string-equal)))
          (t (and (member name listed :test #'string-equal) t)))))

(defun org-export-attributes (node key)
  "NODE's #+ATTR_KEY: line as a plist of keywords and the text after each;
a setting no export uses (ORG-KNOWN-KEYWORD) is left out."
  (let ((line (getf (org-property node :affiliated) (org-known-keyword (format nil "ATTR_~a" key)))))
    (when line
      (loop for (setting . value) in (org-keyword-arguments line)
            for name = (org-known-keyword setting)
            when name
            append (list name value)))))

;;; Macros

(defvar *org-export-expanding* '()
  "The footnotes and macro calls being written, each (KIND . NAME): one met
again within itself (a footnote that refers to itself, macros that call each
other) is written as it is written, not again, never without end.")

(defmacro with-org-export-expanding ((kind name) (&body again) &body body)
  "Run BODY with KIND's NAME among *ORG-EXPORT-EXPANDING*, or AGAIN when it is
there already: being written within itself."
  (let ((key (gensym "KEY")))
    `(let ((,key (cons ,kind ,name)))
       (if (member ,key *org-export-expanding* :test #'equal)
           (progn ,@again)
           (let ((*org-export-expanding* (cons ,key *org-export-expanding*)))
             ,@body)))))

(defun org-export-macro-value (node)
  "What the macro call NODE stands for, as Org text, or NIL for a macro not
known, and NIL for every call once those put in place for the document
would have made it longer than *ORG-MACRO-LIMIT* characters. In the
enhanced export redact and protect are always Tuatara's own
\(ORG-EXPORT-REDACTION); elsewhere a call of them with no #+MACRO: line for it
is an error, never its text printed."
  (let ((room (org-export-macro-room *org-export*)))
    (unless (minusp room)
      (let ((value (%org-export-macro-text node room))
            (growth (- (org-node-begin node) (org-node-written-end node))))
        (when (stringp value) (incf growth (length value)))
        (cond ((null value) nil)
              ((or (eq value :too-long) (> growth room))
               (setf (org-export-macro-room *org-export*) -1)
               (export-note "Macro calls would make the note longer than ~:d characters, ~
so those past that are left as written"
                            *org-macro-limit*)
               nil)
              (t (decf (org-export-macro-room *org-export*) growth)
                 value))))))

(defparameter *org-standard-macros*
  '("title" "author" "date" "email" "keyword" "property" "input-file" "time" "modification-time" "n" "results")
  "The macros Org defines itself, which a note may call with no #+MACRO: line.")

(defun %org-export-macro-text (node left)
  "What the macro call NODE stands for, as ORG-EXPORT-MACRO-VALUE gives it, or
:TOO-LONG when a macro of your own would put more than LEFT characters of
its arguments in."
  (let ((key (org-property node :key))
        (args (mapcar #'org-macro-commas (org-property node :args))))
    (flet ((joined (key) (format nil "~{~a~^ ~}" (org-export-keyword-all key))))
      (cond ((and (org-hiding-kind key) (org-export-enhanced *org-export*))
             ;; the whole of what is inside, commas and all
             (org-export-redaction (org-hiding-kind key)
                                   (string-trim *org-blanks* (org-macro-commas (or (org-property node :inside) "")))))
            ((string= key "title") (joined "TITLE"))
            ((member key '("author" "date" "email") :test #'string=) (or (org-export-keyword (string-upcase key)) ""))
            ((string= key "keyword") (or (org-export-keyword (string-upcase (or (first args) ""))) ""))
            ((string= key "input-file")
             (if (org-export-file *org-export*) (tuatara.io:native-file-name (org-export-file *org-export*)) ""))
            ((string= key "time") (format-time (or (first args) "%Y-%m-%d") (org-now)))
            ((string= key "modification-time")
             (let ((stamp (and (org-export-file *org-export*) (tuatara.io:path-stamp (org-export-file *org-export*)))))
               (format-time (or (first args) "%Y-%m-%d")
                            (if stamp (stamp-modified-time stamp) (org-now)))))
            ((string= key "n")
             (let* ((name (or (first args) ""))
                    (counters (org-export-macro-counters *org-export*)))
               (cond ((equal (second args) "-") (princ-to-string (gethash name counters 0)))
                     ((whole-number (second args) :digits-only t :most-digits 9)
                      (princ-to-string (setf (gethash name counters) (whole-number (second args)))))
                     (t (princ-to-string (incf (gethash name counters 0)))))))
            (t
             (let ((definition (assoc key (org-macro-definitions) :test #'string-equal)))
               (when (and (null definition) (org-hiding-kind key))
                 (refuse (substitute-command-keys "{{{~a(...)}}} hides text only in the enhanced export ~
                                                   (\\[org-export-latex-pdf-enhanced]), or with a #+macro: ~a ~
                                                   line of your own"
                                                  :for-format t)
                         key key))
               (when definition
                 (let ((body (cdr definition)))
                   ;; a value that is code is never run
                   (if (uiop:string-prefix-p "(eval" body)
                       ""
                       (let ((value (cl-ppcre:regex-replace-all "\\$([0-9])" body
                                                                (lambda (match n)
                                                                  (declare (ignore match))
                                                                  ;; $1 the first argument; $0 none
                                                                  (let* ((k (parse-integer n))
                                                                         (argument (or (and (plusp k) (nth (1- k) args))
                                                                                       "")))
                                                                    (if (minusp (decf left (length argument)))
                                                                        ""
                                                                        argument)))
                                                                :simple-calls t)))
                         (cond ((minusp left) :too-long)
                               ;; a mark defined by the note itself, in the export that hides nothing
                               ((org-hiding-kind key) (org-export-let-through (org-hiding-kind key) value))
                               (t value))))))))))))

(defun org-export-redacting-p (kind)
  "True when the text KIND marks, redact or protect, is hidden: redact unless
#+OPTIONS: redact:nil, protect when #+OPTIONS: protect:t."
  (and (org-export-option kind) t))

(defun org-keyword-lines (text)
  "The lines of the Org TEXT, a string or a rope, that begin with #+, and for
each heading a line * alone, which ends a block never closed as the heading
does: enough to read its keywords, the lines that begin and end its blocks
still telling them from what a block holds, the rest never parsed. A rope is
read where it is kept, only those lines copied out of it.
Complexity: O(the length of TEXT)."
  (with-output-to-string (out)
    (if (stringp text)
        (cl-ppcre:do-matches-as-strings (line "(?m)^(?:[ \\t]*#\\+.*$|\\*+ )" text)
          (write-line (if (char= (char line 0) #\*) "* " line) out))
        (let* ((n (tuatara.text:rope-octet-length text))
               (hash -1) (star -1))
          (flet ((next (octet found pos)
                   ;; where OCTET stands from POS on, FOUND where it was found last; N when nowhere
                   (cond ((>= found pos) found)
                         ((>= pos n) n)
                         (t (or (tuatara.text:rope-find-octet text octet :start pos) n)))))
            (loop with pos = 0
                  do (setf hash (next 35 hash pos)
                           star (next 42 star pos))
                     (let ((at (min hash star)))
                       (when (>= at n) (return))
                       (let* ((newline (tuatara.text:rope-find-octet-backward text 10 :end at))
                              (start (if newline (1+ newline) 0))
                              (end (or (tuatara.text:rope-find-octet text 10 :start at) n)))
                         (if (= at star)
                             (let ((after (if (= start star) (tuatara.text:rope-skip-octets text star '(42)) n)))
                               (when (and (< after end) (= (tuatara.text:rope-octet text after) 32))
                                 (write-line "* " out)))
                             (when (and (< (1+ hash) end)
                                        (= (tuatara.text:rope-octet text (1+ hash)) 43)
                                        (= (tuatara.text:rope-skip-octets text start '(32 9)) hash))
                               (write-line (tuatara.text:rope-string text :start start :end end) out)))
                         (setf pos (1+ end))))))))))

(defmacro with-org-note-keywords ((text directory &key file whole) &body body)
  "Run BODY with the keywords of the Org note TEXT, a string or a rope, read as
its export reads them, those of its #+SETUPFILE: in their place
\(ORG-EXPORT-KEYWORD), DIRECTORY the note's directory for setup files named
relative to it and FILE its file. Only its #+ lines are read, so that a long
note is looked at in an instant (ORG-KEYWORD-LINES); with WHOLE, for TEXT a
string, all of it, as the export itself does, for what must not differ from
what the export finds (a line in a drawer or a list may stand in a block or not)."
  (let ((note (gensym)) (dir (gensym)))
    `(let* ((,note ,text) (,dir ,directory)
            (*org-export* (make-org-export ,note ,dir ,file)))
       (setf (org-export-keywords *org-export*)
             (org-export-collect-keywords (org-parse (if ,whole ,note (org-keyword-lines ,note))) ,dir))
       ,@body)))

(defun org-macro-definitions (&optional (export *org-export*))
  "The macros the note EXPORT reads defines with #+MACRO: lines, its setup
files' too, as (NAME . BODY), each name once with its last definition, in
the order of their first."
  (org-export-per-keywords
   'macro-definitions
   (lambda ()
     (let ((definitions '()))
       (dolist (line (org-export-keyword-all "MACRO" export) (nreverse definitions))
         (let ((name (first (tuatara.text:split-words line))))
           (when name
             (let ((body (string-trim '(#\Space #\Tab) (subseq line (+ (search name line) (length name)))))
                   (known (assoc name definitions :test #'string-equal)))
               (if known (setf (cdr known) body) (push (cons name body) definitions))))))))
   export))

(defparameter *redacted-words* "[redacted]"
  "What stands for hidden text where only plain words can be: a PDF's
bookmarks and facts, a Word document's contents, links and properties.")

(defparameter *org-redaction-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "(?:@@latex:\\\\texorpdfstring\\{\\\\redactedbox\\{n*\\}\\}\\{[^}]*\\}@@)?"
                "@@docx:redacted:(\\d{1,9})@@"))
  "Hidden text as ORG-EXPORT-REDACTION writes it, how many characters it hid a
group; the Word document's part alone too.")

(defparameter *org-export-most-redacted* 10000
  "The most characters wide the black bar of a redaction is, in every export
alike: in a Word document, on a web page, and as a table cell is counted when
the table's columns are measured. A note may write the redaction's marker
itself, with any number in it.")

(defun org-export-redaction (kind text)
  "What {{{KIND(TEXT)}}} stands for, KIND redact or protect: TEXT as it is when
it is shown (ORG-EXPORT-REDACTING-P), else a black box as wide as TEXT would be.
For LaTeX it is made from as many letters n, [redacted] in its bookmarks, and
for a word processor or a web page as many characters (@@docx:redacted:N@@). This way TEXT is
in neither, nor in what is made from them. What is made so is read back by
*ORG-REDACTION-SCANNER*. TEXT is kept among the HIDDEN of *ORG-EXPORT*, and one shown
among those let through (ORG-EXPORT-LET-THROUGH)."
  (cond ((org-export-redacting-p kind)
         (push text (org-export-hidden *org-export*))
         (format nil "@@latex:\\texorpdfstring{\\redactedbox{~a}}{~a}@@@@docx:redacted:~d@@"
                 (make-string (max 1 (length text)) :initial-element #\n) *redacted-words* (max 1 (length text))))
        (t (org-export-let-through kind text))))

;;; The marked texts an export prints

(defvar *org-let-through* nil
  "While a document is made whose marked texts printed are to be known, their
ORG-LET-THROUGH; NIL otherwise.")

(define-record (org-let-through (:constructor make-org-let-through ()) (:copier nil))
  "The marked texts an export did not hide. Which of them the document shows is seen by
making it once more with a word of its own in place of each (STANDING): a text whose word
is in it is printed, one whose word is not was left out, and of one not MET again nothing
is known."
  (texts (make-hash-table :test 'equal)
         :read-only t
         :documentation "The number of each text of ORG-LET-THROUGH, by its kind of mark, whether the export
hides at all, and the text.")
  (numbered (make-array 8 :adjustable t :fill-pointer 0)
            :read-only t
            :documentation "The texts of ORG-LET-THROUGH, each at its number.")
  (met (make-hash-table) :read-only t :documentation "The numbers of the texts of ORG-LET-THROUGH met while STANDING.")
  (standing nil :documentation "True once the texts of ORG-LET-THROUGH are to be written as their words."))

(defparameter *org-standing-word* "zqjx~d~@[y~d~]xjqz"
  "The word that stands for a marked text while it is looked for in a document, a FORMAT
control of the text's number, and of which argument it is when the text is those of a call.")

(defparameter *org-standing-word-scanner*
  (cl-ppcre:create-scanner "zqjx([0-9]{1,9})(?:y([0-9]{1,9}))?xjqz" :case-insensitive-mode t)
  "A word of *ORG-STANDING-WORD*, its number a group, and the argument's.")

(defun org-let-through-key (kind text)
  "What TEXT, marked as KIND, is known by among the TEXTS of an ORG-LET-THROUGH."
  (list kind (and (org-export-enhanced *org-export*) t) (string-trim *org-blanks* text)))

(defun org-standing-words-read (known text)
  "TEXT with each word of KNOWN, an ORG-LET-THROUGH, in it (*ORG-STANDING-WORD*) read as
the text it stands for."
  (cl-ppcre:regex-replace-all
   *org-standing-word-scanner* text
   (lambda (word number argument)
     (let ((number (parse-integer number)) (texts (org-let-through-numbered known)))
       (if (< number (length texts))
           (let* ((text (aref texts number))
                  (bounds (and argument
                               (nth (parse-integer argument) (org-macro-argument-bounds text 0 (length text))))))
             (cond ((null argument) text)
                   (bounds (org-macro-commas (string-trim *org-blanks* (subseq text (car bounds) (cdr bounds)))))
                   (t word)))
           word)))
   :simple-calls t))

(defun org-export-let-through (kind text &optional argument)
  "TEXT, marked as KIND and printed by this export: noted in *ORG-LET-THROUGH*, and given
back as it is, or as the word that stands for it, with ARGUMENT that of the argument of
that number of a call whose arguments TEXT is."
  (let ((known *org-let-through*))
    (if (or (null known) (not (org-hides-words-p text)))
        text
        (let* ((texts (org-let-through-texts known))
               (standing (org-let-through-standing known))
               (key (org-let-through-key kind text))
               (number (or (gethash key texts)
                           ;; made of words that stand already: the text it was
                           (and standing (cl-ppcre:scan *org-standing-word-scanner* text)
                                (or (gethash (org-let-through-key kind (org-standing-words-read known text)) texts)
                                    (return-from org-export-let-through text)))
                           (setf (gethash key texts)
                                 (vector-push-extend (third key) (org-let-through-numbered known))))))
          (cond (standing (setf (gethash number (org-let-through-met known)) t)
                          (format nil *org-standing-word* number argument))
                (t text))))))

(defun org-export-printed-kind (name)
  "The kind of mark, redact or protect, as which the macro NAME marks a text this export
does not hide; NIL when it hides it, or NAME marks none."
  (find-if-not (lambda (kind) (and (org-export-enhanced *org-export*) (org-export-redacting-p kind)))
               (gethash (string-downcase name) (org-macro-hiding-kinds))))

(defun org-export-calls-let-through (text)
  "TEXT, a note with its macros expanded or the value of a keyword line, with the texts of
the marks left in it, where Org reads no macros or not yet, noted as printed and put as
ORG-EXPORT-LET-THROUGH gives them. The bodies of #+MACRO: lines stay. Complexity:
O(length of TEXT)."
  (let ((places '()) (reached 0))
    (labels ((put (kind from to)
               (push (list from to (org-export-let-through kind (org-macro-commas (subseq text from to)))) places))
             (known-p (kind words)
               ;; (the words of a line of the note stand already when its keywords are looked at)
               (gethash (org-let-through-key kind (org-standing-words-read *org-let-through* (org-macro-commas words)))
                        (org-let-through-texts *org-let-through*)))
             (put-arguments (kind from to)
               ;; the arguments that are marked texts when the call is expanded, else the call as one text
               (org-export-let-through kind (subseq text from to))
               (when (org-let-through-standing *org-let-through*)
                 (let* ((arguments (loop for (begin . finish) in (org-macro-argument-bounds text from to)
                                         for number from 0
                                         for words = (string-trim *org-blanks* (subseq text begin finish))
                                         when (org-hides-words-p words)
                                           collect (let ((begin (search words text :start2 begin)))
                                                     (list begin (+ begin (length words)) words number))))
                        (marked (remove-if-not (lambda (argument) (known-p kind (third argument))) arguments)))
                   (loop for (begin finish words number) in (or marked arguments)
                         do (push (list begin finish
                                        (if marked
                                            (org-export-let-through kind (org-macro-commas words))
                                            (org-export-let-through kind (subseq text from to) number)))
                                  places))))))
      (map-org-hiding-calls
       (lambda (start end name from to)
         (declare (ignore end))
         (when (and (>= start reached) (not (org-macro-line-p text start)) (org-hides-words-p (subseq text from to)))
           (let ((kind (org-export-printed-kind name)))
             (cond ((org-hiding-kind name)
                    (put kind from to))
                   (t (put-arguments kind from to)))
             (setf reached to))))
       text :every-opening t :hiding-p #'org-export-printed-kind))
    (if (and places (org-let-through-standing *org-let-through*))
        (with-output-to-string (out)
          (let ((at 0))
            (loop for (from to words) in (reverse places)
                  do (write-string text out :start at :end from)
                     (write-string words out)
                     (setf at to))
            (write-string text out :start at)))
        text)))

(defun org-export-let-keywords-through ()
  "Note the marks in the keyword lines of *ORG-EXPORT*, its setup files' too, as
ORG-EXPORT-CALLS-LET-THROUGH does those of the text; nothing unless they are asked for."
  (when *org-let-through*
    (setf (org-export-keywords *org-export*)
          (loop for (key . value) in (org-export-keywords *org-export*)
                collect (cons key (if (string= key "MACRO") value (org-export-calls-let-through value)))))))

(defun org-redaction-width (value)
  "How many characters wide the black bar of VALUE, the text of an export
snippet redacted:N, is: N, from 1 to *ORG-EXPORT-MOST-REDACTED*; the most for
digits too many to read, 1 when N is not a whole number. A note from outside
may write the snippet itself, so N is never taken as it is, nor a number of any
length read."
  (let* ((start (length "redacted:"))
         (n (whole-number value :start start :most-digits 9)))
    (cond (n (max 1 (min *org-export-most-redacted* n)))
          ((and (< start (length value)) (not (find-if-not #'ascii-digit-p value :start start)))
           *org-export-most-redacted*)
          (t 1))))

(defparameter *org-linked-titles-most* 3
  "How many titles deep the title a link shows is written out, a title's own links
to headings showing their titles in turn.")

(defvar *org-linked-titles* '()
  "The headlines whose titles are being written for a link to them, the one under
way first.")

(defun org-export-linked-title (headline write escape)
  "The title of HEADLINE as a link with no words of its own shows it, which
WRITE, a function of no arguments, gives. The title of one that links to itself,
or one more than *ORG-LINKED-TITLES-MOST* titles deep, is its words as the note
has them, what is hidden in them as [redacted], put through ESCAPE."
  (if (or (member headline *org-linked-titles*) (>= (length *org-linked-titles*) *org-linked-titles-most*))
      (funcall escape (cl-ppcre:regex-replace-all
                       *org-export-snippet-re*
                       (cl-ppcre:regex-replace-all *org-redaction-scanner* (org-property headline :raw-value)
                                                   *redacted-words*)
                       ""))
      (let ((*org-linked-titles* (cons headline *org-linked-titles*)))
        (funcall write))))

(defun org-export-plain (string)
  "STRING, the value of a keyword, as plain text for the PDF's facts: its
macro calls replaced by what they stand for, and the text redacted or
protected in it, when it is hidden, as [redacted]."
  ;; a counter ({{{n}}}) counts where the text itself is written, not here too
  (let ((counters (alexandria:copy-hash-table (org-export-macro-counters *org-export*))))
    (labels ((plain (string)
               (with-output-to-string (out)
                 (let ((copied 0))
                   (org-walk-tree
                    (org-parse-line string)
                    (lambda (node)
                      (when (eq (org-node-type node) 'macro)
                        (write-string string out :start copied :end (org-node-begin node))
                        (write-string (call node (subseq string (org-node-begin node) (org-node-written-end node))) out)
                        (setf copied (org-node-written-end node)))))
                   (write-string string out :start copied))))
             (call (node written)
               (let ((key (org-property node :key)))
                 (if (org-hiding-kind key)
                     written
                     (let ((value (org-export-macro-value node)))
                       (if value
                           (with-org-export-expanding (:macro key) (written) (plain value))
                           written))))))
      (let ((expanded (plain string)) (copied 0))
        (setf (org-export-macro-counters *org-export*) counters)
        (with-output-to-string (out)
          (map-org-hiding-calls
           (lambda (start end name from to)
             (write-string expanded out :start copied :end start)
             (if (and (org-export-enhanced *org-export*) (org-macro-hides-p name))
                 (write-string *redacted-words* out)
                 ;; a macro of no arguments may hold the mark: met here for the first time
                 (write-string (org-export-let-through (org-export-printed-kind name)
                                                       (org-macro-commas (subseq expanded from to)))
                               out))
             (setf copied end))
           expanded :hiding-p (lambda (name) (or (org-hiding-kind name) (org-macro-hides-p name))))
          (write-string expanded out :start copied))))))

(defun org-export-expand-macros (text)
  "TEXT with the macro calls it holds replaced by what they stand for, again
while what they stand for holds more, at most eight times: a call Org's
syntax reads as one (never in a block), a macro not known left as it is,
and the calls that would make TEXT longer than *ORG-MACRO-LIMIT* characters
left as they are. The parse of the text returned, its keywords those of
*ORG-EXPORT*, is the second value when a round found no more calls, else NIL."
  (setf (org-export-macro-room *org-export*) (- *org-macro-limit* (length text)))
  (loop repeat 8
        until (minusp (org-export-macro-room *org-export*))
        do (let ((tree (org-parse text)) (calls '()))
             (setf (org-export-keywords *org-export*)
                   (org-export-collect-keywords tree (org-export-directory *org-export*)))
             ;; the options before the calls: they say what redact and protect hide
             (org-export-read-options *org-export*)
             (org-walk-tree tree (lambda (node)
                                   (when (eq (org-node-type node) 'macro)
                                     (org-refuse-mark-within node)
                                     (let ((value (org-export-macro-value node)))
                                       (when value (push (list node value) calls))))))
             (when (null calls) (return (values text tree)))
             ;; where each call's text lands after the round, for errors to be told at the text as written
             (let ((shift 0) (moves '()))
               (dolist (call (sort (copy-list calls) #'< :key (lambda (c) (org-node-begin (first c)))))
                 (destructuring-bind (node value) call
                   (let* ((begin (org-node-begin node))
                          (end (org-node-written-end node))
                          (after (+ begin shift)))
                     (incf shift (- (length value) (- end begin)))
                     (push (list after (+ after (length value)) begin shift) moves))))
               (push (coerce (nreverse moves) 'vector) (org-export-expansions *org-export*)))
             ;; the text written once, each call's value in its place
             (setf text (with-output-to-string (out)
                          (let ((at 0))
                            (dolist (call (sort calls #'< :key (lambda (c) (org-node-begin (first c)))))
                              (destructuring-bind (node value) call
                                (write-string text out :start at :end (org-node-begin node))
                                (write-string value out)
                                (setf at (org-node-written-end node))))
                            (write-string text out :start at)))))
        finally (return text)))

(defun org-export-original-position (position)
  "Where POSITION, in the text with its macros expanded, was in the text as
written: the start of the call when it is inside what a call stood for."
  (dolist (moves (org-export-expansions *org-export*) position)
    ;; the last move that begins at or before POSITION, by bisection
    (let ((low 0) (high (length moves)))
      (loop while (< low high)
            do (let ((middle (floor (+ low high) 2)))
                 (if (<= (first (aref moves middle)) position) (setf low (1+ middle)) (setf high middle))))
      (when (plusp low)
        (destructuring-bind (after after-end begin shift) (aref moves (1- low))
          (declare (ignore after))
          (setf position (if (< position after-end) begin (- position shift))))))))

(defun org-image-link-p (node accepts)
  "True when NODE is a link to a picture, with no description, shown as the
picture: a file whose type is one of ACCEPTS, a list of types (png, jpg), or
which ACCEPTS, a function of the file's name, takes."
  (and (eq (org-node-type node) 'link)
       (equal (org-property node :type) "file")
       (null (org-node-contents-begin node))
       (let ((path (org-property node :path)))
         (if (functionp accepts)
             (funcall accepts path)
             (member (tuatara.io:native-file-type path) accepts :test #'string-equal)))
       t))

(defun org-export-link-targets ()
  "What a link inside the document being written may lead to, a table made
once from its tree, the first of each in order: headlines by (:CUSTOM-ID .
ID), (:ID . ID) and (:TITLE . TITLE), targets by (:TARGET . WORDS), elements
named by (:NAME . NAME). What is left out of the export (ORG-EXPORT-SKIPPED-P)
is not among them: a link to it is written as its words."
  (or (org-export-targets *org-export*)
      (setf (org-export-targets *org-export*)
            (let ((table (make-hash-table :test 'equal)))
              (labels ((put (key value n)
                         (let ((key (cons key value))) (unless (gethash key table) (setf (gethash key table) n))))
                       (walk (n)
                         (let ((type (org-node-type n)))
                           (unless (and (eq type 'headline) (org-export-skipped-p n))
                             (cond ((eq type 'headline)
                                    (put :custom-id (org-headline-property n "CUSTOM_ID") n)
                                    (put :id (org-headline-property n "ID") n)
                                    (put :title (org-property n :raw-value) n))
                                   ((member type '(target radio-target)) (put :target (org-property n :value) n))
                                   ((org-property n :name) (put :name (org-property n :name) n)))
                             (when (eq type 'headline) (mapc #'walk (org-property n :title)))
                             (mapc #'walk (org-node-children n))))))
                (walk (org-export-tree *org-export*)))
              table))))

(defun org-export-link-target (node)
  "The node a link NODE inside the document leads to, or NIL (ORG-EXPORT-LINK-TARGETS)."
  (let ((type (org-property node :type)) (path (org-property node :path)) (targets (org-export-link-targets)))
    (flet ((found (key value) (gethash (cons key value) targets)))
      (cond ((string= type "id") (found :id path))
            ((member type '("custom-id" "fuzzy") :test #'string=)
             (loop for (kind . value) in (org-link-target-kinds (if (string= type "custom-id")
                                                                    (concatenate 'string "#" path) path))
                   thereis (found kind value)))))))

(defun org-special-strings (string)
  "STRING with Org's special strings as the characters they stand for: --- a
long dash, -- a short one, ... an ellipsis, \\- a place to break a word; STRING
as it is with #+OPTIONS: -:nil."
  (if (org-export-option "-")
      (cl-ppcre:regex-replace-all "---?|\\.\\.\\.|\\\\-" string
                                  (lambda (match)
                                    (string (code-char (cond ((string= match "---") #x2014)
                                                             ((string= match "--") #x2013)
                                                             ((string= match "...") #x2026)
                                                             (t #xAD)))))
                                  :simple-calls t)
      string))

(defun org-export-link-kind (node picture-p)
  "What the link NODE leads to, as every export reads it, as two values: its
kind and what writing it needs.
- :PICTURE and nothing: PICTURE-P, a function of the link, says it is a
  picture the export shows.
- :ADDRESS and the address of the web, mail or news (ORG-LINK-ADDRESS).
- :FILE and the file's name as written.
- :HEADING or :TARGET and the heading or the element it leads to in the
  document (ORG-EXPORT-LINK-TARGET).
- :PLAIN and the words it shows when it has no description: the identifier of
  a note for denote:ID, else its target as written. So is a link to a heading,
  id or target the document does not have, the * of a heading's left out, and
  that is said after the export (EXPORT-NOTE)."
  (let* ((type (org-property node :type))
         (path (org-property node :path))
         (address (org-link-address type path)))
    (cond ((funcall picture-p node) :picture)
          (address (values :address address))
          ((string= type "file") (values :file path))
          (t (let ((target (org-export-link-target node)))
               (cond ((null target)
                      (when (member type '("id" "custom-id" "fuzzy") :test #'string=)
                        (export-note "~a leads to nothing in the document: written as its words"
                                     (org-export-written node)))
                      (values :plain (cond ((uiop:string-prefix-p "denote:" path) (subseq path 7))
                                           ((and (string= type "fuzzy") (uiop:string-prefix-p "*" path))
                                            (string-left-trim " " (subseq path 1)))
                                           (t path))))
                     ((eq (org-node-type target) 'headline) (values :heading target))
                     (t (values :target target))))))))

(defun org-export-script-p (node &optional (default (org-option-default "^")))
  "True when the subscript or superscript NODE is written as one, as the
document's #+OPTIONS: ^: says, DEFAULT when it says nothing: with ^:{} only
one in braces (a_{1}), with ^:nil none. One that is not is written as it
stands."
  (let ((script (org-export-option "^" default)))
    (and script (or (not (equal script "{}")) (org-property node :use-brackets-p)))))

(defun org-export-macro-expansion (node written expand)
  "What the macro call NODE is written as: EXPAND, a function of the Org text
it stands for (ORG-EXPORT-MACRO-VALUE), gives it; WRITTEN, the call as it
stands in the export's own form, stands for a macro not known and for one
called within itself. One left as written that holds a text to hide is
refused (ORG-REFUSE-HIDDEN)."
  (flet ((as-written ()
           (org-refuse-hidden (org-export-written node))
           written))
    (let ((value (org-export-macro-value node)))
      (if value
          (with-org-export-expanding (:macro (org-property node :key)) ((as-written))
            ;; a mark of VALUE's may stand where Org reads no macros
            (funcall expand (if *org-let-through* (org-export-calls-let-through value) value)))
          (as-written)))))

(defun org-export-footnote-text (node objects elements &optional again)
  "What the footnote reference NODE refers to as an export writes it: the
words of an inline footnote by OBJECTS, a function of NODE; the definition
found elsewhere in the document by ELEMENTS, a function of that definition;
NIL when there is none; AGAIN for a footnote written within itself."
  (with-org-export-expanding (:footnote (or (org-property node :label) node)) (again)
    (if (eq (org-property node :type) 'inline)
        (funcall objects node)
        (let* ((label (org-property node :label))
               (found (and label (gethash label (org-export-footnotes *org-export*)))))
          (and found (funcall elements found))))))

(defun org-macro-hiding-kinds ()
  "What each macro of the note being exported hides text as, a table from its
name in lower case to a list of \"redact\" and \"protect\": those of
*ORG-HIDING-MACROS*, and each #+MACRO: whose text calls one of them, or calls
another that does (#+MACRO: person {{{redact($1)}}}). Made once for the note's
keywords. Complexity: O(the length of the #+MACRO: lines)."
  (org-export-per-keywords
   'hiding-kinds
   (lambda ()
     (let ((kinds (make-hash-table :test 'equal)) (callers (make-hash-table :test 'equal)))
       (loop for (name . body) in (org-macro-definitions)
             do (cl-ppcre:do-register-groups (called) ("\\{\\{\\{([a-zA-Z][-\\w]*)" body)
                  (push (string-downcase name) (gethash (string-downcase called) callers))))
       (labels ((mark (name kind)
                  ;; NAME hides text as KIND, and so does what calls it
                  (let ((pending (list name)))
                    (loop while pending
                          do (let ((name (pop pending)))
                               (unless (member kind (gethash name kinds) :test #'string=)
                                 (push kind (gethash name kinds))
                                 (dolist (caller (gethash name callers)) (push caller pending))))))))
         (loop for names in *org-hiding-macros*
               do (dolist (name names) (mark name (first names)))))
       kinds))))

(defun org-macro-hides-p (name)
  "True when a call of the macro NAME, in any case, holds text the export
hides: of redact or protect, or of a macro of the note's own that calls one
\(ORG-MACRO-HIDING-KINDS, ORG-EXPORT-REDACTING-P)."
  (some #'org-export-redacting-p (gethash (string-downcase name) (org-macro-hiding-kinds))))

(defun org-export-hidden-call (string &optional (hiding-p #'org-macro-hides-p))
  "The name, as written, of the first macro STRING calls whose text the
enhanced export hides (ORG-HIDES-WORDS-P), HIDING-P, a function of a macro's name,
saying which do (ORG-MACRO-HIDES-P unless given); NIL when it calls none."
  (map-org-hiding-calls (lambda (start end name from to)
                          (declare (ignore start end))
                          (when (find-if #'alphanumericp string :start from :end to)
                            (return-from org-export-hidden-call name)))
                        string :hiding-p hiding-p)
  nil)

(defun org-refuse-hidden (string)
  "Refuse the export when STRING, a stretch of the note about to be written as
it is, holds a text to hide; nothing in an export that hides none."
  (let ((name (and (org-export-enhanced *org-export*) (org-export-hidden-call string))))
    (when name
      (refuse "{{{~a(...)}}} is where its text would be printed, not hidden: not exported" name))))

(defun org-refuse-hidden-as-written (name way values)
  "Refuse the template's place NAME read WAY when it prints VALUES, a keyword's,
as written (:RAW or :PATH) and one holds a name to hide: printed as written,
the call hides nothing."
  (let ((call (and (member way '(:raw :path)) (some #'org-export-hidden-call values))))
    (when call
      (refuse "#+~(~a~): holds {{{~a(...)}}}, which the template prints as written, ~
               its text with it: not exported" name call))))

(defun org-export-line (string)
  "STRING, a line of Org text the export writes (a keyword's value, a caption,
what a macro stands for), parsed (ORG-PARSE-LINE). In the enhanced export one
holding a text to hide where Org reads no macros (in =code=, in a link's
address) is refused: it would be printed."
  (let ((tree (org-parse-line string)))
    (when (and (org-export-enhanced *org-export*) (org-export-hidden-call string))
      (map-org-hiding-calls
       (lambda (start end name from to)
         (declare (ignore end))
         ;; a call inside another macro's goes with it: hidden with its text, or read again in what it stands for
         (unless (or (not (find-if #'alphanumericp string :start from :end to))
                     (org-node-of-type-at tree start 'macro))
           (refuse "{{{~a(...)}}} in a title, a caption or another line of its own is where Org reads no macros ~
                    (code, a link's address): its text would be printed, not hidden; not exported. Take it out of ~
                    there, or put a space after its first brace to print it"
                   name)))
       string :every-opening t :hiding-p #'org-macro-hides-p))
    tree))

(defparameter *org-keywords-as-written*
  '("BIBLIOGRAPHY" "CITE_EXPORT" "EXPORT_FILE_NAME" "LANGUAGE" "LATEX" "LATEX_CLASS" "LATEX_CLASS_OPTIONS"
    "LATEX_COMPILER" "LATEX_HEADER" "LATEX_HEADER_EXTRA" "PRINT_BIBLIOGRAPHY")
  "The keyword lines whose value an export writes, or names its file, as it
stands: a text to hide in one would be printed. The values of the others are
written as Org text, where the macros that hide work, or not at all; those a
template names are looked at when it asks for them (ORG-REFUSE-HIDDEN-AS-WRITTEN).")

(defun org-hides-words-p (text)
  "True when TEXT, between the parentheses of a mark that hides it, has a letter
or a digit in it: {{{redact(...)}}}, as an explanation writes it, hides nothing."
  (and (find-if #'alphanumericp text) t))

(defun org-macro-line-p (string at)
  "True when the character AT of STRING is on a #+MACRO: line."
  ;; no further than the line: the scanner looks for the word ahead of it
  (and (cl-ppcre:scan "(?i)\\A[ \\t]*#\\+macro:" string :start (string-line-start string at)
                                                       :end (string-line-end string at))
       t))

(defun org-macro-lines (string)
  "A function of a character of STRING, asked in the order of the text, that is true
when it is on a #+MACRO: line (ORG-MACRO-LINE-P). Complexity: O(length of STRING) for
all it is asked together, however long a line is."
  (let ((previous 0) (answer (org-macro-line-p string 0)))
    (lambda (at)
      (when (find #\Newline string :start previous :end at) (setf answer (org-macro-line-p string at)))
      (setf previous at)
      answer)))

(defun org-macro-body-text-p (string at text)
  "True when TEXT, what a mark at the character AT of STRING hides, is only the
arguments of the #+MACRO: line it stands on ({{{redact($1)}}}): each call of that
macro says what they are."
  (and (cl-ppcre:scan "\\A(?:\\W|_|\\$[0-9])*\\z" text) (org-macro-line-p string at)))

(defun map-org-hidden-texts (function text)
  "Call FUNCTION on each text TEXT hides in the export of the note whose
keywords and options are read, with five arguments: where the call that hides it
begins in TEXT and ends, the text, \"redact\" or \"protect\", and where in the call an
argument stands that it does not hide, a list of conses. A call of a
macro of the note's own that hides something (ORG-MACRO-HIDES-P) hides the texts
its expansion does; a #+MACRO: line's own mark of its arguments hides none."
  (let ((counters (alexandria:copy-hash-table (org-export-macro-counters *org-export*)))
        (room (org-export-macro-room *org-export*))
        (macro-line (org-macro-lines text)))
    (labels ((open-arguments (start from to name)
               ;; (a macro line's own $1 is no text)
               (unless (funcall macro-line start)
                 (let ((hidden (org-macro-argument-uses name)))
                   (loop for bounds in (org-macro-argument-bounds text from to)
                         for number from 1
                         unless (member number hidden) collect bounds))))
             (look (string outer)
               (map-org-hiding-calls
                (lambda (start end name from to)
                  (let ((kind (org-hiding-kind name)) (inside (subseq string from to)))
                    (cond ((and (null outer) (org-macro-body-text-p string start inside)))
                          (kind (destructuring-bind (start end . open) (or outer (list start end))
                                  (funcall function start end (org-macro-commas inside) kind open)))
                          (t (let* ((node (first (org-node-children (org-parse-line (subseq string start end)))))
                                    (value (and node (eq (org-node-type node) 'macro) (org-export-macro-value node))))
                               (when value
                                 (with-org-export-expanding (:macro (org-property node :key)) (nil)
                                   (look value (or outer (list* start end
                                                                (open-arguments start from to name)))))))))))
                string :hiding-p #'org-macro-hides-p)))
      (look text nil))
    ;; looking counts nothing: the text itself is written after
    (setf (org-export-macro-counters *org-export*) counters
          (org-export-macro-room *org-export*) room)))

(defun org-macro-argument-bounds (string from to)
  "Where each argument of the macro call whose parentheses hold STRING from FROM
below TO begins and ends, a list of conses: parted as ORG-MACRO-ARGUMENTS does."
  (let ((bounds '()) (start from))
    (loop for i from from below to
          when (and (char= (char string i) #\,) (not (and (> i from) (char= (char string (1- i)) #\\))))
            do (push (cons start i) bounds)
               (setf start (1+ i)))
    (nreverse (cons (cons start to) bounds))))

(defun org-macro-argument-uses (name)
  "What the macro NAME of the note being exported does with its arguments, two
lists of their numbers from 1: those a mark hides somewhere in what it stands for,
by a macro it calls too, and those that stand there outside every mark hidden.
Worked out once for the note's keywords. Complexity: O(length of its body)."
  (let ((known (org-export-per-keywords 'argument-uses (lambda () (make-hash-table :test 'equal))))
        (key (string-downcase name)))
    (multiple-value-bind (uses there) (gethash key known)
      (unless there
        ;; a macro that calls itself is not looked into again
        (setf uses (list '() '()) (gethash key known) uses)
        (let ((body (or (cdr (assoc key (org-macro-definitions) :test #'string-equal)) "")) (calls '()))
          (unless (uiop:string-prefix-p "(eval" body)
            (map-org-hiding-calls (lambda (start end name from to)
                                    (declare (ignore start end))
                                    (push (list name from to) calls))
                                  body :every-opening t :hiding-p (constantly t))
            (cl-ppcre:do-matches (at end "\\$[1-9]" body)
              (let ((number (digit-char-p (char body (1- end))))
                    ;; the innermost call it stands in, the last that begins before it
                    (call (find-if (lambda (call) (and (<= (second call) at) (< at (third call)))) calls)))
                (flet ((note (hidden open)
                         (when hidden (pushnew number (first uses)))
                         (when open (pushnew number (second uses)))))
                  (destructuring-bind (&optional called from to) call
                    (cond ((null call) (note nil t))
                          ((org-hiding-kind called)
                           (if (org-export-redacting-p (org-hiding-kind called)) (note t nil) (note nil t)))
                          ((assoc called (org-macro-definitions) :test #'string-equal)
                           (let ((argument (1+ (position-if (lambda (bounds) (<= (car bounds) at (cdr bounds)))
                                                            (org-macro-argument-bounds body from to)))))
                             (multiple-value-bind (hidden open) (org-macro-argument-uses called)
                               (note (member argument hidden) (member argument open)))))
                          (t (note nil t))))))))))
      (values (first uses) (second uses)))))

(defun map-org-hiding-stretches (function text)
  "Call FUNCTION on each call in TEXT of a macro that hides text in this export
\(ORG-MACRO-HIDES-P), with four arguments: where the call begins, its name, its
stretches (FROM TO USE NUMBER) with a letter or a digit in them, and true on a
#+MACRO: line. A stretch is all that a mark hides, NUMBER NIL, or each argument of a
macro of the note's own, USE :HIDDEN, :OPEN for one it does not hide, or :BOTH for one
it hides and prints too."
  (let ((macro-line (org-macro-lines text)))
    (map-org-hiding-calls
     (lambda (start end name from to)
       (declare (ignore end))
       (funcall function start name
                (remove-if-not
                 (lambda (stretch) (find-if #'alphanumericp text :start (first stretch) :end (second stretch)))
                 (if (org-hiding-kind name)
                     (list (list from to :hidden nil))
                     (multiple-value-bind (hidden open) (org-macro-argument-uses name)
                       (loop for (begin . finish) in (org-macro-argument-bounds text from to)
                             for number from 1
                             for use = (cond ((not (member number hidden)) :open)
                                             ((member number open) :both)
                                             (t :hidden))
                             collect (list begin finish use number)))))
                (funcall macro-line start)))
     text :hiding-p #'org-macro-hides-p)))

(defun org-export-check-arguments (original)
  "Refuse, naming the macro and the line, a call in ORIGINAL, the note as written, or
in a keyword line of its setup files, of a macro of its own that hides an argument in
one place and prints it in another; not one in a comment or under a heading left out."
  (flet ((look (text where &optional left-out-p)
           (map-org-hiding-stretches
            (lambda (start name stretches macro-line)
              (loop for (from to use number) in stretches
                    when (and (eq use :both)
                              (not (and left-out-p (funcall left-out-p start)))
                              ;; what a #+MACRO: line passes on is looked at where that macro is called
                              (not (and macro-line (org-macro-body-text-p text start (subseq text from to)))))
                      do (refuse "{{{~a(...)}}} ~a hides its argument $~d and prints it too: the #+macro: ~a line has ~
                                  $~d outside the mark; not exported. Take $~:*~d out of the one or the other"
                                 name (funcall where start) number name number)))
            text)))
    (let ((tree nil))
      (look original
            (lambda (at) (format nil "on line ~d" (org-export-line-number at :written t)))
            ;; read as written only when there is something to refuse
            (lambda (at) (org-export-left-out-at-p (or tree (setf tree (org-parse original))) at))))
    (loop for (key . value) in (org-export-keywords *org-export*)
          do (look (format nil "#+~a: ~a" key value)
                   (lambda (at) (declare (ignore at)) (format nil "in #+~(~a~):" key))))))

;;; The note with every hidden text exchanged

(defvar *org-export-twin* nil
  "While a document is made twice to prove that no hidden text is in it, the
ORG-EXPORT-TWIN of the two; NIL otherwise.")

(define-record (org-export-twin (:constructor make-org-export-twin ()) (:copier nil))
  "An export made twice, the second time of the note with every text it hides
exchanged for another of the same length and shape: what differs in the two shows
hidden text."
  (export nil :documentation "The ORG-EXPORT of the making under way of ORG-EXPORT-TWIN.")
  (note nil
        :documentation "The note of ORG-EXPORT-TWIN with its hidden texts exchanged, once read the first time; NIL
while it hides none.")
  (setups nil
          :documentation "The texts of the setup files of ORG-EXPORT-TWIN, theirs exchanged too, by path: a table,
or NIL.")
  (unhidden '()
            :documentation "What looks like a mark in the note of ORG-EXPORT-TWIN, which marks nothing, and hides
nothing: each as written, where it is and what is wrong with it."))

(defun exchanged-character (c)
  "The character put in the place of C, one of a hidden text, in its exchange: for a
letter another letter of its case and for a digit another digit, always the same one
and never C, taking as many octets where Unicode has such; for any other, C."
  (let ((code (char-code c)))
    (flet ((turned (base count) (code-char (+ base (mod (+ (- code base) (floor count 2)) count)))))
      (cond ((char<= #\a c #\z) (turned 97 26))
            ((char<= #\A c #\Z) (turned 65 26))
            ((char<= #\0 c #\9) (turned 48 10))
            ((not (alphanumericp c)) c)
            (t (loop for bit in '(2 4 8 16 1 32)
                     for other = (code-char (logxor code bit))
                     when (and other (>= (logxor code bit) 128) (alphanumericp other)
                               (eq (sb-unicode:general-category other) (sb-unicode:general-category c)))
                       return other
                     finally (return #\x)))))))

(defun org-export-exchanged (text)
  "TEXT, the note being exported as written or one of its setup files, with the
letters and digits of every text it hides exchanged (EXCHANGED-CHARACTER), those of
its macros' arguments too; the $1 of a #+MACRO: line stays. Complexity: O(length of
TEXT)."
  (let ((new (copy-seq text)))
    (map-org-hiding-stretches
     (lambda (start name stretches macro-line)
       (declare (ignore start name))
       (loop for (from to use) in stretches
             unless (eq use :open)
               do (loop for i from from below to
                        for c = (char text i)
                        unless (and macro-line (digit-char-p c) (> i from) (char= (char text (1- i)) #\$))
                          do (setf (char new i) (exchanged-character c)))))
     text)
    new))

(defun org-export-exchanged-setup (path)
  "The text of the setup file at PATH as the second making of *ORG-EXPORT-TWIN* reads
it, or NIL when it is to be read from disk."
  (let ((setups (and *org-export-twin* (org-export-twin-setups *org-export-twin*))))
    (and setups (gethash path setups))))

(defun org-export-prepare-twin (original)
  "Give *ORG-EXPORT-TWIN*, when a document is made twice, the note ORIGINAL, just
read as *ORG-EXPORT*, and its setup files with their hidden texts exchanged, for the
second making."
  (let ((twin *org-export-twin*))
    (when twin
      (unless (org-export-twin-export twin)
        (let ((note (org-export-exchanged original)) (setups (make-hash-table :test 'equal)) (changed nil))
          (loop for path being the hash-keys of (org-export-setups *org-export*) using (hash-value text)
                when text
                  do (let ((new (org-export-exchanged text)))
                       (setf (gethash path setups) new
                             changed (or changed (string/= new text)))))
          (when (or changed (string/= note original))
            (setf (org-export-twin-note twin) note
                  (org-export-twin-setups twin) setups))))
      (setf (org-export-twin-export twin) *org-export*))))

(defun org-export-keyword-hides-p (key)
  "True when a text to hide may stand in the value of the keyword line KEY:
the export writes it as Org text or not at all. Not so for
*ORG-KEYWORDS-AS-WRITTEN*, for a #+ATTR_ line, nor for the other keywords of an
element (*ORG-AFFILIATED-KEYWORDS*) but its caption."
  (not (or (uiop:string-prefix-p "ATTR_" (string-upcase key))
           (member key *org-keywords-as-written* :test #'string-equal)
           (and (string-not-equal key "CAPTION") (member key *org-affiliated-keywords* :test #'string-equal)))))

(defun org-export-element-at (tree at)
  "The innermost element of the text parsed as TREE that holds the character AT: a
paragraph or an item, not a link or bold words within it."
  (org-node-at tree at (lambda (node) (not (member (org-node-type node) *org-standard-objects*))) :innermost t))

(defun org-export-hides-at-p (tree text at line)
  "True when the call at the character AT of TEXT, parsed as TREE, on the line
beginning at LINE, of a macro that hides its text, prints nothing: it is in a
comment, in a keyword line or an item's tag, written as Org text
\(ORG-EXPORT-KEYWORD-HIDES-P), or under a heading left out
\(ORG-EXPORT-SKIPPED-P), but for a footnote's text there, which the reference
to it prints, and a keyword line, which holds for the whole note."
  (let* ((node (org-export-element-at tree at))
         (line-key (and (< at (or (org-node-post-affiliated node) 0))
                        (nth-value 1 (cl-ppcre:scan-to-strings "^[ \\t]*#\\+([-\\w]+):" text :start line)))))
    (cond (line-key (org-export-keyword-hides-p (aref line-key 0)))
          ((< at (or (org-node-post-affiliated node) 0)) nil)
          ;; of an item's own text only its tag is written, as a line of its own (ORG-EXPORT-LINE)
          ((member (org-node-type node) '(comment comment-block item)) t)
          ((eq (org-node-type node) 'keyword) (org-export-keyword-hides-p (org-property node :key)))
          (t (org-export-under-left-out-p node)))))

(defun org-export-under-left-out-p (node)
  "True when NODE is under a heading left out (ORG-EXPORT-SKIPPED-P), and in no
footnote's text there, which the reference to it prints."
  (loop for up = node then (org-node-parent up)
        while up
        do (case (org-node-type up)
             (footnote-definition (return nil))
             (headline (when (org-export-skipped-p up) (return t))))))

(defun org-export-left-out-at-p (tree at)
  "True when the character AT of the text parsed as TREE is in a comment or under
a heading left out: nothing there is printed."
  (let ((node (org-export-element-at tree at)))
    (or (and (member (org-node-type node) '(comment comment-block)) t)
        (org-export-under-left-out-p node))))

(defun org-export-line-number (position &key written)
  "The line of the file, as it is counted for you, that POSITION in the text being
exported, its macros expanded as far as they are, was written on; with WRITTEN,
POSITION is one in the text as written."
  (let* ((original (org-export-text *org-export*))
         (lines (org-export-lines *org-export*))
         (at (if written position (org-export-original-position position)))
         (line (1+ (count #\Newline original :end (min at (length original))))))
    (user-count-number (1- (if lines (aref lines (min (1- (length lines)) (1- line))) line)) :line)))

(defun org-refuse-mark-within (node)
  "Refuse the macro call NODE of the text being exported when a mark inside it
would not hide what it was written round: another call in the text of a mark that
hides it, which ends at the first )}}}, or in another macro's argument a mark
whose text has a comma that ends the argument."
  (let* ((inside (or (org-property node :inside) ""))
         (name (org-property node :key))
         (marks '()))
    (when (search "{{{" inside)
      (if (org-macro-hides-p name)
          (when (org-mark-crossed-p inside)
            (refuse "{{{~a(...)}}} on line ~d is not closed before the next macro call begins: a mark ends at the ~
                     first )}}} after it, and holds no other call; not exported"
                    name (org-export-line-number (org-node-begin node))))
          (progn
            (map-org-hiding-calls (lambda (start end name from to)
                                    (declare (ignore start end to))
                                    (push (cons name from) marks))
                                  ;; closed here: the mark's own )}}} was taken for this call's
                                  (concatenate 'string inside ")}}}")
                                  :hiding-p #'org-macro-hides-p)
            (loop for (mark . from) in marks
                  when (cl-ppcre:scan "(?<!\\\\)," inside :start from)
                    do (refuse "{{{~a(...)}}} on line ~d is in an argument of {{{~a(...)}}}, and a comma in its text ~
                                ends the argument: write the comma \\, ; not exported"
                               mark (org-export-line-number (org-node-begin node)) name)))))))

(defun org-export-check-marks (tree text original)
  "Refuse, with an error naming its line and how to write it, a mark that hides text
written nearly right in TEXT, parsed as TREE, ORIGINAL the text as written, or in a
keyword line, of a setup file too (MAP-ORG-BROKEN-MARKS): it would be printed as it
stands. What is easily ordinary text, or code shown as such, is refused only in a note
that marks something to hide, or has a macro that does (ORG-EXPORT-MARKS-P); in another
it is kept to be asked about (ORG-EXPORT-NOTE-UNHIDDEN)."
  (let ((marks (org-export-marks-p original)))
    (labels ((keyword-line-p (text at)
               (cl-ppcre:scan "^[ \\t]*#\\+[-\\w]+:" text :start (string-line-start text at) :end at))
             (look (text sure-p where &optional key)
               (map-org-broken-marks
                (lambda (at name why kind)
                  (let ((sure (funcall sure-p at kind)))
                    (cond ((null sure))
                          ((or marks (eq sure :sure))
                           (refuse "~:[{{{~a(...)}}}~;\\~a{...}~] ~a ~a: its text would be printed, not hidden; not ~
                                    exported. Write {{{redact(...)}}} to hide it, or ~:[put a space after the first ~
                                    brace~;~:[show it as =code=~;take the backslash out~]~] to print it"
                                   (char= #\\ (char text at)) name (funcall where at) why
                                   ;; nothing is code in a keyword line
                                   (char= #\\ (char text at)) (or key (keyword-line-p text at))))
                          (t (org-export-note-unhidden text at (funcall where at) why)))))
                text
                ;; LaTeX's own command of that name is the LaTeX program's to read
                :commands (not (eq (org-export-format *org-export*) :latex))
                :hiding-p (lambda (name) (or (org-hiding-kind name) (org-macro-hides-p name)))
                :known-p (lambda (name) (or (assoc name (org-macro-definitions) :test #'string-equal)
                                            (member name *org-standard-macros* :test #'string-equal)))
                :names (append (mapcar #'first *org-hiding-macros*)
                               (loop for name being the hash-keys of (org-macro-hiding-kinds) collect name)))))
      (look text
            (lambda (at kind)
              (flet ((within-p (types)
                       (org-node-at tree at (lambda (node) (and (member (org-node-type node) types)
                                                                (< (org-node-begin node) at))))))
                (cond ((org-export-left-out-at-p tree at) nil)
                      ((eq kind :mark) :sure)
                      ;; a formula's own braces and letters, or a program's
                      ((within-p '(latex-fragment latex-environment src-block export-block)) nil)
                      ;; what is shown as code
                      ((within-p '(code verbatim example-block fixed-width))
                       (and (member kind '(:near :letter)) :maybe))
                      ((member kind '(:near :command)) :sure)
                      (t :maybe))))
            (lambda (at) (format nil "on line ~d" (org-export-line-number at))))
      (loop for (key . value) in (org-export-keywords *org-export*)
            do (look value
                     (lambda (at kind)
                       (declare (ignore at))
                       (cond ((eq kind :mark) :sure)
                             ((uiop:string-prefix-p "LATEX" key) nil)
                             ((member kind '(:near :command)) :sure)
                             (t :maybe)))
                     (lambda (at) (declare (ignore at)) (format nil "in #+~(~a~):" key))
                     key)))
    (org-export-check-empty-marks original marks)))

(defun org-export-check-empty-marks (original marks)
  "Refuse a call of a macro that hides its argument with nothing in it and its text after it,
{{{R}}}(Otago) or {{{R}}} Otago, in the note ORIGINAL as written: it prints a black bar, and
then the text. One with no bracket after it is refused with MARKS, true for a note that
marks a text to hide, else kept to be asked about (ORG-EXPORT-NOTE-UNHIDDEN)."
  (let ((tree nil))
    (cl-ppcre:do-scans (start end starts ends
                        "\\{\\{\\{([-\\w]+)\\}\\}\\}[ \\t]*(?:([(\\[{])[^)\\]}\\n]{0,200}|\\w)" original)
      (let ((name (subseq original (aref starts 0) (aref ends 0)))
            (bracket (aref starts 1)))
        (when (and (if bracket (org-macro-hides-p name) (org-hiding-kind name))
                   (find-if #'alphanumericp original :start (+ 3 (aref ends 0)) :end end)
                   (not (org-export-left-out-at-p (or tree (setf tree (org-parse original))) start)))
          (if (or bracket marks)
              (refuse "{{{~a}}} on line ~d has its text after its braces, not between them: it would be printed, not ~
                       hidden; not exported. Write {{{~a(...)}}} to hide it, or take the call away to print it"
                      name (org-export-line-number start :written t) name)
              (org-export-note-unhidden original start
                                        (format nil "on line ~d" (org-export-line-number start :written t))
                                        "has its text after its braces, not between them")))))))

(defparameter *org-unhidden-kept* 100
  "How many places that look like marks and hide nothing an export keeps to ask about.")

(defun org-export-note-unhidden (text at where why)
  "Keep, for the question before a document is written (ORG-EXPORT-TWIN-UNHIDDEN), that
what stands at AT in TEXT looks like a mark that hides text and hides nothing: WHERE and
WHY in words. The first *ORG-UNHIDDEN-KEPT* are kept, of the first making."
  (let ((twin *org-export-twin*))
    (when (and twin (null (org-export-twin-note twin))
               (< (length (org-export-twin-unhidden twin)) *org-unhidden-kept*))
      (let ((end (min (string-line-end text at) (+ at 60))))
        (setf (org-export-twin-unhidden twin)
              (append (org-export-twin-unhidden twin)
                      (list (list (string-right-trim " " (subseq text at end)) where why))))))))

(defun org-export-marks-p (original)
  "True when the note being read, ORIGINAL as written, or a keyword line of a setup file
marks a text to be hidden, or has a macro of its own that does."
  (or (org-export-marked-p original)
      (loop for (nil . value) in (org-export-keywords *org-export*) thereis (org-export-marked-p value))))

(defun org-export-check-unread (original text)
  "Refuse the export when a setup file the note names was not read, or it has an
#+INCLUDE:, which no export reads, and the note, ORIGINAL as written and TEXT with
its macros expanded, marks text to hide or calls a macro it does not define: what
was not read may say what that hides."
  (let ((unread (first (last (org-export-unread *org-export*))))
        (include (org-export-keyword "INCLUDE")))
    (when (and (or unread include)
               (or (org-export-marks-p original) (org-export-unknown-call-p text)))
      (let* ((name (or unread include))
             (at (cl-ppcre:scan (format nil "(?im)^[ \\t]*#\\+~a:[ \\t]*\"?~a" (if unread "setupfile" "include")
                                        (cl-ppcre:quote-meta-chars name))
                                original)))
        (refuse "The file ~a of #+~a:~@[ on line ~d~] was not read, and the note marks text to hide or calls a ~
                 macro it does not define: the file may say what is hidden; not exported. Put the file there, or take ~
                 the line out"
                name (if unread "setupfile" "include")
                (and at (org-export-line-number at :written t)))))))

(defun org-export-marked-p (string)
  "True when STRING has a call of a macro that hides text, hidden now or not, with a
letter or a digit in it (ORG-HIDES-WORDS-P)."
  (and (org-export-hidden-call string (lambda (name) (gethash (string-downcase name) (org-macro-hiding-kinds)))) t))

(defun org-export-unknown-call-p (string)
  "True when STRING calls, with arguments, a macro neither the note nor Org defines."
  (map-org-hiding-calls (lambda (start end name from to)
                          (declare (ignore start end name from to))
                          (return-from org-export-unknown-call-p t))
                        string
                        :hiding-p (lambda (name)
                                    (not (or (assoc name (org-macro-definitions) :test #'string-equal)
                                             (org-hiding-kind name)
                                             (member name *org-standard-macros* :test #'string-equal)))))
  nil)

(defun org-export-check-hidden (tree text original)
  "Refuse, with an error naming its line, a call of a macro that hides its
text (ORG-MACRO-HIDES-P) left in TEXT, parsed as TREE, once its macros are
expanded (ORIGINAL the text as written), but where nothing of it is printed
\(ORG-EXPORT-HIDES-AT-P): one Org reads no macros in (a code or example block, a
link's address, raw LaTeX, an #+ATTR_ line), which would print its text. One with
no letter or digit in it, as an explanation writes it, is let through. The
keyword lines of setup files are looked at too, and a macro that prints what it
hides is refused where it is called (ORG-EXPORT-CHECK-ARGUMENTS)."
  (org-export-check-arguments original)
  (let ((previous 0) (line-start 0))
    (map-org-hiding-calls
     (lambda (at end name from to)
       (declare (ignore end))
       ;; where the line begins looked for once, however many calls it holds
       (when (find #\Newline text :start previous :end at) (setf line-start (string-line-start text at)))
       (setf previous at)
       (when (and (find-if #'alphanumericp text :start from :end to)
                  (not (org-export-hides-at-p tree text at line-start)))
         (refuse "{{{~a(...)}}} on line ~d is where Org reads no macros (a code or example block, a link's ~
                  address, raw LaTeX, an #+attr_ line): its text would be printed, not hidden; not exported. ~
                  Take it out of there, or put a space after its first brace to print it"
                 (or (org-hiding-kind name) name) (org-export-line-number at))))
     text :every-opening t :hiding-p #'org-macro-hides-p))
  (loop for (key . value) in (org-export-keywords *org-export*)
        unless (org-export-keyword-hides-p key)
        do (let ((name (org-export-hidden-call value)))
             (when name
               (refuse "#+~(~a~): of a setup file holds {{{~a(...)}}}, whose text would be printed, not hidden: ~
                        not exported" key name)))))

(defun org-template-name ()
  "The template the note being written names, by name or path: its
#+TEMPLATE:, or #+LATEX_TEMPLATE: or #+LATEX_STYLE:, that keyword's older
names; NIL when none."
  (let ((value (or (org-export-keyword "TEMPLATE")
                   (org-export-keyword "LATEX_TEMPLATE")
                   (org-export-keyword "LATEX_STYLE"))))
    (and value (plusp (length (string-trim " " value))) (string-trim " " value))))

(defun org-export-take-in (tree directory &key keywords-read)
  "Have *ORG-EXPORT* know the note being written, its text, macros expanded,
parsed as TREE, DIRECTORY its directory: its keywords (unless KEYWORDS-READ
says *ORG-EXPORT* holds those of TREE already) and options, its lowest
level of headline, its footnotes' definitions by label, the parts it keeps
out, and, in the enhanced export, its :EXPORT: drawers' settings; for the
PDF and the Word export alike."
  (setf (org-export-tree *org-export*) tree
        (org-export-targets *org-export*) nil)
  (unless keywords-read
    (setf (org-export-keywords *org-export*) (org-export-collect-keywords tree directory)))
  (org-export-read-options *org-export*)
  (let ((levels '()))
    (org-walk-tree tree (lambda (n)
                          (when (org-property n :flattened)
                            (export-note "Text nested deeper than *org-depth-limit* (~d) is written as the note has ~
                                          it, its markup, comment lines and :noexport: headings too"
                                         *org-depth-limit*))
                          (case (org-node-type n)
                            (headline (push (org-property n :level) levels))
                            (footnote-definition (setf (gethash (org-property n :label)
                                                                (org-export-footnotes *org-export*)) n)))))
    (setf (org-export-min-level *org-export*) (if levels (reduce #'min levels) 1)))
  (setf (org-export-kept *org-export*) (org-export-find-kept tree))
  (when (org-export-enhanced *org-export*)
    (setf (org-export-settings *org-export*) (org-export-gather-settings tree))))

(defun org-export-check-read (tree text original)
  "Refuse the export of the note read, ORIGINAL as written, TEXT with its macros
expanded, TREE its parse, when it would print a text it marks to be hidden: a file
not read (ORG-EXPORT-CHECK-UNREAD), a mark written nearly right
\(ORG-EXPORT-CHECK-MARKS), and in the enhanced export a mark where Org reads no
macros (ORG-EXPORT-CHECK-HIDDEN). A mark in the file's name is refused in every export
\(ORG-EXPORT-CHECK-FILE-NAME)."
  (org-export-check-unread original text)
  (org-export-check-marks tree text original)
  (when (org-export-enhanced *org-export*)
    (org-export-check-hidden tree text original))
  (org-export-check-file-name original))

(defun org-export-check-file-name (original)
  "Refuse the export of the note read, ORIGINAL as written, when its #+EXPORT_FILE_NAME
marks a text, hidden by this export or not: whoever is given the file sees its name."
  (when (some #'org-export-marked-p (org-export-keyword-all "EXPORT_FILE_NAME"))
    (let ((at (cl-ppcre:scan "(?im)^[ \\t]*#\\+export_file_name:.*\\{\\{\\{" original)))
      (refuse "#+export_file_name:~:[ of a setup file~*~; on line ~d~] marks a text, and the file's name is seen by ~
               everyone who is given it: not exported. Name the file without it"
              at (and at (org-export-line-number at :written t))))))

(defmacro with-org-export-reading ((text tree directory)
                                   (source file &key enhanced lines ((:format export-format) :html))
                                   &body body)
  "Run BODY with SOURCE, the text of an Org note from FILE (or NIL), read as
every export reads it: *ORG-EXPORT* made for it for FORMAT (:LATEX, :DOCX,
:ODT or :HTML; an ORG-LATEX for :LATEX), ENHANCED or not, its macros expanded, what
redact and protect hide checked for (enhanced only; LINES, for a part of a file
exported alone, the line of the file each of its lines comes from), marks written
nearly right and files not read refused, parsed and taken in (ORG-EXPORT-TAKE-IN).
TEXT is bound to the text as expanded, TREE to its parse and DIRECTORY to
FILE's directory, or NIL."
  (let ((original (gensym "ORIGINAL")) (where (gensym "FILE")) (enhanced-p (gensym "ENHANCED"))
        (parsed (gensym "PARSED")) (kind (gensym "FORMAT")))
    `(let* ((,original ,source)
            (,kind ,export-format)
            (,where ,file)
            (,enhanced-p ,enhanced)
            (,directory (and ,where (tuatara.io:parent-path ,where)))
            (*org-list-allow-alphabetical* ,enhanced-p)
            (*org-export* (let ((export (if (eq ,kind :latex)
                                            (make-org-latex ,original ,directory ,where)
                                            (make-org-export ,original ,directory ,where))))
                            (setf (org-export-enhanced export) ,enhanced-p
                                  (org-export-lines export) ,lines
                                  (org-export-format export) ,kind)
                            export))
            (,parsed nil)
            (,text (multiple-value-bind (expanded tree) (org-export-expand-macros ,original)
                     (let ((let-through (if *org-let-through* (org-export-calls-let-through expanded) expanded)))
                       (setf ,parsed (and (eq let-through expanded) tree))
                       let-through)))
            (,tree (or ,parsed (org-parse ,text)))
            (*org-export-text* ,text))
       (declare (ignorable ,text ,tree ,directory))
       (org-export-take-in ,tree ,directory :keywords-read ,parsed)
       (org-export-let-keywords-through)
       ;; no name to hide printed where Org reads no macros
       (org-export-check-read ,tree ,text ,original)
       (when ,enhanced-p (org-export-prepare-twin ,original))
       ,@body)))

;;; What every export shares

(defvar *export-text-before* nil
  "While the text between a paragraph's objects is written: the character
before it in the note, :OBJECT when an object ends there, NIL at the start of
the text.")

(defvar *export-text-after* nil
  "While the text between a paragraph's objects is written: the character
after it in the note, :OBJECT when an object begins there, NIL at the end.")

(defun export-quote-boundary-p (c)
  "True when C, the character beside a quote mark, is a place a quotation
begins or ends: nothing, a space, a bracket or a dash, or another quote mark."
  (or (null c)
      (and (characterp c)
           (or (member c '(#\Space #\Tab #\Newline #\No-break_space))
               (find c "([{<)]}>-–—/*_+\"'“‘”’")))))

(defparameter *quote-elisions* '("tis" "twas" "twere" "em" "n")
  "The words a single quote may begin as an apostrophe, as in 'tis, 'twas and
rock 'n' roll, not as an opening mark.")

(defun export-quote-mark-at (string i)
  "The typographic mark for the straight quote at I in STRING (\" or ') in the
style of the note's language (*EXPORT-QUOTE-MARKS*): opening where a word
begins, closing everywhere else, and an apostrophe inside a word. A single
quote before a digit ('90s) or before one of *QUOTE-ELISIONS* is an
apostrophe too, so a quoted word that begins like one of them, 'em or 'tis
meant as a quotation, is misread. The characters beside STRING are
*EXPORT-TEXT-BEFORE* and *EXPORT-TEXT-AFTER* (:OBJECT where an object stands)."
  (destructuring-bind (open-double close-double open-single close-single) (export-quote-marks)
    (let* ((n (length string))
           (c (char string i))
           (before (if (plusp i) (char string (1- i)) *export-text-before*))
           (after (if (< (1+ i) n) (char string (1+ i)) *export-text-after*))
           (opening (and (export-quote-boundary-p before)
                         (not (and (characterp before) (find before ")]}>")))
                         (not (export-quote-boundary-p after))
                         (not (and (char= c #\')
                                   (characterp after)
                                   (or (digit-char-p after)
                                       (let ((end (or (position-if-not #'alpha-char-p string :start (1+ i)) n)))
                                         (member (subseq string (1+ i) end) *quote-elisions*
                                                 :test #'string-equal))))))))
      (string (if (char= c #\")
                  (if opening open-double close-double)
                  (if opening open-single close-single))))))

(defun export-smart-quotes (string)
  "STRING with each straight quote written as the mark for it (EXPORT-QUOTE-MARK-AT)."
  (if (find-if (lambda (c) (find c "\"'")) string)
      (with-output-to-string (out)
        (dotimes (i (length string))
          (let ((c (char string i)))
            (if (find c "\"'") (write-string (export-quote-mark-at string i) out) (write-char c out)))))
      string))

(defun org-export-tag-list (settings default)
  "The tags of the keywords SETTINGS (a list: EXPORT_EXCLUDE_TAGS and
EXCLUDE_TAGS ...), or DEFAULT when none is given."
  (let ((values (mapcan #'org-export-keyword-all settings)))
    (if values (mapcan #'tuatara.text:split-words values) default)))

(defun org-export-excluded-tags ()
  "The tags of #+EXCLUDE_TAGS and #+EXPORT_EXCLUDE_TAGS of the note exported,
or *ORG-EXPORT-DEFAULT-EXCLUDE-TAGS* when it gives none; worked out once for
its keywords, not for each headline asked about."
  (org-export-per-keywords 'excluded-tags
                           (lambda ()
                             (org-export-tag-list '("EXCLUDE_TAGS" "EXPORT_EXCLUDE_TAGS")
                                                  *org-export-default-exclude-tags*))))

(defun org-export-skipped-p (headline)
  "True when HEADLINE and what is under it are left out: commented, a tag of
#+EXCLUDE_TAGS or #+EXPORT_EXCLUDE_TAGS (noexport), or not among those kept by
#+SELECT_TAGS or #+EXPORT_SELECT_TAGS (export) when some headline has one."
  (let ((tags (org-property headline :tags)))
    (or (org-property headline :commentedp)
        (and tags (intersection tags (org-export-excluded-tags) :test #'string=))
        (and (org-property headline :archivedp) (not (eq (org-export-option "arch") t)))
        (let ((kept (org-export-kept *org-export*)))
          (and kept (not (gethash headline kept)))))))

(defun org-export-find-kept (tree)
  "The headlines exported when some carry a select tag: those, what is above
them and what is under them, as a table; NIL when none carries one."
  (let ((select (org-export-tag-list '("SELECT_TAGS" "EXPORT_SELECT_TAGS") '("export")))
        (kept (make-hash-table :test 'eq))
        (any nil))
    (org-walk-tree tree (lambda (node)
                          (when (and (eq (org-node-type node) 'headline)
                                     (intersection (org-property node :tags) select :test #'string=))
                            (setf any t)
                            (org-walk-tree node
                                           (lambda (n)
                                             (when (eq (org-node-type n) 'headline) (setf (gethash n kept) t))))
                            (loop for up = (org-node-parent node) then (org-node-parent up)
                                  while up do (setf (gethash up kept) t)))))
    (and any kept)))

(defun org-export-numbered-p (headline)
  "True when HEADLINE is printed with a number, as #+OPTIONS: num says, but
not with :UNNUMBERED: t, nor numbered: no in its :EXPORT: drawer."
  (and (org-export-option "num") (not (org-headline-property headline "UNNUMBERED"))
       (not (export-setting-no-p headline "numbered"))))

(defun org-toc-keyword (value)
  "What a #+TOC: line of VALUE asks for, as two values: :HEADLINES, :TABLES or
:FIGURES (NIL for another word), and for headlines how many levels deep, a
number below 100, or NIL for all."
  (let ((words (tuatara.text:split-words value)))
    (values (cdr (assoc (first words) '(("headlines" . :headlines) ("tables" . :tables) ("figures" . :figures))
                        :test #'string-equal))
            (let ((depth (second words)))
              (whole-number depth :digits-only t :most-digits 2)))))

(defparameter *org-latex-image-types* '("png" "jpg" "jpeg" "gif" "pdf" "eps" "tif" "tiff" "bmp")
  "The kinds of file, by their names' endings, a link to which is shown as a picture.")

(defparameter *org-latex-enhanced-image-types* '("svg" "webp" "heic" "heif" "avif" "ico")
  "The kinds of file, by their names' endings, a link to which is shown as a
picture in the enhanced export too, made into PNG (LATEX-PICTURE).")

(defun org-latex-image-link-p (node)
  "True when NODE is a link to a picture the PDF export shows as the picture
\(ORG-IMAGE-LINK-P), of the types the enhanced export takes when it is the
one running."
  (org-image-link-p node (if (org-export-enhanced *org-export*)
                             (append *org-latex-image-types* *org-latex-enhanced-image-types*)
                             *org-latex-image-types*)))

(defun org-export-picture-alone-p (paragraph &optional (picture-p #'org-latex-image-link-p))
  "True when PARAGRAPH holds a picture alone, a link to one with nothing else
but white space around it; PICTURE-P says which links are pictures, those a
PDF shows unless it is given."
  (let ((children (org-node-children paragraph)))
    (and (= 1 (length children)) (funcall picture-p (first children))
         (string= "" (string-trim '(#\Space #\Tab #\Newline)
                                  (concatenate 'string
                                               (subseq *org-export-text*
                                                       (org-node-contents-begin paragraph)
                                                       (org-node-begin (first children)))
                                               (subseq *org-export-text*
                                                       (org-node-end (first children))
                                                       (org-node-contents-end paragraph))))))))

(defun org-export-paragraph-after (node)
  "The paragraph right after NODE among its parent's children, or NIL."
  (let ((next (second (member node (org-node-children (org-node-parent node))))))
    (and next (eq (org-node-type next) 'paragraph) next)))

(defun org-export-cell-text (cell)
  "What CELL holds as written, without the spaces around it."
  (if (org-node-contents-begin cell)
      (string-trim '(#\Space #\Tab)
                   (subseq *org-export-text* (org-node-contents-begin cell) (org-node-contents-end cell)))
      ""))

(defun org-export-cookie-row-p (row)
  "True when ROW holds only column widths and alignments (<l> <r10>...), which are not printed."
  (let ((cells (mapcar #'org-export-cell-text (org-node-children row))))
    (and (some (lambda (c) (plusp (length c))) cells)
         (every (lambda (c) (or (string= c "") (org-table-cookie-p c))) cells))))

(defun org-export-special-column-p (rows)
  "True when the first column of ROWS only marks rows for calculations (! # * ^ _ $ or nothing)."
  (let ((firsts (loop for row in rows
                      when (eq (org-property row :type) 'standard)
                      collect (let ((cell (first (org-node-children row)))) (if cell (org-export-cell-text cell) "")))))
    (and firsts
         (some (lambda (c) (plusp (length c))) firsts)
         (every (lambda (c) (member c '("" "!" "#" "*" "^" "_" "$") :test #'string=)) firsts))))

(defun org-export-table-shape (table)
  "The parts of TABLE an export lays out, as five values: its rows without
the row of widths and alignments, whether its first column only marks rows
for calculations, its rows of cells, its row of widths and alignments or
NIL, and how many columns it prints."
  (let* ((rows (remove-if #'org-export-cookie-row-p (org-node-children table)))
         (special (org-export-special-column-p rows))
         (standard (remove 'rule rows :key (lambda (r) (org-property r :type)))))
    (values rows special standard
            (find-if #'org-export-cookie-row-p (org-node-children table))
            (max 1 (loop for row in standard maximize (- (length (org-node-children row)) (if special 1 0)))))))

(defun org-export-visible-text (text)
  "About what TEXT, a table cell as written, prints as: a redaction its box,
a link its description, markup without its marks."
  (let ((text (cl-ppcre:regex-replace-all *org-redaction-scanner* text
                                          (lambda (match count)
                                            (declare (ignore match))
                                            (make-string (org-redaction-width (concatenate 'string "redacted:"
                                                                                           count))
                                                         :initial-element #\n))
                                          :simple-calls t)))
    (org-plain-text (cl-ppcre:regex-replace-all *org-export-snippet-re* text ""))))

(defun org-export-visible-length (text)
  "About how many characters TEXT, a table cell as written, prints as
\(ORG-EXPORT-VISIBLE-TEXT)."
  (length (org-export-visible-text text)))

(defparameter *latex-code-break-after* "-/._:=,;|)@"
  "The characters after which code in a line of text may go on to the next line
in the enhanced export, when a letter, a digit, \\, ( or [ follows and three
characters at least stay on each side, so that a key such as C-x is kept whole.
A number such as 10.25 and a repeat such as {1,2} are kept whole too.")

(defparameter *latex-code-run-limit* 16
  "The most characters of code in a line of text the enhanced export keeps
together where nothing else lets it go on to the next line: a long digest,
hexadecimal number or address goes on after that many, so that no table
column is made as wide as the longest of them.")

(defun latex-code-break-p (string i &optional (run 0) start end)
  "True when the code STRING may go on to the next line after its character
at I: after one of *LATEX-CODE-BREAK-AFTER*, or anywhere once RUN, the
characters since the last place it could, reaches *LATEX-CODE-RUN-LIMIT*;
three characters at least kept on each side. START and END, where the word
I is in begins and ends, are looked for when not given."
  (let ((c (char string i))
        (next (and (< (1+ i) (length string)) (char string (1+ i))))
        (blank (lambda (c) (member c '(#\Space #\Tab #\Newline)))))
    (and next (not (funcall blank next)) (not (funcall blank c))
         (or (and (find c *latex-code-break-after*) (or (alphanumericp next) (find next "\\(["))
                  (not (and (digit-char-p next) (plusp i) (digit-char-p (char string (1- i))))))
             (>= run *latex-code-run-limit*))
         (let ((start (or start (let ((b (position-if blank string :end i :from-end t))) (if b (1+ b) 0))))
               (end (or end (position-if blank string :start i) (length string))))
           (and (>= (- (1+ i) start) 3) (>= (- end (1+ i)) 3))))))

(defun org-export-longest-piece (text)
  "How many characters the longest part of TEXT, a table cell as written, is
that cannot go on to the next line: a word, or the part of a name or path
between the places LATEX-CODE-BREAK-P allows."
  (let ((text (org-export-visible-text text))
        (run 0)
        (longest 0)
        (word-start nil)
        (word-end nil))
    (dotimes (i (length text) longest)
      (cond ((member (char text i) '(#\Space #\Tab #\Newline)) (setf run 0 word-start nil))
            (t (setf longest (max longest (incf run)))
               (unless word-start
                 (setf word-start i
                       word-end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline))) text :start i)
                                    (length text))))
               (when (latex-code-break-p text i run word-start word-end) (setf run 0)))))))

(defun org-export-written (node &optional (from (org-node-begin node)))
  "The text of NODE as the note writes it, from FROM (where it begins unless
given) to its end, the blanks after it left out: what a back end writes,
escaped its own way, for what it has no form of its own for."
  (subseq *org-export-text* from (org-node-written-end node)))

(defun org-export-contents-text (node between)
  "The contents of NODE, text and objects, as BETWEEN writes them, the line
breaks at their end left out; \"\" for a node with none. BETWEEN is a back end's
writer of a stretch of text, a function of its objects, its start and end,
and the stream."
  (if (org-node-contents-begin node)
      (string-right-trim '(#\Newline)
                         (with-output-to-string (s)
                           (funcall between (org-node-children node) (org-node-contents-begin node)
                                    (org-node-contents-end node) s)))
      ""))

(defun org-export-objects-between (objects begin end out &key text object blank)
  "Write the note's text from BEGIN below END to OUT, OBJECTS the objects in
it: the text between them as TEXT, a function of a string, gives it, each
object by OBJECT, a function of it and OUT, and the spaces after one as
BLANK, a function of how many, gives them."
  (let ((p begin) (blanks 0))
    (flet ((before ()
             ;; the character before the stretch of text from P: a space after an object's own, else the object
             (cond ((and (> p begin) (plusp blanks)) #\Space)
                   ((> p begin) :object)
                   ((plusp p) (char *org-export-text* (1- p))))))
      (dolist (o objects)
        (let ((*export-text-before* (before))
              (*export-text-after* :object))
          (write-string (funcall text (subseq *org-export-text* p (org-node-begin o))) out))
        (funcall object o out)
        (when (plusp (org-node-post-blank o))
          (write-string (funcall blank (org-node-post-blank o)) out))
        (setf blanks (org-node-post-blank o)
              p (org-node-end o)))
      (when (and p end (< p end))
        (let ((*export-text-before* (before))
              (*export-text-after* (and (< end (length *org-export-text*)) (char *org-export-text* end))))
          (write-string (funcall text (subseq *org-export-text* p end)) out))))))

(defun replaced-type (path type)
  "PATH with the ending of its name (after its last dot) replaced by TYPE, or
TYPE added when it has none; a name whose only dot is its first (.notes) has
no ending."
  (concatenate 'string (subseq path 0 (1+ (or (position #\/ path :from-end t) -1))) (tuatara.io:native-file-stem path)
               "." type))

(defun org-export-file-name (text file)
  "Where the Org note TEXT, a string or a rope, of FILE or NIL, says its export goes: its
#+EXPORT_FILE_NAME as a full name ending in .tex whatever ending it gives (so
that an export never writes over a file of another kind), or NIL when it gives
none. A name ending in / is a directory: the export goes there under the
note's own name (with no FILE, NIL). Its #+ lines alone are read, as written:
every export takes the name from here, so that the name a note is checked for
is the name it is written to."
  (with-org-note-keywords (text (and file (tuatara.io:parent-path file)) :file file)
    (let ((name (string-trim " " (or (org-export-keyword "EXPORT_FILE_NAME") ""))))
      (cond ((zerop (length name)) nil)
            ((char= (char name (1- (length name))) #\/)
             (and file (replaced-type (org-export-path (concatenate 'string name (tuatara.io:native-file-name file)))
                                      "tex")))
            (t (replaced-type (org-export-path name) "tex"))))))

(defun org-export-title ()
  "The title of the document being written: its #+TITLE: lines joined by
spaces, else its file's name without its ending, else an empty string."
  (let ((title (format nil "~{~a~^ ~}" (org-export-keyword-all "TITLE")))
        (file (org-export-file *org-export*)))
    (if (and (zerop (length title)) file) (tuatara.io:native-file-stem file) title)))

(defun org-export-author ()
  "The author of the document being written, when #+OPTIONS: says to show one:
its #+AUTHOR:, else your name (USER-FULL-NAME); NIL when not shown."
  (and (org-export-option "author") (or (org-export-keyword "AUTHOR") (user-full-name))))

(defun org-export-created ()
  "The time the document is being written, as its {{{created}}} place says it."
  (format-time "%Y-%m-%d %a %H:%M" (org-now)))
