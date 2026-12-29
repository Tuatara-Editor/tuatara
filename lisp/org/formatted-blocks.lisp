;;;; lisp/org/formatted-blocks.lisp --- Dynamic blocks of files with formatted names: links, backlinks, text, sequences.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As Emacs's denote-org writes its dynamic blocks (by Protesilaos Stavrou,
;;;; GPL-3.0-or-later), line for line, so that a note kept in both editors
;;;; stays the same in each: formatted-links lists links to the files whose
;;;; names a regular expression matches, formatted-missing-links those of them
;;;; the file does not link to yet, formatted-backlinks the files that link to
;;;; it, formatted-files and formatted-files-as-headings their text, and
;;;; formatted-sequence a file and those under it in a sequence. Denote's own
;;;; names for them (denote-links and the rest) make the same blocks, their
;;;; regular expressions read as Emacs writes them and case ignored, as Denote
;;;; reads them; formatted-... reads them as Tuatara's searches do (smart
;;;; case). Like every dynamic block they are made on a thread of their own:
;;;; the files are read only as text, the kinds notes are kept in.

(in-package #:tuatara.defaults)

;;; Regular expressions in Org's regexp syntax

(defun org-regexp-char-class (name)
  "What a set of characters holds for the class [:NAME:] of Org's regexp
syntax, written as CL-PPCRE reads it inside [...]: ranges of letters, Latin
ones past ASCII among them; NIL for a class Tuatara does not know."
  (let ((latin (format nil "~c-~c" (code-char #xC0) (code-char #x24F)))
        (punct "!-/:-@\\[-`{-~"))
    (cond ((string= name "digit") "0-9")
          ((string= name "xdigit") "0-9a-fA-F")
          ((string= name "alpha") (format nil "a-zA-Z~a" latin))
          ((string= name "alnum") (format nil "0-9a-zA-Z~a" latin))
          ((string= name "upper") (format nil "A-Z~c-~c" (code-char #xC0) (code-char #xDE)))
          ((string= name "lower") (format nil "a-z~c-~c" (code-char #xDF) (code-char #xFF)))
          ((string= name "word") "\\w")
          ((string= name "space") "\\s")
          ((string= name "blank") " \\t")
          ((string= name "punct") punct)
          ((string= name "cntrl") (format nil "~c-~c" (code-char 0) (code-char 31)))
          ((member name '("ascii" "unibyte") :test #'string=) (format nil "~c-~c" (code-char 0) (code-char 127)))
          ((member name '("nonascii" "multibyte") :test #'string=)
           (format nil "~c-~c" (code-char 128) (code-char (1- char-code-limit))))
          ((string= name "graph") (format nil "!-~~~c-~c" (code-char 161) (code-char (1- char-code-limit))))
          ((string= name "print") (format nil " -~~~c-~c" (code-char 160) (code-char (1- char-code-limit))))
          (t nil))))

(defun org-regexp-to-ppcre (regex)
  "REGEX, a regular expression in Org's regexp syntax, as one CL-PPCRE reads:
its groups, alternatives and counts (a backslash before the bracket, the bar or
the brace) made CL-PPCRE's, and a bracket, bar or brace with no backslash a
letter. Its marks for the text's start and end, the edges of words and symbols,
words and spaces made CL-PPCRE's, [:class:] as ORG-REGEXP-CHAR-CLASS has it. A
backslash in [...] a letter; ^ and $ anchors only where that syntax takes them
so, * + ? at the start letters; a back reference such as \\1 a group of its own,
so that a digit after it stays a digit. As a second value, the scanner for it,
case ignored, refused as a pattern from a file is when it repeats a repeated
part (TUATARA.SYNTAX:COMPILE-PATTERN-OR-WHY), and as a third, when there is no
scanner, the condition saying why. NIL for what cannot be read so: a category, a
syntax class not listed, a backslash at the end, a group not closed."
  (let ((n (length regex)) (i 0) (start t)
        (out (make-string-output-stream)))
    (flet ((emit (text) (write-string text out))
           (fail () (return-from org-regexp-to-ppcre nil)))
      (loop while (< i n)
            do (let ((c (char regex i)) (next-start nil))
                 (incf i)
                 (cond
                   ((char= c #\\)
                    (when (>= i n) (fail))
                    (let ((d (char regex i)))
                      (incf i)
                      (case d
                        (#\( (cond ((and (< (1+ i) n) (char= (char regex i) #\?) (char= (char regex (1+ i)) #\:))
                                    (emit "(?:") (incf i 2))
                                   ((and (< i n) (char= (char regex i) #\?))
                                    ;; \(?3: a group of a number given; a group
                                    (let ((colon (position #\: regex :start i)))
                                      (unless (and colon
                                                   (whole-number regex :start (1+ i) :end colon
                                                                       :digits-only t :most-digits 9))
                                        (fail))
                                      (emit "(") (setf i (1+ colon))))
                                   (t (emit "(")))
                             (setf next-start t))
                        (#\) (emit ")"))
                        (#\| (emit "|") (setf next-start t))
                        (#\{ (emit "{"))
                        (#\} (emit "}"))
                        (#\` (emit "\\A"))
                        (#\' (emit "\\z"))
                        (#\= nil)
                        (#\b (emit "\\b"))
                        (#\B (emit "\\B"))
                        (#\< (emit "\\b(?=\\w)"))
                        (#\> (emit "\\b(?<=\\w)"))
                        (#\_ (when (>= i n) (fail))
                             (case (char regex i)
                               (#\< (emit "(?<![\\w_-])(?=[\\w_-])"))
                               (#\> (emit "(?<=[\\w_-])(?![\\w_-])"))
                               (t (fail)))
                             (incf i))
                        (#\w (emit "\\w"))
                        (#\W (emit "\\W"))
                        ((#\s #\S)
                         (when (>= i n) (fail))
                         (let ((class (char regex i)))
                           (incf i)
                           (emit (cond ((member class '(#\- #\Space)) (if (char= d #\s) "\\s" "\\S"))
                                       ((char= class #\w) (if (char= d #\s) "\\w" "\\W"))
                                       ((char= class #\_) (if (char= d #\s) "[\\w_-]" "[^\\w_-]"))
                                       ((char= class #\.)
                                        (format nil "[~:[^~;~]~a]" (char= d #\s) (org-regexp-char-class "punct")))
                                       (t (fail))))))
                        ((#\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) (emit (format nil "(?:\\~c)" d)))
                        ((#\c #\C) (fail))
                        (t (emit (cl-ppcre:quote-meta-chars (string d)))))))
                   ((char= c #\[)
                    ;; a set of characters: ] first a letter, a backslash a letter, [:class:] as it is
                    (emit "[")
                    (when (and (< i n) (char= (char regex i) #\^)) (emit "^") (incf i))
                    (when (and (< i n) (char= (char regex i) #\])) (emit "\\]") (incf i))
                    (loop (when (>= i n) (fail))
                     (let ((e (char regex i)))
                       (cond ((char= e #\]) (incf i) (emit "]") (return))
                             ((and (char= e #\[) (< (1+ i) n) (char= (char regex (1+ i)) #\:))
                              (let* ((close (search ":]" regex :start2 (+ i 2)))
                                     (class (and close (org-regexp-char-class (subseq regex (+ i 2) close)))))
                                (unless class (fail))
                                (emit class)
                                (setf i (+ close 2))))
                             ((find e "\\[") (emit (format nil "\\~c" e)) (incf i))
                             (t (emit (string e)) (incf i))))))
                   ((char= c #\^) (emit (if start "^" "\\^")) (setf next-start start))
                   ((char= c #\$)
                    (emit (if (or (= i n) (and (< (1+ i) n) (char= (char regex i) #\\) (find (char regex (1+ i)) ")|")))
                              "$" "\\$")))
                   ((find c "*+?") (emit (if start (format nil "\\~c" c) (string c))))
                   ((find c "()|{}") (emit (format nil "\\~c" c)))
                   (t (emit (string c))))
                 (setf start next-start))))
    (let ((translated (get-output-stream-string out)))
      (multiple-value-bind (scanner why)
          (ignoring-errors-reported ("reading the pattern ~a" (tuatara.display:shorten-string translated 200))
            (tuatara.syntax:compile-pattern-or-why translated :case-fold t :untrusted t))
        (values (and scanner translated) scanner why)))))

(defun formatted-block-scanner (params key denote)
  "A function of a text, true when the regular expression a dynamic block's
PARAMS give under KEY matches it (TUATARA.SYNTAX:FILE-PATTERN-TEST): with DENOTE
in Org's regexp syntax, case ignored; else as Tuatara's searches read it, case
ignored unless it has a capital letter. NIL when there is none; :BAD, and said,
when it is no regular expression, is not text (a list), is longer or larger than
a pattern from a file may be, or could take for ever on some text
\(NESTED-REPEAT-TREE-P), such as a repeat of a repeat, a back-reference to a
repeated group or choices that start alike."
  (let ((regex (formatted-param params key)))
    (cond ((null regex) nil)
          ((not (stringp regex))
           (message "The block's ~(~s~) is not read: write it as a string" key)
           :bad)
          (t (multiple-value-bind (scanner why)
                 (if denote
                     (multiple-value-bind (translated scanner why) (org-regexp-to-ppcre regex)
                       (declare (ignore translated))
                       (values scanner why))
                     (ignoring-errors-reported ("reading the pattern ~a" (tuatara.display:shorten-string regex 200))
                       (tuatara.syntax:compile-pattern-or-why regex :untrusted t)))
               (if scanner
                   (tuatara.syntax:file-pattern-test scanner regex)
                   (progn (message "The block's ~(~s~) ~s is ~:[no regular expression~;~:*~a~]" key
                                   (tuatara.display:shorten-string regex 40)
                                   (and (typep why 'tuatara.syntax:pattern-refused) why))
                          :bad)))))))

(defun formatted-param (params key)
  "The value a dynamic block's PARAMS give KEY, the words nil and t taken
as NIL and T."
  (let ((value (getf params key)))
    (cond ((equal value "nil") nil)
          ((equal value "t") t)
          (t value))))

;;; The files, listed as Denote lists them

(defparameter *formatted-block-most-files* 100000
  "The most files a dynamic block of files with formatted names looks at: the
rest of a larger directory left out, and said to be.")

(defun formatted-block-listing (&optional excluded)
  "The files with formatted names in *FORMATTED-FILE-DIRECTORY* and its
subdirectories, as a dynamic block lists them: in each directory the files of
its subdirectories first, then its own, each in order of name.
Hidden files and directories, backups and names with no identifier left out,
links to directories not followed, and the directories whose path from there
EXCLUDED, a function of it, is true of. A list of (PATH . RELATIVE), PATH the
native path, RELATIVE the path from that directory. Each directory is listed as
every walk lists it (DIRECTORY-LISTING); none once the most files are found."
  (let ((count 0) (said nil))
    (labels ((enough ()
               (when (>= count *formatted-block-most-files*)
                 (unless said
                   (setf said t)
                   (message "A dynamic block looks at the first ~:d files only" *formatted-block-most-files*))
                 t))
             (walk (directory relative)
               (dblock-check-stop)
               (let ((entries (sort (loop for (name kind) in (index-directory-entries
                                                              (directory-listing directory :rules nil))
                                          collect (list (if (eq kind :directory) (concatenate 'string name "/") name)
                                                        name kind))
                                    #'string< :key #'car))
                     (below '()) (own '()))
                 (loop for (nil name kind) in entries
                       do (let ((path (concatenate 'string directory name))
                                (inside (concatenate 'string relative name)))
                            (case kind
                              (:directory
                               (unless (or (and excluded (funcall excluded inside)) (enough))
                                 (push (walk (concatenate 'string path "/") (concatenate 'string inside "/")) below)))
                              (:regular
                               (when (and (name-parts name) (not (enough)))
                                 (incf count)
                                 (push (cons path inside) own))))))
                 (nconc (loop for part in (nreverse below) nconc part) (nreverse own)))))
      (walk (directory-name *formatted-file-directory*) ""))))

(defun formatted-own-path ()
  "The native path of the file of the buffer whose block is made, or NIL."
  (let ((file (and *current-buffer* (tuatara.buffer:buffer-file *current-buffer*))))
    (and file (tuatara.io:native file))))

(defun formatted-block-files (params denote &key (omit t) (regexp :regexp))
  "The files a dynamic block's PARAMS name: those whose path from
*FORMATTED-FILE-DIRECTORY* the REGEXP parameter matches (all when it has none),
the file of the block left out with OMIT, then those whose path from there
:NOT-REGEXP matches left out, the directories :EXCLUDED-DIRS-REGEXP matches not
looked in (FORMATTED-BLOCK-SCANNER reads them, DENOTE saying how). :BAD when one
of them is no regular expression."
  (let ((matching (and regexp (formatted-block-scanner params regexp denote)))
        (leaving (formatted-block-scanner params :not-regexp denote))
        (excluded (formatted-block-scanner params :excluded-dirs-regexp denote))
        (own (and omit (formatted-own-path))))
    (if (member :bad (list matching leaving excluded))
        :bad
        (loop for file in (formatted-block-listing excluded)
              when (and (or (null matching) (funcall matching (cdr file)))
                        (not (and own (string= own (car file))))
                        (not (and leaving (funcall leaving (cdr file)))))
              collect file))))

;;; Names, kinds and titles

(defun formatted-name-parts (file)
  "The parts of the name of FILE, (PATH . RELATIVE), as NAME-PARTS gives them:
its identifier, signature, title and keywords, four values, each NIL when
the name has none."
  (name-parts (tuatara.io:native-file-name (cdr file))))

(defun formatted-identifier (file)
  "The identifier in the name of FILE, (PATH . RELATIVE), or NIL."
  (values (formatted-name-parts file)))

(defun formatted-signature (file)
  "The signature in the name of FILE, (PATH . RELATIVE), or NIL."
  (nth-value 1 (formatted-name-parts file)))

(defun formatted-name-title (file)
  "The title in the name of FILE, (PATH . RELATIVE), as it is written there
(my-title), or NIL."
  (nth-value 2 (formatted-name-parts file)))

(defun formatted-name-keywords (file)
  "The keywords in the name of FILE, (PATH . RELATIVE), as one string as they
are written there (alpha_beta), or NIL."
  (let ((keywords (nth-value 3 (formatted-name-parts file))))
    (and keywords (format nil "~{~a~^_~}" keywords))))

(defun formatted-file-kind (file &optional text)
  "The kind of note FILE, (PATH . RELATIVE), is by the end of its name. It is
:ORG (.org), :MARKDOWN-YAML or, when its TEXT has a title = line and no title:
line, :MARKDOWN-TOML (.md), :TEXT (.txt); NIL for another kind of file, an
encrypted one too."
  (let ((extension (name-extension (tuatara.io:native-file-name (cdr file)))))
    (cond ((string-equal extension ".org") :org)
          ((string-equal extension ".md")
           (if (and text (not (cl-ppcre:scan "(?im)^title[ \\t]*:" text)) (cl-ppcre:scan "(?im)^title[ \\t]*=" text))
               :markdown-toml
               :markdown-yaml))
          ((string-equal extension ".txt") :text)
          (t nil))))

(defun formatted-file-text (file)
  "The text of FILE, (PATH . RELATIVE), as a dynamic block reads it
(DBLOCK-SOURCE-TEXT): its buffer's when open, else the disk's; NIL when it
cannot be read, and for an encrypted file (ENCRYPTED-FILE-P), even one a
buffer shows decrypted, so that no block carries its text, its links or its
title into another file."
  (let ((text (dblock-source-text (car file))))
    (unless (encrypted-file-p (car file) text)
      text)))

(defun formatted-file-head (file)
  "The start of the text of FILE, (PATH . RELATIVE), as FORMATTED-FILE-TEXT
reads it, enough for its title and tags (DBLOCK-SOURCE-HEAD): a long note is
never read whole for them. NIL as for FORMATTED-FILE-TEXT."
  (let ((head (dblock-source-head (car file))))
    (unless (encrypted-file-p (car file) head)
      head)))

(defun formatted-front-matter (text kind)
  "The title, the tags and the identifier the front matter of TEXT gives, as
three values, read as a note of KIND (FORMATTED-FILE-KIND) writes them
\(FRONT-MATTER)."
  (front-matter text (if (member kind '(:markdown-yaml :markdown-toml)) :markdown kind)))

(defun formatted-title-or-name (file kind &optional (text nil text-given))
  "The title of FILE, (PATH . RELATIVE), its front matter read as a note of
KIND writes it: for a note of a kind notes are kept in, the title of its front
matter, else of its name, else an empty string. TEXT is the start of FILE's
text when it is given (FORMATTED-FILE-HEAD), read when it is not."
  (let ((name-title (formatted-name-title file)))
    (if (formatted-file-kind file)
        (or (and kind (let ((text (if text-given text (formatted-file-head file))))
                        (and text (formatted-front-matter text kind))))
            name-title
            "")
        (or name-title ""))))

(defun formatted-link-title (file &optional kind)
  "The title of FILE, (PATH . RELATIVE), read as a note of KIND writes it
\(FORMATTED-TITLE-OR-NAME), of its own kind when KIND is NIL. Only the start of
FILE is read, once."
  (let* ((text (and (formatted-file-kind file) (formatted-file-head file)))
         (kind (or kind (formatted-file-kind file text))))
    (formatted-title-or-name file kind text)))

(defun formatted-link-description (file &optional kind)
  "The label of a link to FILE, (PATH . RELATIVE): its signature, two spaces
and its title when it has a signature, else its title (FORMATTED-LINK-TITLE,
read as a note of KIND writes it)."
  (let ((title (formatted-link-title file kind))
        (signature (formatted-signature file)))
    (if signature (format nil "~a  ~a" signature title) title)))

(defun formatted-denote-link (file description id-only)
  "An Org link to FILE, (PATH . RELATIVE), by its identifier, labelled
DESCRIPTION; with ID-ONLY, or with no DESCRIPTION, the identifier alone."
  (org-link-text (format nil "denote:~a" (formatted-identifier file)) (if id-only "" description)))

(defun formatted-identifier-date (identifier)
  "The date IDENTIFIER (20260106T090000) stands for, 2026-01-06, or NIL when it is not a date."
  (and identifier (identifier-at-start-p identifier) (identifier-date identifier)))

(defun formatted-link-lines (files id-only include-date &optional denote)
  "The lines of a block of links to FILES, (PATH . RELATIVE) each: - and a
link, labelled as FORMATTED-LINK-DESCRIPTION labels it, the titles as their
notes write them, each read as a note of its own kind; with INCLUDE-DATE that
label and the date of its identifier, or with DENOTE, as Denote has it, the
title alone and the date; with ID-ONLY the identifier alone."
  (with-output-to-string (out)
    (loop with count = (max 1 (length files))
          for file in files
          for i from 0
          do (dblock-progress (/ i count))
          (let ((description
                 (cond (id-only nil)
                       (include-date
                        (let* ((title (if denote (formatted-link-title file) (formatted-link-description file)))
                               (date (formatted-identifier-date (formatted-identifier file))))
                          (if date (format nil "~a (~a)" title date) title)))
                       (t (formatted-link-description file)))))
            (format out "- ~a~%" (formatted-denote-link file description id-only))))))

;;; Sorting

(defparameter *formatted-sort-components* '("identifier" "title" "keywords" "signature" "last-modified" "random")
  "What a block of files with formatted names can be sorted by: a part of
their names, when they last changed, or chance.")

(defun formatted-block-sorted (files component reverse)
  "FILES, (PATH . RELATIVE) each, sorted by COMPONENT: \"title\", \"keywords\",
\"signature\" or \"identifier\" of their names (one with none after those with
one), \"last-modified\" (the latest first), \"random\"; another, or NIL, leaves
them in order. REVERSE turns the order round, but for random."
  (let ((part (cond ((equal component "title") #'formatted-name-title)
                    ((equal component "keywords") #'formatted-name-keywords)
                    ((equal component "signature") #'formatted-signature)
                    ((equal component "identifier") #'formatted-identifier))))
    (cond ((equal component "random")
           (let ((vector (coerce files 'vector)))
             (loop for i from (1- (length vector)) downto 1
                   do (rotatef (aref vector i) (aref vector (random (1+ i)))))
             (coerce vector 'list)))
          (t (flet ((sorted-by (key predicate)
                      ;; each file's key worked out once, not at each comparison
                      (mapcar #'cdr (stable-sort (mapcar (lambda (file) (cons (funcall key file) file)) files)
                                                 predicate :key #'car))))
               (let ((sorted (cond (part
                                    (sorted-by part (lambda (one two)
                                                      (cond ((or (null one) (string= one "")) nil)
                                                            ((or (null two) (string= two "")) t)
                                                            (t (string< one two))))))
                                   ((equal component "last-modified")
                                    (sorted-by (lambda (file)
                                                 (let ((stamp (tuatara.io:path-stamp (car file) :failure nil)))
                                                   (if stamp (tuatara.io:stamp-mtime stamp) 0)))
                                               #'>))
                                   (t (copy-list files)))))
                 (if reverse (reverse sorted) sorted)))))))

;;; Links in a note's text

(defparameter *formatted-org-link-re*
  (cl-ppcre:create-scanner "\\[\\[denote:([^\\]\\[:\\n]*)(?:::[^\\]\\[\\n]*)?\\][\\]\\[]")
  "A link to a note by its identifier as an Org note writes it, labelled or
not, to the note or a place in it: the identifier the first group. Only the
link's start is matched, up to its label or its end, so that no run of text
is read again for each bracket of a line.")

(defparameter *formatted-markdown-link-re*
  (cl-ppcre:create-scanner
   "\\]\\(denote:([^\\]\\[()\\s:]*)(?:::[^\\]\\[()\\n]*)?\\)|\\[\\[denote:([^\\]\\[:\\n]*)(?:::[^\\]\\[\\n]*)?\\]\\]")
  "A link to a note by its identifier as Markdown writes it, or as an Org note
writes one with no label: the identifier the first or the second group. Only
what follows a Markdown link's label is matched, so that no run of text is
read again for each bracket of a line.")

(defun formatted-linked-identifiers (text kind)
  "The identifiers the links of TEXT, a note of KIND, lead to, each once, in a
hash table. Complexity: O(the length of TEXT)."
  (let ((found (make-hash-table :test 'equal))
        (markdown (member kind '(:markdown-yaml :markdown-toml))))
    (cl-ppcre:do-scans (start end starts ends (if markdown *formatted-markdown-link-re* *formatted-org-link-re*) text)
      (let ((group (if (aref starts 0) 0 1)))
        (when (aref starts group)
          (setf (gethash (subseq text (aref starts group) (aref ends group)) found) t))))
    found))

;;; Backlinks

(defun formatted-backlinks (identifier files)
  "The FILES, (PATH . RELATIVE) each, that link to the note IDENTIFIER, in the
order: by kind, Org, Markdown, then text; of each kind first those with a link
to the note itself, then those with a link to a place in it (::), each in the
order of FILES. Each file is read once, and its text let go."
  (let ((whole (make-hash-table)) (place (make-hash-table)))
    (loop with count = (max 1 (length files))
          for file in files
          for i from 0
          do (dblock-progress (/ i count))
          (let* ((text (and (formatted-file-kind file) (formatted-file-text file)))
                 (kind (and text (formatted-file-kind file text))))
            (when (and text (gethash identifier (formatted-linked-identifiers text kind)))
              (let ((markdown (member kind '(:markdown-yaml :markdown-toml))))
                (if (search (format nil (if markdown "(denote:~a)" "[denote:~a]") identifier) text)
                    (push file (gethash kind whole))
                    (when (search (format nil (if markdown "(denote:~a::" "[denote:~a::") identifier) text)
                      (push file (gethash kind place))))))))
    (loop for kind in '(:org :markdown-yaml :markdown-toml :text)
          append (reverse (gethash kind whole))
          append (reverse (gethash kind place)))))

(defun formatted-heading-backlinks (identifier custom-id files)
  "The FILES, (PATH . RELATIVE) each, whose text links to the place CUSTOM-ID
of the note IDENTIFIER (IDENTIFIER::#CUSTOM-ID), in order."
  (let ((target (cl-ppcre:create-scanner
                 ;; as far as the link's end: intro is not the start of intro-2
                 (format nil "~a[\\])]" (cl-ppcre:quote-meta-chars (format nil "~a::#~a" identifier custom-id))))))
    (loop with count = (max 1 (length files))
          for file in files
          for i from 0
          do (dblock-progress (/ i count))
          when (and (formatted-file-kind file)
                    (let ((text (formatted-file-text file))) (and text (cl-ppcre:scan target text))))
          collect file)))

(defun formatted-own-custom-id ()
  "The CUSTOM_ID of the headline the block being made is under, or NIL."
  (let* ((tree (and *dblock-own* (org-parse-tree *dblock-own*)))
         (headline (and tree *dblock-position* (org-current-headline tree *dblock-position*))))
    (and headline (org-headline-property headline "CUSTOM_ID"))))

;;; The text of files

(defparameter *formatted-separator* (format nil "~%~%~a~%~%~%" (make-string 50 :initial-element #\-))
  "What stands between the texts of files a block holds when its
:file-separator is t.")

(defparameter *formatted-block-most-text* (* 64 1024 1024)
  "The most characters of files' text a dynamic block holds: the files past
that left out, and said to be.")

(defun formatted-escape-code (text)
  "TEXT with a zero-width space before each #+ that begins a line, spaces
before it or not, as a file's text is written into a block, so that
its keywords are not taken for the note's own."
  (cl-ppcre:regex-replace-all "(?m)^([ \\t]*)#\\+" text (format nil "\\1~a#+" *org-zero-width-space*)))

(defun formatted-indent-lines (text column)
  "TEXT with each line that holds more than spaces begun at COLUMN, its own
indentation left out, and each line of spaces only made empty."
  (cl-ppcre:regex-replace-all
   "(?m)^[ \\t]*([^\\n]?)"
   text
   (lambda (match first &rest more)
     (declare (ignore match more))
     (if (string= first "") "" (concatenate 'string (spaces column) first)))
   :simple-calls t))

(defun formatted-without-front-matter (text how)
  "TEXT with its front matter left out, as a block's :no-front-matter says
HOW: a number, that many lines; else up to the first empty line and it, the
text kept whole when it has none."
  (if (integerp how)
      (let ((at 0))
        (loop repeat how
              while (< at (length text))
              do (setf at (let ((newline (position #\Newline text :start at)))
                            (if newline (1+ newline) (length text)))))
        (subseq text at))
      (multiple-value-bind (start end) (cl-ppcre:scan "(?m)^$" text)
        (declare (ignore start))
        (if (and end (< end (length text)))
            (subseq text (1+ end))
            text))))

(defun formatted-file-contents (file no-front-matter add-links)
  "The text of FILE, (PATH . RELATIVE), as a block of files' text holds it:
its front matter left out as NO-FRONT-MATTER says; with ADD-LINKS a link to
it first and its text indented by two, the link of its identifier alone when
ADD-LINKS is id-only; each #+ beginning a line escaped. NIL when it cannot
be read."
  (let ((text (formatted-file-text file)))
    (when text
      (let* ((text (if no-front-matter (formatted-without-front-matter text no-front-matter) text))
             (text (if add-links (formatted-indent-lines text 2) text)))
        (concatenate 'string
                     (if add-links
                         (let ((id-only (equalp add-links "id-only")))
                           (format nil "- ~a~%~%"
                                   (formatted-denote-link file (and (not id-only) (formatted-link-description file))
                                                          id-only)))
                         "")
                     (formatted-escape-code text))))))

(defun formatted-heading-contents (file add-links exclude-tags &optional denote)
  "The text of FILE, (PATH . RELATIVE), an Org note, as a block of files'
text under headlines holds it: its front matter, up to the first
empty line, left out and its #+title made a headline above its own, which go
one level down, its #+filetags that headline's tags unless EXCLUDE-TAGS (with
DENOTE a space still after the title, as Denote leaves it), the title a link
to it with ADD-LINKS; each #+ beginning a line escaped. A note
with no title or no tags gets no headline. NIL when it cannot be read."
  (let ((text (formatted-file-text file)))
    (when text
      (multiple-value-bind (title tags) (formatted-front-matter text :org)
        (let* ((tags (cond ((and exclude-tags denote) " ") (exclude-tags "") (tags (format nil " :~{~a:~}" tags))))
               (body (formatted-without-front-matter text t))
               (heading (cond ((not (and title tags)) "")
                              (add-links (format nil "* ~a~a~%~%" (formatted-denote-link file title nil) tags))
                              (t (format nil "* ~a~a~%~%" title tags))))
               ;; the tags put in their column first, then the note's own headlines a level down
               (aligned (and title tags (not exclude-tags)))
               (heading (if aligned (formatted-tags-aligned heading) heading))
               (body (if aligned (formatted-tags-aligned body) body))
               (body (org-shift-levels body 1)))
          (formatted-escape-code (concatenate 'string heading body)))))))

(defun formatted-tags-aligned (text)
  "TEXT, Org's, with the tags of its headlines where *ORG-TAGS-COLUMN* says."
  (text-with-edits text (org-tags-alignment-edits (org-headlines (org-parse text)) text)))

(defun formatted-final-newline (text)
  "TEXT, a block's, ending with a line end unless it is empty."
  (if (string= text "") text (ensure-final-newline text)))

;;; Sequences

(defun formatted-sequence-p (signature)
  "True when SIGNATURE is a sequence, numbered 1=1=2 or written with letters,
1a2."
  (and signature
       (plusp (length signature))
       (digit-char-p (char signature 0))
       (not (char= (char signature (1- (length signature))) #\=))
       (every (lambda (c) (or (alphanumericp c) (char= c #\=))) signature)))

(defun formatted-sequence-numeric-p (sequence)
  "True when SEQUENCE is numbered: digits and =."
  (and (formatted-sequence-p sequence) (every (lambda (c) (or (digit-char-p c) (char= c #\=))) sequence)))

(defun formatted-sequence-parts (sequence)
  "The levels of SEQUENCE: 1=1=2 as (1 1 2), 1a2 as (1 a 2), as strings."
  (if (formatted-sequence-numeric-p sequence)
      (remove "" (cl-ppcre:split "=" sequence) :test #'string=)
      (cl-ppcre:all-matches-as-strings "[0-9]+|[A-Za-z]+" (remove #\= sequence))))

(defun formatted-sequence-key (sequence)
  "What SEQUENCE is ordered by, as strings are (STRING<): each level written
after its length, so that a shorter one comes first however long they are
\(99999 before 100000, z before za), the levels joined by =."
  (format nil "~{~a~^=~}" (mapcar (lambda (part) (format nil "~6,'0d~a" (length part) part))
                                  (formatted-sequence-parts sequence))))

(defun formatted-sequence-files (files)
  "Those of FILES, (PATH . RELATIVE) each, whose signature is a sequence."
  (remove-if-not (lambda (file) (formatted-sequence-p (formatted-signature file))) files))

(defun formatted-sequence-family (sequence files)
  "Of FILES with sequences, the one whose sequence is SEQUENCE (an Org one
first when there are more) and those under it at any depth, numbered as it
is; NIL when there is none of the first."
  (let* ((parts (formatted-sequence-parts sequence))
         (depth (length parts))
         (same (remove-if-not (lambda (file) (string= sequence (formatted-signature file))) files))
         (parent (if (rest same)
                     (or (find :org same :key #'formatted-file-kind) (find-if #'formatted-file-kind same) (first same))
                     (first same)))
         (children (remove-if-not (lambda (file)
                                    (let ((other (formatted-signature file)))
                                      (and (formatted-sequence-p other)
                                           (eq (not (formatted-sequence-numeric-p other))
                                               (not (formatted-sequence-numeric-p sequence)))
                                           (let ((other-parts (formatted-sequence-parts other)))
                                             (and (> (length other-parts) depth)
                                                  (every #'string= parts other-parts))))))
                                  files)))
    (and parent (cons parent children))))

(defun formatted-sequence-lines (files depth denote)
  "The lines of a sequence block of FILES with sequences: in the order of
their sequences, those within DEPTH levels of the first (all with no DEPTH),
each a list item indented by two for each level below it, its link labelled
as FORMATTED-LINK-DESCRIPTION labels it (its sequence and title), or with
DENOTE, as Denote has it, by its sequence, a colon and that label."
  (let* ((sorted (stable-sort (copy-list files) #'string< :key (lambda (file)
                                                                 (formatted-sequence-key (formatted-signature file)))))
         (root (length (formatted-sequence-parts (formatted-signature (first sorted)))))
         (kept (remove-if-not (lambda (file)
                                (or (not (integerp depth))
                                    (<= (length (formatted-sequence-parts (formatted-signature file)))
                                        (+ root depth -1))))
                              sorted)))
    (with-output-to-string (out)
      (dolist (file kept)
        (let ((sequence (formatted-signature file)))
          (format out "~a- ~a~%"
                  (spaces (* 2 (- (length (formatted-sequence-parts sequence)) root)))
                  (formatted-denote-link file (if denote
                                                  (format nil "~a: ~a" sequence (formatted-link-description file))
                                                  (formatted-link-description file))
                                         nil)))))))

;;; The writers

(defun formatted-block-name-line (params)
  "The #+name: line a block's :block-name asks for, or an empty string."
  (let ((name (formatted-param params :block-name)))
    (if name (format nil "#+name: ~a~%" name) "")))

(defun formatted-files-asked (params denote &rest keys)
  "The files a block's PARAMS name (FORMATTED-BLOCK-FILES, given KEYS); when
one of its patterns is no regular expression the block is not made
\(FORMATTED-BLOCK-TEXT)."
  (let ((files (apply #'formatted-block-files params denote keys)))
    (when (eq files :bad) (throw 'formatted-block-refused nil))
    files))

(defun formatted-sorted-as-asked (params files)
  "FILES sorted as a block's PARAMS say with :sort-by-component and
:reverse-sort (FORMATTED-BLOCK-SORTED)."
  (let ((component (formatted-param params :sort-by-component)))
    (when (and component (not (member component *formatted-sort-components* :test #'equal)))
      (message "The block's :sort-by-component ~a is not one of ~{~a~^, ~}: the order is left as it is"
               component *formatted-sort-components*))
    (formatted-block-sorted files component (formatted-param params :reverse-sort))))

(defun formatted-links-of (params files denote)
  "The lines of a block of links to FILES, as the block's PARAMS ask for them
(FORMATTED-LINK-LINES, DENOTE saying whose labels): with :id-only the
identifiers alone, with :include-date the dates of the notes."
  (formatted-link-lines files (formatted-param params :id-only) (formatted-param params :include-date) denote))

(defun formatted-links-text (params denote)
  "The text of a block of links to the files its PARAMS name (DENOTE as
FORMATTED-BLOCK-TEXT takes it)."
  (concatenate 'string (formatted-block-name-line params)
               (formatted-links-of params (formatted-sorted-as-asked params (formatted-files-asked params denote))
                                   denote)))

(defun formatted-text-outside-block (params)
  "The text of the note whose block is made, the block's own contents (the
:content PARAMS give) left out, so that the links it wrote before are not
read as the note's own; the whole text when they are not found where the
block begins (*DBLOCK-POSITION*)."
  (let* ((text (org-parse-text *dblock-own*))
         (content (getf params :content))
         (start (and *dblock-position* (stringp content)
                     (let ((line-end (position #\Newline text :start *dblock-position*)))
                       (and line-end (1+ line-end)))))
         (end (and start (+ start (length content)))))
    (if (and end (<= end (length text)) (string= content text :start2 start :end2 end))
        (concatenate 'string (subseq text 0 start) (subseq text end))
        text)))

(defun formatted-missing-links-text (params denote)
  "The text of a block of links to the files its PARAMS name that the note
does not link to yet, the block's own links not counted; under its denote-
name (DENOTE), as Denote has it: every link of the note counted, the block's
too, and none for a note that links to none of them."
  (let* ((linked (formatted-linked-identifiers (if denote
                                                   (org-parse-text *dblock-own*)
                                                   (formatted-text-outside-block params))
                                               :org))
         (missing (remove-if (lambda (file) (gethash (formatted-identifier file) linked))
                             (formatted-files-asked params denote))))
    (concatenate 'string (formatted-block-name-line params)
                 (formatted-links-of params (if (and denote (zerop (hash-table-count linked)))
                                                '()
                                                (formatted-sorted-as-asked params missing))
                                    denote))))

(defun formatted-backlinks-text (params denote)
  "The text of a block of links to the files that link to the note it is in,
or with :this-heading-only to the headline it is under (its CUSTOM_ID); NIL,
and said, when the note has no identifier or the headline no CUSTOM_ID."
  (let* ((own (formatted-own-path))
         (identifier (and own (values (name-parts (tuatara.io:native-file-name own))))))
    (cond ((null identifier)
           (message "This file has no identifier in its name: nothing links to it")
           nil)
          ;; a file outside the directory has none
          ((not (uiop:string-prefix-p (directory-name *formatted-file-directory*) own)) (string #\Newline))
          (t
           (let* ((heading (formatted-param params :this-heading-only))
                  (custom-id (and heading (formatted-own-custom-id))))
             (if (and heading (null custom-id))
                 (progn (message "The headline of the block has no CUSTOM_ID to link to") nil)
                 (let ((found (if heading
                                  (formatted-heading-backlinks identifier custom-id
                                                               (formatted-files-asked params denote :regexp nil))
                                  (formatted-backlinks identifier
                                                       (formatted-files-asked params denote :regexp nil :omit nil)))))
                   (cond ((null found) (string #\Newline))
                         (denote (formatted-links-of params (formatted-sorted-as-asked params found) denote))
                         (t (concatenate 'string (formatted-block-name-line params)
                                         (formatted-links-of params (formatted-sorted-as-asked params found)
                                                             denote)))))))))))

(defun formatted-texts-text (params pieces separator)
  "The text of a block of files' text: PIECES, each file's, joined with
SEPARATOR (FORMATTED-JOINED), after the #+name: line PARAMS ask for."
  (formatted-final-newline (concatenate 'string (formatted-block-name-line params)
                                        (joined-text pieces separator))))

(defun formatted-pieces (files function)
  "What FUNCTION gives for each of FILES, an empty string where it gives NIL,
the block's progress told as it goes: at most *FORMATTED-BLOCK-MOST-TEXT*
characters of them, the files past that never read, and said to be."
  (let ((total 0) (pieces '()))
    (loop with count = (max 1 (length files))
          for file in files
          for i from 0
          do (dblock-progress (/ i count))
             (let ((piece (or (funcall function file) "")))
               (when (> (incf total (length piece)) *formatted-block-most-text*)
                 (message "The block holds the first ~:d characters of the files only" *formatted-block-most-text*)
                 (return))
               (push piece pieces)))
    (nreverse pieces)))

(defun formatted-regexp-given-p (params)
  "True when a block of notes' text has the :regexp its PARAMS need; else
NIL, said, and the block is left as it is: without one it would hold the
text of every note."
  (or (formatted-param params :regexp)
      (progn (message "The block ~a needs a :regexp naming the notes whose text it holds" (getf params :name))
             nil)))

(defun formatted-files-text (params denote)
  "The text of a block holding the text of the notes its PARAMS name (a
:regexp needed), parted by its :file-separator, their front matter left out as
:no-front-matter says, each with a link to it first with :add-links."
  (if (not (formatted-regexp-given-p params))
      nil
      (let ((no-front-matter (formatted-param params :no-front-matter))
            (add-links (formatted-param params :add-links))
            (separator (let ((s (formatted-param params :file-separator)))
                         (cond ((null s) "")
                               ((not (stringp s)) *formatted-separator*)
                               ;; a line of its own, so that it never runs into the next note's first line
                               ((or denote (string= s "")) s)
                               (t (ensure-final-newline s))))))
        (formatted-texts-text params
                              (formatted-pieces (remove-if-not #'formatted-file-kind
                                                               (formatted-sorted-as-asked
                                                                params (formatted-files-asked params denote)))
                                                (lambda (file)
                                                  (formatted-file-contents file no-front-matter add-links)))
                              separator))))

(defun formatted-files-as-headings-text (params denote)
  "The text of a block holding the Org notes its PARAMS name (a :regexp
needed), each under a headline of its title (FORMATTED-HEADING-CONTENTS)."
  (if (not (formatted-regexp-given-p params))
      nil
      (let ((add-links (formatted-param params :add-links))
            (exclude-tags (formatted-param params :exclude-tags)))
        (formatted-texts-text params
                              (formatted-pieces (remove-if-not (lambda (file) (eq (formatted-file-kind file) :org))
                                                               (formatted-sorted-as-asked
                                                                params (formatted-files-asked params denote)))
                                                (lambda (file)
                                                  (formatted-heading-contents file add-links exclude-tags denote)))
                              ""))))

(defun formatted-sequence-text (params denote)
  "The text of a block of links to the notes in the sequence its :sequence
names and those under it, within its :depth (FORMATTED-SEQUENCE-LINES); all
the notes with sequences when it names none; NIL, and said, when no note has
that sequence."
  (let* ((sequence (let ((s (formatted-param params :sequence))) (if (stringp s) s (and s (princ-to-string s)))))
         (all (formatted-sequence-files (formatted-files-asked params denote :regexp nil :omit nil)))
         (named (not (or (null sequence) (string= sequence "") (string= sequence ".+"))))
         (family (if named (formatted-sequence-family sequence all) all)))
    (cond ((and named (null family))
           (message "No file has the sequence ~a" sequence)
           nil)
          ((null family) (string #\Newline))
          (t (concatenate 'string (formatted-block-name-line params)
                          (formatted-sequence-lines family (formatted-param params :depth) denote))))))

(defparameter *formatted-block-kinds*
  (let ((chosen '(:not-regexp :excluded-dirs-regexp :sort-by-component :reverse-sort)))
    `(("links" formatted-links-text :regexp ,@chosen :id-only :include-date :block-name)
      ("missing-links" formatted-missing-links-text :regexp ,@chosen :id-only :include-date :block-name)
      ("backlinks" formatted-backlinks-text ,@chosen :id-only :include-date :this-heading-only :block-name)
      ("files" formatted-files-text :regexp ,@chosen :no-front-matter :file-separator :add-links :block-name)
      ("files-as-headings" formatted-files-as-headings-text :regexp ,@chosen :add-links :exclude-tags :block-name)
      ("sequence" formatted-sequence-text :sequence :depth :not-regexp :excluded-dirs-regexp :block-name)))
  "The kinds of dynamic blocks of files with formatted names, each with the
function making its text and the parameters it reads: each kind is the writer
formatted-KIND, and denote-KIND too.")

(defun formatted-unread-parameters (kind params)
  "The parameters of a block of KIND its PARAMS give a value, other than NIL,
that its kind does not read though another kind does: written by mistake."
  (let ((reads (cddr (assoc kind *formatted-block-kinds* :test #'string=)))
        (known (remove-duplicates (loop for entry in *formatted-block-kinds* append (cddr entry)))))
    (loop for (key value) on params by #'cddr
          when (and (member key known) (not (member key reads)) (formatted-param (list key value) key))
            collect key)))

(defun formatted-block-text (kind params denote)
  "The text of a dynamic block of files with formatted names of KIND (one of
*FORMATTED-BLOCK-KINDS*) its PARAMS ask for; DENOTE when the block has its
denote- name (its regular expressions in Org's regexp syntax). NIL, and said,
when it cannot be made: the block is then left as it is."
  (let ((unread (formatted-unread-parameters kind params)))
    (when unread
      (message "The block ~a does not read ~{~(~s~)~^, ~}" (getf params :name) unread)))
  (catch 'formatted-block-refused
    (funcall (second (assoc kind *formatted-block-kinds* :test #'string=)) params denote)))

(loop for (kind) in *formatted-block-kinds*
      do (let ((kind kind))
           (setf (gethash (format nil "formatted-~a" kind) *dblock-writers*)
                 (lambda (params) (formatted-block-text kind params nil))
                 (gethash (format nil "denote-~a" kind) *dblock-writers*)
                 (lambda (params) (formatted-block-text kind params t)))))

;;; Putting the blocks in

(defun read-formatted-block-regex (words)
  "Ask for a regular expression the names of files with formatted names are
to match, for what WORDS says is done with it, read as Tuatara's searches
read it (smart case, \\<pattern>\\[search-toggle-regex] for literal text), the files it
matches listed as it is typed; NIL, and said, when it is no regular expression."
  (let ((regex (read-formatted-files-query words #'formatted-files-matching)))
    (cond ((string= regex "") (message "No regular expression given") nil)
          ((tuatara.syntax:compile-pattern-or-why regex) regex)
          (t (message "~a is no regular expression" regex) nil))))

(defun formatted-block-params (regex sort &rest more)
  "The parameters of a new block of the files whose names REGEX matches, in
the order its #+BEGIN: line gives them: none left out, its files sorted by
SORT (NIL for the block's own order), then MORE."
  (list* :regexp regex :not-regexp nil :excluded-dirs-regexp nil :sort-by-component sort :reverse-sort nil more))

(defun read-formatted-sort-component ()
  "Ask what a block's files are to be sorted by (*FORMATTED-SORT-COMPONENTS*),
as a word for its #+BEGIN: line."
  (make-symbol (string-upcase (completing-read "Sort the files by: " *formatted-sort-components* :require-match t))))

(defun read-formatted-sequence ()
  "Ask for one of the files with formatted names whose signature is a
sequence, listed in the order of their sequences as they are found in the
background (READ-FORMATTED-FILE); its sequence, or NIL when none was chosen."
  (flet ((sequence-of (relative) (nth-value 1 (name-parts (tuatara.io:native-file-name relative)))))
    (let ((chosen (read-formatted-file "The file whose sequence to list: "
                                       :keep (lambda (relative) (formatted-sequence-p (sequence-of relative)))
                                       :predicate #'string<
                                       :key (lambda (entry) (formatted-sequence-key (sequence-of (first entry))))
                                       :none "none has a sequence")))
      (and chosen (sequence-of chosen)))))

(define-command insert-formatted-links-block ()
  "Put in a dynamic block of links to the files with formatted names whose
names a regular expression matches (a block also written denote-links): asked
for, the files it matches listed as it is typed; the links labelled with the
files' signatures and titles. \\[org-dblock-update] on the block makes it
again; the parameters on its #+BEGIN: line say what more it does
\(:not-regexp, :sort-by-component, :reverse-sort, :id-only, :include-date)."
  (let ((regex (read-formatted-block-regex "links to files whose names match")))
    (when regex
      (dblock-insert "formatted-links" (formatted-block-params regex nil :id-only nil :include-date nil)))))

(define-command insert-formatted-missing-links-block ()
  "Put in a dynamic block of links to the files with formatted names whose
names a regular expression matches and that this file does not link to yet,
(a block also written denote-missing-links): the regular expression asked for,
the files it matches listed as it is typed."
  (let ((regex (read-formatted-block-regex "missing links to files whose names match")))
    (when regex
      (dblock-insert "formatted-missing-links" (formatted-block-params regex nil :id-only nil :include-date nil)))))

(define-command insert-formatted-backlinks-block ()
  "Put in a dynamic block of links to the files with formatted names that link
to this one (a block also written denote-backlinks). With :this-heading-only t
on its #+BEGIN: line, those that link to the headline it is under, by its
CUSTOM_ID."
  (dblock-insert "formatted-backlinks" (list :excluded-dirs-regexp nil :sort-by-component nil :reverse-sort nil
                                             :id-only nil :this-heading-only nil :include-date nil)))

(define-command insert-formatted-files-block ()
  "Put in a dynamic block holding the text of the files with formatted names
whose names a regular expression matches (a block also written denote-files):
the regular expression and the order of the files asked for. Only notes are
read, Org, Markdown and text files; :no-front-matter, :file-separator and
:add-links on its #+BEGIN: line say more of how."
  (let ((regex (read-formatted-block-regex "text of files whose names match")))
    (when regex
      (dblock-insert "formatted-files" (formatted-block-params regex (read-formatted-sort-component)
                                                               :no-front-matter nil :file-separator nil
                                                               :add-links nil)))))

(define-command insert-formatted-files-as-headings-block ()
  "Put in a dynamic block holding the text of the Org files with formatted
names whose names a regular expression matches, each under a headline of its
title and tags, its own headlines a level down (a block also written
denote-files-as-headings): the regular expression and the order of the
files asked for."
  (let ((regex (read-formatted-block-regex "Org files whose names match, as headlines")))
    (when regex
      (dblock-insert "formatted-files-as-headings" (formatted-block-params regex (read-formatted-sort-component)
                                                                           :add-links nil :exclude-tags nil)))))

(define-command insert-formatted-sequence-block ()
  "Put in a dynamic block listing a file with a sequence for its signature and
those under it (a block also written denote-sequence): the file asked for, and
how many levels to list, its own the first."
  (let ((sequence (read-formatted-sequence)))
    (when sequence
      (let ((depth (read-whole-number "Levels (default ~d): " 2
                                      :details "How many levels of the sequence to list, the file's own the first.")))
        (dblock-insert "formatted-sequence" (list :sequence sequence :depth depth))))))

(loop for (name command) in '(("formatted-links" insert-formatted-links-block)
                              ("formatted-missing-links" insert-formatted-missing-links-block)
                              ("formatted-backlinks" insert-formatted-backlinks-block)
                              ("formatted-files" insert-formatted-files-block)
                              ("formatted-files-as-headings" insert-formatted-files-as-headings-block)
                              ("formatted-sequence" insert-formatted-sequence-block))
      do (setf (gethash name *dblock-inserters*) command))
