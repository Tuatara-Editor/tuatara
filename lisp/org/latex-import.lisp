;;;; lisp/org/latex-import.lisp --- A LaTeX document given made a template and a note template to write in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; LATEX-IMPORT reads a LaTeX document someone gave you to write a report
;;;; in and makes of it what M-x export-template-from-latex promises:
;;;;
;;;; - A LaTeX template, latex-templates/NAME.tex, the document as it is up
;;;;   to its first \section (or \chapter, \part), its preamble, cover and
;;;;   facts, with each field a place, as \title, \author and \date; a value
;;;;   defined in the preamble (\newcommand{\refnumber}{REF-0001}, \def);
;;;;   in the front, placeholder text ([Enter name], <Version>, «Date»), a
;;;;   tabular row of labels and values (REFERENCE: & REF-XXXX) and a line
;;;;   labelled "Version: 0.1". The text from the first section on becomes
;;;;   {{{body}}}; the packages an Org note's text needs are loaded before
;;;;   \begin{document} unless the document loads them itself.
;;;;
;;;; - Its note template, note-templates/NAME.org, as template-import.lisp
;;;;   writes one, with the fields, then the document's text as Org: its
;;;;   sections headings (a starred one unnumbered, those after \appendix
;;;;   tagged :appendix:), its lists, tables with their captions, pictures
;;;;   (saved in note-templates/NAME-media/), footnotes, bold, italic, links
;;;;   and formulas.
;;;;
;;;; A place written in it already, {{{case}}}, is a field as it is. A
;;;; document that has {{{body}}} already is a Tuatara template: it is taken
;;;; as it is, and its places are the note template's fields.
;;;;
;;;; The document is only read: nothing in it is run, \input files are not
;;;; read, and a picture is taken only from its directory or the directories in it.
;;;; Nothing is written beside it.

(in-package #:tuatara.defaults)

(defvar *latex-org-source* ""
  "The LaTeX document being read as Org, as written.")

(defvar *latex-org-text* ""
  "The LaTeX document being read as Org, its comments made spaces, so that a
place in it is the same place in *LATEX-ORG-SOURCE*.")

(defparameter *latex-org-depth-limit* 200
  "How deep groups and environments within each other are read as Org; deeper
ones are kept as the document writes them.")

(defvar *latex-org-depth* 0
  "How deep within groups and environments the reading is.")

(defvar *latex-org-indent* ""
  "What each line written begins with: a list item's indentation.")

(defvar *latex-org-levels* '()
  "The sectioning commands of the document read, from the outermost, as heading levels.")

(defvar *latex-org-appendix* nil
  "True after \\appendix: the outermost headings are tagged :appendix:.")

(defvar *latex-org-drawers* nil
  "True when a heading was given an :EXPORT: drawer.")

(defvar *latex-org-footnotes* '()
  "The footnotes met, newest first, as their Org text.")

(defvar *latex-org-pictures* nil
  "The pictures met, as IMPORT-PICTURES, or NIL while none are saved: each by its
full name, with the file the note links it as.")

(defvar *latex-org-left-out* nil
  "While the text of a note is made of a LaTeX document, a table of how many times
each thing was left out of it, by (KIND . NAME) (LATEX-ORG-LEAVE-OUT); else NIL.")

(defvar *latex-org-on-one-line* nil
  "True while what is read of a LaTeX document goes on one line of the note, where
Org reads no block and no environment.")

(defvar *latex-org-listed* nil
  "True while the content of a list's item is read (LATEX-ORG-LIST), where Org
reads a line beginning with a bullet as an item, in a formula too.")

(defvar *latex-org-directory* nil
  "The directory of the LaTeX document being read, its pictures' only source.")

(defvar *latex-org-media* nil
  "The directory pictures are saved to, as links write it, or NIL for none saved.")

;;; Reading LaTeX

(defparameter *latex-verbatim-environments* '("verbatim" "verbatim*" "Verbatim" "lstlisting" "minted" "alltt")
  "The LaTeX environments whose text is taken as it is written, a % in it no
comment.")

(defun latex-blank-comments (text)
  "TEXT with each comment (from an unescaped % to its line's end) made
spaces, its length and every other character as they were. A % is taken as
it is where LaTeX takes it so: in the address of \\url{...} and \\href{...},
in \\verb's text and in the environments of *LATEX-VERBATIM-ENVIRONMENTS*."
  (let ((out (copy-seq text)) (i 0) (n (length text))
        ;; the end of the line at I, and the characters known to be nowhere on it from where they were looked for
        (line-end -1) (absent '()))
    (flet ((at-p (word) (let ((end (+ i (length word)))) (and (<= end n) (string= word text :start2 i :end2 end))))
           (past (word from) (let ((at (search word text :start2 from))) (if at (+ at (length word)) n)))
           (past-on-line (char from)
             ;; past the next CHAR from FROM on its line, or NIL when the line has none; each line looked
             ;; through for a character once at most when it is not there
             (when (> i line-end)
               (setf line-end (or (position #\Newline text :start i) n) absent '()))
             (unless (member char absent)
               (let ((at (position char text :start (min from n) :end line-end)))
                 (if at (1+ at) (progn (push char absent) nil))))))
      (loop while (< i n)
            do (let ((c (char out i)))
                 (cond ((and (char= c #\\) (or (at-p "\\url{") (at-p "\\href{")) (past-on-line #\} i))
                        (setf i (past-on-line #\} i)))
                       ((and (char= c #\\) (at-p "\\verb") (< (+ i 5) n) (not (alpha-char-p (char text (+ i 5)))))
                        ;; its text runs from the character after \verb (or \verb*) to the next of that character
                        (let ((delimiter (+ i (if (char= (char text (+ i 5)) #\*) 6 5))))
                          (setf i (or (and (< delimiter n) (past-on-line (char text delimiter) (1+ delimiter)))
                                      (+ i 5)))))
                       ((char= c #\\)
                        (let ((verbatim (and (at-p "\\begin{")
                                             (let ((close (position-if (lambda (c) (find c "{}\\")) text
                                                                       :start (+ i 7))))
                                               (and close (char= (char text close) #\})
                                                    (find-if (lambda (name)
                                                               (string= name text :start2 (+ i 7) :end2 close))
                                                             *latex-verbatim-environments*))))))
                          (setf i (if verbatim (past (format nil "\\end{~a}" verbatim) i) (+ i 2)))))
                       ((char= c #\%)
                        (loop while (and (< i n) (char/= (char out i) #\Newline))
                              do (setf (char out i) #\Space) (incf i)))
                       (t (incf i))))))
    out))

(defvar *latex-group-ends* nil
  "The ends of the groups of the text last read by LATEX-GROUP-END: (TEXT .
ENDS), ENDS a table of where each group opening at a position ends. Each
import has its own (LATEX-IMPORT), so that two read at once on two threads
never share it.")

(defun latex-environment-named-at (text at)
  "The name in the braces after AT in TEXT, the end of a \\begin or an \\end, and where
it ends, past the }; NIL for none."
  (let* ((open (latex-skip-space text at))
         (end (and (< open (length text)) (char= (char text open) #\{)
                   (position-if (lambda (c) (find c "{}\\")) text :start (1+ open)))))
    (when (and end (char= (char text end) #\}))
      (values (subseq text (1+ open) end) (1+ end)))))

(defun latex-group-ends (text)
  "A table of where each group of TEXT ends, by the position it opens at, and each
environment, by that of its content made negative, (CLOSE . END) of its \\end: for
a { the position after its closing }, braces within counted; for a [ after the
first ] outside the braces opened after it; an escaped bracket none. A group
or an environment that never ends is not in it. TEXT is read once."
  (let ((ends (make-hash-table)) (braces '()) (squares (make-hash-table)) (depth 0) (i 0) (n (length text))
        (begun (make-hash-table :test 'equal)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (case c
                 (#\\
                  (cond ((string-at-p "\\begin" text i)
                         (multiple-value-bind (name start) (latex-environment-named-at text (+ i 6))
                           (when name (push start (gethash name begun)))))
                        ((string-at-p "\\end" text i)
                         (multiple-value-bind (name end) (latex-environment-named-at text (+ i 4))
                           (when (and name (gethash name begun))
                             (setf (gethash (- (pop (gethash name begun))) ends) (cons i end))))))
                  (incf i))
                 (#\{ (push i braces) (incf depth))
                 (#\} (when braces (setf (gethash (pop braces) ends) (1+ i))) (decf depth))
                 (#\[ (push i (gethash depth squares)))
                 (#\] (dolist (open (gethash depth squares)) (setf (gethash open ends) (1+ i)))
                      (remhash depth squares))))
          (incf i))
    ends))

(defun latex-ends (text)
  "The table of LATEX-GROUP-ENDS of TEXT, made once and kept (*LATEX-GROUP-ENDS*)."
  (let ((kept *latex-group-ends*))
    (unless (eq (car kept) text)
      (setf kept (cons text (latex-group-ends text))
            *latex-group-ends* kept))
    (cdr kept)))

(defun latex-group-end (text start)
  "Where the group TEXT opens at START ({ or [) ends: the position after its
closing } or ], braces within counted, an escaped one not; NIL when it never
ends. The ends of all of TEXT's groups are found once (LATEX-GROUP-ENDS)."
  (values (gethash start (latex-ends text))))

(defun latex-skip-space (text i &optional (end (length text)))
  "The first position from I in TEXT that is no space, tab or single line end."
  (let ((lines 0))
    (loop while (and (< i end) (blank-char-p (char text i)))
          do (when (char= (char text i) #\Newline) (incf lines))
          (when (> lines 1) (return))
          (incf i))
    i))

(defun blank-between-p (text start end)
  "True when TEXT from START below END holds nothing but blanks (BLANK-CHAR-P), or nothing."
  (not (position-if-not #'blank-char-p text :start start :end end)))

(defun latex-command-at (text i)
  "The command TEXT has at I (a backslash): its name (letters, a * after
kept; else the one character) and where it ends."
  (let* ((n (length text)) (j (1+ i)))
    (cond ((>= j n) (values "" j))
          ((alpha-char-p (char text j))
           (loop while (and (< j n) (alpha-char-p (char text j))) do (incf j))
           (when (and (< j n) (char= (char text j) #\*)) (incf j))
           (values (subseq text (1+ i) j) j))
          (t (values (string (char text j)) (1+ j))))))

(defun latex-arguments (text i count &optional (end (length text)))
  "The groups after I in TEXT: optional [..] ones and up to COUNT {..} ones,
each (KIND START . END) with START and END inside its brackets, and where
they end."
  (let ((found '()) (mandatory 0))
    (loop
     (let ((j (latex-skip-space text i end)))
       (when (>= j end) (return))
       (let ((c (char text j)))
         (cond ((and (char= c #\[) (zerop mandatory))
                (let ((e (latex-group-end text j)))
                  (unless (and e (<= e end)) (return))
                  (push (list* :optional (1+ j) (1- e)) found)
                  (setf i e)))
               ((and (char= c #\{) (< mandatory count))
                (let ((e (latex-group-end text j)))
                  (unless (and e (<= e end)) (return))
                  (push (list* :mandatory (1+ j) (1- e)) found)
                  (incf mandatory)
                  (setf i e)))
               (t (return))))))
    (values (nreverse found) i)))

(defun latex-mandatory (arguments &optional (n 0))
  "The Nth mandatory group of ARGUMENTS (LATEX-ARGUMENTS), (START . END), or NIL."
  (cdr (nth n (remove :optional arguments :key #'first))))

(defun latex-environment-end (text start end)
  "Where the \\end of the environment whose content begins at START in TEXT, past the
name of its \\begin, begins and where it ends, as two values, nested ones of the same
name counted; NIL when it is not closed before END. The ends of all of TEXT's
environments are found once (LATEX-GROUP-ENDS)."
  (destructuring-bind (&optional close . close-end) (gethash (- start) (latex-ends text))
    (when (and close (<= close-end end))
      (values close close-end))))

(defun latex-find-command (text names start end)
  "Where TEXT first has one of the commands NAMES (without backslash) from
START below END, as two values: its start and its name; NIL when it has none."
  (let ((i start))
    (loop
     (let ((b (position #\\ text :start i :end end)))
       (unless b (return nil))
       (multiple-value-bind (name after) (latex-command-at text b)
         (when (member name names :test #'string=)
           (return (values b name)))
         (setf i (max after (1+ b))))))))

;;; What a note has not

(defun latex-org-leave-out (kind &optional (name "") (count 1))
  "Count COUNT more of what the note made of the LaTeX document being read has not:
KIND :COMMENTS, :COMMANDS, those called NAME, left out with their words, :OWN-WORDS,
commands and environments called NAME of which the note has the words given to them and
not what they write themselves, :LOOKS, commands that hold none, :BRACKETS, what a
command called NAME has in square ones, :COLUMNS, what a table
or a cell called NAME sets between its columns, or :FORMULAS, those kept as words."
  (when *latex-org-left-out*
    (incf (gethash (cons kind name) *latex-org-left-out* 0) count)))

(defun latex-comment-count (start end)
  "How many comments with a word in them the LaTeX document being read has from START below END."
  (let ((count 0) (i start))
    (loop
      (let ((at (position #\% *latex-org-source* :start i :end end)))
        (unless at (return count))
        (if (char= (char *latex-org-text* at) #\%)
            (setf i (1+ at))
            (let ((line-end (min end (string-line-end *latex-org-source* at))))
              (when (find-if #'alphanumericp *latex-org-source* :start at :end line-end) (incf count))
              (setf i line-end)))))))

(defparameter *latex-org-named-most* 20
  "How many commands an import names of those a note has not, those met most first.")

(defun latex-org-left-out-notes ()
  "What the note made of the LaTeX document being read has not, a list of sentences with counts."
  (flet ((count-of (kind) (gethash (cons kind "") *latex-org-left-out* 0))
         (named (kind)
           (let* ((all (sort (loop for (this . name) being the hash-keys of *latex-org-left-out*
                                     using (hash-value count)
                                   when (eq this kind) collect (cons name count))
                             (lambda (a b) (or (> (cdr a) (cdr b))
                                               (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
                  (more (- (length all) *latex-org-named-most*)))
             (and all (format nil "~{~a (~d)~^, ~}~@[ and ~d more~]"
                              (loop for (name . count) in all
                                    repeat *latex-org-named-most*
                                    collect (org-safe-line (tuatara.display:shorten-string name 40)) collect count)
                              (and (plusp more) more))))))
    (let ((comments (count-of :comments)) (looks (count-of :looks)) (formulas (count-of :formulas))
          (commands (named :commands)) (brackets (named :brackets))
          (columns (named :columns)) (own-words (named :own-words)))
      (remove nil (list (and (plusp comments) (format nil "~d comment~:p left out of the note" comments))
                        (and commands (format nil "commands left out of the note with their words: ~a" commands))
                        (and own-words
                             (format nil "commands and environments the note has only the words given to: ~a"
                                     own-words))
                        (and (plusp looks) (format nil "~d command~:p of looks and places left out of the note" looks))
                        (and brackets (format nil "what stands in square brackets after these left out of the note: ~a"
                                              brackets))
                        (and columns (format nil "what these set between the columns left out of the note: ~a" columns))
                        (and (plusp formulas)
                             (format nil "~d formula~:p kept as words: each holds what Org reads as a link or a mark ~
                                          of its own"
                                     formulas)))))))

(defparameter *latex-org-marks-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\[\\[[^\\]]|\\[fn:|\\[(?i:cite)[/:]|\\{\\{\\{[A-Za-z][-\\w]*(?:\\(|\\}\\}\\})"
                "|<<[^<>]+>>|@@[-\\w]+:|" (format nil "[<\\[](?:~a)" *org-date-mark*)))
  "Matches what Org reads as more than words, a link, a macro call or a date, wherever its
own rules do not take what is around it for a formula or for code.")

(defparameter *latex-org-address-scanner*
  (cl-ppcre:create-scanner (format nil "(?<![^\\W_])(~{~a~^|~}):(?=\\S)" *org-link-types*) :case-insensitive-mode t)
  "Matches the kind of link an address begins with, and its colon, where Org reads
the address in a line as a link with no brackets around it.")

(defun latex-org-marks-p (start stop)
  "True when what the LaTeX document being read has from START below STOP holds what
Org reads as more than words (*LATEX-ORG-MARKS-SCANNER*, *LATEX-ORG-ADDRESS-SCANNER*),
or as code to run (src_sh{...}, call_name(...)). Complexity: O(its length)."
  (let ((text *latex-org-source*))
    (or (cl-ppcre:scan *latex-org-marks-scanner* text :start start :end stop)
        (cl-ppcre:scan *latex-org-address-scanner* text :start start :end stop)
        ;; a run with no bracket after it is passed over whole, the ones that begin in it with it
        (cl-ppcre:do-scans (from to begins ends "\\b(?i:call|src)_[^\\s({\\[]+([({\\[])?" text nil
                                 :start start :end stop)
          (when (aref begins 0) (return t))))))

(defun latex-org-kept (written start stop &key kind words-p)
  "WRITTEN, how a note has what the LaTeX document being read has from START below
STOP, a formula or words shown as they are. It is all of it words instead, counted
as KIND (LATEX-ORG-LEAVE-OUT) when that is given, with WORDS-P true or when it holds
what Org reads as a link or another mark of its own (LATEX-ORG-MARKS-P): one of
emphasis beside it can keep Org from reading the formula or the code, and the link
would be one. An address in it has a zero-width space before its colon, and is none."
  (cond ((or words-p (latex-org-marks-p start stop))
         (when kind (latex-org-leave-out kind))
         (cl-ppcre:regex-replace-all
          *latex-org-address-scanner*
          (org-guarded-lines (org-escaped-next-words (subseq *latex-org-source* start stop) :line t))
          (format nil "\\1~a:" *org-zero-width-space*)))
        (t written)))

(defun latex-org-other-marks-p (written next)
  "True when Org reads marks of its own in WRITTEN, a formula, before the character
NEXT or NIL: it is none to Org with a blank inside its dollar signs, or a letter
after them, and one over several lines ends where a line of it begins something else."
  (let ((text (format nil "a ~a~@[~a~]" written next)))
    (org-find-in-tree (if (find #\Newline written) (org-parse text) (org-parse-line text))
                      (lambda (node)
                        (not (member (org-node-type node) '(latex-fragment paragraph section org-data)))))))

(defun latex-org-environment-lines (source env)
  "SOURCE, an environment ENV of a LaTeX document from its \\begin to its \\end, with
each of the two on a line of its own, where Org looks for them; what follows the
\\begin on its line stays there when it is an option, a group or a comment."
  (let* ((begin (+ (length "\\begin{}") (length env)))
         (end (- (length source) (length "\\end{}") (length env)))
         (inside (if (<= begin end) (subseq source begin end) ""))
         (first (find-if-not #'space-or-tab-char-p inside))
         (last (find-if-not #'space-or-tab-char-p inside :from-end t)))
    (format nil "~a~:[~%~;~]~a~:[~%~;~]~a"
            (subseq source 0 begin) (or (null first) (find first '(#\Newline #\[ #\{ #\%)))
            inside (eql last #\Newline) (subseq source (max begin end)))))

(defun latex-org-environment-read-p (written)
  "True when Org reads all of WRITTEN, the lines of a formula's environment, as one
LaTeX environment where it is to stand, in a list's item when one is being read
\(*LATEX-ORG-LISTED*): a line in it that ends another of its name, or begins an item
there, would leave the rest to be read as the note's own text. Never of one with a
date in it, which an agenda may find in any text."
  (let* ((text (if *latex-org-listed*
                   (format nil "- a~%~a~%  b" (cl-ppcre:regex-replace-all "(?m)^(?=.)" written "  "))
                   (format nil "a~%~a~%b" written)))
         (kinds '()))
    (org-walk-tree (org-parse text) (lambda (node) (push (org-node-type node) kinds)))
    (and (not (cl-ppcre:scan (load-time-value (cl-ppcre:create-scanner (format nil "[<\\[](?:~a)" *org-date-mark*)))
                             written))
         (= 1 (count 'latex-environment kinds))
         (= 2 (count 'paragraph kinds))
         (<= (count 'item kinds) 1)
         (null (set-difference kinds '(latex-environment paragraph section org-data plain-list item))))))

;;; LaTeX as Org

(defparameter *latex-org-dropped*
  '((nil "maketitle" "tableofcontents" "listoffigures" "listoftables" "clearpage" "cleardoublepage" "newpage"
         "noindent" "centering" "raggedright" "raggedleft" "small" "footnotesize" "scriptsize" "tiny" "large" "Large"
         "LARGE" "huge" "Huge" "normalsize" "bfseries" "itshape" "ttfamily" "sffamily" "rmfamily" "normalfont"
         "hline" "endhead" "endfirsthead" "endfoot" "endlastfoot" "medskip" "bigskip" "smallskip" "hfill" "vfill"
         "dotfill" "hrulefill"
         "null" "relax" "protect" "phantomsection" "em" "it" "bf" "tt" "sc" "sf" "rm" "sl" "scshape" "upshape" "slshape"
         "mdseries" "selectfont" "indent" "leavevmode" "strut" "sloppy" "fussy" "allowbreak" "nobreak" "newblock"
         "ignorespaces" "unskip" "xspace" "bigbreak" "medbreak" "smallbreak" "singlespacing" "onehalfspacing"
         "doublespacing" "frontmatter" "mainmatter" "backmatter")
    (0 "toprule" "midrule" "bottomrule" "addlinespace" "pagebreak" "nopagebreak" "linebreak")
    (1 "selectlanguage" "pagestyle" "thispagestyle" "label" "vspace" "vspace*" "hspace" "hspace*" "cline" "cmidrule"
       "color" "index")
    (2 "setlength" "addtocounter" "setcounter")
    (3 "addcontentsline"))
  "The commands an Org note does not keep, by how many {..} groups each takes,
which go with it and an optional [..] before them; NIL for those that take
neither, where a group that follows is the document's own text.")

(defparameter *latex-org-lengths*
  '("itemsep" "parskip" "parsep" "topsep" "partopsep" "parindent" "baselineskip" "leftskip" "rightskip" "leftmargin"
    "itemindent" "labelsep" "tabcolsep" "vskip" "hskip" "kern")
  "The commands of looks that take a length with no braces around it, \\itemsep0pt.")

(defparameter *latex-length-scanner*
  (let ((length (concatenate 'string "(?:-(?>[ \\t]*))?(?:(?=[\\d.])[\\d.]+|(?=\\\\))(?>[ \\t]*)(?:true)?"
                             "(?:pt|em|ex|cm|mm|in|pc|sp|bp|fil+|\\\\[A-Za-z]+)")))
    (cl-ppcre:create-scanner
     (format nil "\\A(?>\\s*)=?(?>[ \\t]*)~a(?:(?>[ \\t]+)(?:plus|minus)(?>[ \\t]*)~:*~a){0,2}" length)))
  "Matches a length with no braces around it, after the command it is given to.")

(defparameter *latex-org-transparent*
  '("mbox" "hbox" "vbox" "fbox" "text" "textrm" "textsf" "textsc" "textmd" "textup" "textnormal" "centerline" "leftline"
    "rightline" "ensuremath" "shortstack")
  "Commands that write what their one group holds and nothing of their own.")

(defun latex-org-past-dropped (name after end)
  "Where the command NAME of the LaTeX document being read, its name ending at
AFTER, ends with its own groups, below END, when an Org note does not keep it
\(*LATEX-ORG-DROPPED*), which is counted (LATEX-ORG-LEAVE-OUT); NIL for another
command."
  (let ((row (find-if (lambda (row) (member name (rest row) :test #'string=)) *latex-org-dropped*)))
    (cond ((member name *latex-org-lengths* :test #'string=)
           (latex-org-leave-out :looks)
           (or (nth-value 1 (cl-ppcre:scan *latex-length-scanner* *latex-org-text* :start after :end end)) after))
          ((null row) nil)
          ((null (first row)) (latex-org-leave-out :looks) after)
          (t (let* ((text *latex-org-text*)
                    ;; the trimming of a \cmidrule(lr){2-3}
                    (trim (and (string= name "cmidrule") (< after end) (char= (char text after) #\()
                               ;; a few letters and widths, looked for no further
                               (position #\) text :start after :end (min end (+ after 60))))))
               (multiple-value-bind (args stop) (latex-arguments text (if trim (1+ trim) after) (first row) end)
                 (if (latex-mandatory args) (latex-org-leave-out :commands name) (latex-org-leave-out :looks))
                 stop))))))

(defparameter *latex-org-environment-groups*
  '((0 "figure" "figure*" "table" "table*" "tcolorbox" "Verbatim" "lstlisting")
    (1 "minipage" "subfigure" "subtable" "multicols" "multicols*" "column" "spacing" "thebibliography" "minted"
       "tabular" "longtable" "tabu")
    (2 "wrapfigure" "wraptable" "adjustwidth" "tabular*" "tabularx" "tabulary" "xltabular"))
  "The LaTeX environments that take groups of their own after \\begin{NAME}, by
how many {..} ones; an optional [..] before them goes with them.")

(defparameter *latex-org-plain-environments*
  '("center" "flushleft" "flushright" "raggedright" "titlepage" "landscape" "sloppypar" "document" "small"
    "footnotesize" "scriptsize" "tiny" "large" "threeparttable" "appendices" "tabbing")
  "Environments that write what they hold and nothing of their own.")

(defparameter *latex-org-markup*
  '(("textbf" "*" "*") ("textit" "/" "/") ("emph" "/" "/") ("textsl" "/" "/") ("underline" "_" "_") ("uline" "_" "_")
    ("texttt" "~" "~") ("sout" "+" "+") ("st" "+" "+"))
  "Commands an Org note writes as its emphasis: the name, what goes before, what goes after.")

(defparameter *latex-before-marks* (format nil " ~~&{([~%~c" #\Tab)
  "The characters of LaTeX after which Org reads a mark of emphasis.")

(defparameter *latex-after-marks* (format nil " ~~&}).,;:!?~%~c" #\Tab)
  "The characters of LaTeX before which Org reads a mark of emphasis that ends.")

(defparameter *latex-org-accents*
  '(("'" . #x301) ("`" . #x300) ("^" . #x302)
    ("\"" . #x308) ("~" . #x303) ("c" . #x327)
    ("=" . #x304) ("." . #x307) ("u" . #x306)
    ("v" . #x30C) ("H" . #x30B) ("r" . #x30A)
    ("k" . #x328) ("d" . #x323) ("b" . #x331)
    ("t" . #x361) ("h" . #x309) ("G" . #x30F)
    ("U" . #x30E) ("f" . #x311) ("textcommabelow" . #x326))
  "Accent commands and the codes of the combining characters they stand for.")

(defparameter *latex-letter-commands*
  '(("ss" . "ß") ("SS" . "ẞ") ("aa" . "å") ("AA" . "Å") ("o" . "ø") ("O" . "Ø") ("ae" . "æ") ("AE" . "Æ") ("oe" . "œ")
    ("OE" . "Œ") ("l" . "ł") ("L" . "Ł") ("i" . "ı") ("j" . "ȷ") ("dh" . "ð") ("DH" . "Ð") ("dj" . "đ") ("DJ" . "Đ")
    ("ng" . "ŋ") ("NG" . "Ŋ") ("th" . "þ") ("TH" . "Þ"))
  "The LaTeX commands that write a letter of their own, by name, and the letter.")

(defparameter *latex-symbol-commands*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name . text) in '(("textbackslash" . "\\") ("textbar" . "|") ("textbraceleft" . "{")
                                 ("textbraceright" . "}")
                                 ("textdollar" . "$") ("textunderscore" . "_") ("textasteriskcentered" . "*")
                                 ("textendash" . "–") ("textemdash" . "—") ("textellipsis" . "…") ("ldots" . "…")
                                 ("textquotesingle" . "'") ("textasciigrave" . "`") ("textexclamdown" . "¡")
                                 ("textquestiondown" . "¿") ("copyright" . "©") ("euro" . "€") ("EUR" . "€")
                                 ("degree" . "°") ("textdegree" . "°") ("textnumero" . "№") ("textsection" . "§")
                                 ("textparagraph" . "¶")
                                 ("textsterling" . "£") ("textminus" . "−") ("slash" . "/") ("textvisiblespace" . "␣")
                                 ("textasciicircum" . "^") ("textperiodcentered" . "·") ("guillemetleft" . "«")
                                 ("guillemetright" . "»") ("space" . " ") ("quad" . " ") ("qquad" . " ")
                                 ("enspace" . " ") ("enskip" . " ") ("thinspace" . " ") ("nobreakspace" . " "))
          do (setf (gethash name table) text))
    ;; the rest are those Org's entities are exported as
    (loop for entity being the hash-keys of *org-entities-latex* using (hash-value (latex))
          for name = (cl-ppcre:register-groups-bind (name) ("^\\\\([A-Za-z]+)(?:\\{\\})?$" latex) name)
          when (and name (not (gethash name table)) (not (assoc name *latex-org-accents* :test #'string=)))
            do (setf (gethash name table) (gethash entity *org-entities*)))
    table)
  "The LaTeX commands that stand for a character other than a letter, or for a space,
each name with it as a string: \\textbackslash, \\S, \\rightarrow.")

(defun latex-past-blanks (text i)
  "Where the blanks that end a command's name at I of TEXT end, one line's end among them
at most: I itself before an empty line, which ends the paragraph."
  (let ((end (latex-skip-space text i)))
    (if (and (< end (length text)) (char= (char text end) #\Newline)) i end)))

(defparameter *latex-letter-most* 60
  "How many characters the group of one accented letter is looked through for its end.")

(defun latex-character-at (latex i &optional (depth 3))
  "When the command whose backslash is at I of LATEX writes one letter, an
accented one (\\\"o, \\'{e}, \\c c) or one of its own (\\ss, \\AA, \\o), two
values: that letter, composed where Unicode has it as one character, and
where the command ends, after the blanks or the empty group that end a
command's name; NIL otherwise. A letter has DEPTH accents at most."
  (let ((n (length latex)))
    (when (and (< (1+ i) n) (char= (char latex i) #\\))
      (let* ((wordp (alpha-char-p (char latex (1+ i))))
             (j (if wordp (or (position-if-not #'alpha-char-p latex :start (1+ i)) n) (+ i 2)))
             (name (subseq latex (1+ i) j))
             (accent (cdr (assoc name *latex-org-accents* :test #'string=))))
        (cond ((and accent (plusp depth))
               (let ((k (if wordp (latex-past-blanks latex j) j)) (base nil) (end nil))
                 (cond ((>= k n))
                       ((char= (char latex k) #\{)
                        (let ((close (position #\} latex :start k :end (min n (+ k *latex-letter-most*)))))
                          (when close
                            (let ((inner (string-trim " " (subseq latex (1+ k) close))))
                              (setf base (if (= (length inner) 1)
                                             (and (alpha-char-p (char inner 0)) inner)
                                             (multiple-value-bind (letter past) (latex-character-at inner 0 (1- depth))
                                               ;; the whole group, not the first letter of a word
                                               (and (eql past (length inner)) letter)))
                                    end (1+ close))))))
                       ((alpha-char-p (char latex k)) (setf base (string (char latex k)) end (1+ k)))
                       (t (multiple-value-setq (base end) (latex-character-at latex k (1- depth)))))
                 (when base (values (latex-accented base accent) end))))
              ((and wordp (assoc name *latex-letter-commands* :test #'string=))
               (values (cdr (assoc name *latex-letter-commands* :test #'string=))
                       ;; the name ends at blanks, which go with it, or at an empty group
                       (if (string-at-p "{}" latex j) (+ j 2) (latex-past-blanks latex j)))))))))

(defun latex-accented (letter accent)
  "LETTER, a string, with the combining character of the code ACCENT, composed where
Unicode has it as one character. An i or a j with no dot is the plain letter, which loses
its dot under an accent."
  (sb-unicode:normalize-string
   (concatenate 'string (cond ((string= letter "ı") "i") ((string= letter "ȷ") "j") (t letter))
                (string (code-char accent)))
   :nfc))

;;; What is set between words and between columns

(defparameter *latex-org-gaps* '("hfill" "dotfill" "hrulefill" "hspace" "hspace*" "hskip")
  "Those of the commands an Org note does not keep that part the words on both sides of them.")

(defun latex-org-dropped-command (name start after end plain)
  "Pass over the command NAME of the LaTeX document being read, its backslash at START
and its name ending at AFTER, when an Org note does not keep it (LATEX-ORG-PAST-DROPPED),
writing a space to PLAIN for one that parts two words with no blank between them,
\\hfill{}, but not for one of no width or less. Returns where it ends, below END; NIL for
another command."
  (let ((text *latex-org-text*) (stop (latex-org-past-dropped name after end)))
    (when (and stop (member name *latex-org-gaps* :test #'string=))
      (when (and (<= (+ stop 2) end) (string-at-p "{}" text stop)) (incf stop 2))
      (unless (or (zerop start) (blank-char-p (char text (1- start)))
                  (>= stop end) (blank-char-p (char text stop))
                  (cl-ppcre:scan "\\A[\\s{=]*(?:-|[0.]+(?![\\d.]))" text :start after :end stop))
        (write-char #\Space plain)))
    stop))

(defvar *latex-org-tabbing* nil
  "True while what a tabbing environment holds is read, where \\=, \\', \\` and \\> go to a
tab stop and an accent is written \\a=.")

(defun latex-org-tab-command (name after end plain)
  "Write to PLAIN what the command NAME writes in a tabbing environment of the LaTeX
document being read, its name ending at AFTER, below END: a space for one that goes to a
tab stop, nothing for one that sets the margin, the letter for an accent (\\a=o). Returns
the position after it; NIL for a command that is the same elsewhere."
  (cond ((member name '("=" ">" "'" "`") :test #'string=) (write-char #\Space plain) after)
        ((member name '("+" "<") :test #'string=) after)
        ((and (string= name "a") (< after end) (find (char *latex-org-text* after) "='`"))
         (multiple-value-bind (letter stop)
             (latex-character-at (format nil "\\~a" (subseq *latex-org-text* after
                                                            (min end (+ after 2 *latex-letter-most*))))
                                 0)
           (when letter
             (write-string letter plain)
             (+ after (1- stop)))))))

(defparameter *latex-column-looks* '("columncolor" "cellcolor" "rowcolor" "extracolsep" "rule")
  "Commands of looks among what a table sets between its columns, whose groups are no words.")

(defun latex-column-words-p (start end)
  "True when what a table of the LaTeX document being read sets between two columns, from
START below END, shows a character, @{ : } or >{No.~}, and is not looks alone."
  (let ((text *latex-org-text*) (*latex-org-left-out* nil) (i start))
    (loop
      (when (>= i end) (return nil))
      (let ((c (char text i)))
        (cond ((char= c #\\)
               (multiple-value-bind (name after) (latex-command-at text i)
                 (when (or (find (char name 0) "%#_&$")
                           (latex-character-at text i)
                           (cl-ppcre:scan "\\S" (gethash name *latex-symbol-commands* "")))
                   (return t))
                 (setf i (cond ((string= name "vrule") end)
                               ((latex-org-past-dropped name after end))
                               ((member name *latex-column-looks* :test #'string=)
                                (nth-value 1 (latex-arguments text after 2 end)))
                               ;; \hsize=.5\hsize
                               ((and (< after end) (char= (char text after) #\=))
                                (or (nth-value 1 (cl-ppcre:scan *latex-length-scanner* text :start after :end end))
                                    (1+ after)))
                               (t after)))))
              ((or (blank-char-p c) (find c "{}$&~")) (incf i))
              (t (return t)))))))

(defun latex-org-columns-left-out (name columns)
  "Count what the table or the cell NAME of the LaTeX document being read sets between its
columns in words, COLUMNS, (START . END), being the group that says how they are, or NIL:
what follows @, !, > or < there, and what a column D{.}{,}{2} sets in place of its numbers'
decimal point."
  (when columns
    (let ((text *latex-org-text*) (i (car columns)))
      (loop
        (let ((mark (or (position-if (lambda (c) (find c "@!<>D")) text :start i :end (cdr columns)) (return))))
          (flet ((group (from)
                   ;; the group that comes next from FROM, where it begins and ends, or NIL
                   (let ((open (latex-skip-space text from (cdr columns))))
                     (and (< open (cdr columns)) (char= (char text open) #\{)
                          (values open (latex-group-end text open))))))
            (multiple-value-bind (open close) (group (1+ mark))
              (when (and close (char= (char text mark) #\D)) (setf (values open close) (group close)))
              (when (and close (latex-column-words-p (1+ open) (1- close)))
                (latex-org-leave-out :columns name))
              (setf i (or close (1+ mark))))))))))

;;; Environments, words and tables

(defparameter *latex-org-raw-environments*
  '("equation" "equation*" "align" "align*" "gather" "gather*" "multline" "multline*" "eqnarray" "eqnarray*"
    "displaymath" "math"
    "tikzpicture")
  "Environments an Org note keeps as LaTeX, as the export writes them.")

(defparameter *latex-org-tables* '("tabular" "tabular*" "tabularx" "tabulary" "longtable" "xltabular" "tabu")
  "Environments that are tables.")

(defparameter *latex-ligatures-scanner* (cl-ppcre:create-scanner "---|--|``|''|~")
  "The ligatures of LaTeX's plain text for quotes and dashes, and its tie, as
LATEX-ORG-WORDS finds them.")

(defparameter *latex-line-start-scanner* (cl-ppcre:create-scanner "\\n[ \\t]*")
  "A line end and the blanks after it, as LATEX-ORG-INDENTED finds them.")

(defun latex-org-indented (text)
  "TEXT with its lines after the first begun with *LATEX-ORG-INDENT*."
  (cl-ppcre:regex-replace-all *latex-line-start-scanner* text
                              (lambda (match) (declare (ignore match)) (format nil "~%~a" *latex-org-indent*))
                              :simple-calls t))

(defun latex-org-words (text &key literal)
  "Plain TEXT of a LaTeX document as an Org note's words (ORG-ESCAPED-WORDS),
its lines after the first begun with *LATEX-ORG-INDENT*, its ligatures for
quotes and dashes the characters they make, a tie a space; with LITERAL true
each of those characters is itself."
  (let* ((text (if literal
                   text
                   (cl-ppcre:regex-replace-all *latex-ligatures-scanner* text
                                               (lambda (match)
                                                 (cond ((string= match "---") "—") ((string= match "--") "–")
                                                       ((string= match "``") "“") ((string= match "''") "”")
                                                       (t " ")))
                                               :simple-calls t)))
         (text (org-guarded-lines (org-escaped-next-words text :line t))))
    (latex-org-indented text)))

(defun latex-org-string (start end)
  "The text from START below END of the document being read, as Org, on one line."
  (string-trim " " (cl-ppcre:regex-replace-all "(?<!\\s)\\s*\\n\\s*"
                                               (let ((*latex-org-indent* "") (*latex-org-on-one-line* t))
                                                 (with-output-to-string (s) (latex-org start end s)))
                                               " ")))

(defun latex-org-brackets-left-out (name arguments &optional (words "[^\\W\\d_]"))
  "Count what the command or environment NAME has in square brackets, of ARGUMENTS
\(LATEX-ARGUMENTS), left out of the note when WORDS, a regular expression, matches it."
  (tuatara.runtime:job-check-stop)
  (loop for (kind start . end) in arguments
        when (and (eq kind :optional) (cl-ppcre:scan words *latex-org-text* :start start :end end))
          do (latex-org-leave-out :brackets name)))

(defun latex-org-picture (name)
  "The Org link to the picture NAME a LaTeX document shows, saved with the
note template when it is in the document's directory or a directory in it (an
ending tried when it has none); else words saying what it was."
  (let* ((name (string-trim " " name))
         (name (if (uiop:string-prefix-p "./" name) (subseq name 2) name))
         (safe (and *latex-org-directory* *latex-org-media*
                    (safe-part-name-p name :link t)
                    (not (char= (char name 0) #\~))
                    (not (find #\: name))))
         (found (and safe
                     (flet ((size (path)
                              (or (ignoring-errors-reported ("measuring ~a" path)
                                                            (tuatara.io:call-with-file path (lambda (fd p size)
                                                                                              (declare (ignore fd p))
                                                                                              size)))
                                  (1+ *note-picture-limit*))))
                       (loop for ending in '("" ".png" ".jpg" ".jpeg" ".pdf" ".svg")
                             for path = (concatenate 'string *latex-org-directory* name ending)
                             when (and (eq :regular (tuatara.io:path-kind path))
                                       (tuatara.io:really-within-p path *latex-org-directory*)
                                       (<= (size path) *note-picture-limit*))
                             return path)))))
    (if found
        (let ((file (import-picture-file found
                                         *latex-org-media*
                                         (substitute #\- #\/ (subseq found (length *latex-org-directory*)))
                                         *latex-org-pictures*)))
          (format nil "[[file:~a]]" file))
        (format nil "[picture ~a]" (org-safe-line name)))))

(defun latex-org-past-row-height (after end)
  "Where the height in square brackets after a line break \\\\ of the LaTeX document being
read ends, the break ending at AFTER, below END; AFTER when it has none. What is no
height is counted."
  (multiple-value-bind (arguments stop) (latex-arguments *latex-org-text* after 0 end)
    (latex-org-brackets-left-out "\\\\" arguments "^\\s*[^-+\\d.\\s\\\\]")
    stop))

(defun latex-tabular-rows (text start end)
  "The cells of the tabular inside TEXT from START below END (after its column
spec): a list of rows, each a list of (START . END) places of a cell's text.
A cell ends at & and a row at \\\\ outside braces, and the row height after
a \\\\ (\\\\[2pt]) is skipped. The second value is true when a rule follows
the first row."
  (let ((rows '()) (rule-after-first nil) (row-start start) (cells '()) (cell-start start) (depth 0) (i start))
    (flet ((cell (from to) (push (cons from to) cells))
           (rule-follows (from)
             (cl-ppcre:scan "^(?>\\s*)(?:\\[[^\\]]*\\]\\s*)?\\\\(?:hline|midrule|toprule|cmidrule)" text :start from
                            :end end)))
      (loop while (< i end)
            do (let ((c (char text i)))
                 (cond ((and (char= c #\\) (< (1+ i) end) (char= (char text (1+ i)) #\\) (zerop depth))
                        (cell cell-start i)
                        (push (nreverse cells) rows)
                        (when (and (null (rest rows)) (rule-follows (+ i 2))) (setf rule-after-first t))
                        (setf cells '() i (+ i 2))
                        (setf i (latex-org-past-row-height i end))
                        (setf cell-start i row-start i))
                       ((char= c #\\) (incf i 2))
                       ((char= c #\{) (incf depth) (incf i))
                       ((char= c #\}) (decf depth) (incf i))
                       ((and (char= c #\&) (zerop depth)) (cell cell-start i) (setf cell-start (1+ i)) (incf i))
                       (t (incf i)))))
      (when (find-if-not #'blank-char-p text :start row-start :end end)
        (cell cell-start end)
        (push (nreverse cells) rows))
      (values (nreverse rows) rule-after-first))))

(defun latex-org-table (start end out)
  "Write the table whose rows are from START below END (a tabular's inside,
after its column spec) to OUT as an Org table, a line under its first row
when a rule follows it."
  (multiple-value-bind (places rule-after-first) (latex-tabular-rows *latex-org-text* start end)
    ;; the source looked at, not its reading: reading a \footnote again would list it twice
    (let ((rows (remove-if (lambda (row) (every #'zerop (mapcar #'length row)))
                           (loop for row in places
                                 collect (loop for (from . to) in row collect (latex-org-string from to))))))
      (format out "~%")
      (org-write-table-rows rows out :indent *latex-org-indent* :rule rule-after-first)
      (write-string *latex-org-indent* out))))

(defparameter *latex-list-label*
  ;; read once from its start to its end, whatever it holds: it may be as long as the file
  (concatenate 'string "\\b(?:label|before|after|first|ref)\\b|"
               "^(?!\\s*(?:nosep|noitemsep|nolistsep|wide|resume)\\s*(?:,|$))(?=(?>[^=,]*)(?:,|$))"
               "(?>(?:[^\\w,]|[\\d_])*)[^\\W\\d_]")
  "Matches the options of a list when they hold words the list shows: a label that stands first
with no key, [Step 1:] or [Step, start=2], and label=, before=, after=, first= and ref=.")

(defun latex-org-list (kind start end out)
  "Write the list KIND (itemize, enumerate, description) whose inside is from
START below END to OUT as an Org list, nested lists within indented."
  (let ((text *latex-org-text*) (items '()) (i start))
    ;; the \items of this list, not of lists within it
    (loop
     (multiple-value-bind (at name) (latex-find-command text '("item" "begin") i end)
       (unless at (return))
       (if (string= name "item")
           (progn (push at items) (setf i (+ at 5)))
           (multiple-value-bind (args after) (latex-arguments text (+ at 6) 1 end)
             (let ((inner (latex-mandatory args)))
               (setf i
                     (or (and inner
                              (nth-value 1 (latex-environment-end text after end)))
                         after)))))))
    (setf items (nreverse items))
    ;; what stands before the first \item, all of it when the items are made by a command of the document's own
    (multiple-value-bind (arguments from) (latex-arguments text start 0 (or (first items) end))
      (latex-org-brackets-left-out kind arguments *latex-list-label*)
      (let ((before (latex-org-string from (or (first items) end))))
        (unless (string= before "") (format out "~%~a~a~%" *latex-org-indent* before))))
    (loop for (at next) on items
          for number from 1
          do (multiple-value-bind (args after) (latex-arguments text (+ at 5) 0 (or next end))
               (let* ((term (find :optional args :key #'first))
                      (bullet (cond ((string= kind "enumerate") (format nil "~d. " number))
                                    ((and term (string= kind "description"))
                                     (format nil "- ~a :: " (latex-org-string (cadr term) (cddr term))))
                                    (term (format nil "- ~a " (latex-org-string (cadr term) (cddr term))))
                                    (t "- "))))
                 (format out "~%~a~a" *latex-org-indent* bullet)
                 (let* ((*latex-org-listed* t)
                        (*latex-org-indent* (concatenate 'string *latex-org-indent* (spaces (length bullet))))
                        (content (string-trim '(#\Space #\Newline)
                                              (with-output-to-string (s) (latex-org after (or next end) s)))))
                   ;; an environment and a block begin a line; words that look like one have a zero-width space
                   (when (or (uiop:string-prefix-p "\\begin{" content) (uiop:string-prefix-p "#+begin_" content))
                     (format out "~%~a" *latex-org-indent*))
                   (write-string content out)))))
    (format out "~%")))

(defun latex-org-heading (name arguments out)
  "Write the sectioning command NAME (section, subsection*...) with its
ARGUMENTS to OUT as an Org heading, unnumbered when starred, tagged
:appendix: after \\appendix when outermost."
  (let* ((starred (uiop:string-suffix-p name "*"))
         (base (string-right-trim "*" name))
         (level (1+ (or (position base *latex-org-levels* :test #'string=) 0)))
         (title (let ((m (latex-mandatory arguments))) (if m (latex-org-string (car m) (cdr m)) ""))))
    (latex-org-brackets-left-out base arguments)
    (format out "~%~%~a ~a~:[~; :appendix:~]~%" (make-string level :initial-element #\*) title
            (and *latex-org-appendix* (= level 1)))
    (when starred
      (setf *latex-org-drawers* t)
      (format out ":EXPORT:~%numbered: no~%:END:~%"))))

(defun latex-org-flush (plain out)
  "Write the words PLAIN, a string output stream, holds to OUT as an Org
note's (LATEX-ORG-WORDS), leaving PLAIN empty."
  (let ((words (get-output-stream-string plain)))
    (when (plusp (length words))
      (write-string (latex-org-words words) out))))

(defun latex-code-language (env arguments)
  "The programming language the environment ENV of code (lstlisting's
language=, minted's group) names in its ARGUMENTS (LATEX-ARGUMENTS), in lower
case as a source block has it; NIL when it names none."
  (flet ((words (argument) (and argument (subseq *latex-org-source* (car argument) (cdr argument)))))
    (let ((name (if (string= env "minted")
                    (words (latex-mandatory arguments))
                    (cl-ppcre:register-groups-bind (name)
                        ("\\blanguage\\s*=(?>\\s*)\\{?(?:\\[[^\\[\\]]*\\])?(?>\\s*)([^\\s,}]+)"
                         (or (words (cdr (assoc :optional arguments))) ""))
                      name))))
      (and name (cl-ppcre:scan "^[A-Za-z][\\w+#-]*$" name) (string-downcase name)))))

(defun latex-org-block (out text)
  "Write TEXT, a block's lines from its first to its last, to OUT on lines of
their own, as far in as the item of a list they are in (*LATEX-ORG-INDENT*), so
that they do not end the list; and begin the line after it there."
  (format out "~%~a~%~a" (cl-ppcre:regex-replace-all "(?m)^(?=.)" text (list *latex-org-indent*)) *latex-org-indent*))

(defun latex-org-environment (env start stop close close-end out)
  "Write the environment ENV of the LaTeX document being read to OUT as Org:
its \\begin at START, its content (its own groups first,
*LATEX-ORG-ENVIRONMENT-GROUPS*) from STOP below CLOSE, its \\end ending at
CLOSE-END. Returns CLOSE-END."
  (let ((text *latex-org-text*)
        (groups (find-if (lambda (row) (member env (rest row) :test #'string=)) *latex-org-environment-groups*))
        (arguments '()))
    (when (and groups (not (member env *latex-org-raw-environments* :test #'string=)))
      (multiple-value-setq (arguments stop) (latex-arguments text stop (first groups) close))
      (latex-org-brackets-left-out env arguments "\\b(?:caption|title|label)\\b"))
    (cond
      ;; where Org reads no block and no environment, what holds a mark of its own is words
      ((and *latex-org-on-one-line*
            (or (member env *latex-org-raw-environments* :test #'string=)
                (member env *latex-verbatim-environments* :test #'string=))
            (latex-org-marks-p start close-end))
       (write-string (latex-org-kept "" start close-end) out))
      ((member env *latex-org-raw-environments* :test #'string=)
       (latex-org-leave-out :comments "" (- (latex-comment-count start close-end)))
       (let ((written (org-guarded-lines
                       (latex-org-environment-lines (subseq *latex-org-source* start close-end) env))))
         (latex-org-block out (if (latex-org-environment-read-p written)
                                  written
                                  (latex-org-kept written start close-end :kind :formulas :words-p t)))))
      ((member env *latex-verbatim-environments* :test #'string=)
       (let ((language (latex-code-language env arguments)))
         (latex-org-block out (format nil "#+begin_~a~%~a~&#+end_~a"
                                      (if language (format nil "src ~a" language) "example")
                                      (org-escape-block (string-trim '(#\Newline)
                                                                     (subseq *latex-org-source* stop close)))
                                      (if language "src" "example")))))
      ((member env *latex-org-tables* :test #'string=)
       (latex-org-columns-left-out env (latex-mandatory arguments (1- (first groups))))
       (latex-org-table stop close out))
      ((member env '("itemize" "enumerate" "description") :test #'string=)
       (latex-org-list env stop close out))
      ((member env '("quote" "quotation") :test #'string=)
       (latex-org-block out (format nil "#+begin_quote~%~a~%#+end_quote"
                                    (string-trim '(#\Space #\Newline)
                                                 (let ((*latex-org-indent* ""))
                                                   (with-output-to-string (s) (latex-org stop close s)))))))
      ((string= env "abstract")
       (format out "~%~%* Abstract~%") (latex-org stop close out))
      (t (unless (or groups (member env *latex-org-plain-environments* :test #'string=))
           (latex-org-leave-out :own-words env))
         (let ((*latex-org-tabbing* (or *latex-org-tabbing* (string= env "tabbing"))))
           (latex-org stop close out))))
    close-end))

(defun latex-org-write-formula (start stop out)
  "Write the formula the LaTeX document being read has from START below STOP to
OUT as it is written, or as words (LATEX-ORG-KEPT); a comment in it is kept."
  (latex-org-leave-out :comments "" (- (latex-comment-count start stop)))
  (let ((written (org-guarded-lines (subseq *latex-org-source* start stop)))
        (next (and (< stop (length *latex-org-source*)) (char *latex-org-source* stop))))
    (write-string (latex-org-indented
                   (latex-org-kept written start stop :kind :formulas :words-p (latex-org-other-marks-p written next)))
                  out)))

(defun latex-org-character-command (name start after end out plain)
  "Write the command NAME of the LaTeX document being read when it stands for
characters, a break or a mark of its own (an escaped character, an accent,
a line break, par, verb, appendix), its backslash at START and its name
ending at AFTER, below END, to OUT as Org, its plain words to PLAIN for
LATEX-ORG-FLUSH. Returns the position after it; NIL for a command of
another kind."
  (let ((text *latex-org-text*))
    (flet ((flush () (latex-org-flush plain out)))
      (cond
        ((and *latex-org-tabbing* (latex-org-tab-command name after end plain)))
        ((member name '("(" "[") :test #'string=)
         (let* ((close (search (if (string= name "(") "\\)" "\\]") text :start2 after :end2 end))
                (stop (if close (+ close 2) end)))
           (flush)
           (latex-org-write-formula start stop out)
           stop))
        ((string= name "\\")
         (flush)
         (format out "\\\\~%~a" *latex-org-indent*)
         (latex-org-past-row-height after end))
        ((member name '("&" "%" "$" "#" "_" "{" "}") :test #'string=)
         (write-string name plain) after)
        ((or (blank-char-p (char name 0)) (find (char name 0) ",;:>")) (write-char #\Space plain) after)
        ((string= name "-") after)
        ;; no space, though what is on both sides makes no ligature
        ((find (char name 0) "/!@") (flush) after)
        ((multiple-value-bind (letter stop) (latex-character-at text start)
           (when letter (write-string letter plain) (min stop end))))
        ((assoc name *latex-org-accents* :test #'string=)
         (flush)
         (latex-org-accent name after end out))
        ((gethash (string-right-trim "*" name) *latex-symbol-commands*)
         (let ((symbol (gethash (string-right-trim "*" name) *latex-symbol-commands*)))
           (cond ((find (char symbol 0) "~`'") (flush) (write-string (latex-org-words symbol :literal t) out))
                 (t (write-string symbol plain)))
           ;; a star after it is the text's
           (if (uiop:string-suffix-p name "*") (1- after) (min end (latex-past-blanks text after)))))
        ((string= name "par") (flush) (format out "~%~%") after)
        ((string= name "newline") (flush) (format out "\\\\~%~a" *latex-org-indent*) after)
        ((string= name "today") (write-string "%date%" plain) after)
        ((member name '("LaTeX" "TeX") :test #'string=) (write-string name plain) after)
        ((string= name "appendix") (setf *latex-org-appendix* t) after)
        ((member name '("verb" "verb*") :test #'string=)
         (let* ((delimiter (and (< after end) (char text after)))
                (close (and delimiter (position delimiter text :start (1+ after) :end end))))
           (flush)
           (cond (close (write-string (latex-org-kept (format nil "=~a=" (org-guarded-lines
                                                                          (subseq *latex-org-source* (1+ after) close)))
                                                      (1+ after) close)
                                      out)
                        (1+ close))
                 (t (latex-org-leave-out :commands name) after))))))))

(defun latex-org-accent (name after end out)
  "Write to OUT what the accent NAME of the LaTeX document being read, its name ending at
AFTER below END, stands over when that is no letter alone (LATEX-CHARACTER-AT): the
character itself over nothing, \\~{}; the first letter of a word with it; else the words
without it, which is counted. Returns the position after it."
  (let* ((text *latex-org-text*) (accent (cdr (assoc name *latex-org-accents* :test #'string=)))
         (open (latex-skip-space text after end))
         (close (and (< open end) (char= (char text open) #\{) (latex-group-end text open)))
         (group (and close (<= close end) (cons (1+ open) (1- close)))))
    (flet ((literal (words) (write-string (latex-org-words words :literal t) out)))
      (cond ((null group) (latex-org-leave-out :commands name))
            ((blank-between-p text (car group) (cdr group))
             (literal (if (member name '("~" "^") :test #'string=)
                          name
                          (format nil "~c~c" #\No-break_space (code-char accent)))))
            (t (multiple-value-bind (letter past) (if (alphanumericp (char text (car group)))
                                                      (values (string (char text (car group))) (1+ (car group)))
                                                      (latex-character-at text (car group)))
                 (if (and letter (<= past (cdr group)))
                     (literal (latex-accented letter accent))
                     (latex-org-leave-out :commands name))
                 (latex-org (if (and letter (<= past (cdr group))) past (car group)) (cdr group) out)))))
    (if group (1+ (cdr group)) after)))

(defun latex-org-mark-spaces (start group end)
  "What goes before and after a word marked as emphasis, by a command of the LaTeX
document being read at START whose GROUP, (START . END), holds it, below END, as two
values: a zero-width space where the character beside it would keep Org from reading the
marks (foo\\textbf{bar}), or a space when the word has one there, which is left out of
the marks (\\textbf{Name: }Kea); else the empty string."
  (let* ((text *latex-org-text*) (stop (1+ (cdr group))) (next (and (< stop end) (char text stop))))
    (flet ((apart (fine-p edge)
             (cond (fine-p "")
                   ((and (< (car group) (cdr group)) (blank-char-p (char text edge))) " ")
                   (t *org-zero-width-space*))))
      (let ((after (apart (or (null next) (find next *latex-after-marks*)) (1- (cdr group)))))
        (values (apart (or (zerop start) (find (char text (1- start)) *latex-before-marks*)) (car group))
                ;; another word marked has the zero-width space before it
                (if (and (eql next #\\) (string/= after " ")
                         (assoc (latex-command-at text stop) *latex-org-markup* :test #'string=))
                    ""
                    after))))))

(defun latex-org-link (after end out)
  "Write to OUT the link whose \\href ends at AFTER, its groups below END; with
no words to show, its address, which is what tells of it. Returns the position
after it."
  (multiple-value-bind (args stop) (latex-arguments *latex-org-text* after 2 end)
    (let ((target (latex-mandatory args 0)) (words (latex-mandatory args 1)))
      (when target
        (let ((address (subseq *latex-org-source* (car target) (cdr target)))
              (shown (if words (latex-org-string (car words) (cdr words)) "")))
          (write-string (org-safe-link address (if (string= shown "") address shown)) out)))
      stop)))

(defparameter *latex-org-apart-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "(?:^|[\\s{]|(?<!\\\\)[&~]|\\{\\}|\\\\[A-Za-z]{1,30}\\*?|\\\\\\\\\\*?(?:\\[[^\\[\\]]{0,30}\\])?"
                "|\\\\(?:label|color|index|[hv]space\\*?)\\{[^{}]{0,40}\\})$"))
  "Matches what ends LaTeX after which a note has a blank or a line's start: a blank, a
cell's &, a group just begun, a line break, a command that shows nothing.")

(defun latex-org-word-before-p (start)
  "True when what stands right before START in the LaTeX document being read shows a character
there, as Org needs before a word set above or below the line: ^{1} after a blank is only text."
  (not (cl-ppcre:scan *latex-org-apart-scanner* (subseq *latex-org-text* (max 0 (- start 80)) start))))

(defun latex-org-raised (after end out)
  "Write to OUT the words of the \\raisebox of the LaTeX document being read whose name ends at
AFTER, below END, the group after its height and the two lengths in square brackets it may
have. Returns the position after it."
  (multiple-value-bind (arguments stop)
      (latex-arguments *latex-org-text* (nth-value 1 (latex-arguments *latex-org-text* after 1 end)) 1 end)
    (let ((words (latex-mandatory arguments)))
      (if words
          (latex-org (car words) (cdr words) out)
          (latex-org-leave-out :commands "raisebox")))
    stop))

(defun latex-org-other-command (name after end out)
  "Write to OUT the words of the command NAME, one the import does not know, its
name ending at AFTER: those of its group when it has one alone, below END.
What it was, or the words of several groups, is said to be left out. Returns the
position after it."
  (let ((text *latex-org-text*))
    (multiple-value-bind (args stop) (latex-arguments text after 3 end)
      (let* ((mandatory (remove :optional args :key #'first))
             (only (and (null (rest mandatory)) (first mandatory)))
             (transparent-p (member name *latex-org-transparent* :test #'string=)))
        (latex-org-brackets-left-out name args)
        (cond ((or (null only) (blank-between-p text (cadr only) (cddr only)))
               (unless (and only transparent-p) (latex-org-leave-out :commands name)))
              (t (unless transparent-p (latex-org-leave-out :own-words name))
                 (latex-org (cadr only) (cddr only) out)))
        stop))))

(defun latex-org-command (name start after end out plain)
  "Write the command NAME of the LaTeX document being read, its backslash at
START and its name ending at AFTER, with its groups below END, to OUT as Org,
its plain words to PLAIN for LATEX-ORG-FLUSH. Returns the position after it."
  (let ((text *latex-org-text*))
    (flet ((flush () (latex-org-flush plain out))
           (raw (from to) (subseq *latex-org-source* from to))
           (group (count index function)
             ;; its COUNT groups read, FUNCTION called with the INDEXth mandatory one, (START . END); when it has
             ;; fewer, those it has are left out
             (multiple-value-bind (args stop) (latex-arguments text after count end)
               (let ((m (latex-mandatory args index)))
                 (latex-org-flush plain out)
                 (cond (m (funcall function m))
                       (args (latex-org-leave-out :commands name)))
                 stop))))
      (or
       (latex-org-character-command name start after end out plain)
       (cond
         ((member (string-right-trim "*" name)
                  '("part" "chapter" "section" "subsection" "subsubsection" "paragraph" "subparagraph")
                  :test #'string=)
          (multiple-value-bind (args stop) (latex-arguments text after 1 end)
            (flush) (latex-org-heading name args out) stop))
         ((assoc name *latex-org-markup* :test #'string=)
          (let ((marks (assoc name *latex-org-markup* :test #'string=)))
            (group 1 0 (lambda (m)
                         (let ((inner (latex-org-string (car m) (cdr m))))
                           (when (plusp (length inner))
                             (multiple-value-bind (before after) (latex-org-mark-spaces start m end)
                               (format out "~a~a~a~a~a" before (second marks) inner (third marks) after))))))))
         ((string= name "url")
          (group 1 0 (lambda (m)
                       (let ((target (raw (car m) (cdr m)))) (write-string (org-safe-link target target) out)))))
         ((string= name "href")
          (flush) (latex-org-link after end out))
         ((string= name "footnote")
          (group 1 0 (lambda (m)
                       (push (latex-org-string (car m) (cdr m)) *latex-org-footnotes*)
                       (format out "[fn:~d]" (length *latex-org-footnotes*)))))
         ((string= name "includegraphics")
          (latex-org-brackets-left-out name (latex-arguments text after 1 end) "\\b(?:alt|title)\\b")
          (group 1 0 (lambda (m) (write-string (latex-org-picture (raw (car m) (cdr m))) out))))
         ((string= name "caption")
          (latex-org-brackets-left-out name (latex-arguments text after 1 end))
          (group 1 0 (lambda (m)
                       (format out "~%~a#+caption: ~a~%~a" *latex-org-indent* (latex-org-string (car m) (cdr m))
                               *latex-org-indent*))))
         ((member name '("textsuperscript" "textsubscript") :test #'string=)
          (group 1 0 (if (latex-org-word-before-p start)
                         (lambda (m)
                           (write-string (org-own-next-words (if (string= name "textsuperscript") "^{" "_{")) out)
                           (write-string (latex-org-string (car m) (cdr m)) out)
                           (write-string (org-own-next-words "}") out))
                         (lambda (m) (latex-org (car m) (cdr m) out)))))
         ((member name '("enquote" "enquote*") :test #'string=)
          (write-char #\“ plain)
          (let ((stop (group 1 0 (lambda (m) (latex-org (car m) (cdr m) out)))))
            (write-char #\” plain)
            stop))
         ((member name '("textcolor" "colorbox" "hyperlink" "parbox" "foreignlanguage") :test #'string=)
          (group 2 1 (lambda (m) (latex-org (car m) (cdr m) out))))
         ((member name '("multicolumn" "multirow" "fcolorbox") :test #'string=)
          (when (string= name "multicolumn")
            (latex-org-columns-left-out name (latex-mandatory (latex-arguments text after 2 end) 1)))
          (group 3 2 (lambda (m) (latex-org (car m) (cdr m) out))))
         ((string= name "begin")
          (multiple-value-bind (args stop) (latex-arguments text after 1 end)
            (let* ((m (latex-mandatory args))
                   (env (and m (subseq text (car m) (cdr m)))))
              (flush)
              (multiple-value-bind (close close-end) (and env (latex-environment-end text stop end))
                (if close
                    (latex-org-environment env start stop close close-end out)
                    stop)))))
         ((string= name "raisebox") (flush) (latex-org-raised after end out))
         ((latex-org-dropped-command name start after end plain))
         (t (flush) (latex-org-other-command name after end out)))))))

(defun latex-org (start end out)
  "Write the LaTeX document being read from START below END to OUT as Org;
past *LATEX-ORG-DEPTH-LIMIT* groups deep, as it is written."
  (when (>= *latex-org-depth* *latex-org-depth-limit*)
    (write-string (latex-org-words (subseq *latex-org-source* start end)) out)
    (return-from latex-org))
  (tuatara.runtime:job-check-stop)
  (let ((*latex-org-depth* (1+ *latex-org-depth*))
        (text *latex-org-text*) (i start) (plain (make-string-output-stream)))
    (loop while (< i end)
          do (let ((c (char text i)))
               (cond
                 ;; formulas as written: $...$, $$...$$; \(...\) and \[...\] are commands
                 ((char= c #\$)
                  (let* ((double (and (< (1+ i) end) (char= (char text (1+ i)) #\$)))
                         (close (search (if double "$$" "$") text :start2 (+ i (if double 2 1)) :end2 end)))
                    (latex-org-flush plain out)
                    (if close
                        (let ((stop (+ close (if double 2 1))))
                          (latex-org-write-formula i stop out)
                          (setf i stop))
                        (progn (write-string "\\dollar{}" out) (incf i)))))
                 ((char= c #\{)
                  ;; one never closed goes on to the end
                  (let ((e (latex-group-end text i)))
                    (latex-org-flush plain out)
                    (latex-org (1+ i) (if e (min (max (1+ i) (1- e)) end) end) out)
                    (setf i (if e (min e end) end))))
                 ((char= c #\}) (incf i))
                 ((char= c #\&) (write-char #\Space plain) (incf i))
                 ((char= c #\\)
                  (multiple-value-bind (name after) (latex-command-at text i)
                    (setf i (latex-org-command name i after end out plain))))
                 (t (write-char c plain) (incf i)))))
    (latex-org-flush plain out)))

(defun latex-org-note-text (start end)
  "The text of the LaTeX document being read from START below END as an Org
note's: its blank lines at most one, its footnotes at the end."
  (let* ((*latex-org-footnotes* '())
         (*org-words-before* (list ""))
         (text (with-output-to-string (s) (latex-org start end s)))
         (text (cl-ppcre:regex-replace-all "(?m)(?<![ \\t])[ \\t]+$" text ""))
         (text (cl-ppcre:regex-replace-all "\\n{3,}" text (format nil "~%~%")))
         (text (string-trim '(#\Newline #\Space) text)))
    (if *latex-org-footnotes*
        (format nil "~a~2%~{~a~%~}" text
                (loop for note in (reverse *latex-org-footnotes*)
                      for n from 1
                      collect (format nil "[fn:~d] ~a" n note)))
        text)))

;;; The fields

(defun latex-import-plain (start end)
  "The words of the document being read from START below END, as a field's
example: on one line, nothing escaped."
  (let ((*latex-org-pictures* nil) (*latex-org-media* nil) (*latex-org-footnotes* '()))
    (string-trim " " (cl-ppcre:regex-replace-all (format nil "\\s+|~a" *org-zero-width-space*)
                                                 (cl-ppcre:regex-replace-all
                                                  "\\[fn:\\d+\\]"
                                                  (with-output-to-string (s)
                                                    (let ((*latex-org-indent* "")) (latex-org start end s)))
                                                  "")
                                                 " "))))

(defun latex-import-camel-words (name)
  "NAME, a command's name, in words: refNumber is ref Number."
  (cl-ppcre:regex-replace-all "([a-z])([A-Z])" name "\\1 \\2"))

(defvar *latex-import-taken* nil
  "While the places of a template's fields are found, for each character of the
document 0, or 1 when an edit replaces it, or 2 when an edit puts text in before
it; so that a place taken is known at once, however many there are.")

(defun latex-import-overlaps-p (start end)
  "True when the text from START below END overlaps an edit made already
\(LATEX-IMPORT-EDIT)."
  (let ((taken *latex-import-taken*))
    (if (< start end)
        (or (find 1 taken :start start :end end) (find 2 taken :start (1+ start) :end end))
        (and (< 0 start (length taken)) (= 1 (aref taken (1- start)) (aref taken start))))))

(defun latex-import-edit (edits start end replacement)
  "EDITS with REPLACEMENT for START below END added, unless it overlaps one made
already."
  (cond ((latex-import-overlaps-p start end) edits)
        (t (if (< start end)
               (fill *latex-import-taken* 1 :start start :end end)
               (when (and (< start (length *latex-import-taken*)) (zerop (aref *latex-import-taken* start)))
                 (setf (aref *latex-import-taken* start) 2)))
           (cons (list start end replacement) edits))))

(defun latex-import-value-edit (edits start end label)
  "EDITS with the value from START below END, labelled LABEL, made the place
of a field named for LABEL (a date when LABEL says so)."
  (if (latex-import-overlaps-p start end)
      edits
      (let ((key (template-field-key label)))
        (template-field key (if (template-date-label-p label) :date :text) :example (latex-import-plain start end)
                        :label label)
        (latex-import-edit edits start end (format nil "{{{~a}}}" key)))))

(defun latex-import-preamble-fields (text end edits)
  "EDITS with the values the preamble of TEXT (below END) defines without
arguments, \\newcommand{\\refnumber}{REF-0001} or \\def\\owner{...}, made
places. What \\renewcommand gives another value is LaTeX's own or a package's
\(\\arraystretch, \\contentsname) and stays as it is."
  (let ((i 0))
    (loop
     (multiple-value-bind (at name)
         (latex-find-command text '("newcommand" "providecommand" "def") i end)
       (unless at (return edits))
       (setf i (1+ at))
       (let* ((p (latex-skip-space text (+ at 1 (length name)) end))
              (macro (cond ((>= p end) nil)
                           ((char= (char text p) #\{)
                            (let ((e (latex-group-end text p)))
                              (and e (cl-ppcre:scan "^\\{\\s*\\\\[A-Za-z]+\\s*\\}$" (subseq text p e))
                                   (cons (string-trim "{} \\" (subseq text p e)) e))))
                           ((char= (char text p) #\\)
                            (multiple-value-bind (n after) (latex-command-at text p)
                              (and (alpha-char-p (char n 0)) (cons n after)))))))
         (when macro
           (let ((v (latex-skip-space text (cdr macro) end)))
             ;; a value with no arguments, of words alone
             (when (and (< v end) (char= (char text v) #\{))
               (let ((e (latex-group-end text v)))
                 (when (and e (<= e end))
                   (let ((value (subseq text (1+ v) (1- e))))
                     (when (and (plusp (length (string-trim " " value)))
                                (not (find #\# value))
                                (not (cl-ppcre:scan "[\\\\{}]" (cl-ppcre:regex-replace-all "\\\\[&%$_{} ]" value ""))))
                       (let ((key (template-field-key (latex-import-camel-words (car macro)))))
                         (template-field key (if (template-date-label-p (car macro)) :date :text)
                                         :example (latex-import-plain (1+ v) (1- e))
                                         :label (latex-import-camel-words (car macro)))
                         (setf edits (latex-import-edit edits (1+ v) (1- e) (format nil "{{{~a}}}" key))))))))))))))))

(defun latex-import-title-fields (text end edits)
  "EDITS with what \\title, \\author and \\date of TEXT (below END) hold made
{{{title}}}, {{{author}}} and {{{date}}}; the title's words as a second value."
  (let ((title nil))
    (dolist (name '("title" "author" "date"))
      (let ((at (latex-find-command text (list name) 0 end)))
        (when at
          (let ((m (latex-mandatory (latex-arguments text (+ at 1 (length name)) 1 end))))
            (when m
              (let ((example (latex-import-plain (car m) (cdr m))))
                (cond ((string= name "title") (setf title example))
                      ((string= name "date")
                       (template-field "date" :date :example (unless (string= example "%date%") example) :label "Date"))
                      (t (template-field name :text :example example :label "Author")))
                (setf edits (latex-import-edit edits (car m) (cdr m) (format nil "{{{~a}}}" name)))))))))
    (values edits title)))

(defun latex-import-front-fields (text start end edits)
  "EDITS with the fields of the front of TEXT, from START below END, made
places, as tabular rows of labels and values, lines labelled \"Version: 0.1\",
then placeholder text ([Enter name], «Name», <Version>)."
  ;; tables of labels and values: a cell ending in : and the one after it
  (let ((i start))
    (loop
     (let ((at (search "\\begin{tabular" text :start2 i :end2 end)))
       (unless at (return))
       (multiple-value-bind (args stop) (latex-arguments text (+ at 6) 1 end)
         (let* ((m (latex-mandatory args))
                (env (and m (subseq text (car m) (cdr m))))
                (from (nth-value 1 (latex-arguments text stop (if (equal env "tabular") 1 2) end)))
                (close nil) (close-end nil))
           (when env (setf (values close close-end) (latex-environment-end text stop end)))
           (unless close (return))
           (dolist (row (latex-tabular-rows text from close))
             (loop for ((label-from . label-to) (value-from . value-to)) on row
                   when value-from
                   do (let ((words (latex-import-plain label-from label-to))
                            (value (subseq text value-from value-to)))
                        (when (and (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9 /'.()-]{0,40}:$" words)
                                   (not (search "{{{" value))
                                   (cl-ppcre:scan "^(?>\\s*)(?:\\\\text(?:bf|it|tt)\\{)?(?>[^\\\\{}]*)\\}?\\s*$" value))
                          (let* ((inner (cl-ppcre:scan-to-strings "\\S(?:.*\\S)?" value))
                                 (vs (if inner (search inner text :start2 value-from :end2 value-to) value-from))
                                 (ve (if inner (+ vs (length inner)) value-from)))
                            (setf edits (latex-import-value-edit edits vs ve (string-right-trim ":" words))))))))
           (setf i close-end)))))
    ;; lines labelled Label: value
    (cl-ppcre:do-scans (ms me rs
                           re #.(concatenate 'string "(?m)^[ \\t]*(?:\\\\textbf\\{)?([A-Za-z][A-Za-z /'-]{0,"
                                             "30}):\\}?(?>[ \\t]+)([^\\\\{}%&\\s](?:[^\\\\{}%&\\n]*[^\\\\{}%&\\s])?)[ "
                                             "\\t]*(?:\\\\\\\\.*)?$") text nil :start start :end end)
      (setf edits (latex-import-value-edit edits (aref rs 1) (aref re 1) (subseq text (aref rs 0) (aref re 0)))))
    ;; placeholder text, never a command's optional group
    (cl-ppcre:do-scans (ms me rs re *template-placeholder-scanner* text nil :start start :end end)
      (when (or (char/= (char text ms) #\[)
                (and (> ms 0)
                     (member (char text (1- ms)) '(#\Space #\Tab #\Newline))
                     (find #\Space (subseq text ms me))))
        (let ((key (template-field-key (subseq text (1+ ms) (1- me)))))
          (unless (latex-import-overlaps-p ms me)
            (template-field key :text :label (subseq text ms me))
            (setf edits (latex-import-edit edits ms me (format nil "{{{~a}}}" key)))))))
    edits))

(defparameter *latex-import-packages*
  "% What an Org note's text needs, each package loaded unless the document loads it already
\\makeatletter
\\let\\tuatara@usepackage\\usepackage
\\renewcommand{\\usepackage}[2][]{\\@ifpackageloaded{#2}{}{\\tuatara@usepackage[#1]{#2}}}
\\makeatother
{{{packages}}}{{{latex_header}}}{{{font_fallbacks}}}\\makeatletter
\\let\\usepackage\\tuatara@usepackage
\\makeatother
"
  "What a template made from a LaTeX document has before \\begin{document}.")

;;; The whole

(defparameter *latex-file-commands-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\\\(?:includegraphics|includepdf|includesvg|input|include|InputIfFileExists|IfFileExists|"
                "lstinputlisting|verbatiminput|inputminted|import|subimport|openin|usepackage|documentclass|"
                "bibliography|addbibresource|pgfplotstableread)(?![A-Za-z@])\\*?"))
  "Matches the name of a LaTeX command that takes in a file.")

(defun latex-line-marks (text start end)
  "A function of a kind of mark and a position of the line TEXT has from START below
END: where the first of them from there on stands, or END. The kinds: :SQUARE, a ];
:BRACE, a }; :UP, a ../ or ..\\; :STOP, what no file's name without braces has; :END,
what ends one. Complexity: O(the line), then O(log of it) for each call."
  (flet ((places (test) (coerce (loop for i from start below end when (funcall test i) collect i) 'simple-vector))
         (one-of (chars) (lambda (i) (find (char text i) chars))))
    (let ((blanks (coerce *blank-characters* 'string)))
      (let ((marks (list :square (places (one-of "]")) :brace (places (one-of "}"))
                         :up (places (lambda (i) (or (string-at-p "../" text i end) (string-at-p "..\\" text i end))))
                         :stop (places (one-of (concatenate 'string blanks "{}%\"")))
                         :end (places (one-of (concatenate 'string blanks "%"))))))
        (lambda (kind from)
          (let* ((places (getf marks kind)) (low 0) (high (length places)))
            (loop while (< low high)
                  do (let ((middle (floor (+ low high) 2)))
                       (if (< (svref places middle) from) (setf low (1+ middle)) (setf high middle))))
            (if (< low (length places)) (svref places low) end)))))))

(defun latex-outside-file-end (text after end next import-p)
  "Where the groups of a command that takes in a file, its name ending at AFTER in
TEXT, end when that file is named from the root, from a home directory or from a
directory above the document's, in braces or not; NIL for another file. END is that
of the line, NEXT what LATEX-LINE-MARKS gives of it, and IMPORT-P true for a command
that takes a directory first."
  (labels ((at-p (i chars) (and (< i end) (find (char text i) chars)))
           (past (i chars) (loop while (at-p i chars) do (incf i)) i)
           (blanks (i) (past i '(#\Space #\Tab)))
           ;; a name at FROM that ends by STOP
           (outside-p (from stop) (or (at-p from "~/") (< (funcall next :up from) stop)))
           (file-end (i)
             (if (at-p i "{")
                 (let ((close (funcall next :brace i)))
                   (and (< close end) (outside-p (past i '(#\{ #\Space #\Tab #\")) close) (1+ close)))
                 (let ((from (if (at-p i "\"") (1+ i) i)))
                   (and (outside-p from (funcall next :stop from)) (funcall next :end from))))))
    (let ((i (blanks after)))
      (loop repeat 1000
            for close = (and (at-p i "[") (funcall next :square i))
            while (and close (< close end))
            do (setf i (blanks (1+ close))))
      ;; \openin\stream=, \openin 3
      (let ((stream (cond ((at-p i "\\") (or (position-if-not (lambda (c) (or (alpha-char-p c) (char= c #\@))) text
                                                              :start (1+ i) :end end)
                                             end))
                          (t (or (position-if-not #'digit-char-p text :start i :end end) end)))))
        (when (> stream i)
          (setf i (blanks stream))
          (when (at-p i "=") (setf i (blanks (1+ i))))))
      (or (and import-p (at-p i "{")
               (let ((close (funcall next :brace i))) (and (< close end) (file-end (blanks (1+ close))))))
          (file-end i)
          ;; what stands in square brackets may be the name itself
          (file-end (blanks after))))))

(defun latex-import-without-outside-files (template)
  "TEMPLATE, a LaTeX document being made a template, with each command taking
in a file named from the root, a home directory or a directory above it
\(LATEX-OUTSIDE-FILE-END: \\input{~/name}, \\input /etc/name, \\openin\\stream=../name)
made a comment of its own line, and that noted. Complexity: O(TEMPLATE). The
list is a courtesy, not a barrier: LaTeX can name a file in ways no list
foresees (\\csname input\\endcsname, a path put together by \\def). What keeps
a document given to you from putting files of yours into a report is the
sandbox the export runs LaTeX in; without one the import says the template is
unchecked."
  (let ((count 0) (done 0) (line-end -1) (next nil))
    (prog1 (with-output-to-string (s)
             (cl-ppcre:do-scans (start after begins ends *latex-file-commands-scanner* template)
               (when (>= start done)
                 (when (> after line-end)
                   (setf line-end (or (position #\Newline template :start after) (length template))
                         next (latex-line-marks template start line-end)))
                 (let ((end (latex-outside-file-end template after line-end next
                                                    (search "import" template :start2 start :end2 after))))
                   (when end
                     (incf count)
                     (write-string template s :start done :end start)
                     (format s "%~a (left out on import: a file outside the template)~%" (subseq template start end))
                     (setf done end)))))
             (write-string template s :start done))
      (when (plusp count)
        (template-import-note
         (format nil "~d command~:p taking in files outside it (~~/..., /... or ../...) made comments" count)))
      (unless (eq (tuatara.io:sandbox-status) :ready)
        (template-import-note #.(concatenate 'string "no sandbox is ready here: LaTeX runs the template as it is, "
                                             "and what files it reads is unchecked"))))))

(defun latex-document-end (text start)
  "Where the \\end{document} of TEXT from START on begins, one shown as it is written, by
\\verb or in an environment of *LATEX-VERBATIM-ENVIRONMENTS*, passed over; NIL for none."
  (let ((end "\\end{document}") (i start))
    (loop
      (tuatara.runtime:job-check-stop)
      (let ((at (position #\\ text :start i)))
        (cond ((null at) (return (search end text :start2 start)))
              ((string-at-p end text at) (return at))
              ((and (string-at-p "\\verb" text at) (< (+ at 5) (length text)) (not (alpha-char-p (char text (+ at 5)))))
               (let* ((delimiter (+ at (if (char= (char text (+ at 5)) #\*) 6 5)))
                      (mark (if (< delimiter (length text)) (char text delimiter) #\Newline))
                      ;; one never closed ends with its line, looked for no further than the mark that closes it
                      (close (if (char= mark #\Newline)
                                 delimiter
                                 (position-if (lambda (c) (or (char= c mark) (char= c #\Newline))) text
                                              :start (1+ delimiter)))))
                 (setf i (cond ((null close) (length text))
                               ((char= (char text close) #\Newline) close)
                               (t (1+ close))))))
              ((string-at-p "\\begin{" text at)
               (multiple-value-bind (name after) (latex-environment-named-at text (+ at 6))
                 (setf i (if (member name *latex-verbatim-environments* :test #'equal)
                             ;; one never closed has the end of the document in it
                             (or (search (format nil "\\end{~a}" name) text :start2 after)
                                 (return (search end text :start2 start)))
                             (or after (+ at 2))))))
              (t (setf i (min (length text) (+ at 2)))))))))

(defun latex-import (path name &key (tex (concatenate 'string (latex-templates-directory) name ".tex"))
                                 (note (concatenate 'string (note-templates-directory) name ".org")))
  "Make of the LaTeX document at PATH the template NAME, TEX, and its note
template NOTE, as this file's header says, its pictures in the directory
NAME-media beside NOTE. Returns the note template's path, and as a second
value what to say of it, a list of sentences. Both have their lines ended by
a newline alone, however PATH's are. Signals an error when it cannot be read; writes over nothing that exists."
  (let* ((source (lf-newlines (read-file-text path)))
         (text (latex-blank-comments source))
         (media (template-import-media note name))
         (*template-import* (make-template-import))
         (*latex-org-source* source)
         (*latex-org-text* text)
         (*latex-org-directory* (tuatara.io:native (tuatara.io:parent-path path)))
         (*latex-org-media* (abbreviated-path media))
         (*latex-org-pictures* (make-import-pictures))
         (*latex-org-appendix* nil)
         (*latex-org-drawers* nil)
         (*latex-group-ends* nil)
         (begin (search "\\begin{document}" text))
         (finish (and begin (latex-document-end text begin))))
    (template-import-check-free (list tex note media))
    (unless (and begin finish)
      (refuse "~a has no \\begin{document} and \\end{document}: no LaTeX document to fill in"
              (tuatara.io:native-file-name path)))
    (let ((*latex-org-levels* (let ((present (remove-if-not (lambda (n)
                                                              (latex-find-command text (list n (format nil "~a*" n))
                                                                                  begin finish))
                                                            '("part" "chapter"))))
                                (append present '("section" "subsection" "subsubsection" "paragraph" "subparagraph"))))
          (template source) (title nil) (body ""))
      (if (search "{{{body}}}" source)
          ;; a Tuatara template already: its places the fields
          (template-places-in source)
          (let* ((body-start (or (latex-find-command text '("part" "part*" "chapter" "chapter*" "section" "section*")
                                                     begin finish) finish))
                 (edits '())
                 (*latex-import-taken* (make-array (length source) :element-type '(unsigned-byte 8)
                                                                   :initial-element 0)))
            ;; the fields tagged already, {{{case}}}, first, in the order written
            (template-places-in (subseq source 0 body-start))
            (multiple-value-setq (edits title) (latex-import-title-fields text body-start edits))
            (setf edits (latex-import-preamble-fields text begin edits))
            (setf edits (latex-import-front-fields text (+ begin (length "\\begin{document}")) body-start edits))
            (push (list body-start finish (format nil "{{{body}}}~%")) edits)
            (push (list begin begin *latex-import-packages*) edits)
            (let ((*latex-org-left-out* (make-hash-table :test 'equal)))
              (latex-org-leave-out :comments "" (latex-comment-count body-start finish))
              (setf body (latex-org-note-text body-start finish))
              (mapc #'template-import-note (latex-org-left-out-notes)))
            (setf template (format nil (concatenate 'string
                                                    "% Made the Tuatara template ~a from ~a by "
                                                    "export-template-from-latex: each field a~%"
                                                    "% place, {{{body}}} the note's text. Change it as you like.~%~a")
                                   name (org-safe-line (tuatara.io:native-file-name path))
                                   (text-with-edits source edits)))))
      (setf template (latex-import-without-outside-files template))
      (when (search "\\input" text) (template-import-note "its \\input files not read (the template still names them)"))
      (template-import-commit
       (list tex note media)
       (append (loop for (source . file) in (import-pictures-saved *latex-org-pictures*)
                     collect (cons (tuatara.io:native (tuatara.io:expand-path file))
                                   (tuatara.io:file-octets source :limit *note-picture-limit*)))
               (list (cons tex template)
                     (cons note (template-note-text name (or title name) (template-import-fields *template-import*) body
                                                    :drawers *latex-org-drawers*)))))
      (template-import-result note))))
