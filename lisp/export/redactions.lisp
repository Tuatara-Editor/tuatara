;;;; lisp/export/redactions.lisp --- Text hidden in one place, found shown in another.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A name hidden by {{{redact(...)}}} in an Org note, or by \R{...} in a
;;;; LaTeX file, is no secret when it is written out plainly elsewhere in the
;;;; same file. M-x export-check-redactions gathers what the buffer hides and lists in
;;;; *Redactions* every other place it shows, RET on one showing it; the
;;;; enhanced export and latex-export-pdf look first, and ask before making a
;;;; PDF that would give a hidden text away. M-x org-macro-wrap and
;;;; org-macro-unwrap put such a call round a word or take it off.

(in-package #:tuatara.export)

(define-setting *latex-redaction-commands* '("R" "D" "redact")
  "The LaTeX commands that hide their argument in your LaTeX files, \\R{John
Otago} for one. \\[export-check-redactions] and \\[latex-export-pdf]
look for them in a LaTeX file, as hidden text to be found nowhere else.
- a list of texts: the commands' names without the backslash, \"R\", \"D\" and
  \"redact\" as standard."
  :values (list-of string))

(defun hidden-text-shown (inside)
  "INSIDE, what a mark of an Org note being read hides, as it would be printed: each
macro call in it with no arguments ({{{author}}}) as what that stands for, and the
references to footnotes left out."
  (if (find-if (lambda (c) (find c "{[")) inside)
      (cl-ppcre:regex-replace-all
       "\\[fn:[^\\]:]+\\]"
       (cl-ppcre:regex-replace-all "\\{\\{\\{[a-zA-Z][-\\w]*\\}\\}\\}" inside
                                   (lambda (call)
                                     (let ((node (first (org-node-children (org-parse-line call)))))
                                       (or (and node (eq (org-node-type node) 'macro)
                                                (org-export-macro-value node))
                                           "")))
                                   :simple-calls t)
       "")
      inside))

(defun keyword-name-end (text at)
  "Where the name of the keyword on the line of the Org text TEXT beginning at AT ends,
past its #+; AT when the line has none."
  (let ((name (position-if-not (lambda (c) (find c " \t")) text :start at)))
    (if (and name (< (1+ name) (length text)) (string= "#+" text :start2 name :end2 (+ name 2)))
        (or (position-if-not (lambda (c) (or (name-char-p c) (char= c #\-))) text :start (+ name 2)) (length text))
        at)))

(defun keyword-lines-alone (text)
  "TEXT, a setup file, with every line but its #+ lines left empty: all of it a note reads."
  (cl-ppcre:regex-replace-all "(?m)^(?![ \\t]*#\\+).+$" text ""))

(defun hidden-spans (text kind &optional directory)
  "The texts TEXT hides, each (START END INSIDE NAME . OPEN): where the call is,
the text it hides, the name of the call (redact), and where in the call an argument
stands that is not hidden, a list of conses. In Org, the calls of
redact and protect, by their short names R and P too, and of the note's own
macros that call one (MAP-ORG-HIDDEN-TEXTS), of the kinds its export hides
\(redact unless redact:nil, protect with protect:t, in #+OPTIONS: or a setup
file's, DIRECTORY the note's directory); in LaTeX, those of *LATEX-REDACTION-COMMANDS*: an argument holding groups of
its own (\\R{John \\textbf{Otago}}) hides all of them, INSIDE the words it
shows (LATEX-PLAIN-TEXT), and one never closed hides the rest of its
paragraph. A second value in Org: each setup file the note names (PATH LINES SPANS),
LINES its text with every line but its #+ lines left empty and SPANS what they hide.
Complexity: O(length of TEXT)."
  (let ((found '()) (setups '()))
    (ecase kind
      (:org
       (with-org-note-keywords (text directory :whole t)
         (org-export-read-options *org-export*)
         (flet ((spans (text)
                  (let ((spans '()))
                    (map-org-hidden-texts (lambda (start end inside kind open)
                                            (push (list* start end (hidden-text-shown inside) kind open) spans))
                                          text)
                    spans)))
           (setf found (spans text)
                 setups (loop for path being the hash-keys of (org-export-setups *org-export*) using (hash-value read)
                              when read
                                collect (let ((lines (keyword-lines-alone read)))
                                          (list path lines (reverse (spans lines)))))))))
      (:latex
       (let ((names (format nil "~{~a~^|~}" (mapcar #'cl-ppcre:quote-meta-chars *latex-redaction-commands*)))
             (groups nil)
             (at 0))
         (when (plusp (length names))
           ;; an argument may hold groups of its own (\R{John \textbf{Otago}}): it reaches its closing brace,
           ;; and the next call is looked for after it, so that a call inside another is part of that one
           (let ((scanner (cl-ppcre:create-scanner (format nil "\\\\(~a)[ \\t]*(?:\\r?\\n)?[ \\t]*\\{" names))))
             (loop
               (multiple-value-bind (start open rs re) (cl-ppcre:scan scanner text :start at)
                 (unless start (return))
                 (let ((close (and (evenp (loop for i downfrom (1- start) to 0 while (char= #\\ (char text i))
                                                count t))
                                   (gethash (1- open) (or groups (setf groups (latex-groups text)))))))
                   (if (null close)
                       ;; \\R{...}, a line break and then letters, or a call in a comment: nothing hidden
                       (setf at open)
                       (let* ((inside-end (if (eq close :unclosed)
                                              (or (cl-ppcre:scan *latex-blank-line* text :start open) (length text))
                                              close))
                              (end (if (eq close :unclosed) inside-end (1+ close))))
                         (push (list start end (latex-plain-text (subseq text open inside-end))
                                     (subseq text (aref rs 0) (aref re 0)))
                               found)
                         (setf at end)))))))))))
    (values (nreverse found) setups)))

(defun latex-groups (text)
  "The groups of LaTeX TEXT, a table from where each opening brace is to where
its closing brace is, or :UNCLOSED for one never closed. A brace written \\=\\{
or \\=\\}, or in a comment (from % to the end of its line), is none. One pass
through TEXT. Complexity: O(length of TEXT)."
  (let ((groups (make-hash-table)) (open '()) (n (length text)) (i 0))
    (loop while (< i n)
          do (case (char text i)
               (#\\ (incf i))
               (#\% (setf i (1- (or (position #\Newline text :start i) n))))
               (#\{ (push i open))
               (#\} (when open (setf (gethash (pop open) groups) i))))
             (incf i))
    (dolist (brace open groups)
      (setf (gethash brace groups) :unclosed))))

(defparameter *latex-letter-commands*
  '(("ss" . "ß") ("aa" . "å") ("AA" . "Å") ("o" . "ø") ("O" . "Ø") ("ae" . "æ") ("AE" . "Æ") ("oe" . "œ")
    ("OE" . "Œ") ("l" . "ł") ("L" . "Ł") ("i" . "ı") ("j" . "ȷ"))
  "The LaTeX commands that write a letter of their own, by name, and the letter.")

(defun latex-character-at (latex i)
  "When the command whose backslash is at I of LATEX writes one letter, an
accented one (\\\"o, \\'{e}, \\c c) or one of its own (\\ss, \\AA, \\o), two
values: that letter, composed where Unicode has it as one character, and
where the command ends, after the blanks or the empty group that end a
command's name; NIL otherwise."
  (let ((n (length latex)))
    (when (and (< (1+ i) n) (char= (char latex i) #\\))
      (let* ((wordp (alpha-char-p (char latex (1+ i))))
             (j (if wordp (or (position-if-not #'alpha-char-p latex :start (1+ i)) n) (+ i 2)))
             (name (subseq latex (1+ i) j))
             (accent (cdr (assoc name *latex-org-accents* :test #'string=))))
        (flet ((after-name (k)
                 ;; a command's name ends at blanks, which go with it, or at an empty group
                 (cond ((not wordp) k)
                       ((and (< (1+ k) n) (char= (char latex k) #\{) (char= (char latex (1+ k)) #\})) (+ k 2))
                       (t (or (position-if-not (lambda (c) (find c '(#\Space #\Tab))) latex :start k) n)))))
          (cond (accent
                 (let ((k (after-name j)) (base nil) (end nil))
                   (cond ((>= k n))
                         ((char= (char latex k) #\{)
                          (let ((close (position #\} latex :start k)))
                            (when close
                              (let ((inner (string-trim " " (subseq latex (1+ k) close))))
                                (setf base (if (= (length inner) 1)
                                               (and (alpha-char-p (char inner 0)) inner)
                                               (and (plusp (length inner)) (latex-character-at inner 0)))
                                      end (1+ close))))))
                         ((alpha-char-p (char latex k)) (setf base (string (char latex k)) end (1+ k)))
                         (t (multiple-value-setq (base end) (latex-character-at latex k))))
                   (when base
                     (values (sb-unicode:normalize-string (concatenate 'string base (string (code-char accent))) :nfc)
                             end))))
                ((and wordp (assoc name *latex-letter-commands* :test #'string=))
                 (values (cdr (assoc name *latex-letter-commands* :test #'string=)) (after-name j)))))))))

(defparameter *latex-fallback-scanner* (cl-ppcre:create-scanner "\\{\\\\tuataraFallback[A-Z]+\\{\\}([^{}]*)\\}")
  "Letters the document's font lacks as the export writes them, in a font of their own.")

(defun latex-fallback-letters (latex at)
  "Where the letters written at AT of LATEX in a font of their own, as the document's
lacks them, begin and end, two values; NIL when none are there."
  (when (and (< (1+ at) (length latex)) (char= #\{ (char latex at)) (char= #\\ (char latex (1+ at))))
    (multiple-value-bind (start end starts ends)
        (cl-ppcre:scan *latex-fallback-scanner* latex :start at :end (min (length latex) (+ at 100)))
      (declare (ignore end))
      (when (eql start at) (values (aref starts 0) (aref ends 0))))))

(defun latex-plain-text (latex &key joined)
  "The words LATEX, a piece of a LaTeX file, shows, as one line: the names of
its commands (\\textbf) left out, a letter written as a command (\\\"o, \\AA)
as the letter, a character written as a command (\\&) as itself, a space
written as one (\\, or \\\\) as a space, braces and comments left out, and each
run of blanks, line breaks and ties (~) one space. A command's name parts two words,
but with JOINED not when its argument follows it (Ota\\textbf{go})."
  (let ((out (make-string-output-stream)) (n (length latex)) (i 0))
    (loop while (< i n)
          do (let ((c (char latex i)))
               (cond ((multiple-value-bind (letter end) (latex-character-at latex i)
                        (when letter (write-string letter out) (setf i end))))
                     ((and (char= c #\\) (< (1+ i) n) (alpha-char-p (char latex (1+ i))))
                      (setf i (or (position-if-not #'alpha-char-p latex :start (1+ i)) n))
                      (when (and (< i n) (char= (char latex i) #\*)) (incf i))
                      (unless (and joined (< i n) (char= (char latex i) #\{)) (write-char #\Space out)))
                     ((char= c #\\)
                      ;; a space of its own (\, \  \\), a break allowed (\- \/), or a character as itself (\&)
                      (when (< (1+ i) n)
                        (let ((next (char latex (1+ i))))
                          (cond ((find next "\\ ,;:>!") (write-char #\Space out))
                                ((not (find next "-/")) (write-char next out)))))
                      (incf i 2))
                     ((char= c #\%) (setf i (or (position #\Newline latex :start i) n)))
                     ((find c "{}") (incf i))
                     ((find c '(#\~ #\Space #\Tab #\Newline #\Return)) (write-char #\Space out) (incf i))
                     (t (write-char c out) (incf i)))))
    (string-trim " " (cl-ppcre:regex-replace-all " {2,}" (get-output-stream-string out) " "))))

(defun token-char-p (c)
  "True when C joins characters into one token, as in an address (90.233.1.40), a path or a name."
  (or (alphanumericp c) (find c ".:-/_@")))

(defun token-bounds (text start end)
  "Where the token of TEXT holding the stretch from START below END begins and
ends, as two values: widened over the characters TOKEN-CHAR-P joins on either
side."
  (values (loop for i downfrom start above 0 while (token-char-p (char text (1- i))) finally (return i))
          (loop for i from end below (length text) while (token-char-p (char text i)) finally (return i))))

(defun redaction-whole (text start end inside)
  "What INSIDE, hidden by the call from START below END of TEXT, stands for
there: INSIDE alone, or when the call is part of a token (90.233.1.{{{redact(40)}}}),
that token with INSIDE in the call's place (90.233.1.40), what would give it
away written elsewhere."
  (multiple-value-bind (from to) (token-bounds text start end)
    (if (and (= from start) (= to end))
        inside
        (concatenate 'string (subseq text from start) inside (subseq text end to)))))

(defun redaction-folded (text kind)
  "TEXT of a file of KIND (:ORG or :LATEX) as REDACTION-FINDINGS reads it, so
that a word is found however it is written: each letter with its marks in
Unicode's compatibility form (NFKC: a decomposed Å as one character, the
ligature fi and full-width letters as plain ones), the characters that draw
nothing left out (soft hyphens, zero-width spaces and joiners, direction
marks), curly apostrophes as ' and Unicode's hyphens as -; in LaTeX also a
letter written as a command as the letter (LATEX-CHARACTER-AT), the break
hints \\- and \\/ left out, braces between two letters left out, and a comment
that joins two pieces of a word (Ota%...<line end>go) left out with the
line end, and a letter set in another font for want of it (LATEX-FALLBACK-END) as
the letter. Three values: the text so read, and for each of its characters
where in TEXT what it stands for begins and ends, as two vectors; for a
text of ASCII alone in Org, TEXT itself and NIL. Complexity: O(length of
TEXT)."
  (if (and (eq kind :org) (every (lambda (c) (< (char-code c) 128)) text))
      (values text nil nil)
      (let* ((n (length text))
             (out (make-array n :element-type 'character :adjustable t :fill-pointer 0))
             (starts (make-array n :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0))
             (ends (make-array n :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0))
             (i 0)
             (command-end -1))
        (labels ((put (chars from to)
                   ;; CHARS a character, or a string of them, standing for TEXT from FROM below TO
                   (flet ((put-one (c)
                            (vector-push-extend c out) (vector-push-extend from starts) (vector-push-extend to ends)))
                     (if (characterp chars) (put-one chars) (loop for c across chars do (put-one c)))))
                 (mark-p (c) (member (sb-unicode:general-category c) '(:mn :mc :me)))
                 (last-name-p ()
                   ;; a letter before, not the end of a command's name
                   (and (plusp (fill-pointer out)) (/= (fill-pointer out) command-end)
                        (name-char-p (char out (1- (fill-pointer out))))))
                 (latex-fallback-step ()
                   (multiple-value-bind (from to) (latex-fallback-letters text i)
                     (when from
                       (loop for k from from below to
                             do (put (sb-unicode:normalize-string (string (char text k)) :nfkc) k (1+ k)))
                       (1+ to))))
                 (latex-step (c)
                   ;; the end of what LaTeX's own writing of a letter, a break hint, a joining brace or comment
                   ;; at I takes, having put what it stands for; NIL when there is none
                   (case c
                     (#\\ (multiple-value-bind (letter end) (latex-character-at text i)
                             (cond (letter (put letter i end) end)
                                   ((and (< (1+ i) n) (find (char text (1+ i)) "-/")) (+ i 2))
                                   ((< (1+ i) n)
                                    ;; a backslash and what it escapes, or a command's whole name, as written
                                    (let ((end (if (alpha-char-p (char text (1+ i)))
                                                   (or (position-if-not #'alpha-char-p text :start (1+ i)) n)
                                                   (+ i 2))))
                                      (loop for k from i below end do (put (char text k) k (1+ k)))
                                      (setf command-end (fill-pointer out))
                                      end)))))
                     ((#\{ #\}) (or (latex-fallback-step)
                                      (let ((end (or (position-if-not (lambda (c) (find c "{}")) text :start i) n)))
                                  (and (last-name-p) (< end n) (name-char-p (char text end)) end))))
                     (#\% (let* ((line-end (position #\Newline text :start i))
                                 (end (and line-end
                                           (or (position-if-not (lambda (c) (find c '(#\Space #\Tab))) text
                                                                :start (1+ line-end))
                                               n))))
                            (and end (last-name-p) (< end n) (name-char-p (char text end)) end))))))
          (loop while (< i n)
                do (let* ((c (char text i))
                          (code (char-code c))
                          (cluster-end (or (position-if-not #'mark-p text :start (1+ i)) n)))
                     (setf i (cond ((and (eq kind :latex) (< code 128) (latex-step c)))
                                   ((and (< code 128) (= cluster-end (1+ i))) (put c i (1+ i)) (1+ i))
                                   ((tuatara.display:invisible-code-p code) (1+ i))
                                   ((find code '(#x2018 #x2019 #x02BC)) (put #\' i (1+ i)) (1+ i))
                                   ((find code '(#x2010 #x2011)) (put #\- i (1+ i)) (1+ i))
                                   (t (put (sb-unicode:normalize-string (subseq text i cluster-end) :nfkc)
                                           i cluster-end)
                                      cluster-end))))))
        (values (coerce out 'simple-string) starts ends))))

(defun redaction-findings (text kind &optional directory (spans (hidden-spans text kind directory)))
  "Where TEXT shows a text it hides elsewhere: each (POSITION NEEDLE INSIDE
NAME), POSITION a character of TEXT outside every hiding call, NEEDLE what
stands there as written, the whole of the words it is in, INSIDE the hidden text it
gives away, NAME its call; in the order of the text, one for a place, the longest.
SPANS are TEXT's hidden texts (HIDDEN-SPANS), found when not given. Both are
read as REDACTION-FOLDED reads them, so that a name written in another
Unicode form, with a soft hyphen in it or in LaTeX's own spelling of its
letters is found as well, and looked for as in the document made of the file
\(NEEDLES-IN). Complexity: O(length of TEXT and of what it hides)."
  (multiple-value-bind (folded from-of to-of) (redaction-folded text kind)
    (let* ((spans (sort (copy-list spans) #'< :key #'first))
           (span-starts (map 'vector #'first spans))
           (span-ends (map 'vector #'second spans))
           (open (map 'vector #'cddddr spans))
           (read (words-read folded :places t))
           (line-start 0) (looked 0) (found '()))
      (labels ((origin (place vector map) (let ((at (aref vector place))) (if map (aref map at) at)))
               (from (place) (origin place (read-words-starts read) from-of))
               (hidden-at-p (position)
                 ;; the last span beginning at or before POSITION; spans do not overlap
                 (let ((low (bisect (mid 0 (length span-starts)) (<= (aref span-starts mid) position))))
                   (and (plusp low) (< position (aref span-ends (1- low)))
                        (notany (lambda (bounds) (<= (car bounds) position (cdr bounds))) (aref open (1- low))))))
               (keyword-at-p (position)
                 ;; the name of a keyword, #+title:, is no word of the note; places come in order
                 (loop for next = (position #\Newline text :start looked :end position)
                       while next do (setf line-start (1+ next) looked (1+ next)))
                 (setf looked position)
                 (and (eq kind :org) (< position (keyword-name-end text line-start))))
               (note (needle start end)
                 (multiple-value-bind (first last) (needle-place read start end)
                   (let* ((from (from first))
                          (end (aref (read-words-ends read) (1- last)))
                          (to (if to-of (aref to-of (1- end)) end))
                          ;; the signs a text begins with, @otago, are part of it
                          (signs (or (position-if #'alphanumericp (needle-text needle)) 0)))
                     (when (and (= first start) (<= signs from)
                                (string= (needle-text needle) text :end1 signs :start2 (- from signs) :end2 from))
                       (decf from signs))
                     (destructuring-bind (inside . name) (needle-owner needle)
                       ;; two of its names in one word (LiWu): one place
                       (unless (eql from (first (first found)))
                         (push (list from (subseq text from to) inside name) found)))))))
        (needles-in #'note read
                    (needles-indexed
                     (loop for (start end inside name) in spans
                           append (hidden-text-needles (values (redaction-folded inside kind))
                                                       :whole (values (redaction-folded
                                                                       (redaction-whole text start end inside) kind))
                                                       :owner (cons inside name))))
                    :accept (lambda (start)
                              (let ((from (from start))) (not (or (hidden-at-p from) (keyword-at-p from))))))
        (nreverse found)))))

(defun look-for-redactions (looked kind &optional directory)
  "Look through LOOKED, the text of a file of KIND, :ORG or :LATEX, a rope or a
string, for the texts it hides shown elsewhere in it, DIRECTORY the file's
directory or NIL. Five values: the text as a string, the texts it hides
\(HIDDEN-SPANS), where they show (REDACTION-FINDINGS), and, when they show
anywhere, the text as a rope, for the places to be named in it
\(SHOW-REDACTION-FINDINGS); a fifth, for an Org note, where the #+ lines of its setup
files show one, a list of words. In a job's thread, a stop asked of it is answered
between the two looks. Complexity: O(length of LOOKED)."
  (let ((text (if (stringp looked) looked (tuatara.text:rope-string looked))))
    (multiple-value-bind (spans setups) (hidden-spans text kind directory)
      (tuatara.runtime:job-check-stop)
      ;; the setup files' lines looked through as more of the same text, after its end
      (let ((whole text) (all spans) (begins '()))
        (when setups
          (setf whole (with-output-to-string (out)
                        (write-string text out)
                        (let ((at (length text)))
                          (loop for (path lines theirs) in setups
                                do (terpri out)
                                   (write-string lines out)
                                   (incf at)
                                   (push (cons at path) begins)
                                   (setf all (append all (mapcar (lambda (span) (span-moved span at)) theirs)))
                                   (incf at (length lines)))))))
        (let* ((found (and all (redaction-findings whole kind directory all)))
               (findings (remove-if (lambda (f) (> (first f) (length text))) found))
               (beside (loop with file and line = 0 and at = 0
                             for (position needle) in (nthcdr (length findings) found)
                             for begin = (find position begins :key #'car :test #'>=)
                             do (unless (eq begin file) (setf file begin line 0 at (car begin)))
                                (incf line (count #\Newline whole :start at :end position))
                                (setf at position)
                             collect (format nil "\"~a\" in ~a, line ~d"
                                             (tuatara.display:shorten-string needle 60 :one-line t)
                                             (tuatara.io:native-file-name (cdr begin))
                                             (user-count-number line :line)))))
          (values text all findings
                  (and findings (if (stringp looked) (tuatara.text:string->rope looked) looked))
                  beside))))))

(defun span-moved (span by)
  "SPAN, of HIDDEN-SPANS, of a text that begins BY characters further on."
  (destructuring-bind (start end inside name &rest open) span
    (list* (+ start by) (+ end by) inside name
           (loop for (from . to) in open collect (cons (+ from by) (+ to by))))))

(define-major-mode redactions-mode special-mode
  "*Redactions*: where a text the file hides shows plainly elsewhere in it,
the places under each hidden text. \\<redactions-mode>\\[list-visit] on a place
shows it in another window, \\[list-visit-other] the list staying selected;
\\[list-next-entry] and \\[list-previous-entry] go from one to the next;
\\[search-filter-regex] narrows the list to the places whose words match;
\\`q' closes."
  :lighter "Redactions" :interactive nil)

(defparameter *redaction-line-around* 100
  "How many characters of its line a place listed in *Redactions* is shown with
before it, and after it: the rest of a longer line is left out, … in its place.")

(defun redaction-line-around (text position length)
  "The line of TEXT that LENGTH characters at POSITION are in, blanks at its
ends left out, cut to *REDACTION-LINE-AROUND* characters before them and after
them. Complexity: O(LENGTH), however long the line."
  (let* ((from (max 0 (- position *redaction-line-around*)))
         (to (min (length text) (+ position length *redaction-line-around*)))
         (newline (position #\Newline text :start from :end position :from-end t))
         (end (position #\Newline text :start position :end to)))
    (format nil "~:[~;…~]~a~:[~;…~]"
            (and (null newline) (plusp from) (char/= #\Newline (char text (1- from))))
            (string-trim '(#\Space #\Tab #\Return) (subseq text (if newline (1+ newline) from) (or end to)))
            (and (null end) (< to (length text)) (char/= #\Newline (char text to))))))

(defun show-redaction-findings (buffer text findings &optional (rope (tuatara.buffer:buffer-text buffer)))
  "List FINDINGS (REDACTION-FINDINGS) of BUFFER, whose text is TEXT, in
*Redactions*: under the hidden text each gives away, each place with its line,
as much as *REDACTION-LINE-AROUND* shows of a long one.
ROPE is TEXT as a rope, BUFFER's text when TEXT was taken of it (its text as
it is now unless given): the lines are numbered in it, and each place shows
the same octet of BUFFER."
  (flet ((line-number (octet)
           (if (eq rope (tuatara.buffer:buffer-text buffer))
               (tuatara.buffer:buffer-line-number buffer octet)
               (tuatara.text:byte->line rope octet))))
    (multiple-value-bind (pieces entries)
        (entry-lines
         (lambda (put)
           (loop for group in (let ((groups '()) (by-text (make-hash-table :test 'equal)))
                                (dolist (f findings (nreverse groups))
                                  (let ((g (gethash (third f) by-text)))
                                    (if g
                                        (push f (cdr g))
                                        (push (setf (gethash (third f) by-text) (list (third f) f)) groups)))))
                 do (destructuring-bind (inside . places) group
                      (funcall put "")
                      (funcall put (format nil "~a (~a), ~d place~:p:" inside (fourth (first places)) (length places))
                               :heading
                               (list :hidden inside))
                      (dolist (f (reverse places))
                        (destructuring-bind (position needle inside name) f
                          (declare (ignore inside name))
                          (let* ((octet (tuatara.text:char->byte rope position))
                                 (line (user-count-number (line-number octet) :line))
                                 ;; one entry, the place, on both its lines
                                 (entry (list :place buffer octet)))
                            (funcall put (format nil "  ~a:~d  ~a" (tuatara.buffer:buffer-name buffer) line needle)
                                     nil entry)
                            (funcall put (format nil "    | ~a"
                                                 (redaction-line-around text position (length needle)))
                                     nil entry))))))))
      (let ((list (set-search-filtering (buffer-in-mode "*Redactions*" 'redactions-mode)
                                        :nouns "places" :heading (lambda (entry) (eq (first entry) :hidden)))))
        (render-pieces list
                       (cons (format nil
                                     "Text hidden in ~a, found shown elsewhere in it:~%"
                                     (tuatara.buffer:buffer-name buffer))
                             pieces)
                       :entries entries :first-line 1 :point :start)
        (display-buffer list)))))

(defmethod visit-entry ((mode redactions-mode) list entry other)
  "Show the place on the line in the file it is in, in another window,
selected, or with OTHER the list kept selected."
  (declare (ignore list))
  (destructuring-bind (kind &optional buffer octet) entry
    (cond ((not (eq kind :place)) (message "No place on this line"))
          ((not (live-buffer-p buffer)) (message "The buffer the place is in is gone"))
          (t (keeping-list-selected other (lambda () (show-buffer-position buffer octet :other t)))))))

(define-record (redactions-look (:include tuatara.runtime:job)
                                (:constructor make-redactions-look (buffer rope kind directory))
                                (:copier nil))
  "A look through BUFFER's text, ROPE, a file of KIND, :ORG or :LATEX, whose
directory is DIRECTORY or NIL, for the texts it hides shown elsewhere in it, a
job: once done, TEXT, the text looked through, SPANS, what it hides
\(HIDDEN-SPANS), and FINDINGS, where it shows (REDACTION-FINDINGS)."
  (rope nil :documentation "The text REDACTIONS-LOOK looks through, as a rope.")
  (kind nil :documentation "What the file REDACTIONS-LOOK looks through is, :ORG or :LATEX.")
  (directory nil :documentation "The directory of the file REDACTIONS-LOOK looks through, or NIL.")
  (text nil :documentation "The text REDACTIONS-LOOK looked through, as a string, once done.")
  (spans nil :documentation "The texts the file of REDACTIONS-LOOK hides (HIDDEN-SPANS), once done.")
  (findings nil :documentation "Where the file of REDACTIONS-LOOK shows a text it hides, once done.")
  (beside '() :documentation "Where its setup files show one, a list of words (LOOK-FOR-REDACTIONS)."))

(tuatara.runtime:define-job-words redactions-look
    :doing "Looking for hidden text"
    :description "Looking for hidden text shown elsewhere"
    :verb "look for hidden text"
    :left-words "nothing listed")

(defparameter *redactions-wait* 1/10
  "How many seconds \\[export-check-redactions] waits for its look through the
file before it goes on in the background, the places listed once found.")

(defmethod tuatara.runtime:job-take-in ((job redactions-look))
  "Say what the look through the file found, listing the places in
*Redactions* when there are any (SHOW-REDACTION-FINDINGS); say why when it did
not end well."
  (let ((buffer (tuatara.runtime:job-buffer job))
        (spans (redactions-look-spans job))
        (findings (redactions-look-findings job))
        (beside (redactions-look-beside job)))
    (cond ((not (eq (tuatara.runtime:job-status job) :done))
           (message "~a" (tuatara.runtime:job-ending-words job)))
          ((not (live-buffer-p buffer)))
          ((null spans)
           (message "Nothing in ~a is hidden (~a)" (tuatara.buffer:buffer-name buffer)
                    (cond ((eq (redactions-look-kind job) :org) "redact unless redact:nil, protect with protect:t")
                          (*latex-redaction-commands*
                           (format nil "looked for: ~{\\~a~^, ~}" *latex-redaction-commands*))
                          (t "*latex-redaction-commands* names no command"))))
          ((and (null findings) beside)
           (message "Text hidden in ~a shows in its setup files: ~{~a~^; ~}" (tuatara.buffer:buffer-name buffer)
                    beside))
          ((null findings)
           (message "None of the ~d text~:p hidden in ~a shows anywhere else in it" (length spans)
                    (tuatara.buffer:buffer-name buffer)))
          (t
           (show-redaction-findings buffer (redactions-look-text job) findings (redactions-look-rope job))
           (message "~d place~:p in ~a show~:[~;s~] text hidden elsewhere in it: see *Redactions*~@[; ~{~a~^; ~}~]"
                    (length findings) (tuatara.buffer:buffer-name buffer) (= 1 (length findings)) beside)))))

(defun start-redactions-look (buffer)
  "Look through BUFFER's text, as it is now, for the texts it hides shown
elsewhere in it, in a job of BUFFER's (REDACTIONS-LOOK), the places listed in
*Redactions* once found. The job, or NIL, said why, for a buffer neither in
Org nor in LaTeX."
  (let ((kind (export-kind buffer)))
    (if (null kind)
        (progn (message "~a is neither an Org nor a LaTeX file: nothing hidden to look for"
                        (tuatara.buffer:buffer-name buffer))
               nil)
        (let ((job (make-redactions-look buffer (tuatara.buffer:buffer-text buffer) kind (note-directory buffer))))
          (tuatara.runtime:start-job-thread
           job (tuatara.runtime:carry-settings
                (append *latex-carried-settings* '(*latex-redaction-commands*))
                (lambda (job)
                  (multiple-value-bind (text spans findings rope beside)
                      (look-for-redactions (redactions-look-rope job) (redactions-look-kind job)
                                           (redactions-look-directory job))
                    (declare (ignore rope))
                    (setf (redactions-look-text job) text
                          (redactions-look-beside job) beside
                          (redactions-look-spans job) spans
                          (redactions-look-findings job) findings))))
           :name "tuatara redactions")
          (take-in-soon job *redactions-wait* "Looking for hidden text in the background")
          job))))

(define-command export-check-redactions (:cursors :once)
  "Look for the texts this Org or LaTeX file hides shown plainly elsewhere in
it, and list each place in *Redactions*, where
\\<redactions-mode>\\[list-visit] shows it. Hidden are in an Org note what
{{{redact(...)}}} marks, and {{{protect(...)}}} when its #+options say
protect:t; in a LaTeX file the arguments of *LATEX-REDACTION-COMMANDS*
\(\\R{...}, \\D{...}). Each hidden text is looked for whole, its words apart
by any spaces and line ends, and each of its long words alone, as whole
words in any case: John Otago hidden is given away by John Otago, by John
and Otago on two lines, or by Otago written elsewhere. The enhanced export and
\\[latex-export-pdf] look first, and ask before making the PDF. The
file is looked through in the background, as it is when asked."
  (start-redactions-look (current-buffer))
  (values))

;;; Wrapping text in a macro: R and P to hide it, or any the note declares

(defparameter *macro-call-reach* 4096
  "How many octets on either side of point a macro call or a word around it
is looked for in (MACRO-CALL-AT, TOKEN-AT), so that a line of many
megabytes is not read through for one.")

(defun text-around (buffer point)
  "The text of BUFFER within *MACRO-CALL-REACH* octets on either side of the
octet POINT, cut at whole characters, as three values: the text, the octet it
begins at, and the character of it POINT is at."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (tuatara.text:rope-char-start rope (max 0 (- point *macro-call-reach*))))
         (end (tuatara.text:rope-char-start rope (min (tuatara.buffer:buffer-size buffer)
                                                       (+ point *macro-call-reach*))))
         (text (tuatara.buffer:buffer-string buffer :start start :end end)))
    (values text start (length (tuatara.buffer:buffer-string buffer :start start :end point)))))

(defun macro-call-at (buffer point)
  "The macro call with arguments (*ORG-MACRO-CALL-RE*) in BUFFER that holds
the octet POINT, over lines too, as (START END NAME INSIDE), octets; NIL when
none. Only *MACRO-CALL-REACH* octets on either side of POINT are looked at."
  (multiple-value-bind (text base at) (text-around buffer point)
    (flet ((octet (char) (+ base (tuatara.text:string-octet-length text :end char))))
      ;; the calls begun before point, the nearest first: the first whole call holds point or none does
      ;; point on one of the braces opening a call is in it too
      (loop for open = (search "{{{" text :end2 (min (length text) (+ at 3)) :from-end t)
              then (and (plusp open) (search "{{{" text :end2 open :from-end t))
            while open
            do (multiple-value-bind (start end rs re)
                   (cl-ppcre:scan *org-macro-call-re* text :start open)
                 (when (and start (= start open))
                   (return (and (<= at end)
                                (list (octet start) (octet end) (subseq text (aref rs 0) (aref re 0))
                                      (subseq text (aref rs 1) (aref re 1)))))))))))

(defun token-at (buffer point)
  "The token around the octet POINT of BUFFER (TOKEN-CHAR-P: a name, an address
as 90.233.1.40, a mail address or a path), as START and END octets; NIL when
point is on none. Only *MACRO-CALL-REACH* octets on either side are looked at."
  (multiple-value-bind (text base at) (text-around buffer point)
    (multiple-value-bind (from to) (token-bounds text at at)
      ;; a full stop or colon ending a sentence is not the token's
      (loop while (and (> to from) (find (char text (1- to)) ".:")) do (decf to))
      (when (< from to)
        (values (+ base (tuatara.text:string-octet-length text :end from))
                (+ base (tuatara.text:string-octet-length text :end to)))))))

(defun org-macro-choices (buffer)
  "The macros text in BUFFER, an Org note, may be wrapped in, as candidates:
R and P, which hide it in the enhanced export's PDF, then each its #+macro:
lines declare, with what it stands for."
  (let ((declared (remove-if #'org-hiding-kind
                             (with-org-note-keywords ((tuatara.buffer:buffer-text buffer) (note-directory buffer))
                               (org-macro-definitions))
                             :key #'car)))
    (append (list (make-candidate
                   "R" :annotation "hidden in the PDF, a black box (redact; #+options: redact:nil prints it)")
                  (make-candidate "P" :annotation "hidden in the PDF only with #+options: protect:t (protect)"))
            (loop for (name . body) in declared
                  collect (make-candidate name :annotation (format nil "declared: ~a" body))))))

(defun macro-argument-text (text name)
  "TEXT written as the one argument of a call of the macro NAME, so that the
call stands for TEXT as it is (ORG-MACRO-COMMAS): for a macro declared with
#+macro:, each comma written \\, so that the text is not split at it; for R
and P, which take their whole text, only a \\, of TEXT, given one backslash
more."
  (if (org-hiding-kind name)
      (cl-ppcre:regex-replace-all "\\\\," text "\\\\\\\\,")
      (cl-ppcre:regex-replace-all "," text "\\\\,")))

(defvar *org-last-macro* "R"
  "The macro \\[org-macro-wrap] wrapped text in last, offered first the next time.")

(define-command org-macro-wrap ()
  "In an Org note, wrap the selection, or the word at point, in a macro chosen
from a list: R, {{{R(John Otago)}}}, hidden in the enhanced export's PDF as a
black box; P, hidden there only with #+options: protect:t; or one the note
declares with a #+macro: line, what it stands for shown beside it, each
comma of the text written \\, there so that it stays one argument. A word is
a name, an address as 90.233.1.40, a mail address or a path. On text in a
call already, change the call to another macro; \\[org-macro-unwrap] takes
the call away. While reading, a call shows as its text, in the face
:org-macro-text.
\\[export-check-redactions] finds hidden text written plainly elsewhere."
  (let* ((buffer (current-buffer))
         (point (tuatara.buffer:buffer-point buffer))
         (call (let ((call (macro-call-at buffer point)))
                 ;; a selection reaching out of the call is text to wrap, not the call
                 (and call (or (not (region-active-p buffer))
                               (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer)
                                 (and (<= (first call) start) (<= end (second call)))))
                      call))))
    (if call
        (destructuring-bind (start end name inside) call
          (let ((chosen (completing-read (format nil "Change {{{~a(...)}}} to: " name)
                                         (org-macro-choices buffer)
                                         :require-match t :keep-order t)))
            (tuatara.buffer:buffer-replace buffer start end
                                           (format nil "{{{~a(~a)}}}" chosen
                                                   (macro-argument-text (org-macro-commas inside) chosen)))
            (drop-selection)
            (setf (tuatara.buffer:buffer-point buffer) start
                  *org-last-macro* chosen)
            (message "~a: in ~a now" inside chosen)))
        (multiple-value-bind (start end)
            (if (region-active-p buffer) (selection-range) (token-at buffer point))
          (if (or (null start) (= start end))
              (message "Select the text to wrap, or put point on a word")
              (let ((inside (tuatara.buffer:buffer-string buffer :start start :end end)))
                (if (search ")}}}" inside)
                    (message "The text holds )}}}, which would end the call early")
                    (let ((chosen (completing-read "Wrap in: " (org-macro-choices buffer) :require-match t :keep-order t
                                                   :default *org-last-macro*)))
                      (let ((after (tuatara.buffer:buffer-replace buffer start end
                                                                  (format nil "{{{~a(~a)}}}" chosen
                                                                          (macro-argument-text inside chosen)))))
                        (drop-selection)
                        (setf *org-last-macro* chosen
                              (tuatara.buffer:buffer-point buffer) after)
                        (message "~a: in ~a" (string-trim '(#\Newline) inside) chosen))))))))))

(define-command org-macro-unwrap ()
  "In an Org note, take away the macro call point is in, its text left as it
was: {{{R(John Otago)}}} becomes John Otago, a comma written \\, a comma
again. \\[org-macro-wrap] wraps text again."
  (let* ((buffer (current-buffer))
         (call (macro-call-at buffer (tuatara.buffer:buffer-point buffer))))
    (if (null call)
        (message "Point is in no macro call with text to leave")
        (destructuring-bind (start end name inside) call
          (let ((text (org-macro-commas inside)))
            (tuatara.buffer:buffer-replace buffer start end text)
            (drop-selection)
            (setf (tuatara.buffer:buffer-point buffer) start)
            (message "~a: the call of ~a taken away" text name))))))

(defun install-redactions ()
  "Give *Redactions* the keys of a list whose entries are opened, offer
\\[export-check-redactions] in Org and LaTeX buffers, and bind \\`C-c m' and
\\`C-c M' in Org notes to wrap text in a macro (\\[org-macro-wrap]) and take a
call away (\\[org-macro-unwrap])."
  (entry-list-keys 'redactions-mode "*Redactions*")
  (commands-for-mode 'org-mode "Org and LaTeX files" 'export-check-redactions)
  (commands-for-mode 'org-mode "Org notes" 'org-macro-wrap 'org-macro-unwrap)
  (define-key (mode-keymap 'org-mode) "C-c m" 'org-macro-wrap)
  (define-key (mode-keymap 'org-mode) "C-c M" 'org-macro-unwrap)
  (commands-for-mode 'latex-mode "Org and LaTeX files" 'export-check-redactions))
