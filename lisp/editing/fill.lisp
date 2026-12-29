;;;; lisp/editing/fill.lisp --- Filling: re-flowing paragraphs to a width, as Emacs's fill-paragraph does.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-setting *fill-column* 80
  "The column filled lines end by, unless a buffer has its own: one given to
a fill command as its count, or set with \\[set-fill-column], kept while the
editor runs.
- a whole number, 1 or more: the column. 80 as standard."
  :values (integer 1 *))

(defparameter *fill-prefix-characters* (concatenate 'string "-–!|#%;>*·•‣⁃◦ " (string #\Tab))
  "Characters the text before a paragraph's words may be made of: an
indentation, a comment's ;; or #, a quotation's >, a list's -. A line made of
them alone has no words to fill (PREFIX-ONLY-P); where a line's words begin,
LINE-WORDS-START says.")

(defparameter *fill-prefix-scanner*
  (let ((signs (cl-ppcre:quote-meta-chars (remove-if #'blank-char-p *fill-prefix-characters*))))
    (cl-ppcre:create-scanner (format nil "^[ \\t]*(?:[~a]+[ \\t]+|>+(?![0-9=>]))*" signs)))
  "Matches the text before the words of a paragraph's first line: its
indentation, then signs of *FILL-PREFIX-CHARACTERS* with a blank after them, or
a quotation's > against its words. Signs against a word are the word's: -5,
#42, --force.")

(defun buffer-fill-column (buffer)
  "The column BUFFER's lines are filled to."
  (tuatara.buffer:buffer-local buffer :fill-column *fill-column*))

(define-setting *sentence-end-double-space* nil
  "Whether two spaces separate sentences, as a typist writes them. Either way an
abbreviation's full stop (*SENTENCE-ABBREVIATIONS*: e.g., Dr.) ends none. A
buffer whose file says which it uses (sentence-end-double-space: t in its
Local Variables block) goes by that.
- t: a sentence ends at . ? ! or … followed by two spaces, a tab or a line
  end, and filling keeps two spaces after a sentence's end where there were
  two or a line end.
- nil: one space ends a sentence and filling puts one (the standard)."
  :values boolean)

(defun sentence-end-double-space-p (buffer)
  "True when BUFFER's sentences are two spaces apart (*SENTENCE-END-DOUBLE-SPACE*,
or what its file says)."
  (tuatara.buffer:buffer-local buffer :sentence-end-double-space *sentence-end-double-space*))

(defun (setf sentence-end-double-space-p) (value buffer)
  "Make BUFFER's sentences two spaces apart when VALUE is true, one space when
it is NIL, whatever *SENTENCE-END-DOUBLE-SPACE* says."
  (setf (tuatara.buffer:buffer-local buffer :sentence-end-double-space) value))

(define-command set-fill-column (:cursors :once)
  "Set the column the current buffer's lines are filled to by \\[fill-paragraph]
and \\[fill-region], wrapped at by \\[soft-wrap-mode] and marked by
\\[display-fill-column-mode], while the editor runs: a count given first
(\\[universal-argument] 72 \\[set-fill-column]), or else the column asked for,
the buffer's offered, which \\<minibuffer>\\[minibuffer-finish] alone keeps."
  (let ((b (current-buffer)))
    (unless (take-fill-column-argument b)
      (keep-fill-column b (read-fill-column b)))))

(defun read-fill-column (buffer)
  "Ask for a column to fill BUFFER's text to, its fill column offered, which
an empty answer gives. Asks again while what is typed is no column."
  (read-whole-number "Fill column (default ~d): " (buffer-fill-column buffer) :refusal "Not a column."))

(defun comment-mark-end (text marker)
  "Where the comment's mark at the start of TEXT, a line, ends: after its
indentation, MARKER (a language's comment marker, or NIL), the marker's
characters repeated (;;;) and, when a blank or the line's end follows them, the
signs written against it (///, //!). 0 when TEXT is no comment."
  (let* ((start (position-if-not #'blank-char-p text))
         (end (and marker start (+ start (length marker)))))
    (if (and end (<= end (length text)) (string= marker text :start2 start :end2 end))
        (flet ((run-end (signs)
                 (or (position-if-not (lambda (c) (or (find c marker) (find c signs))) text :start end)
                     (length text))))
          (let ((signs-end (run-end "/!#;%*-|")))
            (if (or (= signs-end (length text)) (blank-char-p (char text signs-end)))
                signs-end
                (run-end ""))))
        0)))

(defun comment-line-p (buffer text)
  "True when TEXT, a line of BUFFER, is a comment: its first non-blank
characters are the language's comment marker."
  (plusp (comment-mark-end text (mode-comment-syntax (buffer-major-mode buffer)))))

(define-setting *fill-paragraph-limit* (* 1024 1024)
  "The most octets a paragraph may span to be filled, by itself
(\\[fill-paragraph], \\<normal>\\[fill-paragraph]) or in a selection
(\\[fill-region]). A larger one is not filled, and says so, so that filling
never holds the editor up for long. Set it larger in the init file to fill
larger paragraphs.
- a size: a whole number of octets, or words such as \"2M\"; 1048576 (1 MB) as
  standard."
  :values (octets 0 *))

(defgeneric mode-unfilled-line-p (mode text)
  (:documentation "True when TEXT, a line of a buffer in major mode MODE, is no prose: it
is never filled, and it ends a paragraph (in Org a headline, a keyword line,
a table's line, a drawer's, a planning line or a fixed-width one; in Markdown
a table's line or a code fence).")
  (:method (mode text)
    (declare (ignore mode text))
    nil))

(defgeneric mode-verbatim-line-p (mode buffer line)
  (:documentation "True when the line of BUFFER, in major mode MODE, starting at LINE is
inside a block kept as written (an Org source or example block, a Markdown
code fence), which is never filled. Any true value will do; a mode may give
what it needs to read on (MODE-VERBATIM-AFTER).")
  (:method (mode buffer line)
    (declare (ignore mode buffer line))
    nil))

(defgeneric mode-verbatim-after (mode text verbatim)
  (:documentation "Whether the line after the line TEXT, in a buffer of major mode MODE,
is inside a block kept as written, VERBATIM what MODE-VERBATIM-LINE-P, or this,
gave for TEXT's line: what reading on line by line finds.")
  (:method (mode text verbatim)
    (declare (ignore mode text))
    verbatim))

(defvar *verbatim-carried* nil
  "While a region is filled, a cons: an anchor on the line last asked whether
it is inside a block kept as written, and the answer, so that the lines after
it are read on from there, not back from each.")

(defun verbatim-line-p (buffer line)
  "True when the line of BUFFER starting at LINE is inside a block kept as
written (MODE-VERBATIM-LINE-P), read on from the line last asked of while a
region is filled (*VERBATIM-CARRIED*)."
  (let* ((mode (buffer-major-mode buffer))
         (version (tuatara.buffer:buffer-version buffer))
         (kept *verbatim-carried*)
         (from (and kept (car kept) (tuatara.text:anchor-position (car kept) version)))
         (verbatim (if (and from (<= from line))
                       (let ((verbatim (cdr kept)))
                         (loop for p = from then (next-line-start buffer p)
                               while (< p line)
                               do (setf verbatim
                                        (mode-verbatim-after mode (tuatara.buffer:buffer-line-text buffer p) verbatim)))
                         verbatim)
                       (mode-verbatim-line-p mode buffer line))))
    (when kept
      (setf (car kept) (tuatara.text:make-anchor version line)
            (cdr kept) verbatim))
    verbatim))

(defun lines-above (buffer line function)
  "Call FUNCTION with the text of each line of BUFFER above the one starting
at LINE, the nearest first, within *FILL-PARAGRAPH-LIMIT* octets, until it
returns true; that value, or NIL."
  (let ((floor (max 0 (- line *fill-paragraph-limit*))) (p line))
    (loop while (> p floor)
          do (setf p (tuatara.buffer:buffer-line-start buffer (1- p)))
             (let ((value (funcall function (tuatara.buffer:buffer-line-text buffer p))))
               (when value (return value))))))

(defun prefix-only-p (buffer text)
  "True when TEXT, a line of BUFFER, is blank or made only of fill prefix
characters (*FILL-PREFIX-CHARACTERS* and the mode's comment marker), as a rule
of hyphens or a quoting > alone is: it has no words to fill and ends a
paragraph."
  (let ((marker (mode-comment-syntax (buffer-major-mode buffer))))
    (every (lambda (c) (or (find c *fill-prefix-characters*) (and marker (find c marker)))) text)))

(defun fill-separator-p (buffer text comments)
  "True when TEXT, a line of BUFFER, is not part of a paragraph of COMMENTS
(comment lines when true, else lines of text): blank or made only of fill
prefix characters (PREFIX-ONLY-P), no prose in its mode
\(MODE-UNFILLED-LINE-P), a line of the other kind, or a comment with nothing
after its marker (the signs ; # / - ! * and the mode's own comment marker
count as a marker)."
  (let ((comment (comment-line-p buffer text)))
    (or (prefix-only-p buffer text)
        (mode-unfilled-line-p (buffer-major-mode buffer) text)
        (not (eq (and comment t) (and comments t)))
        (and comment
             (let ((marker (mode-comment-syntax (buffer-major-mode buffer))))
               (every (lambda (c) (or (find c ";#/-!* ") (char= c #\Tab) (find c marker)))
                      text))))))

(defparameter *item-mark*
  (format nil "(?:[~a]|[0-9]+[.)]|[A-Za-z]\\))" "-+•‣◦⁃·–*")
  "A regular expression for the mark of a list item: one of the signs -, +, •,
‣, ◦, ⁃, ·, – and *, a number with . or ), or a letter with ). These are the
marks of prose, as filling meets it; a list within a docstring, of - and * and
numbers with a full stop, is read by TUATARA.DISPLAY's LIST-ITEM-HEAD.")

(defparameter *item-checkbox* "\\[[ xX-]\\]"
  "A regular expression for the check box that may follow a list item's mark:
a space, x, X or - between square brackets.")

(defparameter *item-head-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "^[ \\t]*(?:" *item-mark* "[ \\t]+(?:" *item-checkbox* "[ \\t]+)?)?"))
  "Matches the start of a line up to the text of a list item: its indentation,
its mark (*ITEM-MARK*) and its check box (*ITEM-CHECKBOX*), each there or not.")

(defparameter *item-start-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "^" *item-mark* "(?:[ \\t]|$)"))
  "Matches a list item's mark at the start of a text, then a blank or the end.")

(defparameter *lone-item-mark-scanner* (cl-ppcre:create-scanner (concatenate 'string "^" *item-mark* "$"))
  "Matches a word that is a list item's mark alone (*ITEM-MARK*): filling never
begins a line with one, or the line would begin an item.")

(defun list-item-start-p (buffer text)
  "True when TEXT, a line of BUFFER, begins an item of a list (after its
indentation, and in a comment after the comment's marker): a mark as
*ITEM-MARK* says, a * only when indented. Each item is a paragraph of its own,
as Org fills one."
  (let* ((marker (mode-comment-syntax (buffer-major-mode buffer)))
         (words (string-left-trim '(#\Space #\Tab) (subseq text (comment-mark-end text marker)))))
    (and (cl-ppcre:scan *item-start-scanner* words)
         ;; * at the start of a line is an Org heading, indented an item
         (or (char/= (char words 0) #\*) (find (char text 0) '(#\Space #\Tab))))))

(defun paragraph-lines (buffer line low high separator-p &optional item-start-p)
  "Two values: the starts of the first and the last line of the paragraph of
BUFFER about LINE, a line start. The lines are looked at above it back to LOW
and below it up to HIGH. The paragraph reaches up to a line SEPARATOR-P, a
function of a line's start, is true of. With ITEM-START-P given, it also
reaches up to a line ITEM-START-P is true of, which begins a paragraph of its
own. An error when the paragraph is larger than *FILL-PARAGRAPH-LIMIT*."
  (let ((from line) (to line))
    (flet ((too-large ()
             (refuse "The paragraph is larger than ~d KB, *fill-paragraph-limit*: it is not filled"
                    (floor *fill-paragraph-limit* 1024))))
      (loop while (and (> from low) (not (and item-start-p (funcall item-start-p from))))
            do (let ((before (tuatara.buffer:buffer-line-start buffer (1- from))))
                 (when (< before (- line *fill-paragraph-limit*)) (too-large))
                 (if (funcall separator-p before) (return) (setf from before))))
      (loop (let ((next (tuatara.buffer:buffer-forward-char buffer (tuatara.buffer:buffer-line-end buffer to))))
              (when (> next (+ line *fill-paragraph-limit*)) (too-large))
              (if (or (>= next high) (= next (tuatara.buffer:buffer-line-end buffer to))
                      (funcall separator-p next)
                      (and item-start-p (funcall item-start-p next)))
                  (return)
                  (setf to next)))))
    (values from to)))

(defun paragraph-bounds (buffer position)
  "Two values: the start of the first line and the end of the last line (its
line end included) of the paragraph at POSITION in BUFFER, or the part of it
shown (\\[narrow-to-region]), or NIL when
POSITION is on a line between paragraphs. A paragraph is a run of comment
lines or of lines of text, not both, an item of a list one of its own
\(LIST-ITEM-START-P); in a programming mode only comments are filled."
  (let* ((line (tuatara.buffer:buffer-line-start buffer position))
         (comments (comment-line-p buffer (tuatara.buffer:buffer-line-text buffer line))))
    (unless (or (and (typep (buffer-major-mode buffer) 'prog-mode) (not comments))
                (fill-separator-p buffer (tuatara.buffer:buffer-line-text buffer line) comments)
                (verbatim-line-p buffer line))
      (let ((size (tuatara.buffer:buffer-end buffer)))
        (multiple-value-bind (start end)
            (paragraph-lines buffer line (tuatara.buffer:buffer-start buffer) size
                             (lambda (l) (fill-separator-p buffer (tuatara.buffer:buffer-line-text buffer l) comments))
                             (lambda (l) (list-item-start-p buffer (tuatara.buffer:buffer-line-text buffer l))))
          (values start (min size (next-line-start buffer end))))))))

(defgeneric mode-fills-strings-p (mode)
  (:documentation "True when \\[fill-paragraph] in a string of MODE's buffers
fills the paragraph of the string at point (STRING-PARAGRAPH-BOUNDS); NIL
when only comments are filled there.")
  (:method (mode) (declare (ignore mode)) nil))

(defun string-at (buffer position)
  "The start and end of the string of BUFFER that POSITION is in, or whose
opening quote mark it is at, by BUFFER's syntax tree; NIL when there is none."
  (let ((syntax (ready-syntax buffer)))
    (when syntax
      (flet ((in (p)
               (multiple-value-bind (kind start end) (tuatara.syntax:text-kind-around syntax p)
                 (and (eq kind :string) (eql (tuatara.buffer:buffer-char-at buffer start) #\")
                      (values start end)))))
        (multiple-value-bind (start end) (in position)
          (cond (start (values start end))
                ((eql (tuatara.buffer:buffer-char-at buffer position) #\")
                 (in (tuatara.buffer:buffer-forward-char buffer position)))))))))

(defun string-paragraph-bounds (buffer position)
  "Two values: the start and end of the paragraph at POSITION of a string of
BUFFER: on the string's first line, that line after the opening quote mark
alone, as a documentation string's summary; else the lines about POSITION
between blank ones, from the string's second line up to its closing quote
mark. No more than the part of BUFFER shown. NIL when POSITION is in no string, or the major mode fills none
(MODE-FILLS-STRINGS-P)."
  (when (mode-fills-strings-p (buffer-major-mode buffer))
    (multiple-value-bind (start end) (string-at buffer position)
      (when start
        (let* ((shown-start (tuatara.buffer:buffer-start buffer))
               (text-start (max shown-start (tuatara.buffer:buffer-forward-char buffer start)))
               (text-end (min (tuatara.buffer:buffer-end buffer)
                              (max text-start (tuatara.buffer:buffer-forward-char buffer end -1))))
               (first-end (tuatara.buffer:buffer-line-end buffer start)))
          (if (<= position first-end)
              (values text-start (min text-end (tuatara.buffer:buffer-forward-char buffer first-end)))
              (let ((second (max shown-start (tuatara.buffer:buffer-forward-char buffer first-end)))
                    (line (tuatara.buffer:buffer-line-start buffer position)))
                (flet ((blank (l)
                         (let ((end (min text-end (tuatara.buffer:buffer-line-end buffer l))))
                           (prefix-only-p buffer (tuatara.buffer:buffer-string buffer :start l :end end)))))
                  (unless (blank line)
                    (multiple-value-bind (from to) (paragraph-lines buffer line second text-end #'blank)
                      (values from (min text-end (next-line-start buffer to)))))))))))))

(defun sentence-end-word-p (word)
  "True when WORD ends a sentence: its last character, past any closing quotes
and brackets, is . ? ! … or ‽, and not the full stop of an abbreviation
\(ABBREVIATION-ENDING-P, e.g., Dr.)."
  (let ((end (position-if-not #'sentence-closing-char-p word :from-end t)))
    (and end (sentence-end-char-p (char word end))
         (not (and (char= (char word end) #\.) (abbreviation-ending-p word :end (1+ end))))
         t)))

(defparameter *marked-word-scanner*
  (cl-ppcre:create-scanner (format nil "(?:[^ \\t~c]|~c[^~c]*~c?)+" +key-open+ +key-open+ +key-close+ +key-close+))
  "A word of a text with keys written in between marks (SUBSTITUTE-COMMAND-KEYS
with :MARKS): a key such as C-c q is one word, its space and all.")

(defun line-words (line start &optional marks)
  "The words of LINE from START, each (WORD . WIDE): WIDE true when two blanks
or more, or the line's end, follow it. With MARKS, a key written in between
marks is one word (*MARKED-WORD-SCANNER*)."
  (loop for (from to) on (cl-ppcre:all-matches (if marks *marked-word-scanner* "[^ \\t]+") line :start start) by #'cddr
        collect (cons (subseq line from to)
                      (let ((next (position-if-not #'tuatara.text:space-or-tab-char-p line :start to)))
                        (or (null next) (>= (- next to) 2))))))

(defparameter *item-mark-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "(?:^|(?<=[ \\t]))" *item-mark* "[ \\t]+$"))
  "Matches a list item's mark (*ITEM-MARK*) and the blanks after it at the end
of the text before a line's words.")

(defparameter *written-item-scanner*
  (cl-ppcre:create-scanner "^(?:[0-9]+[.)]|[A-Za-z]\\))[ \\t]+")
  "Matches a list item's mark that is a number or a letter, and its blanks.")

(defparameter *item-box-scanner* (cl-ppcre:create-scanner (concatenate 'string "^" *item-checkbox* "[ \\t]+"))
  "Matches the check box after a list item's mark, and its blanks.")

(defun first-line-words-start (line marker)
  "Where the words of LINE, a paragraph's first, start, and as a second value
where the mark of the list item it begins does, or NIL: after a comment's mark
\(COMMENT-MARK-END, of MARKER), the signs before the words
\(*FILL-PREFIX-SCANNER*), an item's mark and its check box."
  (flet ((after (scanner position)
           (or (nth-value 1 (cl-ppcre:scan scanner line :start position)) position)))
    (let* ((signs-end (after *fill-prefix-scanner* (comment-mark-end line marker)))
           (mark-end (after *written-item-scanner* signs-end))
           (item (if (> mark-end signs-end)
                     signs-end
                     (cl-ppcre:scan *item-mark-scanner* line
                                    :start (comment-mark-end line marker) :end signs-end))))
      (values (if item (after *item-box-scanner* mark-end) mark-end) item))))

(defun line-words-start (line marker signs)
  "Where the words of LINE, a paragraph's second or a later one, start: after
its comment's mark (COMMENT-MARK-END, of MARKER), its blanks, and those of
SIGNS, the signs the paragraph's first line has before its words, that it has
too. Any other sign is a word's, or a word: > 5, -5, #42."
  (let* ((start (comment-mark-end line marker))
         (end (nth-value 1 (cl-ppcre:scan *fill-prefix-scanner* line :start start)))
         (i 0))
    (or (position-if-not (lambda (c)
                           (or (blank-char-p c)
                               (and (< i (length signs)) (char= c (char signs i)) (incf i))))
                         line :start start :end end)
        end)))

(defun words-start-finder (first-line marker)
  "Where the words of FIRST-LINE, a paragraph's first, start; a function giving
where those of a later line of it do (LINE-WORDS-START); and where the mark of
the list item FIRST-LINE begins does, or NIL. MARKER is the language's comment
marker or NIL."
  (multiple-value-bind (words-start item) (first-line-words-start first-line marker)
    (let* ((first (subseq first-line 0 words-start))
           ;; a paragraph of no comment has no comment's mark to take from its other lines
           (marker (and (plusp (comment-mark-end first marker)) marker))
           (signs (remove-if #'blank-char-p (subseq first (comment-mark-end first marker) item))))
      (values words-start (lambda (line) (line-words-start line marker signs)) item))))

(defun fill-lines (lines column marker &key double-space marks)
  "LINES of one paragraph filled to COLUMN: the words re-flowed, each line
starting with the first line's prefix (FIRST-LINE-WORDS-START, with MARKER the
language's comment marker or NIL) or, after it, the second line's
\(LINE-WORDS-START). A paragraph whose first line begins with a list's mark (-,
1., a), after a comment's marker too), and a check box after it ([ ], [X],
[-]), continues under its words. This holds whatever its other lines began
with. A word that is an item's mark alone (– or 2.) is never put at the start of
a line, where it would begin an item. With DOUBLE-SPACE, a word ending a
sentence that had two blanks or a line end after it is followed by two spaces.
With MARKS, the marks round keys written in (SUBSTITUTE-COMMAND-KEYS with
:MARKS) take no room, and no line ends inside a key. A list of strings."
  (multiple-value-bind (words-start later item) (words-start-finder (first lines) marker)
    (let* ((first (subseq (first lines) 0 words-start))
           (starts (cons words-start (mapcar later (rest lines))))
           (rest (cond
                   ;; an item's lines go on under its words: its mark as spaces, a comment's marker kept
                   (item (concatenate 'string (subseq first 0 item)
                                      (spaces (- (text-columns first) (text-columns (subseq first 0 item))))))
                   ((second lines) (subseq (second lines) 0 (second starts)))
                   (t first)))
           (words (loop for line in lines
                        for start in starts
                        append (line-words line start marks)))
           (out '()) (current nil) (width 0) (gap " "))
      (flet ((columns (text)
               (text-columns (if marks (remove-if #'key-mark-p text) text))))
        (loop for (word . wide) in words
              do (let ((prefix (if out rest first)))
                   (cond ((null current)
                          (setf current (concatenate 'string prefix word)
                                width (columns current)))
                         ((<= (+ width (length gap) (columns word)) column)
                          (setf current (concatenate 'string current gap word))
                          (incf width (+ (length gap) (columns word))))
                         ;; a mark alone stays on its line, even past COLUMN
                         ((cl-ppcre:scan *lone-item-mark-scanner* word)
                          (setf current (concatenate 'string current gap word))
                          (incf width (+ (length gap) (columns word))))
                         (t (push current out)
                            (setf current (concatenate 'string rest word)
                                  width (columns current))))
                   (setf gap (if (and double-space wide (sentence-end-word-p word)) "  " " ")))))
      (when current (push current out))
      (nreverse out))))

(defun paragraph-to-fill (buffer position)
  "Two values, the start and end of the paragraph of BUFFER at POSITION that
\\[fill-paragraph] fills: in a string, as STRING-PARAGRAPH-BOUNDS finds it,
else as PARAGRAPH-BOUNDS does; NIL when there is none."
  (multiple-value-bind (start end) (string-paragraph-bounds buffer position)
    (if start (values start end) (paragraph-bounds buffer position))))

(defun paragraph-filled (buffer start end)
  "The text of BUFFER from START below END, a paragraph or the part of one to
fill, filled to its fill column: the column is counted from the window's
margin, so that in Org's indented view, which shows text under a headline
further in, the lines end at the fill column as shown. NIL when filling
leaves it as it is, or it has no words."
  (let* ((text (tuatara.buffer:buffer-string buffer :start start :end end))
         (ends-with-newline (and (plusp (length text))
                                 (member (char text (1- (length text))) '(#\Newline #\Return))))
         ;; the lines without their line ends, which are made again as the buffer makes them
         (lines (cl-ppcre:split "\\r\\n|\\n|\\r" text :limit (1+ (length text))))
         (lines (if ends-with-newline (butlast lines) lines))
         (newline (tuatara.buffer:buffer-newline buffer))
         (filled-lines (let ((*tab-columns* (buffer-tab-width buffer)))
                         ;; counted from the window's margin: less what the view shows before the lines
                         (fill-lines lines
                                     (max 1 (- (buffer-fill-column buffer)
                                               (tuatara.display:line-prefix-columns buffer start)))
                                     (mode-comment-syntax (buffer-major-mode buffer))
                                     :double-space (sentence-end-double-space-p buffer))))
         (filled (with-output-to-string (out)
                   (loop for (line . more) on filled-lines
                         do (write-string line out)
                            (when (or more ends-with-newline) (write-string newline out))))))
    ;; text with no words to fill is left as it is, never taken away
    (and filled-lines (string/= text filled) filled)))

(defun map-paragraph-words (function buffer start)
  "Call FUNCTION on the lines of the paragraph of BUFFER that starts at START,
one after another until it returns true, with where the line's words start,
after its indentation and comment's mark (WORDS-START-FINDER), and where the
line ends. Returns what FUNCTION returned, or NIL at the end of the text."
  (let ((later nil) (at start) (size (tuatara.buffer:buffer-end buffer)))
    (loop
      (let* ((end (tuatara.buffer:buffer-line-end buffer at))
             (line (tuatara.buffer:buffer-string buffer :start at :end end))
             (words (if later
                        (funcall later line)
                        (multiple-value-bind (words finder)
                            (words-start-finder line (mode-comment-syntax (buffer-major-mode buffer)))
                          (setf later finder)
                          words)))
             (done (funcall function (+ at (tuatara.text:string-octet-length line :end words)) end)))
        (when (or done (>= end size)) (return done))
        (setf at (next-line-start buffer at))))))

(defun words-before (buffer start position)
  "How many characters of the words of the paragraph of BUFFER from START stand
before POSITION, blanks and what each line has before its words left out: where
point stands among the words of a paragraph about to be filled."
  (let ((count 0))
    (map-paragraph-words (lambda (words end)
                           (when (< words position)
                             (incf count (count-if-not #'blank-char-p
                                                       (tuatara.buffer:buffer-string buffer :start words
                                                                                            :end (min end position)))))
                           (<= position end))
                         buffer start)
    count))

(defun goto-after-words (buffer start count)
  "Move point to just after the first COUNT characters of the words of the
paragraph of BUFFER from START (WORDS-BEFORE), or to START for none: by the
same word as before a fill."
  (let ((seen 0) (p start))
    (when (plusp count)
      (map-paragraph-words (lambda (words end)
                             (setf p words)
                             (loop while (and (< seen count) (< p end))
                                   do (unless (blank-char-p (tuatara.buffer:buffer-char-at buffer p))
                                        (incf seen))
                                      (setf p (tuatara.buffer:buffer-forward-char buffer p)))
                             (= seen count))
                           buffer start))
    (goto p)))

(defun fill-paragraph-at (buffer start end)
  "Fill the paragraph of BUFFER from START to END, as PARAGRAPH-TO-FILL finds
it, to its fill column (PARAGRAPH-FILLED), as one change; point stays by the
same word."
  (when (< start end)
    (let* ((point (point))
           (inside (and (<= start point end) (words-before buffer start point)))
           (filled (paragraph-filled buffer start end)))
      (when filled
        (tuatara.buffer:buffer-replace buffer start end filled)
        (when inside (goto-after-words buffer start inside))))))

(defun keep-fill-column (buffer column)
  "Make COLUMN BUFFER's fill column from now on, while the editor runs, and say
so, with the column it was."
  (let ((was (buffer-fill-column buffer)))
    (setf (tuatara.buffer:buffer-local buffer :fill-column) column)
    (if (= column was)
        (message "Fill column stays ~d" column)
        (message "Fill column ~d for this buffer (was ~d)" column was))))

(defun take-fill-column-argument (buffer)
  "When a number above 0 was typed first, make it BUFFER's fill column from now
on, while the editor runs, and say so; true when it was."
  (let ((n (prefix-count)))
    (when (and n (plusp n))
      (keep-fill-column buffer n)
      t)))

(define-setting *fill-ask-column* t
  "Whether \\[fill-paragraph] and \\[fill-region] ask for the column each time
they fill (\\<normal>\\[fill-paragraph] and \\[fill-region] too). The
buffer's fill column is offered: \\<minibuffer>\\[minibuffer-finish] fills to
it, and another number typed fills to that column and makes it the buffer's
from then on, while the editor runs. A count given first
(\\[universal-argument] 72 \\[fill-paragraph]) answers the question.
- t: ask for the column.
- nil: fill at once."
  :values boolean)

(defun ask-fill-column (buffer)
  "Unless a count gave it, ask for the column to fill BUFFER's text to, as
*FILL-ASK-COLUMN* says: its fill column offered, a number typed made its fill
column. Asks again while what is typed is no column."
  (when (and (not (take-fill-column-argument buffer)) *fill-ask-column*)
    (let ((n (read-fill-column buffer)))
      (unless (= n (buffer-fill-column buffer)) (keep-fill-column buffer n)))))

(defun comments-only-words (mode)
  "Words saying that MODE, a programming mode, fills only its comments, and
its strings when it fills those (MODE-FILLS-STRINGS-P)."
  (format nil "~a mode fills only comments~:[~; and strings~]"
          (tuatara.modes:mode-lighter (type-of mode)) (mode-fills-strings-p mode)))

(defun nothing-to-fill (buffer)
  "Say that nothing is filled at point in BUFFER, and why when a programming
mode fills only its comments (and strings) there."
  (let* ((mode (buffer-major-mode buffer))
         (line (tuatara.buffer:buffer-line-start buffer (point))))
    (if (and (typep mode 'prog-mode) (not (blank-text-p (tuatara.buffer:buffer-line-text buffer line))))
        (message "Nothing to fill here: ~a" (comments-only-words mode))
        (message "Nothing to fill here"))))

(define-command fill-paragraph ()
  "Fill the paragraph at point: its words re-flowed so that no line passes
the fill column (80, *FILL-COLUMN*, or the buffer's own), the text before
them on each line kept (an indentation, a comment's ;;, a quotation's >). In
a programming language, the comment at point; in Lisp also a string's, the
lines between blank ones, its first line filled alone as a documentation
string's summary is. Asks for the column first, the buffer's offered
(*FILL-ASK-COLUMN*); with a count, \\[universal-argument] 100 \\[fill-paragraph],
fill to that column. A column given either way is kept as the buffer's while
the editor runs."
  (let ((b (current-buffer)) (p (point)))
    (multiple-value-bind (start end) (paragraph-to-fill b p)
      (if (not start)
          (nothing-to-fill b)
          (let ((version (tuatara.buffer:buffer-version b)))
            (check-writable b)
            (ask-fill-column b)
            ;; found again only when the text changed while the column was asked for
            (unless (eq version (tuatara.buffer:buffer-version b))
              (multiple-value-setq (start end) (paragraph-to-fill b p)))
            (when start (fill-paragraph-at b start end)))))))

(defvar *fill-region-limit* (* 2 1024 1024)
  "The most octets \\[fill-region] fills, at once on the editor's thread: about a
third of a second's work.")

(defun region-to-fill (buffer)
  "The start and end of BUFFER's selection, for \\[fill-region] to fill; NIL
when nothing is selected or it is too large, having said so."
  (multiple-value-bind (start end) (selected-region-or-say buffer 'fill-region)
    (when (and start (not (too-large-here-p start end "Filling" (min *fill-region-limit* *rewrite-threshold*))))
      (values start end))))

(define-command fill-region ()
  "Fill the lines the selection touches, each paragraph in them as
fill-paragraph fills one, the lines before and after the selection left as
they are: the column asked for first, or given by a count, and kept as the
buffer's. A selection of more than *FILL-REGION-LIMIT* octets is refused."
  (let ((b (current-buffer)))
    (when (region-to-fill b)
      (check-writable b)
      (ask-fill-column b)
      ;; the selection as it is now: the text may have changed while the column was asked for
      (multiple-value-bind (start end) (region-to-fill b)
        (when start (fill-lines-between b start end))))))

(defun fill-lines-between (b start end)
  "Fill the paragraphs of the lines of B that the text from START to END
touches, all in one change, let go of the selection and say how many there
were."
  (let* ((from (tuatara.buffer:buffer-line-start b start))
         (p from)
         ;; to the end of the selection's last line, its line break too
         (last (if (= end (tuatara.buffer:buffer-line-start b end))
                   end
                   (tuatara.buffer:buffer-forward-char b (tuatara.buffer:buffer-line-end b end))))
         (point (point))
         (count 0) (edits '()) (done from) (inside nil)
         (*verbatim-carried* (list nil)))
    ;; each paragraph found once in the text as it is, all of them changed in one edit
    (loop while (< p last)
          do (multiple-value-bind (s e) (paragraph-to-fill b p)
               (if s
                   (let ((s (max s done)) (z (min e last)))
                     (when (< s z)
                       (when (<= s point z) (setf inside (cons s (words-before b s point))))
                       (let ((filled (paragraph-filled b s z)))
                         (when filled
                           (push (tuatara.text:make-edit s z (tuatara.text:string-octets filled)) edits)))
                       (setf done z))
                     (incf count)
                     ;; on from the line after the paragraph, which may end before a closing quote mark,
                     ;; and always past the line of P
                     (setf p (max (if (= e (tuatara.buffer:buffer-line-start b e)) e (next-line-start b e))
                                  (next-line-start b p))))
                   (let ((next (tuatara.buffer:buffer-forward-char b (tuatara.buffer:buffer-line-end b p))))
                     (when (= next p) (return))
                     (setf p next)))))
    (when edits
      (let ((before (tuatara.buffer:buffer-version b)))
        (tuatara.buffer:buffer-edit b (coerce (nreverse edits) 'simple-vector))
        (when inside
          (goto-after-words b (tuatara.text:map-forward (car inside) before (tuatara.buffer:buffer-version b)
                                                        :before)
                            (cdr inside)))))
    (setf (tuatara.buffer:buffer-mark-active-p b) nil)
    (if (and (zerop count) (typep (buffer-major-mode b) 'prog-mode))
        (message "Nothing filled: ~a" (comments-only-words (buffer-major-mode b)))
        (message "Filled ~d paragraph~:p to column ~d" count (buffer-fill-column b)))))
