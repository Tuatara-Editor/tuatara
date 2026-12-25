;;;; lisp/export/written.lisp --- What an export wrote, held against the text its note hides.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Two questions, each with its own answer. Does anything come out of a mark? The
;;;; document is made twice: of the note as it is, and of the note with every letter
;;;; and digit it hides exchanged for another. Were anything of a hidden text written,
;;;; whole or in part and in whatever form, the two would differ there, and the export
;;;; is refused. When they are the same, octet for octet, nothing of it is in either.
;;;;
;;;; Does the name stand openly beside the marks, in the note, its title, its file's
;;;; name or the author's? Both makings then hold it, so the second, where whatever is
;;;; found came from no mark, is searched for the hidden texts and their words, and
;;;; they are asked about. The second is never written to disk. What the export only
;;;; names, a picture or a .bib file, is not looked into, nor is the PDF LaTeX makes
;;;; of the source.

(in-package #:tuatara.export)

;;; What comes out of a mark
(defun difference-place (first second type)
  "Where FIRST and SECOND, two makings of a text of TYPE (\"xml\", \"html\" or \"tex\"),
begin to differ, in words, with what stands before it; NIL when they are the same.
Nothing from there on is quoted: it is the hidden text."
  (let ((at (mismatch first second)))
    (when at
      (let* ((from (max 0 (- at 300)))
             (before (subseq first from at))
             (open (position #\< before :from-end t))
             (tag (and open (string/= type "tex") (not (find #\> before :start open)) (subseq before open)))
             (quote-at (and tag (position-if (lambda (c) (find c "\"'")) tag :from-end t)))
             (name (and quote-at (nth-value 1 (cl-ppcre:scan-to-strings "([^\\s=]+)=\\z" tag :end quote-at)))))
        (flet ((after (words)
                 (let ((words (string-trim " " (cl-ppcre:regex-replace-all "\\s+" words " "))))
                   (if (zerop (length words))
                       ""
                       (format nil ", after \"~a\"" (subseq words (max 0 (- (length words) 40))))))))
          (cond ((string= type "tex")
                 (format nil "line ~d of the LaTeX~a" (1+ (count #\Newline first :end (min at (length first))))
                         (after (subseq before (tuatara.text:string-line-start before (length before))))))
                (name (format nil "the attribute ~a~a" (aref name 0) (after (subseq tag (1+ quote-at)))))
                ((and tag (uiop:string-prefix-p "<!--" tag)) "a comment")
                (tag "a tag")
                (t (format nil "the text~a" (after (cl-ppcre:regex-replace-all "\\A[^<>]*>|<[^>]*>" before " "))))))))))

(defun package-differences (first second)
  "Where FIRST and SECOND, the octets of two makings of a Word or OpenDocument file,
differ, a list of words, one for each part that does; NIL when no part does."
  (let ((tuatara.io:*zip-largest-ratio* most-positive-fixnum))
    (flet ((parts (octets)
             (mapcar (lambda (entry) (cons (getf entry :name) (tuatara.io:zip-entry-octets octets entry)))
                     (tuatara.io:zip-entries octets))))
      (let ((ours (parts first)) (theirs (parts second)))
        (if (not (equal (mapcar #'car ours) (mapcar #'car theirs)))
            (list "the names of its parts")
            (loop for (name . octets) in ours
                  for (nil . other) in theirs
                  unless (equalp octets other)
                    collect (format nil "~a, ~a" name
                                    (or (difference-place (tuatara.text:lenient-string octets)
                                                          (tuatara.text:lenient-string other) "xml")
                                        "its octets"))))))))

(defun written-differences (first second type)
  "Where FIRST and SECOND, two makings of a document of TYPE, \"html\", \"tex\",
\"docx\" or \"odt\", differ, a list of words; NIL when they are the same, octet for
octet. Complexity: O(length of FIRST)."
  (cond ((equalp first second)
         (and (stringp first) (string/= first second) (list (difference-place first second type))))
        ((stringp first) (list (or (difference-place first second type) "its end")))
        (t (or (package-differences first second) (list "the file's list of its parts")))))

(defun exchanged-throughout-p (first second)
  "True when SECOND, the texts the second making hid, are those of FIRST with every
letter and digit another: when each was indeed exchanged."
  (and (= (length first) (length second))
       (every (lambda (text other)
                (and (= (length text) (length other))
                     (every (lambda (c d) (or (not (alphanumericp c)) (char/= c d))) text other)))
              first second)))

;;; What stands openly beside the marks

(defparameter *measure-attributes*
  '("angle" "bottom" "char" "colspan" "cx" "cy" "fill" "first" "firstLine" "footer" "gutter" "h" "hanging" "header"
    "height" "left" "line" "linePitch" "padding" "right" "rowspan" "size" "space" "start" "style" "sz" "top" "val"
    "vertical" "w" "width" "x" "y")
  "The attributes, by local name, whose numbers are sizes and places: a hidden
number, 1200, is not looked for there. One not named here is looked in.")

(defparameter *worded-attributes*
  '("alt" "aria-label" "content" "descr" "label" "summary" "title" "value")
  "The attributes, by local name, whose value is running text even when it is one word:
any other word alone in an attribute is an identifier.")

(defun map-markup-pieces (function text)
  "Call FUNCTION on the pieces of TEXT, XML or HTML, with three arguments: the
piece, its entities read, where it is, in words, and what it is, a list: :MEASURE for a
size (*MEASURE-ATTRIBUTES*), :IDENTIFIER for a name of something, :JOINED for text put
together. They are the text with each tag taken out, so that words set in
several runs are whole, and again with a space for each, so that the words of two
cells are apart; and each attribute's value, comment and instruction."
  (let ((joined (make-string-output-stream)) (apart (make-string-output-stream)) (at 0) (n (length text)))
    (loop
      (let ((open (or (position #\< text :start at) n)))
        (write-string text joined :start at :end open)
        (write-string text apart :start at :end open)
        (when (= open n) (return))
        (write-char #\Space apart)
        (flet ((begins-p (what)
                 (let ((end (+ open (length what)))) (and (<= end n) (string= what text :start2 open :end2 end))))
               (section (opening closing where)
                 (let* ((close (search closing text :start2 (min n (+ open (length opening)))))
                        (end (if close (+ close (length closing)) n)))
                   (funcall function (subseq text open end) where nil)
                   (setf at end))))
          (cond ((begins-p "<!--") (section "<!--" "-->" "a comment"))
                ((begins-p "<![CDATA[") (section "<![CDATA[" "]]>" "the text"))
                ((begins-p "<?") (section "<?" "?>" "an instruction"))
                (t (let ((end (or (tuatara.text:xml-tag-end text open) n)))
                     (tuatara.text:xml-map-attributes
                      (lambda (name value)
                        (let ((local (subseq name (1+ (or (position #\: name :from-end t) -1)))))
                          (funcall function (tuatara.text:xml-text-value value) (format nil "the attribute ~a" name)
                                   (append (and (member local *measure-attributes* :test #'string=) '(:measure))
                                           (unless (or (find #\Space value)
                                                       (member local *worded-attributes* :test #'string=))
                                             '(:identifier))))))
                      text
                      (or (position-if (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return))) text
                                       :start (1+ open) :end end)
                          end)
                      end)
                     (setf at (min n (1+ end)))))))))
    (loop for (stream . what) in (list (list joined :joined) (list apart))
          do (funcall function (tuatara.text:xml-text-value (get-output-stream-string stream)) "the text" what))))

(defun map-package-pieces (function octets)
  "Call FUNCTION on the pieces of OCTETS, a Word or OpenDocument file, as
MAP-MARKUP-PIECES does, where each is naming its part: the parts' names, and
every part that is text, its properties among them. A part that is none, a
picture or a font, is passed over."
  (let ((tuatara.io:*zip-largest-ratio* most-positive-fixnum))
    (dolist (entry (tuatara.io:zip-entries octets))
      (tuatara.runtime:job-check-stop)
      (let ((name (getf entry :name))
            (part (tuatara.io:zip-entry-octets octets entry)))
        (funcall function name "the name of a part" '(:identifier))
        (unless (find 0 part)
          (let ((text (tuatara.text:octets-string part)))
            (if (and (plusp (length text)) (find (char text 0) '(#\< #\Zero_width_no-break_space)))
                (map-markup-pieces (lambda (piece where what)
                                     (funcall function piece (format nil "~a, ~a" name where) what))
                                   text)
                (funcall function text name nil))))))))

(defparameter *latex-names-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\\\(?:label|(?:auto|page)?ref|cite|hypertarget|hyperlink|hyperref|href|url|input"
                "|includegraphics)\\*?(?:\\[([^\\]]*)\\])?\\{([^{}]*)\\}"))
  "A LaTeX command whose argument names a place, an address or a file.")

(defun map-latex-pieces (function latex)
  "Call FUNCTION on the pieces of LATEX as MAP-MARKUP-PIECES does: the words it shows
\(LATEX-PLAIN-TEXT) as a reader of its PDF sees them, so that a name set in several fonts
is whole, the names of its environments (\\begin{table}) left out; its comments; and the
names of places, addresses and files."
  (let* ((latex (cl-ppcre:regex-replace-all "\\\\(?:begin|end)\\{[a-zA-Z*]+\\}" latex " "))
         (latex (cl-ppcre:regex-replace-all *latex-fallback-scanner* latex "\\1")))
    (funcall function (latex-plain-text latex :joined t) "the text" '(:joined))
    (funcall function (latex-plain-text latex) "the text" nil)
    (cl-ppcre:do-matches-as-strings (comment "(?m)(?<!\\\\)%.*$" latex)
      (funcall function comment "a comment" nil))
    (cl-ppcre:do-register-groups (option name) (*latex-names-scanner* latex)
      (dolist (words (list option name))
        (when words (funcall function words "the name of a place or a file" '(:identifier)))))))

(defun map-written-pieces (function written type)
  "Call FUNCTION on the pieces of WRITTEN, what an export made as TYPE, \"html\",
\"tex\", \"docx\" or \"odt\", as MAP-MARKUP-PIECES does, LaTeX as MAP-LATEX-PIECES. A web
page's own stylesheet is passed over."
  (cond ((string= type "html")
         (let* ((style (org-html-stylesheet)) (at (search style written)))
           (map-markup-pieces function (if at
                                           (concatenate 'string (subseq written 0 at)
                                                        (subseq written (+ at (length style))))
                                           written))))
        ((string= type "tex") (map-latex-pieces function written))
        (t (map-package-pieces function written))))

(defun needles-written (written type index)
  "Which needles of INDEX (NEEDLES-INDEXED) WRITTEN, what an export made as TYPE
\(MAP-WRITTEN-PIECES), holds: a table from each to a list, one for each kind of place, of
where it is, in words, the words round it there, and the word it is in. Complexity:
O(length of WRITTEN)."
  (let ((found (make-hash-table :test 'eq)))
    (map-written-pieces
     (lambda (piece where what)
       (let ((read (words-read piece :joined (and (member :joined what) t)
                                     :identifier (and (member :identifier what) t))))
         (needles-in (lambda (needle start end)
                       (unless (assoc where (gethash needle found) :test #'string=)
                         (multiple-value-bind (from to) (needle-place read start end)
                           (let ((text (read-words-text read)))
                             (push (list where
                                         (subseq text (max 0 (- from 25)) (min (length text) (+ to 25)))
                                         (subseq text from to))
                                   (gethash needle found))))))
                     read index :measure (member :measure what))))
     written type)
    (loop for needle being the hash-keys of found using (hash-value places)
          do (setf (gethash needle found) (reverse places)))
    found))

(defparameter *note-of-every-kind*
  "#+title: x
#+author: x
* x
:PROPERTIES:
:CUSTOM_ID: x
:END:
x *x* /x/ _x_ +x+ =x= ~x~ x^{x} x_{x} [[https://x.example/x][x]] [[#x]] x[fn:1] \\(x\\) \\alpha <2026-01-01>

** TODO [#A] x :x:
*** x
**** x
***** x
- x
  - [ ] x
- [X] x
- x :: x

1. x
2. x

#+caption: x
| x | x |
|---+---|
| 1 | 2 |

| x | 1 |

#+caption: x
#+begin_src sh
x
#+end_src

#+begin_src lisp
(x \"x\" 1) ; x
#+end_src

#+begin_quote
x
#+end_quote

#+begin_verse
x
#+end_verse

#+begin_center
x
#+end_center

#+begin_example
x
#+end_example

: x

\\[x\\]

-----

[fn:1] x
"
  "An Org note with something of each kind in it and no words, for the words an export
writes of its own (FORMAT-NEEDLES): its styles, colours, captions and settings.")

(defun format-needles (make written type index export &key template)
  "The needles of INDEX the document of TYPE itself holds, whatever the note says, a table
of them (NEEDLES-WRITTEN): those found in what MAKE and WRITTEN (MADE-WITHOUT-HIDDEN-TEXT) make of *NOTE-OF-EVERY-KIND*
with the options and the language of EXPORT, an ORG-EXPORT, and with TEMPLATE its
template. Empty when that cannot be made."
  (let ((*org-export-twin* nil)
        (note (format nil "~:{#+~a: ~a~%~}~a"
                      (loop for (key . value) in (org-export-keywords export)
                            when (or (member key '("OPTIONS" "LANGUAGE") :test #'string=)
                                     (and template
                                          (member key '("TEMPLATE" "LATEX_TEMPLATE" "LATEX_STYLE") :test #'string=)))
                              collect (list key value))
                      *note-of-every-kind*)))
    (or (ignoring-errors-reported ("making a note of no words")
          (needles-written (funcall written (funcall make note)) type index))
        (make-hash-table))))

(defparameter *org-settings-line*
  (cl-ppcre:create-scanner
   "\\A[ \\t]*#\\+(?:begin|end|attr|options|template|startup|language|latex_class|html|odt|property|results)"
   :case-insensitive-mode t)
  "A line of an Org note that says how something looks and gives it no words.")

(defun needles-on-lines (function text index plain)
  "Call FUNCTION on each needle of INDEX that a line of TEXT, Org text whose hidden texts
are exchanged, holds, with the needle, the word it is in as written there, and the
line, from 1: entities (\\ouml{}) read as their characters, the name of a keyword (#+title:)
passed over. A needle in PLAIN, a table of the document's own words, is not looked for in
a line of settings (*ORG-SETTINGS-LINE*). Complexity: O(length of TEXT)."
  (loop for from = 0 then (1+ end)
        for line from 1
        for end = (string-line-end text from)
        do (let ((words (subseq text (keyword-name-end text from) end)))
             (when (find-if #'alphanumericp words)
               (let* ((settings (cl-ppcre:scan *org-settings-line* text :start from :end end))
                      (words (org-entities-as-characters words))
                      (read (words-read words :places t)))
                 (needles-in (lambda (needle start end)
                               (unless (and settings (gethash needle plain))
                                 (funcall function needle (needle-as-written read words start end) line)))
                             read index))))
        while (< end (length text))))

(defun map-outside-texts (function export note)
  "Call FUNCTION on each text the document EXPORT, an ORG-EXPORT, makes of NOTE has from
outside it, with the text and where it is from, in words: your name as the author when the
note gives none, and the name of its file as the title or by its macro."
  (let ((*org-export* export) (file (org-export-file export)))
    (unless (org-export-keyword "AUTHOR")
      (when (org-export-author)
        (funcall function (org-export-author) "in your own name, the author as the note has no #+author: line")))
    (when (and file (or (null (org-export-keyword "TITLE")) (search "{{{input-file" note)))
      (funcall function (tuatara.io:native-file-name file) "in the name of the note's file"))))

(defun written-openly (again type note twin make written hidden)
  "Where AGAIN, the second making of a document of TYPE of NOTE by the ORG-EXPORT-TWIN
TWIN, holds one of HIDDEN, the texts its note hides, or a word of one: no mark let it out, so it
stands openly in the note or comes from outside it. A list of (WORD . PLACE), WORD the one
found, as it is written, PLACE a line of the note, or in words: in a setup file, in the name
of the note's file or your own as the author, else where in the document, one from a template
of your own beside its lines. What the document holds whatever its note says is
left out (FORMAT-NEEDLES). MAKE and WRITTEN are those of MADE-WITHOUT-HIDDEN-TEXT.
Complexity: O(length of AGAIN and of HIDDEN), and where something is found O(length of the
note)."
  (let* ((export (org-export-twin-export twin))
         (note (or (org-export-twin-note twin) note))
         (needles (let ((*org-export* export))
                    (loop for text in hidden
                          append (hidden-text-needles (org-plain-text (hidden-text-shown text))))))
         (found (needles-written again type (needles-indexed needles))))
    (when (plusp (hash-table-count found))
      (tuatara.runtime:job-check-stop)
      (let* ((index (needles-indexed (loop for needle being the hash-keys of found collect needle)))
             ;; the words of a template of your own count, but not the names of its styles
             (own-template (let ((name (let ((*org-export* export)) (org-template-name))))
                             (and name (not (assoc name *built-in-latex-templates* :test #'string-equal)))))
             (format (format-needles make written type index export :template t))
             (words (if own-template (format-needles make written type index export) format))
             (entries (make-hash-table :test 'equal))
             (placed (make-hash-table :test 'equal))
             (all '()))
        (labels ((entry (needle word place)
                   ;; a name's own words stand where it does
                   (dolist (words (cons (needle-key needle)
                                        (tuatara.text:split-words (bare-words (needle-text needle)) '(#\Space))))
                     (setf (gethash words placed) t))
                   (let ((entry (cons word place)))
                     (unless (gethash entry entries)
                       (setf (gethash entry entries) t)
                       (push entry all))))
                 (on-lines (text place)
                   (needles-on-lines (lambda (needle word line) (entry needle word (funcall place line)))
                                     text index words)))
          (on-lines note #'identity)
          (loop for path being the hash-keys of (or (org-export-twin-setups twin) (make-hash-table))
                  using (hash-value text)
                do (on-lines (keyword-lines-alone text)
                             (lambda (line) (format nil "in ~a, line ~d" (tuatara.io:native-file-name path)
                                                    (user-count-number (1- line) :line)))))
          (map-outside-texts (lambda (text place)
                               (let ((read (words-read text :places t)))
                                 (needles-in (lambda (needle start end)
                                               (entry needle (needle-as-written read text start end) place))
                                             read index)))
                             export note)
          (loop for needle in needles
                for places = (gethash needle found)
                for template = (and own-template (not (gethash needle words)) (gethash needle format))
                do (if template
                       ;; named beside its lines too: a yes to those lines says nothing of the template
                       (destructuring-bind (where around word) (first template)
                         (entry needle word
                                (format nil "in the document, from its template, ~a: ... ~a ..." where around)))
                       (unless (gethash (needle-key needle) placed)
                         (loop with named = 0
                               for (where around word) in places
                               while (< named (if (string= type "tex") 1 2))
                               unless (gethash needle
                                               (if (or (search "the text" where) (string= type "tex")) words format))
                                 do (incf named)
                                    (entry needle word (format nil "in the document, ~a: ... ~a ..." where around)))))))
        (nreverse all)))))

;;; The document made

(defparameter *mark-in-pieces*
  "A macro of the note puts a mark together from pieces, so that it cannot be shown that what it hides is nowhere ~
   in the document: write the mark whole in the #+macro: line; not exported"
  "What an export is refused with when a mark is made by a macro whose name is an argument.")

(defun map-raw-texts (function written type)
  "Call FUNCTION on the text of WRITTEN, what an export made as TYPE, as it stands in the
file: of a Word or OpenDocument file, the names of its parts and each part that is text;
of LaTeX, without the places it lets a long word break."
  (cond
    ((string= type "html") (funcall function written))
    ((string= type "tex")
     (funcall function (cl-ppcre:regex-replace-all "\\\\(?:discretionary\\{\\}\\{\\}|codebreak)\\{\\}" written "")))
    (t (let ((tuatara.io:*zip-largest-ratio* most-positive-fixnum))
         (dolist (entry (tuatara.io:zip-entries written))
           (tuatara.runtime:job-check-stop)
           (funcall function (getf entry :name))
           (let ((part (tuatara.io:zip-entry-octets written entry)))
             (unless (find 0 part) (funcall function (tuatara.text:octets-string part)))))))))

(defun marked-texts-printed (known make note type written)
  "Which of KNOWN, an ORG-LET-THROUGH, the texts of NOTE marked and not hidden in the
document of TYPE that MAKE and WRITTEN make (MADE-WITHOUT-HIDDEN-TEXT), that document
shows: for each (:PRINTED KIND HIDES TEXT), KIND of mark, HIDES true in the enhanced
export. The document is made once more, only in memory, with a word of its own in place of
each, and those are given whose word is in it, and those this making did not meet; every
one when it cannot be made so. Complexity: MAKE's, when there are any; else O(1)."
  (let ((texts (org-let-through-texts known)) (seen (make-hash-table)))
    (unless (zerop (hash-table-count texts))
      (tuatara.runtime:job-check-stop)
      (setf (org-let-through-standing known) t)
      (let ((looked (ignoring-errors-reported ("looking for the marked texts printed")
                      (let ((*org-let-through* known) (*org-export-twin* nil))
                        (map-raw-texts (lambda (text)
                                         (cl-ppcre:do-register-groups (number) (*org-standing-word-scanner* text)
                                           (setf (gethash (parse-integer number) seen) t)))
                                       (funcall written (funcall make note)) type))
                      t)))
        (loop for (kind hides text) being the hash-keys of texts using (hash-value number)
              when (or (not looked) (gethash number seen) (not (gethash number (org-let-through-met known))))
                collect (list :printed kind hides text))))))

(defun printed-words (printed)
  "The lines saying of PRINTED, texts marked and not hidden (MARKED-TEXTS-PRINTED), how many
of each kind will be printed, and what makes them black bars; empty when there are none."
  (let ((counts '()))
    (loop for (nil kind hides) in printed
          do (let ((counted (find (list kind hides) counts
                                  :test #'equal :key (lambda (counted) (subseq counted 0 2)))))
               (if counted (incf (third counted)) (push (list kind hides 1) counts))))
    (format nil "~{~a.~%~}"
            (loop for (kind hides count) in (nreverse counts)
                  collect (format nil "~d text~:p marked {{{~a(...)}}} will be printed: ~a" count kind
                                  (cond ((not hides) "only the enhanced export hides such texts")
                                        ((string= kind "redact") "the #+options: say redact:nil")
                                        (t "only with #+options: protect:t are such texts black bars")))))))

(defun refuse-marks-printed (entries unhidden printed)
  "Refuse the export when it would print marked texts, PRINTED (MARKED-TEXTS-PRINTED), and
there is no one to ask, naming the option; else true, whatever ENTRIES and UNHIDDEN are."
  (declare (ignore entries unhidden))
  (when printed (refuse "~a; not exported" (string-right-trim '(#\. #\Newline) (printed-words printed))))
  t)

(defun made-without-hidden-text (make note type &key (written #'identity) hidden (openly #'refuse-marks-printed))
  "The values of MAKE, a function that makes a document of TYPE (WRITTEN-DIFFERENCES)
of NOTE, the text of an Org note, called with it. It is called a second time with every
text the note hides exchanged (ORG-EXPORT-EXCHANGED), and the export is refused, saying
where, when what WRITTEN takes of its first value differs between the two: something of
a hidden text is there. A note that hides nothing is made once. The time the document
says it was made is the same in both, and its setup files and template are read once.
OPENLY, a function, is then called with where a hidden text, or one of HIDDEN, texts to
look for too, stands openly in it (WRITTEN-OPENLY), and what looks like a mark and hides
nothing (ORG-EXPORT-TWIN-UNHIDDEN),
and the marked texts it prints (MARKED-TEXTS-PRINTED), three lists, and must return true
for the document to be kept: else NIL is the only value. Without OPENLY one that prints
marked texts is refused. Runs in a job's thread; the second is only ever in memory.
Complexity: twice MAKE's, three times when marked texts are printed, and O(length of what
it makes)."
  (let* ((*org-now* (org-now))
         (*org-files-read* (make-hash-table :test 'equal))
         (*org-export-twin* (make-org-export-twin))
         (known (make-org-let-through))
         (made (let ((*org-let-through* known)) (multiple-value-list (funcall make note))))
         (exchanged (org-export-twin-note *org-export-twin*))
         (first (org-export-twin-export *org-export-twin*))
         (again (funcall written (first made))))
    (when exchanged
      (tuatara.runtime:job-check-stop)
      (setf again (funcall written (funcall make exchanged)))
      (tuatara.runtime:job-check-stop)
      (let ((places (written-differences (funcall written (first made)) again type)))
        (when places
          (refuse "Hidden text would show in ~{~a~^; ~}~:[~; and ~d more places~]: a macro or a keyword writes what ~
                   a mark hides; not exported"
                  (subseq places 0 (min 3 (length places))) (> (length places) 3) (- (length places) 3))))
      (unless (exchanged-throughout-p (org-export-hidden first)
                                      (org-export-hidden (org-export-twin-export *org-export-twin*)))
        (refuse *mark-in-pieces*))
      ;; the first making read the note as it is, its macros too
      (setf (org-export-twin-export *org-export-twin*) first))
    ;; a mark put together from pieces when nothing else is hidden: nothing was exchanged, so nothing compared
    (when (and first (null exchanged) (some #'org-hides-words-p (org-export-hidden first)))
      (refuse *mark-in-pieces*))
    ;; the plain export hides nothing, so nothing hidden can stand openly in it
    (let ((hidden (and first (append (org-export-hidden first) hidden))))
      (if (funcall openly (and hidden (written-openly again type note *org-export-twin* make written hidden))
                   (org-export-twin-unhidden *org-export-twin*)
                   (marked-texts-printed known make note type written))
          (values-list made)
          nil))))
