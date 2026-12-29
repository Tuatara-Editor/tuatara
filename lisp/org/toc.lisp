;;;; lisp/org/toc.lisp --- A table of contents kept in an Org file, its links working.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As Emacs's toc-org package keeps one (by Sergei Nosov, GPL-3.0-or-later):
;;;; the first headline tagged :TOC: holds a list of links to the file's
;;;; headlines, made again each time the file is saved. Made line for line as
;;;; toc-org makes it, so that a file kept in both editors stays the same in
;;;; each, the headlines up to the depth its tag gives (:TOC_3:), their TODO
;;;; keywords, priorities, tags and links taken out, those under COMMENT and
;;;; :noexport: left out, each a link to a GitHub anchor (#a-headline) or, with
;;;; :TOC_2_org:, to its title. Its links lead to their headlines here too. A
;;;; Markdown file has one the same way, under its first heading tagged :TOC:
;;;; (## Contents <!-- :TOC: -->), its links written [Title](#title).

(in-package #:tuatara.defaults)

(define-setting *org-toc-on-save* t
  "Whether an Org file's table of contents is made again each time it is saved.
The table goes under the file's first headline tagged :TOC:.
- t: made again.
- nil: left to \\[org-update-toc]."
  :values boolean)

(define-setting *org-toc-max-depth* 2
  "How deep the headlines of a table of contents go when neither its tag nor
#+OPTIONS: toc:N gives a depth. That is a tag :TOC: in a note with no toc:
and a number on its #+OPTIONS: lines; 2 is for headlines of one and two
stars. A tag :TOC_3: says 3, and so does #+OPTIONS: toc:3 for a tag :TOC:."
  :values (integer 1 *))

(define-setting *org-toc-style* "gh"
  "How a table of contents links to its headlines when its tag says nothing.
For one table its tag says it, as :TOC_2_org: or :TOC_2_gh:.
- \"gh\": GitHub's anchors (#a-headline), which GitHub shows a README's
  headlines by.
- \"org\": the headlines' titles."
  :values (member "gh" "org"))

(define-setting *markdown-toc-on-save* t
  "Whether a Markdown file's table of contents is made again each time it is saved.
The table goes under the file's first heading tagged :TOC:
(## Contents <!-- :TOC: -->).
- t: made again.
- nil: left to \\[org-update-toc]."
  :values boolean)

(defparameter *org-toc-largest* (* 8 1024 1024)
  "The largest Org or Markdown file whose table of contents is made again on
saving, in octets: a larger one is saved as it is.")

(define-record (toc-line (:constructor make-toc-line (position text last)) (:copier nil))
  "A headline as the table of contents is made from it: where its line begins
(a character of the text), what is left of its line, and whether it is the
text's last line, with no line end after it."
  (position nil :documentation "The character of the text where the headline line of a TOC-LINE begins.")
  (text nil :documentation "What is left of the headline line of a TOC-LINE.")
  (last nil :documentation "True when a TOC-LINE is the text's last line, with no line end after it."))

(defparameter *toc-longest-line* 4096
  "The most characters of a headline line the table of contents reads: a longer
line is taken as its beginning, its tags past that unseen.")

(defun toc-tags-ending (line)
  "The tags of the headline LINE as TOC-LINE-TAGS gives them, of a line that may end in some."
  (let* ((trimmed (string-right-trim '(#\Space #\Tab) line))
         (trimmed (if (uiop:string-suffix-p trimmed "-->")
                      (string-right-trim '(#\Space #\Tab) (subseq trimmed 0 (- (length trimmed) 3)))
                      trimmed))
         (space (position #\Space trimmed :from-end t))
         (run (subseq trimmed (if space (1+ space) 0)))
         (first (position #\: run))
         (end (1- (length run))))
    (and first (< first end) (char= (char run end) #\:)
         (cl-ppcre:split ":" (subseq run (1+ first) end) :limit most-positive-fixnum))))

(defun toc-line-tags (line)
  "The tags at the end of the headline LINE: the words between colons of the
last run of characters with no space in it, which ends with a colon (a \" -->\"
after it left out); NIL when the line ends in none."
  (let ((last (position-if-not #'space-or-tab-char-p line :from-end t)))
    (and last (find (char line last) ":>") (toc-tags-ending line))))

(defun toc-tag-of (line)
  "The tag of LINE that marks the table of contents, TOC, TOC_3, TOC_2_org
\(any case), as written; NIL when it has none."
  (find-if (lambda (tag) (cl-ppcre:scan "(?i)^toc([@_][0-9]([@_][a-zA-Z]+)?)?$" tag)) (toc-line-tags line)))

(defun toc-without-tags (line)
  "LINE without the tags at its end and the spaces before them, taken out
from the first colon of the last run of tag characters
\(letters, digits, _, @ and :) that ends the line with a colon."
  (let* ((end (length (string-right-trim '(#\Space) line)))
         (j end))
    (loop while (and (> j 0) (let ((c (char line (1- j)))) (or (alphanumericp c) (find c "_@:"))))
          do (decf j))
    (let ((colon (position #\: line :start j :end end)))
      (if (and colon (> end (1+ colon)) (char= (char line (1- end)) #\:))
          (string-right-trim '(#\Space) (subseq line 0 colon))
          line))))

(defun toc-headline-lines (text)
  "The lines of TEXT that are headlines (stars, then a space), as TOC-LINEs,
in order; and the lines starting with #+, as (POSITION . LINE)."
  (let ((headlines '()) (keywords '()) (n (length text)) (start 0))
    (loop while (< start n)
          do (let ((end (or (position #\Newline text :start start) n)))
               (cond ((char= (char text start) #\*)
                      (let ((stars (or (position #\* text :start start :end end :test #'char/=) end)))
                        (when (and (< stars end) (char= (char text stars) #\Space))
                          (push (make-toc-line start (subseq text start (min end (+ start *toc-longest-line*)))
                                               (= end n)) headlines))))
                     ((and (< (1+ start) end) (char= (char text start) #\#) (char= (char text (1+ start)) #\+))
                      (push (cons start (subseq text start end)) keywords)))
               (setf start (1+ end))))
    (values (nreverse headlines) (nreverse keywords))))

(defun toc-options-depth (keywords)
  "The depth the note's #+OPTIONS: lines give a table of contents, toc:N, the
last toc: of them counting; NIL when that is no number (toc:t, toc:nil) or
there is none. KEYWORDS are the lines starting with #+, as
TOC-HEADLINE-LINES gives them."
  (let ((depth nil))
    (dolist (keyword keywords depth)
      (cl-ppcre:register-groups-bind (line) ("(?i)^#\\+options:(.*)" (cdr keyword))
        (loop for (key . value) in (org-options-pairs line)
              when (string= key "toc")
                do (setf depth (let ((n (whole-number value :digits-only t :most-digits 9)))
                                 (and n (plusp n) n))))))))

(defun toc-without-states (lines keywords)
  "LINES, each without the TODO keyword after its stars and the spaces after
that: one of *ORG-STANDARD-TODO-KEYWORDS*, or of the #+TODO: lines among KEYWORDS
when there are any, in upper or lower case."
  (let ((states (make-hash-table :test 'equalp))
        (custom (loop for (nil . line) in keywords
                      for groups = (nth-value 1
                                              (cl-ppcre:scan-to-strings "(?i)^#\\+(TODO|SEQ_TODO|TYP_TODO):(.*)$" line))
                      when groups
                      append (remove "" (cl-ppcre:split "[ \\f\\t\\n\\r\\v|]+" (aref groups 1)) :test #'string=))))
    (dolist (keyword (or custom (append (car *org-standard-todo-keywords*) (cdr *org-standard-todo-keywords*))))
      (setf (gethash (cl-ppcre:regex-replace-all "\\(.+?\\)" keyword "") states) t))
    (dolist (line lines lines)
      (let ((text (toc-line-text line)))
        (multiple-value-bind (start end) (org-headline-first-word text)
          (when (and start (< end (length text)) (char= (char text end) #\Space)
                     (gethash (subseq text start end) states))
            (setf (toc-line-text line)
                  (concatenate 'string (subseq text 0 start) (string-left-trim " " (subseq text end))))))))))

(defun toc-level (line)
  "How many stars the headline LINE begins with."
  (or (position #\* line :test #'char/=) (length line)))

(defun toc-title-start (line)
  "Where the title of the headline LINE begins, past its stars and the spaces after them."
  (or (position #\Space line :start (toc-level line) :test #'char/=) (length line)))

(defun toc-drop-subtrees (lines keep-depth)
  "LINES without those KEEP-DEPTH, a function of a line's text, gives a depth
for, and the headlines under each: the depth is how many levels under it
stay (0 for the headline itself going too); those that stay are looked at
again."
  (let ((out '()))
    (loop while lines
          do (let* ((line (pop lines))
                    (depth (funcall keep-depth (toc-line-text line))))
               (if (null depth)
                   (push line out)
                   (let ((level (toc-level (toc-line-text line))) (kept '()))
                     (when (plusp depth) (push line out))
                     (loop while (and lines (> (toc-level (toc-line-text (first lines))) level))
                           do (let ((next (pop lines)))
                                (unless (or (zerop depth) (>= (toc-level (toc-line-text next)) (+ level depth)))
                                  (push next kept))))
                     (setf lines (append (nreverse kept) lines))))))
    (nreverse out)))

(defun toc-edit (lines scanner)
  "Take out of each of LINES what SCANNER matches at its start, but for the match's first group,
which begins it."
  (dolist (line lines)
    (multiple-value-bind (start end starts ends) (cl-ppcre:scan scanner (toc-line-text line))
      (declare (ignore starts))
      (when start
        (setf (toc-line-text line) (concatenate 'string (subseq (toc-line-text line) 0 (aref ends 0))
                                                (subseq (toc-line-text line) end)))))))

(defun toc-gh-anchor (heading taken)
  "HEADING as a GitHub anchor: spaces made dashes, in lower case, all but
letters, digits, _ and - left out, after a #; -1, -2 and on added until it is
none of TAKEN, which it is put in. TAKEN is a hash table (EQUAL) from each
anchor given to the number to try first after it, so that the hundredth
heading of one title costs no more than the second."
  (let* ((base (let ((letters (make-string (1+ (length heading)) :initial-element #\#)) (length 1))
                 ;; in one pass: it is done for every headline listed each time a note is saved
                 (loop for c across heading
                       for new = (if (char= c #\Space) #\- (char-downcase c))
                       when (or (alphanumericp new) (find new "_-"))
                         do (setf (char letters length) new)
                            (incf length))
                 (subseq letters 0 length)))
         (anchor base)
         (next (gethash base taken 1)))
    (loop while (gethash anchor taken)
          do (setf anchor (format nil "~a-~d" base next))
             (incf next))
    (unless (eq anchor base)
      (setf (gethash base taken) next))
    (setf (gethash anchor taken) 1)
    anchor))

(defun toc-entries (text &key markdown)
  "The table of contents of the Org TEXT, when a headline is tagged :TOC:: five
values, its entries (each the line written, the target of its link and the
character its headline begins at), where the tagged headline begins, what goes
before and after them (a quote block's lines with :QUOTE:), and the style of
their links the tag names. NIL when no headline is tagged. With MARKDOWN, TEXT
is a Markdown file as TOC-MARKDOWN-VIEW shows it, and the entries are written
as Markdown links, the quote a fenced block."
  (multiple-value-bind (lines keywords) (toc-headline-lines text)
    (let* ((tagged (find-if (lambda (line) (toc-tag-of (toc-line-text line))) lines)))
      (when tagged
        (let* ((found (toc-tag-of (toc-line-text tagged)))
               (tag (and (> (length found) 3) (subseq found 3)))
               (depth (cond (tag (digit-char-p (char tag 1)))
                            ((and (not markdown) (toc-options-depth keywords)))
                            (t *org-toc-max-depth*)))
               (style (string-downcase (if (and tag (>= (length tag) 4)) (subseq tag 3) *org-toc-style*)))
               (quoted (member "quote" (toc-line-tags (toc-line-text tagged)) :test #'string-equal))
               ;; those too deep to be listed left out first, before the work each line costs: what goes with a
               ;; headline left out below is deeper than it
               (lines (remove-if (lambda (line)
                                   (or (eq line tagged) (> (toc-level (toc-line-text line)) depth)))
                                 lines))
               (leave-states (some (lambda (k) (cl-ppcre:scan "(?i)^#\\+OPTIONS:.* todo:t[ \\n]"
                                                              (format nil "~a~%" (cdr k))))
                                   keywords)))
          (unless leave-states (toc-without-states lines keywords))
          (setf lines (toc-drop-subtrees lines (lambda (text)
                                                 (and (string-at-p "COMMENT " text (toc-title-start text)) 0))))
          (setf lines (toc-drop-subtrees lines (lambda (text)
                                                 (let ((tag (find-if (lambda (tag)
                                                                       (cl-ppcre:scan "(?i)^noexport([@_][0-9])?$" tag))
                                                                     (toc-line-tags text))))
                                                   (and tag (if (> (length tag) 8) (digit-char-p (char tag 9)) 0))))))
          (toc-edit lines (load-time-value (cl-ppcre:create-scanner "^(\\*+ +)\\[#.\\] +")))
          (dolist (line lines)
            (setf (toc-line-text line) (org-links-as-labels (toc-without-tags (toc-line-text line)))))
          (let ((taken (make-hash-table :test 'equal)))
            (values
             (loop with cookie = (load-time-value (cl-ppcre:create-scanner
                                                   (format nil " *~a *" *org-statistics-cookie-re*)))
                   for line in lines
                   for text = (toc-line-text line)
                   for title = (toc-title-start text)
                   for heading = (string-right-trim '(#\Space #\Tab) (subseq text title))
                   for visible = (if (find #\[ heading) (cl-ppcre:regex-replace-all cookie heading "") heading)
                   for target = (if (string= style "org") visible (toc-gh-anchor heading taken))
                   for bullet = (let ((stars (toc-level text)))
                                  (concatenate 'string (spaces (* 2 (1- stars))) "-" (subseq text stars title)))
                   collect (list (if markdown
                                     (concatenate 'string bullet "[" visible "](" target ")")
                                     (concatenate 'string bullet "[[" target "][" visible "]]"))
                                 target (toc-line-position line) (toc-line-last line)))
             (toc-line-position tagged)
             (cond ((not quoted) "") (markdown (format nil "```~%")) (t (format nil "#+BEGIN_QUOTE~%")))
             (cond ((not quoted) "") (markdown (format nil "```~%")) (t (format nil "#+END_QUOTE~%")))
             style)))))))

(defun toc-markdown-view (text)
  "The Markdown TEXT as it is read for its table of contents, each
character where it was: its fenced code blocks (MARKDOWN-FENCE-AFTER, one
never ended going on to the end) made spaces, a star beginning a line (a
list's bullet, no heading) a space, its headings' leading #s stars, the #s
closing a line spaces, and <!-- and --> around a heading's tags (:TOC:,
:draft:) spaces."
  (let ((view (copy-seq text)) (n (length text)) (start 0) (block-start nil) (fence nil))
    (flet ((blank (from to)
             (loop for i from from below to
                   unless (char= (char view i) #\Newline) do (setf (char view i) #\Space))))
      ;; fenced code first, so that a # in it is no heading
      (loop while (< start n)
            do (let ((end (or (position #\Newline text :start start) n)))
                 (let ((after (markdown-fence-after text fence :start start :end end)))
                   (cond ((and after (null fence)) (setf block-start start))
                         ((and fence (null after)) (blank block-start end)))
                   (setf fence after))
                 (setf start (1+ end))))
      (when fence (blank block-start n))
      (setf start 0)
      (loop while (< start n)
            do (let ((end (or (position #\Newline view :start start) n)))
                 (when (and (< start end) (char= (char view start) #\*)) (setf (char view start) #\Space))
                 (let ((hashes (or (position #\# view :start start :end end :test #'char/=) end)))
                   (when (and (> hashes start) (< hashes end) (char= (char view hashes) #\Space))
                     (fill view #\* :start start :end hashes)))
                 ;; spaces and #s closing the line
                 (let ((last (position #\# view :start start :end end :test #'char/= :from-end t)))
                   (when (and last (< (1+ last) end) (char= (char view last) #\Space))
                     (let ((spaces (or (position #\Space view :start start :end (1+ last) :test #'char/= :from-end t)
                                       (1- start))))
                       (blank (1+ spaces) end))))
                 (when (and (< start end) (char= (char view start) #\*))
                   (multiple-value-bind (match-start match-end starts ends)
                       (cl-ppcre:scan "^(\\*.*?)(<!-- )(:[^ ]*:)( -->)$" view :start start :end end)
                     (declare (ignore match-end))
                     (when match-start
                       (blank (aref starts 1) (aref ends 1))
                       (blank (aref starts 3) (aref ends 3)))))
                 (setf start (1+ end)))))
    view))

(defun toc-text (entries before after)
  "The table of contents ENTRIES make, BEFORE and AFTER it, as written in the
file: each a line, but for the text's last line when it had no line end."
  (with-output-to-string (out)
    (write-string before out)
    (dolist (entry entries)
      (write-string (first entry) out)
      (unless (fourth entry) (terpri out)))
    (write-string after out)))

(defun toc-next-star-line (text from &optional (mark #\*))
  "Where the first line of TEXT beginning with MARK, a star (a # in
Markdown), at or after the character FROM (a line's start) begins, or NIL."
  (let ((n (length text)) (p from))
    (loop while (< p n)
          do (when (char= (char text p) mark) (return p))
          (setf p (1+ (or (position #\Newline text :start p) n))))))

(defun toc-place (text headline &optional (mark #\*))
  "Where the table of contents goes in TEXT under the headline beginning at the
character HEADLINE, three values. The start and end of the text it replaces,
from the line after the headline (past its drawers and the blank lines after
each) to the end of the line before the next line beginning with MARK, a star (a
# in Markdown). What goes before it, a line end when the headline is the last
line and has none. And true when a line end goes after it, the next headline
being right under the drawers."
  (let* ((n (length text))
         (line-end (or (position #\Newline text :start headline) n))
         (lead (if (= line-end n) (string #\Newline) ""))
         (point (if (= line-end n) n (1+ line-end))))
    (when (plusp (length lead))
      (return-from toc-place (values n n lead nil)))
    ;; past each drawer line (:PROPERTIES:, :END:) ending before the next line with a star, and the space after it
    (let* ((star (toc-next-star-line text point mark))
           (bound (if star (1+ star) n)))
      (loop
       (let ((drawer (let ((p (if (= point (string-line-start text point))
                                  point
                                  (1+ (or (position #\Newline text :start point) (1- n))))))
                       (loop while (< p n)
                             do (let ((e (or (position #\Newline text :start p) n)))
                                  (when (> e bound) (return nil))
                                  (when (cl-ppcre:scan "^[ \\t]*:[-\\w]+:[ \\t]*$" text :start p :end e)
                                    (return e))
                                  (setf p (1+ e)))))))
         (unless drawer (return))
         (setf point
               (or (position-if-not #'blank-char-p text :start drawer) n)))))
    (setf point (string-line-start text point))
    (if (and (< point n) (char= (char text point) mark))
        (values point point "" t)
        (let ((star (toc-next-star-line text point mark)))
          (values point (if star (1- star) n) "" nil)))))

(defun toc-change (text &key markdown)
  "What making the table of contents of the Org TEXT again changes: four
values, the start and end of the characters replaced, what
replaces them, and how many headlines it lists; :SAME when it is as it should
be, :STYLE (and the style) for a tag naming no style it knows; NIL when no
headline is tagged :TOC:. With MARKDOWN, of the Markdown TEXT, its headings
written with #s."
  (multiple-value-bind (entries headline before after style)
      (toc-entries (if markdown (toc-markdown-view text) text) :markdown markdown)
    (cond ((null headline) nil)
          ((not (member style '("gh" "org") :test #'string=)) (values :style style))
          (t (let ((new (toc-text entries before after)))
               (multiple-value-bind (start end lead open) (toc-place text headline (if markdown #\# #\*))
                 (if (and (not open) (string= lead "") (string= text new :start1 start :end1 end))
                     :same
                     (values start end (concatenate 'string lead new (if open (string #\Newline) ""))
                             (length entries)))))))))

(defun toc-markdown-p (buffer)
  "True when BUFFER is in Markdown mode, whose table of contents is written as Markdown."
  (typep (buffer-major-mode buffer) 'markdown-mode))

(defun toc-update (buffer &key quiet)
  "Make BUFFER's table of contents again, as on saving; true when there is one.
A table as it should be already is left alone. QUIET, as before a save, says
only why it is not made, and that again beside the save's own words. The
buffer is searched first, in place, for a headline line with a :TOC: tag in
it, and its text taken and read, nothing parsed, only when there is one: the
word in prose takes no more time. A buffer in Markdown mode has it written as
Markdown."
  (let* ((tagged (tuatara.syntax:regex-search-forward (tuatara.buffer:buffer-text buffer)
                                                      "^(?:\\*+|#+) [^\\n]*:toc[@_0-9a-z]*:" :threads 1))
         (parse (and tagged (org-text-now buffer))))
    (multiple-value-bind (start end replacement count)
        (and tagged (toc-change (org-parse-text parse) :markdown (toc-markdown-p buffer)))
      (case start
        ((nil) nil)
        (:same (unless quiet (message "The table of contents is up to date")) t)
        (:style (let ((control "The table of contents is not made: no style ~s (gh or org)"))
                  (if quiet (say-with-save buffer control end) (message control end)))
         t)
        (t (let ((p (org-parse-point parse)))
             (org-replace-chars parse start end replacement
                                :point (cond ((<= p start) p)
                                             ((>= p end) (+ p (- (length replacement) (- end start))))
                                             (t start))))
           (unless quiet (message "Table of contents made: ~:d headline~:p" count))
           t)))))

(define-command org-update-toc (:cursors :once)
  "Make the table of contents of the current Org file again, under its first
headline tagged :TOC: (as saving does, with *org-toc-on-save*), a list of links
to its headlines, two levels deep unless the tag says how deep (:TOC_3:), to
GitHub's anchors unless it says :TOC_2_org: for their titles; :TOC:QUOTE: puts
it in a quote block. Headlines tagged :noexport: (or, for those under them,
:noexport_1:), and those under a COMMENT headline, are left out; TODO keywords,
priorities, tags and links are taken out of the titles. \\`RET' or
\\[org-open-at-point] on a link goes to its headline. In a Markdown file the
same, under its first heading tagged :TOC: (## Contents <!-- :TOC: -->), its
links [Title](#title), in a fenced block with :QUOTE:, saving making it again
with *markdown-toc-on-save*."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (unless (toc-update buffer)
      (message "No headline is tagged :TOC:"))))

(defun toc-before-save (buffer)
  "Before BUFFER is saved: when it is an Org file of no more than
*ORG-TOC-LARGEST* octets with a headline tagged :TOC: and *ORG-TOC-ON-SAVE*
is true, or such a Markdown file and *MARKDOWN-TOC-ON-SAVE*, make its table of
contents again, before the save goes on. With one headline in ten listed that
takes about 10 ms in a file of 1 MB and 70 ms in one of 7.5 MB when the table is
right already, 20 and 80 when it is put in; with every one listed, a headline
every 70 octets, 40 and 340 ms, and as much when it is put in."
  (when (and (or (and *org-toc-on-save* (typep (buffer-major-mode buffer) 'org-mode))
                 (and *markdown-toc-on-save* (toc-markdown-p buffer)))
             (<= (tuatara.buffer:buffer-size buffer) *org-toc-largest*)
             (not (buffer-read-only-p buffer)))
    (let ((*current-buffer* buffer))
      (toc-update buffer :quiet t))))

(pushnew 'toc-before-save *before-save-functions*)

(defun toc-target-position (text target &key markdown)
  "The character of TEXT where the headline begins that the table of
contents's link TARGET (#an-anchor, or a title) leads to, or NIL; with
MARKDOWN, of the Markdown TEXT."
  (multiple-value-bind (entries headline) (toc-entries (if markdown (toc-markdown-view text) text) :markdown markdown)
    (when headline
      (third (find target entries :key #'second :test #'string=)))))
