;;;; lisp/lsp/org-blocks.lisp --- A note's source blocks seen by their languages' servers.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In an Org note, the code of each language's source blocks is a document
;;;; of its own for that language's servers: the note's lines, those of no
;;;; such block left empty and a block's own indentation and Org's escaping
;;;; commas left out, so that a place in it is the same line of the note. What
;;;; a server finds wrong in the code is underlined in the note; completion,
;;;; definitions, descriptions, renames and fixes work within the blocks as in
;;;; a file of the language. All of one language's blocks are one document, so
;;;; that a name defined in one is known in the next. Blocks written to one file
;;;; of the project (:tangle, as Org's header arguments give it) are seen as
;;;; that file; others by the note's name with the language's ending
;;;; (notes.org.py), a file that is never written. As the note is changed, a
;;;; server is sent only what changed in that code: the blocks a change
;;;; reaches are read again, the others moved with the lines before them
;;;; (ORG-BLOCKS-SHADOW-CHANGES).

(in-package #:tuatara.lsp)

(defun org-source-block-edge (line open)
  "What LINE, a line of a note's text, is to its source blocks: with OPEN true
\(a block begun before it), true when it ends that block; else the name of
the language when it begins one; NIL when it does neither."
  (if open
      (and (cl-ppcre:scan "(?i)^[ \\t]*#\\+end_src\\b" line) t)
      (multiple-value-bind (match groups)
          (cl-ppcre:scan-to-strings "(?i)^[ \\t]*#\\+begin_src[ \\t]+([^ \\t\\r]+)" line)
        (and match (aref groups 0)))))

(defun org-pair-source-blocks (lines)
  "The source blocks of a note whose lines that may begin or end one are
LINES, each (NUMBER . TEXT) in order, as ORG-SOURCE-BLOCKS gives them."
  (let ((blocks '()) (open nil))
    (loop for (n . line) in lines
          do (if open
                 (when (org-source-block-edge line t)
                   (push (list (first open) (second open) n) blocks)
                   (setf open nil))
                 (let ((name (org-source-block-edge line nil)))
                   (when name
                     (setf open (list name (1+ n)))))))
    (nreverse blocks)))

(defun org-code-line-reader (buffer line)
  "A function giving, each time it is called, the next line of BUFFER, a note,
from its 0-based LINE on, that may begin or end a source block, as its number
and its text (two values), NIL past the last: those its parts keep as lines
that may say where blocks are (ORG-BUFFER-PARTS). Complexity: O(log of the
text) a line."
  (let* ((parts (org-buffer-parts buffer))
         (rope (tuatara.buffer:buffer-text buffer))
         (from (tuatara.text:line->byte rope (min line (tuatara.text:rope-lines rope))))
         (index (org-part-index parts from))
         (offsets (and (< index (org-parts-count parts)) (org-part-code-lines (org-part-at parts index)))))
    (lambda ()
      (loop
        (cond (offsets
               (let ((at (+ (org-part-start parts index) (pop offsets))))
                 (when (>= at from)
                   (return (values (tuatara.text:byte->line rope at)
                                   (tuatara.text:rope-string rope :start at
                                                             :end (tuatara.text:rope-line-end rope at)))))))
              ((< (incf index) (org-parts-count parts))
               (setf offsets (org-part-code-lines (org-part-at parts index))))
              (t (return nil)))))))

(defun org-note-source-blocks (buffer)
  "The source blocks of BUFFER, a note, in order, each (NAME FIRST LAST), NAME
the language it is given, FIRST and LAST the 0-based lines of its code (LAST
past it), line for line, as the note's documents need them: found among the
lines that may begin or end one or say what they are (ORG-CODE-LINE-READER).
As a second value, true when one of those lines names :tangle; else no block
is written to a file, as Org has it by default, and the note need not be
parsed to know that. Complexity: O(parts + those lines x log of the text)."
  (let ((next (org-code-line-reader buffer 0)) (tangle-named nil))
    (values (org-pair-source-blocks (loop for (n line) = (multiple-value-list (funcall next))
                                          while n
                                          do (when (and (not tangle-named) (search ":tangle" line :test #'char-equal))
                                               (setf tangle-named t))
                                          collect (cons n line)))
            tangle-named)))

(defun org-blocks-tangle-files (buffer language)
  "The files LANGUAGE's source blocks of BUFFER, a note, are written to, in
order, as tangling names them (ORG-TANGLE-FILE-NAME) from their header
arguments as Org merges them (ORG-BLOCK-HEADER-ARGUMENTS), NIL for a block
written to none; from the note's last parse, NIL before there is one."
  (let ((tree (let ((parse (org-buffer-parse buffer))) (and parse (org-parse-tree parse))))
        (stem (tuatara.io:native-file-stem (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
        (found '()))
    (labels ((walk (node)
               (when (and (eq (org-node-type node) 'src-block) (not (org-commented-p node))
                          (eq (org-src-language (or (org-property node :language) "")) language))
                 (push (org-tangle-file-name (cdr (assoc "tangle" (org-block-header-arguments tree node)
                                                         :test #'string=))
                                             (or (org-property node :language) "") stem)
                       found))
               (mapc #'walk (org-node-children node))))
      (when tree (walk tree)))
    (nreverse found)))

(define-record (line-stretch (:constructor make-line-stretch (old-first old-last new-first new-last)))
  "Lines of a note changed since its text was last sent: OLD-FIRST to
OLD-LAST of the text then, NEW-FIRST to NEW-LAST of the text now, each the
last of them in it."
  (old-first nil :documentation "The first line of LINE-STRETCH in the text of the note when it was last sent.")
  (old-last nil :documentation "The last line of LINE-STRETCH in the text of the note when it was last sent.")
  (new-first nil :documentation "The first line of LINE-STRETCH in the text of the note now.")
  (new-last nil :documentation "The last line of LINE-STRETCH in the text of the note now."))

(setf (documentation 'copy-line-stretch 'function) "A LINE-STRETCH like STRETCH, apart from it.")

(defun stretch-first (stretch side)
  "The first line of STRETCH in the text then (SIDE :OLD) or now (:NEW)."
  (if (eq side :old) (line-stretch-old-first stretch) (line-stretch-new-first stretch)))

(defun stretch-last (stretch side)
  "The last line of STRETCH in the text then (SIDE :OLD) or now (:NEW)."
  (if (eq side :old) (line-stretch-old-last stretch) (line-stretch-new-last stretch)))

(defun org-block-shown (rope first last)
  "The code of the block of ROPE's lines FIRST below LAST as its document
shows it, its indentation and Org's escaping commas left out: a list of the
text of its lines, and a vector of the octets left out at the start of each."
  (let* ((lines (loop for n from first below last collect (rope-line-text rope n)))
         (indent (loop for line in lines
                       unless (tuatara.text:blank-text-p line)
                         minimize (tuatara.text:indentation-end line)))
         (skipped (make-array (length lines))))
    (values (loop for line in lines
                  for n from 0
                  for cut = (min (or indent 0) (length line))
                  ;; Org's comma before a line that would read as a headline or a keyword
                  for comma = (if (cl-ppcre:scan "^,+(?:\\*|#\\+)" line :start cut) 1 0)
                  do (setf (svref skipped n) (tuatara.text:string-octet-length line :end (+ cut comma)))
                  collect (subseq line (+ cut comma)))
            skipped)))

(defun org-code-line (text indentation)
  "TEXT, a line of code as its document shows it, as a note's source block
indented by INDENTATION holds it: with that before it, and Org's comma where
it would read as a headline or a keyword (ORG-BLOCK-SHOWN takes both off). An
empty line stays empty."
  (if (zerop (length text))
      ""
      (format nil "~a~:[~;,~]~a" indentation (cl-ppcre:scan "^,*(?:\\*|#\\+)" text) text)))

(defun code-block-indentation (rope block)
  "The indentation of BLOCK, a CODE-BLOCK of a document's, in ROPE, the note's
text: what is left out at the start of its first line that is not blank."
  (loop for octets across (code-block-octets block)
        for line from (code-block-first block)
        for start = (tuatara.text:line->byte rope line)
        unless (tuatara.text:blank-text-p (rope-line-text rope line))
          return (string-right-trim "," (tuatara.text:rope-string rope :start start :end (+ start octets)))
        finally (return "")))

(defun edits-by-block (shadow blocks edits)
  "EDITS, of SHADOW, what a document shows of a note's BLOCKS, in order of
place, as a list of (BLOCK FIRST LAST . EDITS): those that touch the same
lines together, FIRST to LAST the lines of BLOCK they touch, LAST the line
ending it when they reach its end. Text put in where no code is goes to the
start of the first block after it, or the end of the last there is, on lines
of its own: the same place among the code. NIL, and words saying why, when
one would change more than code. Complexity: O(blocks + edits x log of the text)."
  (let ((blocks (coerce (remove nil blocks :key #'code-block-octets) 'list))
        (last-block nil) (groups '()))
    (flet ((starts-at (block) (tuatara.text:line->byte shadow (code-block-first block)))
           (ends-at (block) (tuatara.text:line->byte shadow (code-block-last block))))
      (loop for edit across edits
            for start = (tuatara.text:edit-start edit)
            for end = (tuatara.text:edit-end edit)
            for text = (tuatara.text:edit-insert edit)
            unless (and (= start end) (null text))
              do (loop while (and blocks (< (ends-at (first blocks)) start)) do (setf last-block (pop blocks)))
                 (let ((block (first blocks)))
                   (cond ((and block (<= (starts-at block) start) (<= end (ends-at block))))
                         ((or (/= start end) (not (or block last-block)))
                          (return-from edits-by-block (values nil "it would change the note outside its code")))
                         (t (setf start (if block (starts-at block) (ends-at last-block))
                                  end start
                                  block (or block last-block)
                                  ;; on lines of its own, as it was on an empty one
                                  text (if (= 10 (aref text (1- (length text))))
                                           text
                                           (concatenate 'tuatara.text:octets text #(10))))))
                   (let ((first (tuatara.text:byte->line shadow start))
                         (last (tuatara.text:byte->line shadow end))
                         (edit (tuatara.text:make-edit start end text))
                         (group (first groups)))
                     (if (and group (eq (first group) block) (<= first (third group)))
                         (setf (third group) (max last (third group))
                               (cdddr group) (append (cdddr group) (list edit)))
                         (push (list* block first last (list edit)) groups))))))
    (nreverse groups)))

(defun text-with-edits (rope start end edits place)
  "The text of ROPE from START to END with EDITS made, each where PLACE, a function, gives its start and end as."
  (with-output-to-string (out)
    (let ((at start))
      (dolist (edit edits)
        (write-string (tuatara.text:rope-string rope :start at :end (funcall place (tuatara.text:edit-start edit))) out)
        (when (tuatara.text:edit-insert edit)
          (write-string (tuatara.text:octets-string (tuatara.text:edit-insert edit)) out))
        (setf at (funcall place (tuatara.text:edit-end edit))))
      (write-string (tuatara.text:rope-string rope :start at :end end) out))))

(defun code-lines-edits (rope shadow blocks group)
  "The edits of ROPE, a note's text, that make GROUP (EDITS-BY-BLOCK), edits
of SHADOW, what a document shows of its BLOCKS: those same edits, when the
lines they leave are as the block has its lines; else one, replacing what
differs once each line has the block's indentation and Org's comma. NIL, and
words saying why, when a line of them would end the block."
  (destructuring-bind (block first last . edits) group
    (let* ((whole (= last (code-block-last block)))
           (place (lambda (byte) (shown-byte-in-note rope shadow blocks byte)))
           (start (tuatara.text:line->byte rope first))
           (end (if whole (tuatara.text:line->byte rope last) (line-end-byte rope last)))
           (plain (text-with-edits rope start end edits place))
           (shown (text-with-edits shadow (tuatara.text:line->byte shadow first)
                                   (if whole (tuatara.text:line->byte shadow last) (line-end-byte shadow last))
                                   edits #'identity))
           (lines (uiop:split-string shown :separator '(#\Newline)))
           ;; at the block's end what is left ends in a newline, or is nothing
           (lines (if (and whole (string= "" (first (last lines)))) (butlast lines) lines))
           (indentation (code-block-indentation rope block))
           (wanted (loop for line in lines
                         for written = (org-code-line line indentation)
                         when (org-source-block-edge written t)
                           do (return-from code-lines-edits (values nil "a line of it would end the source block"))
                         collect written))
           (wanted (format nil "~{~a~^~%~}~:[~;~%~]" wanted (and whole wanted))))
      (if (string= plain wanted)
          (mapcar (lambda (edit)
                    (tuatara.text:make-edit (funcall place (tuatara.text:edit-start edit))
                                            (funcall place (tuatara.text:edit-end edit))
                                            (tuatara.text:edit-insert edit)))
                  edits)
          (list (narrowed-edit start (tuatara.text:rope-string rope :start start :end end) wanted))))))

(defun narrowed-edit (start old new)
  "The edit putting NEW in the place of OLD, the text from the byte START, what
both begin with and what both end with left out of it."
  (let* ((head (or (mismatch old new) (length old)))
         (tail (min (- (length old) head) (- (length new) head)
                    (let ((at (mismatch old new :from-end t))) (if at (- (length old) at) (length old)))))
         (from (+ start (tuatara.text:string-octet-length old :end head)))
         (text (subseq new head (- (length new) tail))))
    (tuatara.text:make-edit from
                            (+ from (tuatara.text:string-octet-length old :start head :end (- (length old) tail)))
                            (and (plusp (length text)) (tuatara.text:string-octets text)))))

(defun code-text-edits (doc server edits)
  "EDITS, SERVER's TextEdits for DOC, a document of a note's source blocks, as
edits of the note's text, a vector in order of place: the lines they leave
indented as their block is, with Org's commas, text put in where no code is put
among the code (EDITS-BY-BLOCK). NIL, and words saying why, when they say
not where they go, would change the note outside its code, or change text
typed over since DOC was sent."
  (let* ((rope (lsp-doc-sent-rope doc))
         (shadow (lsp-doc-rope doc))
         (blocks (lsp-doc-skipped doc))
         (sent (lsp-doc-sent doc))
         (now (tuatara.buffer:buffer-version (lsp-doc-buffer doc)))
         (placed (text-edits edits (lambda (range) (lsp-range-bytes server shadow range))))
         (made '()))
    (unless placed (return-from code-text-edits (values nil *edits-of-no-place*)))
    (multiple-value-bind (groups why) (edits-by-block shadow blocks placed)
      (when why (return-from code-text-edits (values nil why)))
      (dolist (group groups)
        (multiple-value-bind (edits why) (code-lines-edits rope shadow blocks group)
          (when why (return-from code-text-edits (values nil why)))
          (dolist (edit edits) (push edit made)))))
    (if (or (null sent) (eq sent now))
        (coerce (nreverse made) 'vector)
        ;; moved with the text typed since, which none of them may replace
        (loop for edit in (nreverse made)
              for start = (tuatara.text:edit-start edit)
              for end = (tuatara.text:edit-end edit)
              for to = (tuatara.text:map-forward end sent now :before)
              for from = (min to (tuatara.text:map-forward start sent now :after))
              unless (and (= (- end start) (- to from))
                          (string= (tuatara.text:rope-string rope :start start :end end)
                                   (tuatara.text:rope-string (tuatara.text:version-rope now) :start from :end to)))
                do (return (values nil "the text it changes was typed over since"))
              collect (tuatara.text:make-edit from to (tuatara.text:edit-insert edit)) into moved
              finally (return (coerce moved 'vector))))))

(defun write-code-lines (lines first at out)
  "Write LINES, the text of lines FIRST on, to OUT, where line AT was the last
written to, the lines between them empty; return the number of the last."
  (loop for line in lines
        for n from first
        do (loop repeat (- n at) do (write-char #\Newline out))
        (write-string line out)
        (setf at n))
  at)

(defun org-blocks-shadow (buffer language &optional doc stretches)
  "The code of LANGUAGE's source blocks of BUFFER, a note, line for line with
it, and the stretches of its lines that are code, CODE-BLOCKs, their OCTETS
the octets left out at the start of each line of LANGUAGE's blocks, NIL for
another's: as ORG-BLOCK-DOC-SPECS's documents show it. Given DOC, the
document as last sent, and STRETCHES, what changed since, what changed in
that code instead (ORG-BLOCKS-SHADOW-CHANGES). Complexity: O(blocks, their
code and the lines of the note)."
  (if doc
      (org-blocks-shadow-changes buffer language doc stretches)
      (let* ((rope (tuatara.buffer:buffer-text buffer))
             (lines (1+ (tuatara.text:rope-lines rope)))
             (at 0) (kept '()))
        (values (with-output-to-string (out)
                  (loop for (name first last) in (org-note-source-blocks buffer)
                        do (if (eq (org-src-language name) language)
                               (multiple-value-bind (shown skipped) (org-block-shown rope first last)
                                 (setf at (write-code-lines shown first at out))
                                 (push (make-code-block first last skipped) kept))
                               (push (make-code-block first last nil) kept)))
                  (loop repeat (- lines 1 at) do (write-char #\Newline out)))
                (coerce (nreverse kept) 'simple-vector)))))

(defun stretches-lines (stretches before after)
  "STRETCHES, as CHANGED-STRETCHES gives them, as the lines they are on: a
list in order of LINE-STRETCH, of BEFORE, the text then, and of AFTER, the
text now; stretches on a line in common made one. A stretch just after a
carriage return takes in its line too: what follows the return decides
whether it ends a line."
  (let ((lines '()))
    (flet ((first-line (rope start)
             (tuatara.text:byte->line rope (if (and (plusp start) (= 13 (tuatara.text:rope-octet rope (1- start))))
                                               (1- start)
                                               start))))
      (loop for (old-start old-end new-start new-end) in stretches
            do (let ((line (make-line-stretch (first-line before old-start) (tuatara.text:byte->line before old-end)
                                              (first-line after new-start) (tuatara.text:byte->line after new-end)))
                     (last (first lines)))
                 (if (and last (<= (line-stretch-old-first line) (line-stretch-old-last last)))
                     (setf (line-stretch-old-last last) (line-stretch-old-last line)
                           (line-stretch-new-last last) (line-stretch-new-last line))
                     (push line lines)))))
    (nreverse lines)))

(defun reading-start (old i line)
  "The line of the note, as it was, to read its blocks again from for a change
beginning at LINE, OLD being its blocks then and I the first of them not yet
kept: the line beginning the block LINE is in, else LINE itself, or after the
last block when it is past them all."
  (let* ((count (length old))
         (k (+ i (tuatara.runtime:bisect (mid 0 (- count i)) (< (code-block-last (svref old (+ i mid))) line)))))
    (cond ((and (< k count) (<= (1- (code-block-first (svref old k))) line)) (1- (code-block-first (svref old k))))
          ((< k count) line)
          ((plusp count) (1+ (code-block-last (svref old (1- count)))))
          (t 0))))

(defun org-blocks-read-again (buffer old lines)
  "The source blocks of BUFFER, a note, now, from OLD, those of its text as
last sent (CODE-BLOCKs), and LINES, the lines changed since (STRETCHES-LINES).
The result is a vector in order of OLD's blocks moved by the lines added and
taken away before them, and of those read again, which have a NAME. Only the
lines that may begin or end a block are read, from the block a change begins
in until a block begins where one began before. Complexity: O(blocks, and
the lines read again)."
  (let* ((count (length old))
         (out (make-array count :fill-pointer 0 :adjustable t))
         (i 0) (shift 0))
    (labels ((keep-before (line)
               ;; OLD's blocks ending before LINE of the text then, moved by SHIFT
               (loop while (and (< i count) (< (code-block-last (svref old i)) line))
                     do (let ((block (svref old i)))
                          (vector-push-extend (if (zerop shift)
                                                  block
                                                  (make-code-block (+ (code-block-first block) shift)
                                                                   (+ (code-block-last block) shift)
                                                                   (code-block-octets block)))
                                              out))
                     (incf i)))
             (old-block-at (line)
               ;; the index of OLD's block beginning on the line after LINE of the text then, or NIL
               (let ((j (+ i (tuatara.runtime:bisect (mid 0 (- count i))
                                                     (< (code-block-first (svref old (+ i mid))) (1+ line))))))
                 (and (< j count) (= (code-block-first (svref old j)) (1+ line)) j)))
             (read-from (start covered)
               ;; the blocks from START now, the changes met taken in, until one begins past them
               ;; where one began before (the rest kept as it was) or the end is read
               (let ((next (org-code-line-reader buffer start)) (open nil))
                 (loop
                   (multiple-value-bind (n text) (funcall next)
                     (unless n
                       (setf i count lines '())
                       (return))
                     (loop while (and lines (<= (line-stretch-new-first (first lines)) n))
                           do (let ((line (pop lines)))
                                (setf covered (line-stretch-new-last line)
                                      shift (- (line-stretch-new-last line) (line-stretch-old-last line)))))
                     (if open
                         (when (org-source-block-edge text t)
                           (vector-push-extend (make-code-block (second open) n nil (first open)) out)
                           (setf open nil))
                         (let ((name (org-source-block-edge text nil)))
                           (when name
                             (let ((again (and (> n covered) (old-block-at (- n shift)))))
                               (when again
                                 (setf i again)
                                 (return)))
                             (setf open (list name (1+ n)))))))))))
      (loop while lines
            do (let* ((line (pop lines))
                      (start (reading-start old i (line-stretch-old-first line))))
                 (keep-before start)
                 (let ((from (+ start shift)))
                   (setf shift (- (line-stretch-new-last line) (line-stretch-old-last line)))
                   (read-from from (line-stretch-new-last line)))))
      (keep-before most-positive-fixnum))
    out))

(defun stretch-holding (changed line side)
  "The lines of CHANGED, LINE-STRETCHes in order, that hold LINE of the text
then (SIDE :OLD) or now (:NEW), a new LINE-STRETCH: those whole when LINE is
among them, else LINE and where it is in the other text."
  (let* ((at (1- (tuatara.runtime:bisect (mid 0 (length changed)) (<= (stretch-first (svref changed mid) side) line))))
         (span (and (>= at 0) (svref changed at))))
    (cond ((null span) (make-line-stretch line line line line))
          ((<= line (stretch-last span side)) (copy-line-stretch span))
          (t (let ((other (+ line (- (stretch-last span (if (eq side :old) :new :old)) (stretch-last span side)))))
               (if (eq side :old)
                   (make-line-stretch line line other other)
                   (make-line-stretch other other line line)))))))

(defun stretch-between (changed begin end side)
  "The lines from BEGIN to END of the text then (SIDE :OLD) or now (:NEW), and
those of CHANGED they reach into, as a LINE-STRETCH (STRETCH-HOLDING)."
  (let ((low (stretch-holding changed begin side))
        (high (stretch-holding changed end side)))
    (make-line-stretch (line-stretch-old-first low) (line-stretch-old-last high)
                       (line-stretch-new-first low) (line-stretch-new-last high))))

(defun widen-over-blocks (changed line blocks side)
  "Grow LINE, a LINE-STRETCH, over the blocks of BLOCKS, CODE-BLOCKs of the
text then (SIDE :OLD) or now (:NEW), that reach into it, as CHANGED has their
lines; true when it grew."
  (let* ((low (stretch-first line side))
         (high (stretch-last line side))
         (at (tuatara.runtime:bisect (mid 0 (length blocks)) (< (code-block-last (svref blocks mid)) low)))
         (grown nil))
    (loop for i from at below (length blocks)
          for block = (svref blocks i)
          while (<= (1- (code-block-first block)) high)
          do (let ((span (stretch-between changed (1- (code-block-first block)) (code-block-last block) side)))
               (when (or (< (line-stretch-old-first span) (line-stretch-old-first line))
                         (> (line-stretch-old-last span) (line-stretch-old-last line)))
                 (setf (line-stretch-old-first line) (min (line-stretch-old-first line) (line-stretch-old-first span))
                       (line-stretch-new-first line) (min (line-stretch-new-first line) (line-stretch-new-first span))
                       (line-stretch-old-last line) (max (line-stretch-old-last line) (line-stretch-old-last span))
                       (line-stretch-new-last line) (max (line-stretch-new-last line) (line-stretch-new-last span))
                       grown t))))
    grown))

(defun merged-stretches (lines)
  "LINES, LINE-STRETCHes, in order, those that meet made one."
  (loop with out = '()
        for line in (sort lines #'< :key #'line-stretch-old-first)
        for last = (first out)
        do (if (and last (<= (line-stretch-old-first line) (line-stretch-old-last last)))
               (setf (line-stretch-old-last last) (max (line-stretch-old-last last) (line-stretch-old-last line))
                     (line-stretch-new-last last) (max (line-stretch-new-last last) (line-stretch-new-last line)))
               (push line out))
        finally (return (nreverse out))))

(defun widen-to-blocks (lines old new read-again)
  "LINES, as STRETCHES-LINES gives them, with the lines of READ-AGAIN, blocks
of NEW read again (ORG-BLOCKS-READ-AGAIN). Each is widened until it holds
whole every block of OLD, the blocks as last sent, and of NEW, those now, that
it reaches into: from the line beginning one to the line ending it, then and
now alike. Those that come to meet are made one."
  (let* ((changed (coerce lines 'simple-vector))
         (lines (merged-stretches
                 (append (mapcar #'copy-line-stretch lines)
                         (loop for block in read-again
                               collect (stretch-between changed (1- (code-block-first block)) (code-block-last block)
                                                        :new))))))
    (loop
      (let ((grown nil))
        (dolist (line lines)
          (when (widen-over-blocks changed line old :old) (setf grown t))
          (when (widen-over-blocks changed line new :new) (setf grown t)))
        (let ((count (length lines)))
          (setf lines (merged-stretches lines))
          (unless (or grown (/= count (length lines)))
            (return lines)))))))

(defun org-blocks-shadow-changes (buffer language doc stretches)
  "What changed in the code of LANGUAGE's source blocks of BUFFER, a note,
since DOC, its document, was last sent, STRETCHES the stretches of the note
changed since (CHANGED-STRETCHES): as DOC-CHANGES gives them, and the
stretches of its lines that are code now, as ORG-BLOCKS-SHADOW gives them.
Only the lines changed are read again, with every block they reach into
whole (ORG-BLOCKS-READ-AGAIN, WIDEN-TO-BLOCKS). Complexity: O(blocks, and
the lines of the blocks changed)."
  (let* ((before (lsp-doc-sent-rope doc))
         (after (tuatara.buffer:buffer-text buffer))
         (shown (lsp-doc-rope doc))
         (old (lsp-doc-skipped doc))
         (spans (stretches-lines stretches before after))
         (new (coerce (org-blocks-read-again buffer old spans) 'simple-vector))
         (lines (widen-to-blocks spans old new (loop for block across new when (code-block-name block) collect block)))
         (ours (make-hash-table :test 'equal))
         (changes '()))
    (flet ((ours-p (block)
             (let ((name (code-block-name block)))
               (if (null name)
                   (and (code-block-octets block) t)
                   (multiple-value-bind (known found) (gethash name ours)
                     (if found known (setf (gethash name ours) (eq (org-src-language name) language))))))))
      (dolist (line lines)
        ;; the code of these lines now, the blocks in them read again
        (let* ((new-first (line-stretch-new-first line))
               (new-last (line-stretch-new-last line))
               (j (tuatara.runtime:bisect (mid 0 (length new)) (< (code-block-first (aref new mid)) new-first)))
               (text (with-output-to-string (out)
                       (let ((at new-first))
                         (loop while (and (< j (length new)) (<= (code-block-first (aref new j)) new-last))
                               do (let* ((block (aref new j))
                                         (first (code-block-first block))
                                         (last (code-block-last block)))
                                    (setf (aref new j)
                                          (if (ours-p block)
                                              (multiple-value-bind (code skipped) (org-block-shown after first last)
                                                (setf at (write-code-lines code first at out))
                                                (make-code-block first last skipped))
                                              (make-code-block first last nil))))
                               (incf j))
                         (loop repeat (- new-last at) do (write-char #\Newline out)))))
               (change (trimmed-change shown (tuatara.text:line->byte shown (line-stretch-old-first line))
                                       (line-end-byte shown (line-stretch-old-last line)) text)))
          (when change (push change changes)))))
    (values (coerce (nreverse changes) 'simple-vector) new)))

(defun trimmed-change (rope start end text)
  "The change of ROPE's octets START below END for the string TEXT, as
DOC-CHANGES gives one, less what the two begin and end with alike; NIL when
they are the same."
  (let* ((old (tuatara.text:rope-string rope :start start :end end))
         (head (or (mismatch old text) (return-from trimmed-change nil)))
         (tail (- (length old) (mismatch old text :from-end t)))
         (tail (min tail (- (length old) head) (- (length text) head))))
    (list (+ start (tuatara.text:string-octet-length old :end head))
          (- end (tuatara.text:string-octet-length old :start (- (length old) tail)))
          (subseq text head (- (length text) tail)))))

(defun org-blocks-uri (buffer language tangle-named)
  "The address LANGUAGE's source blocks of BUFFER are seen at: the file of
its project they are all written to (:tangle), when no buffer has it open;
else the note's own name with LANGUAGE's ending. TANGLE-NAMED false says
that no line of the note names :tangle (ORG-NOTE-SOURCE-BLOCKS), so that
the note is not parsed for it."
  (let* ((file (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
         (tangled (and tangle-named (remove-duplicates (org-blocks-tangle-files buffer language) :test #'equal)))
         (target (and (= 1 (length tangled)) (first tangled)))
         (path (and target (tuatara.io:clean-path
                            (tuatara.io:native
                             (tuatara.io:expand-path target :directory (tuatara.io:parent-path file)))))))
    (path-uri (if (and path
                       (tuatara.io:really-within-p path (lsp-project-of buffer language))
                       (not (buffer-visiting path)))
                  path
                  (format nil "~a.~a" file (language-extension language))))))

(defun org-blocks-languages (buffer blocks)
  "The languages a server knows of BLOCKS, the source blocks of BUFFER, a
note (ORG-NOTE-SOURCE-BLOCKS), in the order they first come, those of
commented subtrees (ORG-COMMENTED-RANGES) left out. Nothing is parsed but
the headline lines that may begin a commented subtree."
  (let ((rope (tuatara.buffer:buffer-text buffer))
        (commented (org-commented-ranges buffer))
        (names '()) (languages '()))
    (loop for (name first) in blocks
          do (unless (or (member name names :test #'string-equal)
                         (and commented
                              (let ((at (tuatara.text:line->byte rope first)))
                                (find-if (lambda (range) (and (<= (car range) at) (< at (cdr range)))) commented))))
               (push name names)
               (let ((language (org-src-language name)))
                 (when (and language (language-server-commands language))
                   (pushnew language languages)))))
    (nreverse languages)))

(defvar *open-files-changes* 0
  "A number counted up whenever a buffer may have taken or lost its file: a
file opened, a buffer killed, saved under another name or its file renamed.")

(defun open-files-changed (&rest arguments)
  "Note that the files open in buffers may have changed (*OPEN-FILES-CHANGES*);
ARGUMENTS, what the hook it is on gives, are not looked at."
  (declare (ignore arguments))
  (incf *open-files-changes*))

(defun org-block-specs-key (buffer)
  "What ORG-BLOCK-DOC-SPECS's answer for BUFFER, a note, depends on, as data
to compare: its blocks (ORG-BLOCKS-KEY) and the files open in buffers, as
a block written to a file open in one is seen by the note's own name, by
the count of their changes (*OPEN-FILES-CHANGES*). Complexity: that of
ORG-BLOCKS-KEY, nothing for each buffer."
  (cons *open-files-changes* (org-blocks-key buffer)))

(defun org-blocks-size (buffer blocks language)
  "About the octets of the code of LANGUAGE's source blocks of BUFFER, a note
whose blocks are BLOCKS (ORG-NOTE-SOURCE-BLOCKS), as ORG-BLOCKS-SHADOW makes
it: a line end for each of the note's lines and the octets of the blocks'
lines, their indentation counted. Each name a block gives its language is
looked up once. Complexity: O(blocks x log of the text)."
  (let ((rope (tuatara.buffer:buffer-text buffer))
        (languages '()))
    (flet ((language-of (name)
             (let ((known (assoc name languages :test #'string=)))
               (if known
                   (cdr known)
                   (cdar (push (cons name (org-src-language name)) languages))))))
      (+ (tuatara.text:rope-lines rope)
         (loop for (name first last) in blocks
               when (eq (language-of name) language)
                 sum (- (tuatara.text:line->byte rope last) (tuatara.text:line->byte rope first)))))))

(defun org-block-doc-specs (buffer)
  "What servers see of BUFFER when it is a note with source blocks of a
language a server knows: for each such language, its blocks, as
*LSP-DOC-SPEC-FUNCTIONS* has them, each document's size as it was then;
NIL for any other buffer. Worked out from the lines that may begin or end a
block, the note parsed only when one of them names :tangle, once for each
change of what its blocks are (ORG-BLOCKS-KEY), not again for text typed
elsewhere; again when the files open change (ORG-BLOCK-SPECS-KEY)."
  (when (and (typep (buffer-major-mode buffer) 'org-mode) (tuatara.buffer:buffer-file buffer))
    (let ((key (org-block-specs-key buffer))
          (kept (tuatara.buffer:buffer-local buffer 'org-block-specs)))
      (if (and kept (equal key (car kept)))
          (cdr kept)
          (multiple-value-bind (blocks tangle-named) (org-note-source-blocks buffer)
            (let ((specs (loop for language in (org-blocks-languages buffer blocks)
                               collect (let ((language language))
                                         (list language (org-blocks-uri buffer language tangle-named)
                                               (lambda (b &optional doc stretches)
                                                 (org-blocks-shadow b language doc stretches))
                                               (org-blocks-size buffer blocks language))))))
              ;; kept unless the :tangle values were read from a parse behind the text
              (when (or (not tangle-named) (and (org-buffer-parse buffer) (org-parse-current-p buffer)))
                (setf (tuatara.buffer:buffer-local buffer 'org-block-specs) (cons key specs)))
              specs))))))

(defun org-blocks-visit (buffer)
  "As a note is opened: have its changes noted, so that source blocks added
later are seen by their servers too (in a trusted project)."
  (when (and (typep (buffer-major-mode buffer) 'org-mode) (tuatara.buffer:buffer-file buffer)
             (null (lsp-refusal buffer)))
    (pushnew 'lsp-note-change (tuatara.buffer:buffer-change-functions buffer))))

(defun install-org-blocks ()
  "Have notes' source blocks seen by their languages' servers, the files open
followed for those written to one (OPEN-FILES-CHANGED)."
  (pushnew 'org-block-doc-specs *lsp-doc-spec-functions*)
  (pushnew 'open-files-changed tuatara.buffer:*find-file-functions*)
  (pushnew 'open-files-changed tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'open-files-changed *after-save-functions*)
  (pushnew 'open-files-changed *files-renamed-functions*)
  (setf tuatara.buffer:*find-file-functions*
        (append (remove 'org-blocks-visit tuatara.buffer:*find-file-functions*) (list 'org-blocks-visit))))
