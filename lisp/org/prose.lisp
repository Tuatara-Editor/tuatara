;;;; lisp/org/prose.lisp --- Where prose is written in an Org note, read from its parse.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In an Org note prose is what is written as sentences: all but its code,
;;;; tables, links, maths and the other parts it lays out. The parts are read
;;;; from the note's parse; prose-p (lisp/editing/prose.lisp) asks here for
;;;; an Org buffer.

(in-package #:tuatara.defaults)

(defparameter *org-laid-out-types*
  '(src-block example-block export-block comment-block fixed-width
    table table-row table-cell
    link code verbatim inline-src-block
    latex-fragment latex-environment macro
    citation citation-reference footnote-reference timestamp
    keyword node-property property-drawer)
  "What Org's parse names the parts of a note that are laid out or read as
they are rather than written as prose.")

(defun org-laid-out-ranges (tree text)
  "The parts of TEXT, an Org note, and TREE, its parse, that are laid out
rather than written (*ORG-LAID-OUT-TYPES*), and the blocks not closed yet
whose contents are not prose (*ORG-LAID-OUT-BLOCKS*), to the next headline or
the end: a vector of (START . END) in characters, those that overlap made one,
in order, for WITHIN-RANGES-P."
  (let ((ranges '()) (open nil) (opened 0))
    (labels ((walk (node)
               (if (member (org-node-type node) *org-laid-out-types*)
                   (push (cons (org-node-begin node) (org-node-end node)) ranges)
                   (progn
                     (when (eq (org-node-type node) 'headline) (mapc #'walk (org-property node :title)))
                     (mapc #'walk (org-node-children node))))))
      (walk tree))
    (loop with from = 0
          do (multiple-value-bind (start end group-starts group-ends)
                 (cl-ppcre:scan "(?im)^(?:\\*+ |[ \\t]*#\\+(begin|end)_(\\S+))" text :start from)
               (unless start (return))
               (let ((kind (and (aref group-starts 0) (subseq text (aref group-starts 0) (aref group-ends 0))))
                     (name (and (aref group-starts 1)
                                (string-downcase (subseq text (aref group-starts 1) (aref group-ends 1))))))
                 (cond ((null kind)
                        (when (laid-out-block-p open) (push (cons opened start) ranges))
                        (setf open nil))
                       ((string-equal kind "begin") (unless open (setf open name opened start)))
                       ((equal name open) (setf open nil))))
               (setf from (max end (1+ start)))))
    (when (laid-out-block-p open)
      (push (cons opened (length text)) ranges))
    ;; nested and overlapping parts made one, so that one range at most holds a place
    (let ((merged '()))
      (dolist (range (sort ranges #'< :key #'car))
        (if (and merged (<= (car range) (cdar merged)))
            (setf (car merged) (cons (caar merged) (max (cdar merged) (cdr range))))
            (push range merged)))
      (coerce (nreverse merged) 'simple-vector))))

(defun laid-out-block-p (name)
  "True when NAME, the name of a block as #+begin_NAME writes it in lower case,
is of a block whose contents are not prose (*ORG-LAID-OUT-BLOCKS*)."
  (and name (member name *org-laid-out-blocks* :test #'string=) t))

(defun within-ranges-p (ranges position)
  "True when POSITION is within one of RANGES, a vector of (START . END) in
order that do not overlap, as ORG-LAID-OUT-RANGES gives them. Complexity:
O(log of their number)."
  (let ((after (tuatara.runtime:bisect (mid 0 (length ranges)) (<= (car (svref ranges mid)) position))))
    (and (plusp after) (< position (cdr (svref ranges (1- after)))))))

(defun org-section-around (buffer position)
  "The part of BUFFER's Org text read to tell whether POSITION is prose: from
the headline above it, or at most *ORG-PARSE-AT-ONCE* octets back, to the end
of POSITION's line, as two values, the text and the character of it POSITION
is."
  (let* ((floor (max 0 (- position *org-parse-at-once*)))
         (start (loop with line = (tuatara.buffer:buffer-line-start buffer position)
                      do (when (or (<= line floor) (zerop line))
                           (return (tuatara.buffer:buffer-line-start buffer (max line floor))))
                         (when (eql 0 (cl-ppcre:scan *org-headline-re* (tuatara.buffer:buffer-line-text buffer line)))
                           (return line))
                         (setf line (tuatara.buffer:buffer-line-start buffer (1- line)))))
         (end (tuatara.buffer:buffer-line-end buffer position)))
    (multiple-value-bind (text returns)
        (org-text-as-read (tuatara.buffer:buffer-string buffer :start start :end end) (buffer-crlf-p buffer))
      (let ((rope (tuatara.buffer:buffer-text buffer)))
        (values text (org-raw-char->char returns (- (tuatara.text:byte->char rope position)
                                                    (tuatara.text:byte->char rope start))))))))

(defun org-text-prose-p (ranges text index)
  "True when the character INDEX of TEXT, Org text, is in prose: outside
RANGES, the parts of TEXT laid out as not prose (ORG-LAID-OUT-RANGES), its
line before it leaving nothing open (HALF-TYPED-P)."
  (not (or (within-ranges-p ranges index)
           (half-typed-p (subseq text (tuatara.text:string-line-start text index) index)))))

(defun org-buffer-laid-out-ranges (buffer tree text)
  "ORG-LAID-OUT-RANGES of TREE, the parse of TEXT, BUFFER's text or a part of
it, worked out once for each parse: the last two asked for kept, so that
the whole parse (PROSE-TEST) and a part's (ORG-PROSE-P) do not put each
other out."
  (let* ((kept (tuatara.buffer:buffer-local buffer 'org-laid-out-ranges))
         (hit (assoc tree kept :test #'eq)))
    (if hit
        (cdr hit)
        (let ((ranges (org-laid-out-ranges tree text)))
          (setf (tuatara.buffer:buffer-local buffer 'org-laid-out-ranges)
                (list (cons tree ranges) (first kept)))
          ranges))))

(defun org-prose-p (buffer position)
  "True when POSITION of BUFFER, an Org buffer, is in prose, as the parse of
the part of it POSITION is in tells (ORG-VIEW-AT) when it is of the text as
it is now, else the parse of the section around POSITION (ORG-SECTION-AROUND)."
  (let ((view (org-view-at buffer position)))
    (if (and view (org-view-current view))
        (let ((text (org-view-text view)))
          ;; a part read from the whole parse: the whole parse's ranges, shared with PROSE-TEST
          (org-text-prose-p (org-buffer-laid-out-ranges buffer (or (org-view-root view) (org-view-tree view)) text) text
                            (min (length text) (org-view-char buffer view position))))
        (multiple-value-bind (text index) (org-section-around buffer position)
          (org-text-prose-p (org-laid-out-ranges (org-parse text) text) text index)))))
