;;;; lisp/org/source-blocks.lisp --- A note's source blocks, read from its lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Where the source blocks of a note begin and end, found from the lines
;;;; its parts keep as lines that may say so, without a parse; the files they
;;;; are written to; and a block's code with its indentation and Org's
;;;; escaping commas taken off and put back.  What a language server is shown
;;;; of them is made from these (lisp/lsp/org-blocks.lisp).

(in-package #:tuatara.defaults)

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
LINES, each (NUMBER . TEXT) in order, as ORG-NOTE-SOURCE-BLOCKS gives them."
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

(defun org-block-shown (rope first last)
  "The code of the block of ROPE's lines FIRST below LAST as its document
shows it, its indentation and Org's escaping commas left out: a list of the
text of its lines, and a vector of the octets left out at the start of each."
  (let* ((lines (loop for n from first below last collect (tuatara.text:rope-line-text rope n)))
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
