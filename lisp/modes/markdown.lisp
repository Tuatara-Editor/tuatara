;;;; lisp/modes/markdown.lisp --- Filling Markdown: its tables and fenced code left as written.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defun markdown-table-or-fence-p (text)
  "True when TEXT, a line of Markdown, is a table's line (| first) or a code
fence (MARKDOWN-FENCE-P)."
  (or (markdown-fence-p text) (cl-ppcre:scan "^\\s*\\|" text)))

(defmethod mode-unfilled-line-p ((mode markdown-mode) text)
  "True for a table row or a fence line of Markdown, which filling leaves as it
is."
  (markdown-table-or-fence-p text))

(defun markdown-fence-p (text)
  "True when TEXT, a line of Markdown, is a code fence (``` or ~~~)."
  (cl-ppcre:scan "^\\s*(?:```|~~~)" text))

(defmethod mode-verbatim-line-p ((mode markdown-mode) buffer line)
  "True when LINE of BUFFER is inside a fenced block of Markdown (``` or ~~~)."
  (let ((fences 0))
    (lines-above buffer line (lambda (text) (when (markdown-fence-p text) (incf fences)) nil))
    (oddp fences)))

(defmethod mode-verbatim-after ((mode markdown-mode) text verbatim)
  "A fence begins or ends a fenced block."
  (if (markdown-fence-p text) (not verbatim) verbatim))
