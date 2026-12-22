;;;; lisp/modes/markdown.lisp --- Markdown's lines: its tables, fenced code and line breaks left as written.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defun markdown-fence-after (text fence &key (start 0) (end (length text)) (most-spaces 3))
  "The code fence open after the line of TEXT, Markdown, from START below END,
FENCE being the one open before it, or NIL: the run of ` or ~ that opened it,
three or more, as a string. One is opened by a line beginning with such a run,
and ended by a line of the same character alone, as many or more. A line
of either begins at most MOST-SPACES spaces in; with NIL any, as in a list."
  (let* ((lead (indentation-end text start end))
         (mark (and (< lead end) (or (null most-spaces) (<= (- lead start) most-spaces)) (find (char text lead) "`~")))
         (past (if mark (or (position mark text :start lead :end end :test #'char/=) end) lead))
         (long (>= (- past lead) 3)))
    (cond ((not long) fence)
          ((null fence)
           ;; ```words``` on one line are code in the line, no fence
           (unless (and (char= mark #\`) (find mark text :start past :end end))
             (subseq text lead past)))
          ((and (char= mark (char fence 0)) (>= (- past lead) (length fence))
                (not (find-if-not (lambda (c) (find c '(#\Space #\Tab #\Return))) text :start past :end end)))
           nil)
          (t fence))))

(defmethod mode-unfilled-line-p ((mode markdown-mode) text)
  "True for a table row or a fence line of Markdown, which filling leaves as it
is."
  (or (markdown-fence-after text nil :most-spaces nil) (cl-ppcre:scan "^\\s*\\|" text)))

(defmethod mode-verbatim-line-p ((mode markdown-mode) buffer line)
  "The fence LINE of BUFFER is inside the block of, when it is in fenced code
of Markdown (``` or ~~~, MARKDOWN-FENCE-AFTER)."
  (let ((lines '()) (fence nil))
    (lines-above buffer line
                 (lambda (text)
                   (when (markdown-fence-after text nil :most-spaces nil) (push text lines))
                   nil))
    (dolist (text lines fence)
      (setf fence (markdown-fence-after text fence :most-spaces nil)))))

(defmethod mode-verbatim-after ((mode markdown-mode) text verbatim)
  "A fence begins or ends a fenced block, its end a line of the same kind."
  (markdown-fence-after text verbatim :most-spaces nil))

(defmethod mode-keeps-line-end-blanks-p ((mode markdown-mode) buffer start end)
  "Two spaces or more after a line's words are Markdown's line break."
  (and (>= (- end start) 2)
       (> start (tuatara.buffer:buffer-line-start buffer start))
       (string= "  " (tuatara.buffer:buffer-string buffer :start (- end 2) :end end))))
