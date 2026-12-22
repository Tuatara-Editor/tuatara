;;;; lisp/editing/prose.lisp --- Telling prose from code, tables and links in any mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; prose-p says whether a position is in running text, in an Org note by
;;;; its parse (lisp/org/prose.lisp), in other modes of text by the syntax
;;;; tree, in a programming language inside a comment. Loaded after Org.

(in-package #:tuatara.defaults)

(defparameter *laid-out-node-names*
  (concatenate 'string "code|fence|table|link_destination|uri|url|math|formula|equation|verbatim|raw|literal|"
               "front_matter|metadata|html_block")
  "A pattern matching the names a language's syntax tree gives the parts of a
document that are not prose: code, tables, link targets, maths.")

(defparameter *laid-out-node-scanner* (cl-ppcre:create-scanner *laid-out-node-names*)
  "*LAID-OUT-NODE-NAMES* made ready to match, once.")

(defun half-typed-p (line-text &key org)
  "True when LINE-TEXT, a line up to a position, leaves something open that is
not prose: an Org link with no ]] yet, a Markdown link's target with no ) yet,
an odd number of backquotes (a code span), or with ORG, for a line of Org, a
~code~ or =verbatim= begun after a blank or at the line's start and not closed
yet."
  (or (cl-ppcre:scan "\\[\\[[^\\]]*$" line-text)
      (cl-ppcre:scan "\\]\\([^)]*$" line-text)
      (oddp (count #\` line-text))
      (and org (cl-ppcre:scan "(?:^|[ \\t])(?:~[^ \\t~][^~]*|=[^ \\t=][^=]*)$" line-text))))

(defun line-before (buffer position)
  "The text of BUFFER's line up to POSITION, at most its last 4 KB: a link or
code span begun further back than that is taken as closed. O(log n), the
line however long."
  (let ((start (tuatara.buffer:buffer-line-start buffer position)))
    (tuatara.buffer:buffer-string
     buffer :start (if (<= (- position start) 4096)
                       start
                       (tuatara.text:rope-char-start (tuatara.buffer:buffer-text buffer) (- position 4096)))
            :end position)))

(defun prose-buffer-p (buffer)
  "True when BUFFER's major mode is one for text, prose throughout but its
code, tables, links and maths: text-mode and those made from it (Org among
them), and fundamental-mode itself; false in a programming language, whose
prose is its comments."
  (let ((mode (buffer-major-mode buffer)))
    (or (typep mode 'text-mode) (eq (type-of mode) 'fundamental-mode))))

(defun laid-out-node-p (syntax position)
  "True when POSITION of SYNTAX's text is inside a part its tree names as not
prose (*LAID-OUT-NODE-NAMES*)."
  (some (lambda (node)
          (and (tuatara.syntax:tree-node-named node)
               (cl-ppcre:scan *laid-out-node-scanner* (tuatara.syntax:tree-node-name node))))
        (tuatara.syntax:node-ancestry syntax position (1+ position))))

(defun prose-ready-p (buffer)
  "True when PROSE-P can tell for BUFFER now: an Org buffer, one with no
syntax tree, or one whose syntax tree is up to date."
  (or (typep (buffer-major-mode buffer) 'org-mode)
      (null (tuatara.syntax:buffer-syntax buffer))
      (and (ready-syntax buffer) t)))

(defun prose-p (buffer position)
  "True when the octet POSITION of BUFFER is in prose: in an Org buffer as its
parse tells; in another mode of text (PROSE-BUFFER-P) outside the code,
tables, links and maths its syntax tree names, and never in a line's link or
code span not closed yet (HALF-TYPED-P); anywhere in one with no syntax
tree, where a backquote or a bracket marks nothing; in a programming
language only inside a comment. NIL where a syntax tree is needed and is not
ready (PROSE-READY-P)."
  (cond ((typep (buffer-major-mode buffer) 'org-mode) (org-prose-p buffer position))
        ((prose-buffer-p buffer)
         (or (null (tuatara.syntax:buffer-syntax buffer))
             (let ((syntax (ready-syntax buffer)))
               (and syntax
                    (not (laid-out-node-p syntax position))
                    (not (half-typed-p (line-before buffer position)))))))
        (t (let ((syntax (ready-syntax buffer)))
             (and syntax (eq (tuatara.syntax:text-kind-around syntax position) :comment))))))

(defun prose-test (buffer)
  "A function telling, as PROSE-P does, whether an octet position of BUFFER is
in prose, for positions asked in order from the first: an Org buffer's parse
read once for all of them."
  (if (typep (buffer-major-mode buffer) 'org-mode)
      (let* ((parse (org-parse-now buffer))
             (text (org-parse-text parse))
             (ranges (org-buffer-laid-out-ranges buffer (org-parse-tree parse) text)))
        (lambda (position)
          (org-text-prose-p ranges text (org-parse-char parse position))))
      (lambda (position) (prose-p buffer position))))
