;;;; lisp/modes/org.lisp --- Org files: the mode, what entering and leaving it does.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-major-mode org-mode text-mode
  "Org documents: outlines, notes, tasks and literate programs, in Org's
syntax, with headlines folded with TAB and S-TAB and moved with M-arrows, TODO
states, tags, timestamps, scheduling and deadlines for the agenda, checkboxes,
tables and their formulas, links, the clock, dynamic blocks and source blocks
to tangle; \\[describe-bindings] lists its keys."
  :lighter "Org" :comment "#" :extensions ("org")
  ;; past what Org's own readers take (the agenda, the clock table): a larger file opens in text mode
  :largest-file *org-file-read-limit*)

(defmethod mode-enter ((mode org-mode) buffer)
  "Show BUFFER as its #+STARTUP: lines say: folded or open, indented or not,
the drawers and notes of its tasks folded (*ORG-FOLD-METADATA*)."
  (call-next-method)
  (let ((options (ignoring-errors-reported ("reading the startup options of ~a" (tuatara.buffer:buffer-name buffer))
                   (org-startup-options buffer))))
    (ignoring-errors-reported ("folding the drawers of ~a" (tuatara.buffer:buffer-name buffer))
      (org-startup-metadata buffer options))
    (ignoring-errors-reported ("folding ~a as it opens" (tuatara.buffer:buffer-name buffer))
      (org-startup-visibility buffer options))
    (ignoring-errors-reported ("indenting ~a as it opens" (tuatara.buffer:buffer-name buffer))
      (org-startup-indentation buffer options))
    (ignoring-errors-reported ("showing the pictures of ~a" (tuatara.buffer:buffer-name buffer))
      (org-startup-pictures buffer options))))

(defparameter *org-mode-locals*
  '(:line-scale-function :line-prefix-function :folds :inline-pictures-function :row-pictures-function
    :tall-lines-function :line-float-function :float-before-function :inline-pictures inline-picture-blocks
    org-indent org-links-literal org-state org-parts org-fresh-returns org-hidden org-hidden-anchors
    org-src-colours org-colours org-laid-out-ranges org-formula-preamble org-global-view
    org-save-again)
  "The buffer-locals Org mode gives a buffer, each let go of as it leaves the
mode: its view (indentation, signs, folds, large headlines, pictures), its
parse and its parts, and what is kept from them.")

(defmethod mode-exit ((mode org-mode) buffer)
  "Let go of the view Org mode gave BUFFER and of its parse
\(*ORG-MODE-LOCALS*), so that the mode that follows shows the text as it is
and the parse is not kept."
  (dolist (local *org-mode-locals*)
    (setf (tuatara.buffer:buffer-local buffer local) nil))
  (tuatara.display:remove-replacements buffer :mode)
  (call-next-method))

(defmethod mode-unfilled-line-p ((mode org-mode) text)
  "A headline, a keyword or comment line (#+, # ), a table's line, a drawer's
or a property's, a fixed-width line (: ), a planning or clock line."
  (and (cl-ppcre:scan "^(?:\\*+(?:\\s|$)|\\s*(?:#\\+|#(?:\\s|$)|\\||:|(?:SCHEDULED|DEADLINE|CLOSED|CLOCK):))" text) t))
