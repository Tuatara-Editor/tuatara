;;;; lisp/modes/org.lisp --- Org files: the mode, ahead of Tuatara's own Org implementation.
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

(defmethod mode-unfilled-line-p ((mode org-mode) text)
  "A headline, a keyword or comment line (#+, # ), a table's line, a drawer's
or a property's, a fixed-width line (: ), a planning or clock line."
  (and (cl-ppcre:scan "^(?:\\*+(?:\\s|$)|\\s*(?:#\\+|#(?:\\s|$)|\\||:|(?:SCHEDULED|DEADLINE|CLOSED|CLOCK):))" text) t))

