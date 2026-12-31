;;;; lisp/modes/base.lisp --- The base modes: text, programming, special.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-major-mode text-mode fundamental-mode
  "Prose and plain text: the parent of the modes for written and tabular text."
  :extensions ("txt" "text"))

(define-major-mode prog-mode fundamental-mode
  "Programming languages: the parent of the modes for code, where filling
\(\\[fill-paragraph]) fills comments, not the code around them."
  :lighter "Prog")

(define-major-mode lisp-family-mode prog-mode
  "Lisp and the languages of its family: the parent of their modes. Hyphens
join the words of their names, and their headings are comments of three
semicolons or more and top-level forms."
  :lighter "Lisp family" :interactive nil)

(define-major-mode special-mode fundamental-mode
  "Read-only buffers made by commands, such as help and lists. Letters are the
buffer's own keys first; modal editing adds NORMAL state's keys that move, select and
copy (\\<support>\\[backward-char] \\[next-line] \\[previous-line] \\[forward-char],
\\[forward-word] \\[backward-word], \\[beginning-of-buffer], \\`g e',
\\[end-of-buffer], \\[start-selection], \\[select-lines], \\[copy-selection-or-char]
and the rest) and the \\`SPC' leader."
  :modal-class :support :lighter "Special" :interactive nil)

;;; Colouring by major mode

(defvar *colouring-rules* '()
  "The colouring styles set-colouring has given major modes and every buffer:
each (MODE STYLE LEVEL), MODE a major mode's name or T for every buffer, STYLE
:RICH, :SPARSE or :NONE, LEVEL the sparse style's level or NIL.")

(defun colouring-rule (mode)
  "The style and the sparse level set-colouring gives major mode MODE (an
instance, or NIL for text in no mode of its own), as two values: those given
the nearest mode it is made from, else those given every buffer; else rich,
and level 3."
  (let ((rule (or (mode-setting mode *colouring-rules*) (cdr (assoc t *colouring-rules*)))))
    (values (or (first rule) :rich) (or (second rule) 3))))

(defgeneric mode-link-search (mode buffer search)
  (:documentation "Go to what SEARCH, the part after :: of a link to a file
\([[file:notes.org::A heading]]), names in BUFFER, that file visited in
major mode MODE; true when it is found, or looked for in the background, what
comes of it said then. A text is searched as an Org link
searches it; an image's view shows the picture inside it a search of
picture 2 names."))

(define-setting *list-header-lock* nil
  "Whether the header of a file of records stays at the top of the window as
the rest scrolls under it, wherever there is one: a CSV's first line, a
log's once \\[list-toggle-header] makes it a header.
\\[list-toggle-header-lock] does it for one buffer.
- t: it stays.
- nil: it scrolls with the rest, as standard."
  :values boolean)
