;;;; test/prose.lisp --- Where prose is written: Org's parse, text with no syntax tree, lines half typed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test prose
  :description "Prose told from what is not: in an Org note its paragraphs and headlines, not its source blocks, tables, links or code; in plain text everywhere; never in a link or code span not closed yet; asked one place at a time or many in order alike.")

(defun prose-at (mode text mark)
  "Whether the place of MARK, the first character of it in TEXT, is prose in a
buffer in MODE holding TEXT, asked by PROSE-P and by PROSE-TEST, as two values."
  (let ((b (tuatara.buffer:make-buffer "*prose*" :text text)))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode b mode)
           (let ((tuatara.syntax:*syntax-wait* 5)) (tuatara.defaults::ready-syntax b))
           (let ((at (tuatara.text:string-octet-length text :end (search mark text))))
             (values (tuatara.defaults::prose-p b at)
                     (funcall (tuatara.defaults::prose-test b) at))))
      (tuatara.buffer:kill-buffer b))))

(define-test (prose org-notes)
  (let ((note (format nil "* Héading one~%Prose here.~%#+begin_src sh~%echo code~%#+end_src~%| table cell |~%See [[https://example.org][a link]] and ~~code~~ then more.~%")))
    (dolist (place '(("Héading" t) ("Prose" t) ("echo" nil) ("table" nil) ("https" nil) ("code~" nil) ("then" t)))
      (multiple-value-bind (one many) (prose-at 'tuatara.defaults::org-mode note (first place))
        (is eq (second place) (and one t) "~a" (first place))
        (is eq (second place) (and many t) "~a, in order" (first place))))))

(define-test (prose plain-text)
  ;; text with no syntax tree is prose throughout
  (true (prose-at 'tuatara.defaults::text-mode (format nil "Some words.~%More words.") "More"))
  (true (prose-at 'tuatara.defaults::fundamental-mode "Run `ls a." "a.")))

(define-test (prose half-typed)
  (true (tuatara.defaults::half-typed-p "Run ~ls -l." :org t))
  (true (tuatara.defaults::half-typed-p "=a.b." :org t))
  (true (tuatara.defaults::half-typed-p "See [[https://a.b/c."))
  (false (tuatara.defaults::half-typed-p "So a = b." :org t))
  (false (tuatara.defaults::half-typed-p "Run ~ls~ now." :org t))
  ;; Org's marks say nothing in another language
  (false (tuatara.defaults::half-typed-p "It takes ~5 minutes. the"))
  (true (prose-at 'tuatara.defaults::markdown-mode "It takes about ~5 minutes. the next" "next")))

(define-test (prose special-blocks-are-prose)
  ;; a block of a name of your own (#+begin_note) holds prose to fill and to check the spelling of,
  ;; an example block neither
  (let* ((note (format nil "#+begin_note~%Words in a note.~%#+end_note~%#+begin_example~%kept as it is~%#+end_example~%#+begin_quote~%Quoted words.~%#+end_quote~%"))
         (b (tuatara.buffer:make-buffer "*special-blocks*" :text note)))
    (dolist (place '(("Words" t) ("kept" nil) ("Quoted" t)))
      (is eq (second place) (and (prose-at 'tuatara.defaults::org-mode note (first place)) t) "~a" (first place)))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode b 'tuatara.defaults::org-mode)
           (dolist (place '(("Words" nil) ("kept" t) ("Quoted" nil)))
             (is eq (second place)
                 (and (tuatara.defaults::mode-verbatim-line-p (tuatara.defaults::buffer-major-mode b) b
                                                              (search (first place) note)) t)
                 "~a filled" (first place))))
      (tuatara.buffer:kill-buffer b))))

(define-test (prose laid-out-names-matched)
  ;; every part of a document that is not prose is named by the pattern, the last one too
  (dolist (name '("code" "fence" "metadata" "html_block"))
    (true (cl-ppcre:scan (format nil "^(?:~a)$" tuatara.defaults::*laid-out-node-names*) name) "~a" name)))

(define-test (prose org-unclosed-prose-block-is-prose)
  ;; a quote block not closed before the next headline is prose, as it is at the end of the text
  (flet ((ranges (text) (tuatara.defaults::org-laid-out-ranges (tuatara.defaults::org-parse text) text)))
    (is equalp #() (ranges (format nil "#+begin_quote~%words~%* Next~%")))
    (is equalp #() (ranges (format nil "#+begin_quote~%words~%")))
    (is equalp (vector (cons 0 20)) (ranges (format nil "#+begin_src sh~%echo~%* Next~%")))))

(define-test (prose org-laid-out-ranges-asked-by-halves)
  ;; whether a place is laid out is found by halves among the ranges, nested ones made one
  (let ((ranges (vector (cons 0 10) (cons 20 30) (cons 40 50))))
    (true (tuatara.defaults::within-ranges-p ranges 5))
    (false (tuatara.defaults::within-ranges-p ranges 10))
    (false (tuatara.defaults::within-ranges-p ranges 15))
    (true (tuatara.defaults::within-ranges-p ranges 49))
    (false (tuatara.defaults::within-ranges-p ranges 60))
    (false (tuatara.defaults::within-ranges-p #() 0)))
  (let* ((text (with-output-to-string (s) (dotimes (i 20000) (format s "[[a~d]] ~~c~d~~ " i i))))
         (ranges (tuatara.defaults::org-laid-out-ranges (tuatara.defaults::org-parse text) text))
         (start (monotonic-seconds)))
    (true (simple-vector-p ranges))
    (dotimes (i 20000) (tuatara.defaults::within-ranges-p ranges (- (length text) 2)))
    (true (< (- (monotonic-seconds) start) 1/2))))
