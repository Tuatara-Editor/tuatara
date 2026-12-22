;;;; lisp/modes/markdown-links.lisp --- Following the links of a Markdown file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-c C-o and RET in NORMAL state follow the link point is on: to a heading of
;;;; the file, an address in the desktop's program, or a file. A heading is found
;;;; with the table of contents' reading of the text (lisp/org/toc.lisp).

(in-package #:tuatara.defaults)

(defparameter *markdown-link-title-re*
  (cl-ppcre:create-scanner
   "\\s+(?:\"[^\"\\\\]*(?:\\\\.[^\"\\\\]*)*\"|'[^'\\\\]*(?:\\\\.[^'\\\\]*)*'|\\([^()]*\\))\\s*\\)")
  "The title a Markdown link may have after its target, in double or single
quotes or in parentheses, and the parenthesis that ends the link.")

(defun markdown-closing (text start end open close)
  "Where in TEXT, from START below END, the character CLOSE stands that ends
what an OPEN before START began, the pairs of them between passed over and one
after a backslash a plain character; NIL when it is not ended there."
  (loop with depth = 0
        for i = start then (1+ i)
        while (< i end)
        do (let ((c (char text i)))
             (cond ((char= c #\\) (incf i))
                   ((char= c open) (incf depth))
                   ((char/= c close))
                   ((zerop depth) (return i))
                   (t (decf depth))))))

(defun markdown-link-target (text start end)
  "The target of the Markdown link of TEXT whose parenthesis is opened just
before START, read no further than END, and where the link ends; NIL when it
does not end there. The target is written between < and >, or as it is, its
parentheses in pairs or after a backslash; a title after it is no part of it."
  (let* ((from (or (position #\Space text :start start :end end :test #'char/=) end))
         (bracketed (and (< from end) (char= (char text from) #\<)
                         (markdown-closing text (1+ from) end #\< #\>)))
         (close (markdown-closing text (if bracketed (1+ bracketed) from) end #\( #\))))
    (multiple-value-bind (title title-end)
        (cl-ppcre:scan *markdown-link-title-re* text :start (if bracketed (1+ bracketed) from) :end end)
      (let ((to (if (and title (or (null close) (< title close))) title close)))
        (when to
          (values (if bracketed
                      (subseq text (1+ from) bracketed)
                      (cl-ppcre:regex-replace-all "\\\\([()])" (string-right-trim " " (subseq text from to)) "\\1"))
                  (if (eql to title) title-end (1+ close))))))))

(defun markdown-link-at (text position)
  "The Markdown link of TEXT holding the character POSITION, [label](target
\"title\") or a picture's, ![label](target), as two values: its label and its
target, each as it reads, without what the form needs (\\=\\[ is [, <a b> is
a b); NIL when there is none there. Brackets in the label stand in pairs or
after a backslash. Only the line is looked at, at most *TOC-LONGEST-LINE*
characters of it."
  (let* ((start (string-line-start text position))
         (end (min (string-line-end text position) (+ start *toc-longest-line*))))
    (loop with from = start
          for open = (position #\[ text :start from :end end)
          while (and open (<= (max start (1- open)) position))
          do (let ((close (and (not (and (< (1+ open) end) (char= (char text (1+ open)) #\^)))  ; a footnote
                               (markdown-closing text (1+ open) end #\[ #\]))))
               (setf from (1+ open))
               (when (and close (< (1+ close) end) (char= (char text (1+ close)) #\())
                 (multiple-value-bind (target link-end) (markdown-link-target text (+ close 2) end)
                   (when target
                     (when (and (< position link-end)
                                (or (<= open position) (and (= position (1- open)) (char= (char text position) #\!))))
                       (return (values (cl-ppcre:regex-replace-all "\\\\([\\[\\]\\\\])" (subseq text (1+ open) close)
                                                                   "\\1")
                                       target)))
                     (setf from link-end))))))))

(defun markdown-heading-named (text label)
  "The character of the Markdown TEXT where the first heading whose title is
LABEL begins (#s, a space, then LABEL), the case and the spaces about them
aside; NIL when none is, and for an empty LABEL."
  (let ((view (toc-markdown-view text)) (start 0) (n (length text))
        (label (string-trim " " label)))
    (when (plusp (length label))
      (loop while (< start n)
            do (let ((end (or (position #\Newline view :start start) n)))
                 (when (and (< start end) (char= (char view start) #\*))
                   (let ((title (string-trim " " (string-left-trim "*" (subseq view start end)))))
                     (when (string-equal label title) (return start))))
                 (setf start (1+ end)))))))

(defun markdown-follow-link (buffer)
  "Follow the Markdown link point is on in BUFFER: to the heading of this file
#an-anchor (a table of contents's) leads to, else one titled as its label; to
a web or mail address in the desktop's program, after asking; to a file,
visited, safely when BUFFER's own file was opened safely. True when point is
on a link."
  (let* ((point (tuatara.buffer:buffer-point buffer))
         (start (tuatara.buffer:buffer-line-start buffer point))
         (line (buffer-line-head buffer point (* 4 *toc-longest-line*)))
         (column (and (<= (- point start) (tuatara.text:string-octet-length line))
                      (length (tuatara.buffer:buffer-string buffer :start start :end point)))))
    (multiple-value-bind (label target) (and column (markdown-link-at line column))
      (when target
        (cond ((uiop:string-prefix-p "#" target)
               (let* ((parse (org-text-now buffer))
                      (text (org-parse-text parse))
                      (at (or (toc-target-position text target :markdown t) (markdown-heading-named text label))))
                 (if at
                     (org-goto-char parse at)
                     (message "No heading here for ~a" target))))
              ((open-address-p target) (open-address target))
              ;; a file's name as written in an address, My%20Notes.md for "My Notes.md"
              (t (let ((name (tuatara.io:percent-decoded
                              (subseq target 0 (or (position #\# target) (length target))))))
                   ;; a NUL (%00) would end the name where the system reads it, leading to another file
                   (if (or (string= name "") (find-if (lambda (c) (tuatara.text:control-code-p (char-code c))) name))
                       (message "The link leads nowhere")
                       (let ((path (tuatara.io:native
                                    (tuatara.io:expand-path name :directory (buffer-directory buffer)))))
                         (when (remote-link-agreed-p path)
                           (visit-path path :safe (tuatara.io:safe-visit-p buffer))))))))
        t))))

(define-command markdown-follow-link-at-point ()
  "Follow the Markdown link point is on (\\`C-c C-o', and \\`RET' in NORMAL state): to
the heading a table of contents's link (#an-anchor) leads to, a web or mail
address in the desktop's program after asking, or a file, visited (safely
from a file opened safely)."
  (unless (markdown-follow-link (current-buffer))
    (message "No link here")))

(defun markdown-follow-link-for-return (buffer)
  "For \\`RET' in NORMAL state: follow the Markdown link point is on, when
BUFFER is in Markdown mode; true when it did."
  (and (toc-markdown-p buffer) (markdown-follow-link buffer)))

(defun install-markdown-links ()
  "Bind Markdown's keys for links: \\`C-c C-o' follows the one point is on, and
\\`RET' in NORMAL state does too."
  (define-key (mode-keymap 'markdown-mode) "C-c C-o" 'markdown-follow-link-at-point)
  (pushnew 'markdown-follow-link-for-return *enter-dwim-functions*))
