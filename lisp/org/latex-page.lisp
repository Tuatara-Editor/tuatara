;;;; lisp/org/latex-page.lisp --- The page, the type and the lengths of the LaTeX the exports write.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What the settings of an :EXPORT: drawer (export-settings.lisp) are in LaTeX, a
;;;; length, a size of type, pages turned sideways, columns, and how many characters
;;;; go across the page a template sets.

(in-package #:tuatara.defaults)

(defun org-latex-font-command (value)
  "The LaTeX for the size of type VALUE names (*ORG-FONT-SIZES*), a
LaTeX size command as written (\\small) taken as it is; NIL for none."
  (cond ((or (null value) (string= value "")) nil)
        ((char= (char value 0) #\\) value)
        (t (second (assoc value *org-font-sizes* :test #'string-equal)))))

(defun org-latex-length (value)
  "VALUE, a share of the page (30%) or a length (5cm; a number alone points),
as a LaTeX length, or a share of one of LaTeX's widths as written
\(0.5\\textwidth); NIL for none, and for anything else, said after the export."
  (multiple-value-bind (n unit) (setting-length value)
    (cond ((null value) nil)
          ((eq unit :share) (format nil "~,3f\\linewidth" (/ n 100)))
          (n (format nil "~a~(~a~)" (points-text n) unit))
          ((cl-ppcre:scan "^[0-9]*\\.?[0-9]*\\\\(?:linewidth|textwidth|columnwidth|textheight|baselineskip)$" value)
           value)
          (t (export-note "~a is no length (6pt, 1em, 1cm, 30%); left out" value)))))

(defvar *org-latex-turned* nil
  "True while what is written is on pages turned sideways already: a page
setting within it turns nothing again.")

(defun org-latex-with-page (node out writer)
  "Call WRITER with OUT, on pages turned sideways (*ORG-LATEX-LANDSCAPE*) when NODE's run of them
\(ORG-PAGE-RUN) is on such pages, begun and ended where the run is; within
pages turned already, as they are."
  (multiple-value-bind (page begins ends) (org-page-run node)
    (if (or (null page) *org-latex-turned*)
        (funcall writer out)
        (progn
          (when begins (format out "~&\\begin{tuataralandscape}~%"))
          (let ((*org-latex-turned* t)) (funcall writer out))
          (when ends (format out "~&\\end{tuataralandscape}~%"))))))

(defun latex-template-body-in-columns-p (template)
  "True when the LaTeX TEMPLATE puts the note's text, {{{body}}}, in columns
\(within \\begin{multicols}), as one made from a two-column Word document does."
  (let ((at (search "{{{body}}}" template)))
    (and at
         (> (count-substring "\\begin{multicols}" template :end at)
            (count-substring "\\end{multicols}" template :end at)))))

(defparameter *latex-paper-widths*
  '(("a3paper" . 297) ("a4paper" . 210) ("a5paper" . 148) ("a6paper" . 105) ("b5paper" . 176)
    ("letterpaper" . 2159/10) ("legalpaper" . 2159/10) ("executivepaper" . 18415/100))
  "The width in millimetres of each paper size a geometry option names.")

(defun latex-length-millimetres (value)
  "VALUE, a length as written in a template (28mm, 1.5cm, 1in, 12pt), in
millimetres; NIL for anything else."
  (multiple-value-bind (n unit) (setting-length value)
    (and n (case unit
             (:mm n) (:cm (* 10 n)) (:in (* 254/10 n)) (:pt (* 3515/10000 n))))))

(defun latex-template-text-characters (template)
  "About how many characters of the normal size go across the text of the
page the LaTeX TEMPLATE sets with its geometry package (a paper size or
paperwidth, and the margins left and right, margin or hmargin, or
textwidth), as the enhanced export's own A4 page, 154 mm across, has
*ORG-LATEX-TEXT-CHARACTERS*; NIL when the template says too little to know."
  (let ((options (nth-value 1 (cl-ppcre:scan-to-strings "\\\\usepackage\\[([^\\]]*)\\]\\{geometry\\}" template))))
    (when options
      (let ((given '()))
        (dolist (option (cl-ppcre:split "\\s*,\\s*" (string-trim '(#\Space #\Newline) (aref options 0))))
          (let ((at (position #\= option)))
            (push (if at
                      (cons (string-trim " " (subseq option 0 at)) (string-trim " {}" (subseq option (1+ at))))
                      (cons (string-trim " " option) t))
                  given)))
        (flet ((value (&rest keys)
                 (loop for key in keys
                       for found = (cdr (assoc key given :test #'string=))
                       when (stringp found) return found)))
          (let* ((paper (or (let ((w (value "paperwidth"))) (and w (latex-length-millimetres w)))
                            (loop for (name . width) in *latex-paper-widths*
                                  when (assoc name given :test #'string=) return width)))
                 (text (let ((w (value "textwidth" "width"))) (and w (latex-length-millimetres w))))
                 (left (let ((m (value "left" "lmargin" "inner" "margin" "hmargin")))
                         (and m (latex-length-millimetres m))))
                 (right (let ((m (value "right" "rmargin" "outer" "margin" "hmargin")))
                          (and m (latex-length-millimetres m))))
                 (width (or text (and paper left right (- paper left right)))))
            (and width (plusp width)
                 (max 30 (round (* *org-latex-text-characters* width) 154)))))))))

(defun latex-line-stretch (spacing)
  "The stretch LaTeX's \\linespread takes for the SPACING between lines a word
processor counts (1 single, 1.5, 2 double), as setspace's one and a half
and double spacing have it."
  (if (<= spacing 3/2)
      (+ 1 (* (- spacing 1) 0.426))
      (+ 1.213 (* (- spacing 3/2) 0.81))))

(defun org-latex-with-settings (node out writer)
  "Call WRITER with a stream, NODE's LaTeX written to it, and write that to OUT
in what NODE's settings for any element say (ORG-EXPORT-SETTING): indent, its
font, the space between its lines and its columns."
  (let ((indent (org-latex-length (org-export-setting node "indent")))
        (font (let ((size (org-latex-font-command (org-export-setting node "font")))
                    (spacing (export-line-spacing node)))
                (if spacing
                    (format nil "~@[~a~]\\linespread{~,3f}\\selectfont" size (latex-line-stretch spacing))
                    size)))
        (columns (export-columns node)))
    (if (not (or indent font columns))
        (funcall writer out)
        (let ((inner (let ((*org-latex-in-columns* (or *org-latex-in-columns* (and columns t))))
                       (with-output-to-string (s) (funcall writer s)))))
          (when indent (format out "\\begin{list}{}{\\setlength{\\leftmargin}{~a}}\\item\\relax~%" indent))
          (when font (format out "{~a~%" font))
          (when columns (format out "\\begin{multicols}{~d}~%" columns))
          (write-string inner out)
          (when columns (format out "\\end{multicols}~%"))
          (when font (format out "\\par}~%"))
          (when indent (format out "\\end{list}~%"))))))
