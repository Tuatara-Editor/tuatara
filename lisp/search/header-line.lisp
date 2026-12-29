;;;; lisp/search/header-line.lisp --- The first line of a file of records as its header, and that line kept at the top.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Whether the first line of a file of records is a header, which the search
;;;; filters always show and no command deletes, and whether the windows keep it
;;;; at their top as the rest scrolls under it (the display's header line).

(in-package #:tuatara.defaults)

(defun list-header-line (window)
  "Header line function: the first line of WINDOW's buffer, its header, as the
window shows its text, scrolled as far to the side, coloured as it is below
\(by column in a CSV) and with what the window shows in place of its text
\(TUATARA.DISPLAY:BUFFER-REPLACEMENTS: a CSV's padded columns), its spans as
the second value."
  (let* ((buffer (tuatara.display:window-buffer window))
         (margin (tuatara.display:window-margin window))
         (rope (tuatara.buffer:buffer-text buffer))
         (rows (tuatara.display:layout rope 0
                                       (max 1 (- (tuatara.display:window-width window) margin)) 1
                                       :hscroll (if (tuatara.display:window-wraps-p window)
                                                    0
                                                    (tuatara.display:window-hscroll window))
                                       :tab-width (tuatara.display:tab-width-of buffer)
                                       :crlf (buffer-crlf-p buffer)
                                       :hidden (and (tuatara.display:buffer-replacements-p buffer)
                                                    (tuatara.display:buffer-replacements
                                                     buffer 0 (tuatara.text:rope-line-end rope 0))))))
    (if (zerop (length rows))
        (values "" nil)
        (let ((row (aref (apply #'tuatara.display:apply-highlights
                                rows (mode-syntax-highlights (buffer-major-mode buffer) buffer rows))
                         0)))
          (values (concatenate 'string (spaces margin) (tuatara.display:row-string row))
                  (mapcar (lambda (span) (list (+ margin (first span)) (+ margin (second span)) (third span)))
                          (tuatara.display:row-spans row)))))))

(defun set-header-lock (buffer on)
  "Keep BUFFER's first line at the top of its windows when ON is true, else
let it scroll away with the rest."
  (setf (tuatara.display:buffer-header-line buffer) (and on 'list-header-line)))

(define-command list-toggle-header-lock ()
  "Keep the first line of a file of records, its header, at the top of the
window as the rest scrolls under it, coloured as it is below; the same again
lets it scroll away; with a count, kept when it is positive, let go when it
is zero or less. A CSV's first line is its header; in a log and the other
files of records \\[list-toggle-header] makes it one first.
*LIST-HEADER-LOCK* keeps a header there wherever there is one."
  (let ((buffer (current-buffer)))
    (cond ((not (records-file-p buffer)) (say-not-records 'list-toggle-header-lock))
          ((not (list-header-p buffer))
           (message "No header: \\[list-toggle-header] makes the first line one"))
          (t (let ((on (switched-by-count (tuatara.display:buffer-header-line buffer))))
               (set-header-lock buffer on)
               (message "Header ~:[scrolls with the rest~;kept at the top~]" on))))))

(define-command list-toggle-header ()
  "Take the first line of a file of records as its header, or as a record like
the rest; the same again switches back; with a count, a header when it is
positive, a record when it is zero or less. A header is always shown by search
filters and never deleted by \\[list-keep-records] and \\[list-delete-records],
and its words name the columns offered; a record is filtered with the rest, the
columns offered by their numbers but where the file's kind names them. A CSV's
first line is its header unless *CSV-HEADER* is NIL; a log's, a JSON Lines
file's and the others' is a record. Filters set are worked out again at once."
  (let ((buffer (current-buffer)))
    (if (not (records-file-p buffer))
        (say-not-records 'list-toggle-header)
        (let ((on (switched-by-count (list-header-p buffer)))
              (filtering (list-filtering buffer)))
          (setf (tuatara.buffer:buffer-local buffer :list-header) on)
          (set-header-lock buffer (and on (or *list-header-lock* (tuatara.display:buffer-header-line buffer))))
          (when (and filtering (list-filtering-lines filtering))
            (setf (list-filtering-lines filtering) (if on 1 0)
                  (list-filtering-source filtering) nil)
            (refilter buffer))
          (message "First line ~:[a record like the rest~;the header, always shown~]" on)))))
