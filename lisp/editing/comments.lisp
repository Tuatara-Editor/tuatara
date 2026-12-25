;;;; lisp/editing/comments.lisp --- Lines commented and uncommented, and comments at the ends of lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; toggle-comment-lines-ret comments the lines of the region, or the line
;;;; point is on and then goes to the next, or uncomments them when they all
;;;; are, with the language's marker at their smallest indentation, as
;;;; Emacs's comment-line. comment-dwim (M-;) does that with a region; on a
;;;; line with a comment it goes into it, on a blank line it begins one, and
;;;; after code it puts one at the line's end, at *comment-column*.

(in-package #:tuatara.defaults)

(define-setting *comment-column* 40
  "The column a comment at the end of a line of code goes to: where
\\[comment-dwim] begins one, and, in Lisp, where indenting puts a line holding
only a comment begun with one semicolon.
- a whole number, 0 or more: the column. 40 as standard."
  :values (integer 0 *))

(defun line-bounds (buffer start end)
  "The starts of the lines from the one holding START to the one ending the
range START below END (a range ending at a line's start leaves that line
out), and the offset after the last one's text, as two values."
  (let* ((first (tuatara.buffer:buffer-line-start buffer start))
         (last (tuatara.buffer:buffer-line-start buffer (range-last-place buffer start end))))
    (values (loop for line = first then (next-line-start buffer line)
                  while (<= line last)
                  collect line
                  until (>= (tuatara.buffer:buffer-line-end buffer line) (tuatara.buffer:buffer-size buffer)))
            (tuatara.buffer:buffer-line-end buffer last))))

(defun lines-with-text (buffer start end)
  "The lines of BUFFER from the one holding START to the one ending the range
below END that are not blank, each (LINE . INDENT): the octet the line starts
at and the octets of blanks it begins with."
  (let ((texts '()))
    (dolist (line (line-bounds buffer start end) (nreverse texts))
      (multiple-value-bind (indent blank) (line-indentation buffer line)
        (unless blank (push (cons line indent) texts))))))

(defun block-comment-lines (buffer start end opener closer)
  "Comment the whole lines of BUFFER from the one holding START to the one
ending the range below END each between OPENER and CLOSER (<!-- and --> in
HTML), a space inside each, or uncomment them when every line with text is so
commented; the openers line up at the smallest indentation among them, blank
lines are left alone. One undoable edit. Returns :COMMENTED or :UNCOMMENTED,
NIL when there is no text."
  (let ((texts (lines-with-text buffer start end))
        (rope (tuatara.buffer:buffer-text buffer)))
    (flet ((text-of (entry)
             ;; the line's text from its indentation, trailing blanks left out
             (string-right-trim '(#\Space #\Tab)
                                (tuatara.text:rope-string
                                 rope :start (+ (car entry) (cdr entry))
                                 :end (tuatara.buffer:buffer-line-end buffer (car entry)))))
           (octets (string) (tuatara.text:string-octet-length string)))
      (when texts
        (if (every (lambda (entry)
                     (let ((text (text-of entry)))
                       (and (>= (length text) (+ (length opener) (length closer)))
                            (string= opener text :end2 (length opener))
                            (string= closer text :start2 (- (length text) (length closer))))))
                   texts)
            (let ((edits '()))
              (dolist (entry texts)
                (let* ((text (text-of entry))
                       (at (+ (car entry) (cdr entry)))
                       (inner-start (+ (length opener) (if (and (> (length text) (length opener))
                                                                (char= (char text (length opener)) #\Space))
                                                           1 0)))
                       (inner-end (- (length text) (length closer)
                                     (if (and (> (- (length text) (length closer)) inner-start)
                                              (char= (char text (- (length text) (length closer) 1)) #\Space))
                                         1 0))))
                  (push (tuatara.text:make-edit at (+ at (octets (subseq text 0 inner-start)))) edits)
                  (push (tuatara.text:make-edit (+ at (octets (subseq text 0 inner-end))) (+ at (octets text))) edits)))
              (tuatara.buffer:buffer-edit buffer (coerce (nreverse edits) 'simple-vector))
              :uncommented)
            (let* ((tab-width (buffer-tab-width buffer))
                   (column (reduce #'min texts
                                   :key (lambda (entry) (nth-value 2 (line-indentation buffer (car entry))))))
                   (before (tuatara.text:string-octets (concatenate 'string opener " ")))
                   (after (tuatara.text:string-octets (concatenate 'string " " closer)))
                   (edits '()))
              (dolist (entry texts)
                (let ((at (let ((blanks (tuatara.text:rope-octets rope :start (car entry)
                                                                       :end (+ (car entry) (cdr entry)))))
                            (+ (car entry) (octet-at-column blanks 0 (length blanks) column tab-width))))
                      (stop (+ (car entry) (cdr entry) (octets (text-of entry)))))
                  (push (tuatara.text:make-edit at at before) edits)
                  (push (tuatara.text:make-edit stop stop after) edits)))
              (tuatara.buffer:buffer-edit buffer (coerce (nreverse edits) 'simple-vector))
              :commented))))))

(defun comment-line-facts (octets start end marker tab-width)
  "Three values for the line in OCTETS from START below END: how many octets
of blanks it begins with, or NIL when it has nothing else; whether MARKER
\(octets) follows them; and the column they reach, a tab to the next stop of
TAB-WIDTH (BLANKS-REACH)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets marker) (type fixnum start end tab-width))
  (multiple-value-bind (i column) (blanks-reach octets start end tab-width)
    (declare (type fixnum i))
    (if (= i end)
        (values nil nil nil)
        (values (- i start)
                (and (<= (+ i (length marker)) end)
                     (loop for k of-type fixnum from 0 below (length marker)
                           always (= (aref marker k) (aref octets (+ i k)))))
                column))))

(defun octet-at-column (octets start end column tab-width)
  "Where in OCTETS, from START below END, a line's leading blanks first reach
COLUMN, a tab to the next stop of TAB-WIDTH: the octet the blanks before it
fill to that column, or after the tab that passes it (BLANKS-REACH)."
  (values (blanks-reach octets start end tab-width column)))

(defun comment-marker-end (octets start end marker)
  "Where uncommenting a line takes the comment away to: from START, the index
in OCTETS of a line's comment marker, past the run of MARKER's characters (a
string) and one space after them, short of END."
  (let ((p start))
    (loop while (and (< p end) (find (code-char (aref octets p)) marker)) do (incf p))
    (when (and (< p end) (= 32 (aref octets p))) (incf p))
    p))

(defun comment-job-report (commenting)
  "A job's REPORT for commenting lines in the background, or uncommenting them unless COMMENTING."
  (lambda (job status changes seconds kept)
    (declare (ignore job))
    (case status
      (:done (format nil "~:[Uncommented~;Commented~] ~:d line~:p ~a"
                     commenting changes (job-done-words seconds kept)))
      (:none "No line with text to comment"))))

(defun comment-lines-facts (rope low high halt crlf marker tab-width)
  "What commenting the lines of ROPE from LOW below HIGH, octets at line
starts, needs to know, as two values: the smallest column their text starts
at among those with text (NIL when none has), and true when some of them is
not commented with MARKER (octets) yet. The lines are read on the pool when
there are many (REWRITE-PIECES-FOR), CRLF true for lines ending in a carriage
return and a newline, a tab counting to the next stop of TAB-WIDTH; HALT, a
function of none, or NIL, stops the reading once it answers true."
  (let ((found (tuatara.runtime:run-tasks
                (map 'simple-vector
                     (lambda (piece)
                       (lambda ()
                         (let ((least nil) (all t))
                           (map-piece-lines
                            (lambda (line)
                              (multiple-value-bind (octets at end) (slice-octets line)
                                (multiple-value-bind (indent marked column)
                                    (comment-line-facts octets at end marker tab-width)
                                  (when indent
                                    (setf least (if least (min least column) column))
                                    (unless marked (setf all nil))))))
                            rope (rewrite-piece-start piece) (rewrite-piece-end piece) crlf halt)
                           (cons least all))))
                     (rewrite-pieces-for rope low high))
                :parallelism (max 1 (- (tuatara.runtime:cpu-count) 2)))))
    (let ((column (loop for (least . nil) across found
                        when least collect least into columns
                        finally (return (and columns (reduce #'min columns))))))
      (values column
              (and column (notevery (lambda (entry) (or (null (car entry)) (cdr entry))) found))))))

(defun comment-line-change (function line marker marker-octets insert column tab-width)
  "Call FUNCTION with the change commenting or uncommenting the line of LINE,
a LINE-SLICE, makes, as START-LINE-JOB's per-line functions do: with INSERT,
octets, those put in where the line's blanks reach COLUMN, a tab counting to
the next stop of TAB-WIDTH; without, MARKER's characters (MARKER-OCTETS
after the blanks) and the space after them taken away. A blank line is left
as it is."
  (multiple-value-bind (octets at end) (slice-octets line)
    (let ((indent (comment-line-facts octets at end marker-octets tab-width))
          (start (line-slice-start line)))
      (when indent
        (if insert
            (let ((from (+ start (- (octet-at-column octets at end column tab-width) at))))
              (funcall function from from insert))
            (funcall function (+ start indent)
                     (+ start (- (comment-marker-end octets (+ at indent) end marker) at))
                     (load-time-value (make-array 0 :element-type '(unsigned-byte 8)))))))))

(defun comment-or-uncomment-lines (buffer start end)
  "Comment the whole lines of BUFFER from the one holding START to the one
ending the range below END, or uncomment them when every line with text is
commented. Commenting puts the language's marker and a space at the smallest
indentation among them, as a column, lining the markers up, and leaves blank
lines alone. Uncommenting takes away the run of marker characters and the
space after it. A language whose comments have an end (HTML's <!-- -->) has
each line so enclosed. One undoable edit, made at once or, past
*REWRITE-THRESHOLD* octets, in the background (CHANGE-LINES-FITTING), the
lines read once to learn which and their smallest indentation, then written.
Returns :COMMENTED, :UNCOMMENTED, :BACKGROUND or :QUEUED for work gone to the
background, :TOO-LARGE when refused, :BLANK when the lines have no text, or NIL
when the language has no comments (COMMENT-LINES-SAID says the last two)."
  (multiple-value-bind (marker insert opener closer) (mode-comment-style (buffer-major-mode buffer))
    (cond
      ((null marker)
       (and opener
            (if (too-large-here-p start end "Commenting")
                :too-large
                (or (block-comment-lines buffer start end opener closer) :blank))))
      (t
       (check-writable buffer)
       (let* ((marker-octets (tuatara.text:string-octets marker))
              (insert-octets (tuatara.text:string-octets (concatenate 'string insert " ")))
              (tab-width (buffer-tab-width buffer))
              (column nil) (commenting nil)
              (done (change-lines-fitting
                     buffer (tuatara.buffer:buffer-line-start buffer start)
                     (tuatara.buffer:buffer-line-end buffer (range-last-place buffer start end))
                     (constantly
                      (lambda (function line)
                        (when column
                          (comment-line-change function line marker marker-octets
                                               (and commenting insert-octets) column tab-width))))
                     :prepare (lambda (rope low high halt ends)
                                (declare (ignore ends))
                                (multiple-value-setq (column commenting)
                                  (comment-lines-facts rope low high halt (buffer-crlf-p buffer) marker-octets
                                                       tab-width)))
                     :doing "Commenting" :what "Commenting or uncommenting the lines"
                     :verb "comment the lines" :leaves "the lines are as they were"
                     :report (lambda (job status changes seconds kept)
                               (funcall (comment-job-report commenting) job status changes seconds kept))
                     :announce "Commenting or uncommenting the lines")))
         (case done
           (:done (cond ((null column) :blank) (commenting :commented) (t :uncommented)))
           (:queued :queued)
           ((nil) :too-large)
           (t :background)))))))

(defun comment-lines-said (result)
  "Say why nothing was done when RESULT, what COMMENT-OR-UNCOMMENT-LINES
returned, says so: the mode has no comment syntax, or the lines no text (that
they were too large to change was said when they were refused). True when the
lines were changed, or are being changed in the background."
  (case result
    ((nil) (message "No comment syntax is defined") nil)
    (:blank (message "No line with text to comment") nil)
    (:too-large nil)
    (t t)))

(defun comment-region-lines (buffer start end)
  "Comment the lines of BUFFER from START to END, or uncomment them when they
all are, and let go of the region; say so when nothing was done
\(COMMENT-LINES-SAID)."
  (comment-lines-said (comment-or-uncomment-lines buffer start end))
  (setf (tuatara.buffer:buffer-mark-active-p buffer) nil))

(define-command toggle-comment-lines-ret ()
  "Comment the lines the region touches, or the line point is on, then going
to the next line, or uncomment them when they are all commented; it has no
key of its own. It puts the language's marker (;; in Lisp, // in Rust, # in
shell scripts) at their smallest indentation or, where a comment has an end
\(/* */ in CSS), each line between the two. A count comments as many lines,
no further than the end of the buffer, or of the part shown when it is
narrowed. To have \\`C-z C' or C in NORMAL state move on as this does, in
your init file:
  (bind-key \"C-z C\" 'toggle-comment-lines-ret)
  (bind-key \"C\" 'toggle-comment-lines-ret :map :normal)"
  (let* ((b (current-buffer))
         (region (selected-region b)))
    (if region
        ;; the line the region ends on is one of them, though it ends at its start
        (comment-region-lines b (first region) (tuatara.buffer:buffer-line-end b (second region)))
        (let* ((n (max 1 (prefix)))
               (end (tuatara.buffer:buffer-end b))
               (start (tuatara.buffer:buffer-line-start b (point)))
               ;; as many lines as there are, of the part shown of a narrowed buffer
               (last (loop with p = start repeat (1- n)
                           do (let ((next (next-line-start b p)))
                                (if (< next end) (setf p next) (return p)))
                           finally (return p))))
          ;; to the end of the last line, so that the line is one of them; that line followed through the change
          (let ((anchor (tuatara.text:make-anchor (tuatara.buffer:buffer-version b) last :bias :before)))
            (when (comment-lines-said (comment-or-uncomment-lines b start (tuatara.buffer:buffer-line-end b last)))
              (let* ((end (tuatara.buffer:buffer-end b))
                     (last (tuatara.text:anchor-position anchor (tuatara.buffer:buffer-version b)))
                     (after (next-line-start b (min end last))))
                (goto (min after end)))))))))

(defun end-of-line-comment-at (buffer line line-start marker)
  "Where the comment that MARKER begins on LINE, the text of BUFFER's line
starting at LINE-START, starts, as two values, the octet of BUFFER and the
character of LINE, or NIL: MARKER at the line's start or after white space,
and not inside a string as the syntax tree says when one is ready."
  (let ((syntax (ready-syntax buffer)))
    (loop for i = (search marker line) then (search marker line :start2 (1+ i))
          while i
          do (when (or (zerop i) (space-or-tab-char-p (char line (1- i))))
               (let ((at (+ line-start (tuatara.text:string-octet-length line :end i))))
                 (unless (and syntax (eq :string (tuatara.syntax:text-kind-around syntax at)))
                   (return (values at i))))))))

(defun begin-line-comment (buffer line line-start line-end opener closer)
  "Begin a comment with OPENER at the end of LINE, the text of BUFFER's line
from LINE-START to LINE-END, point in it: on a blank line right there, after
code at *COMMENT-COLUMN*, or a space on when the code goes past it. CLOSER, when
the language has one, goes after point."
  (check-writable buffer)
  (let* ((blank (blank-text-p line))
         (at (if blank
                 line-end
                 (+ line-start (tuatara.text:string-octet-length (string-right-trim '(#\Space #\Tab) line)))))
         (column (tuatara.display:buffer-screen-column buffer at))
         (gap (cond (blank "")
                    ((< column *comment-column*) (indentation-text buffer *comment-column* :from column))
                    (t " ")))
         (text (format nil "~a~a " gap opener)))
    (tuatara.buffer:buffer-replace buffer at line-end (format nil "~a~@[ ~a~]" text closer))
    (goto (+ at (tuatara.text:string-octet-length text)))))

(define-command comment-dwim ()
  "Comment what suits where point is (\\`M-;'): with a region, its lines, or
uncomment them when they all are, a region ending at a line's start leaving
that line out (\\[toggle-comment-lines-ret] takes it in); on a line with a
comment, go into it; on a blank line, begin a comment; after code, begin one
at the line's end, at *COMMENT-COLUMN*. Refused on a line of more than
*TEXT-SCAN-LIMIT* octets."
  (let* ((b (current-buffer))
         (mode (buffer-major-mode b))
         (region (selected-region b)))
    (if region
        (comment-region-lines b (first region) (second region))
        (multiple-value-bind (marker insert opener closer) (mode-comment-style mode)
          (let* ((start-marker (or marker opener))
                 (p (point))
                 (line-start (tuatara.buffer:buffer-line-start b p))
                 (line-end (tuatara.buffer:buffer-line-end b p)))
            (cond
              ((null start-marker) (message "No comment syntax is defined"))
              ((> (- line-end line-start) *text-scan-limit*)
               (refuse "The line is longer than ~a: no comment is looked for or made on it" (scan-limit-words)))
              (t
               (let ((line (tuatara.buffer:buffer-string b :start line-start :end line-end)))
                 (multiple-value-bind (at index) (end-of-line-comment-at b line line-start start-marker)
                   (if at
                       ;; into the comment there, after its marker and a space
                       (let* ((after (or (position-if-not (lambda (c) (find c start-marker)) line :start index)
                                         (length line)))
                              (text (if (and (< after (length line)) (char= (char line after) #\Space))
                                        (1+ after)
                                        after)))
                         (goto (+ at (tuatara.text:string-octet-length line :start index :end text))))
                       (begin-line-comment b line line-start line-end
                                           (if (blank-text-p line) (or insert opener) start-marker) closer)))))))))))
