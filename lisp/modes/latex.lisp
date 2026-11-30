;;;; lisp/modes/latex.lisp --- LaTeX environments: C-c C-e opens one, C-c ] closes one.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Both commands read the text as it stands, with no syntax tree: an environment
;;;; is a \begin{NAME} not yet matched by an \end{NAME}, % starts a comment, and
;;;; \% is a percent sign. The scan for an open one runs back from point in
;;;; chunks that double in size, so a nearby one costs a few kilobytes and a file
;;;; with none is read up to *TEXT-SCAN-LIMIT* and no further. Where verbatim
;;;; text lies is found by one pass forward over the octets, kept with the
;;;; buffer and read on only past the first change.

(in-package #:tuatara.defaults)

(defparameter *latex-common-environments*
  '("itemize" "enumerate" "description" "figure" "table" "tabular" "equation" "align" "center" "quote" "verbatim"
    "minipage" "abstract")
  "The environments offered by LATEX-INSERT-ENVIRONMENT after those the
buffer already uses.")

(defparameter *latex-environment-reach* (* 256 1024)
  "The most octets either side of point looked through for the names of the
environments a buffer uses.")

(defvar *latex-last-environment* nil
  "The name of the environment last given to LATEX-INSERT-ENVIRONMENT, or NIL.")

(defparameter *latex-environment-scanner*
  (cl-ppcre:create-scanner "\\\\[\\\\%]|%[^\\n]*|\\\\(begin|end)\\{([^{}\\n]*)\\}")
  "Matches what the scan for environments reads: an escaped backslash or
percent sign, a comment, or \\begin{NAME} and \\end{NAME} (the word and the
name as groups).")

(defparameter *latex-skipped-environments* '("verbatim" "verbatim*" "lstlisting" "minted" "comment" "Verbatim")
  "The environments of a LaTeX file whose text is never read for formulas or for
environments.")

(defun latex-environment-marks (buffer start end)
  "The \\begin and \\end commands of BUFFER between octets START and END, outside
comments and the text of verbatim environments (*LATEX-SKIPPED-ENVIRONMENTS*),
as a list of (BEGINNING OCTET NAME) in text order: BEGINNING true for \\begin,
OCTET where the command starts. START is the start of a line, or the end of a
verbatim environment, never inside a comment. A verbatim environment that ends
before END is left out whole; one that does not end there is given as open,
and what follows it is not read."
  (let* ((text (tuatara.buffer:buffer-string buffer :start start :end end))
         (marks '()) (at 0) (octet-at (tuatara.text:make-octet-counter text start)))
    (loop
      (multiple-value-bind (match-start match-end starts ends)
          (cl-ppcre:scan *latex-environment-scanner* text :start at)
        (unless match-start (return))
        (setf at (max match-end (1+ match-start)))
        (when (aref starts 0)
          (let* ((beginning (char= #\b (char text (aref starts 0))))
                 (name (subseq text (aref starts 1) (aref ends 1)))
                 (verbatim (and beginning (member name *latex-skipped-environments* :test #'string=)))
                 (closing (and verbatim (search (format nil "\\end{~a}" name) text :start2 match-end))))
            (cond ((and verbatim closing)
                   (setf at (+ closing (length name) 6)))
                  (t
                   (push (list beginning (funcall octet-at match-start) name) marks)
                   (when verbatim (return))))))))
    (nreverse marks)))

(defparameter *latex-skipped-window* (* 256 1024)
  "How many octets of a LaTeX file LATEX-READ-SKIPPED reads at a time.")

(defun latex-read-skipped (rope from to spans)
  "Read ROPE from FROM, a line start or the end of a verbatim environment,
below TO for the environments whose text is not read
\(*LATEX-SKIPPED-ENVIRONMENTS*), outside comments, adding each to SPANS as
LATEX-SKIPPED-SPANS keeps them; the last span of SPANS still open is read on
for its \\end first. Return where reading stopped: TO, or before it when
\\`C-g' was typed meanwhile. Octets are read in windows of
*LATEX-SKIPPED-WINDOW*, no string made: linear in the octets read."
  (let* ((window (make-array (min *latex-skipped-window* (max 1024 (- to from))) :element-type '(unsigned-byte 8)))
         (names (mapcar (lambda (name)
                          (list name
                                (format nil "\\begin{~a}" name)
                                (tuatara.text:string-octets (format nil "\\end{~a}" name))))
                        *latex-skipped-environments*))
         (last (and (plusp (fill-pointer spans)) (aref spans (1- (fill-pointer spans)))))
         (open (and last (null (second last)) last))
         (comment nil)
         (p from))
    (declare (type (simple-array (unsigned-byte 8) (*)) window) (type fixnum p))
    (loop while (< p to)
          do (let* ((end (min to (+ p (length window))))
                    (n (- end p))
                    ;; past STOP a command may run on into the next window: read again from there
                    (stop (if (= end to) n (- n 64)))
                    (i 0))
               (declare (type fixnum n stop i))
               (tuatara.text:rope-copy-into rope p end window 0)
               (loop while (< i stop)
                     do (cond (open
                               (let* ((needle (third (assoc (third open) names :test #'string=)))
                                      (found (tuatara.text:octets-search needle window :start i :end n)))
                                 (cond (found (setf i (+ found (length needle))
                                                    (second open) (+ p i)
                                                    open nil))
                                       (t (setf i (if (= end to) n (max i (- n (length needle)))))
                                          (return)))))
                              (comment
                               (let ((newline (position 10 window :start i :end n)))
                                 (if newline
                                     (setf comment nil i (1+ newline))
                                     (setf i n))))
                              (t
                               (let ((at (loop for j of-type fixnum from i below stop
                                                 when (let ((octet (aref window j))) (or (= octet 92) (= octet 37)))
                                                   return j)))
                                 (cond ((null at) (setf i stop))
                                       ((= (aref window at) 37) (setf comment t i (1+ at)))
                                       ((and (< (1+ at) n) (member (aref window (1+ at)) '(92 37)))
                                        (setf i (+ at 2)))
                                       (t (let ((name (find-if (lambda (name)
                                                                 (tuatara.text:octets-at-p window (second name) at))
                                                               names)))
                                            (cond (name
                                                   (setf open (list (+ p at) nil (first name))
                                                         i (+ at (length (second name))))
                                                   (vector-push-extend open spans))
                                                  (t (setf i (1+ at)))))))))))
               (setf p (+ p i))
               (when (and (< p to) *editor* (pending-quit-p *editor*))
                 (return))))
    p))

(defun latex-skipped-spans (buffer position)
  "The environments of BUFFER whose text is not read
\(*LATEX-SKIPPED-ENVIRONMENTS*) found before POSITION, and maybe after, as a
vector of (BEGIN END NAME) in text order: BEGIN the octet where its \\begin
starts, END the octet after its \\end, NIL while none was found. Kept with the
buffer and read on (LATEX-READ-SKIPPED) only from the line where reading
stopped or where the text was first changed since (UNCHANGED-BEFORE), so that
only the first use reads the text up to POSITION. Refused when \\`C-g' stops
the reading, what was read kept."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (kept (tuatara.buffer:buffer-local buffer 'latex-skipped-spans))
         (low (and kept (if (eq (first kept) version) most-positive-fixnum (unchanged-before (first kept) version)))))
    (unless low
      (setf kept (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-spans)
                       (list version 0 (make-array 16 :adjustable t :fill-pointer 0)))
            low most-positive-fixnum))
    (let ((spans (third kept)))
      (flet ((cut (at)
               ;; forget what was read from the line of AT on: the spans begun there, and the end of one going on
               (let ((line (tuatara.buffer:buffer-line-start buffer (min at (tuatara.buffer:buffer-size buffer)))))
                 (when (< line (second kept))
                   (loop while (and (plusp (fill-pointer spans))
                                    (>= (first (aref spans (1- (fill-pointer spans)))) line))
                         do (vector-pop spans))
                   (let ((last (and (plusp (fill-pointer spans)) (aref spans (1- (fill-pointer spans))))))
                     (when (and last (second last) (> (second last) line))
                       (setf (second last) nil)))
                   (setf (second kept) line)))))
        (cut low)
        (setf (first kept) version)
        (when (< (second kept) position)
          (cut (second kept))
          (let ((stopped (latex-read-skipped (tuatara.buffer:buffer-text buffer) (second kept) position spans)))
            (setf (second kept) stopped)
            (when (< stopped position)
              (refuse "Stopped looking for verbatim text")))))
      spans)))

(defun latex-open-environment (buffer position)
  "The environment still open at POSITION of BUFFER: the name and the octet
where the \\begin of the nearest \\begin not yet closed before POSITION starts,
as two values; NIL when each one is closed. Refused when none is found within
*TEXT-SCAN-LIMIT* octets. The text of an environment of
*LATEX-SKIPPED-ENVIRONMENTS* counts for nothing, however far back it begins
\(LATEX-SKIPPED-SPANS), and POSITION inside one has that one open."
  (let* ((spans (latex-skipped-spans buffer position))
         ;; the spans beginning before POSITION
         (count (let ((low 0) (high (fill-pointer spans)))
                  (loop while (< low high)
                        do (let ((middle (floor (+ low high) 2)))
                             (if (< (first (aref spans middle)) position)
                                 (setf low (1+ middle))
                                 (setf high middle))))
                  low))
         (inside (and (plusp count)
                      (let ((span (aref spans (1- count))))
                        (and (or (null (second span)) (> (second span) position)) span)))))
    (when inside
      (return-from latex-open-environment (values (third inside) (first inside))))
    (let ((end position)
          (limit (max 0 (- position *text-scan-limit*)))
          (width (* 64 1024))
          (depth 0)
          (k count))
      (loop
        (let ((start (tuatara.buffer:buffer-line-start buffer (max limit (- end width))))
              (marks '()))
          ;; the marks of the stretch, read in the stretches between the spans it holds, the last first
          (loop with high = end with j = k
                do (loop while (and (plusp j) (>= (first (aref spans (1- j))) high)) do (decf j))
                   (let* ((span (and (plusp j) (aref spans (1- j))))
                          (low (if (and span (> (second span) start)) (second span) start)))
                     (when (< low high)
                       (setf marks (nconc marks (reverse (latex-environment-marks buffer low high)))))
                     (if (and span (> (second span) start))
                         (setf high (first span))
                         (return))))
          (dolist (mark marks)
            (destructuring-bind (beginning octet name) mark
              (cond ((not beginning) (incf depth))
                    ((plusp depth) (decf depth))
                    (t (return-from latex-open-environment (values name octet))))))
          (loop while (and (plusp k) (>= (first (aref spans (1- k))) start)) do (decf k))
          (setf end start)
          (cond ((zerop start) (return nil))
                ((<= start limit) (refuse "No open environment within ~a" (scan-limit-words)))
                (t (setf width (* 2 width)))))))))

(defun latex-environments-used (buffer position)
  "The names of the environments BUFFER uses near POSITION, the most used first."
  (let* ((size (tuatara.buffer:buffer-size buffer))
         (start (tuatara.buffer:buffer-line-start buffer (max 0 (- position *latex-environment-reach*))))
         (end (tuatara.buffer:buffer-line-end buffer (min size (+ position *latex-environment-reach*))))
         (counts '()))
    (loop for (beginning nil name) in (latex-environment-marks buffer start end)
          when (and beginning (plusp (length name)))
            do (incf (cdr (or (assoc name counts :test #'string=) (car (push (cons name 0) counts))))))
    (mapcar #'car (stable-sort (nreverse counts) #'> :key #'cdr))))

(defun insert-lines-alone (buffer lines)
  "Put LINES, strings, in BUFFER at point each on a line of its own and return
the octet where the first starts and the octet after the last. On a line
holding only blanks they replace the blanks; elsewhere the line is split at
point, so that no text of it shares a line with them. Point is left after them."
  (flet ((text-between-p (start end)
           (not (tuatara.text:blank-text-p (tuatara.buffer:buffer-string buffer :start start :end end)))))
    (let* ((point (tuatara.buffer:buffer-point buffer))
           (line-start (tuatara.buffer:buffer-line-start buffer point))
           (line-end (tuatara.buffer:buffer-line-end buffer point))
           (blank (not (text-between-p line-start line-end)))
           (newline (tuatara.buffer:buffer-newline buffer))
           (before (and (not blank) (text-between-p line-start point)))
           (after (and (not blank) (text-between-p point line-end)))
           (text (format nil "~{~a~}" (loop for (line . more) on lines collect line when more collect newline)))
           (from (if blank line-start point))
           (first (+ from (if before (length newline) 0)))
           (end (+ first (length (tuatara.text:string-octets text)))))
      (tuatara.buffer:buffer-edit
       buffer (vector (tuatara.text:make-edit
                       from (if blank line-end point)
                       (tuatara.text:string-octets
                        (concatenate 'string (if before newline "") text (if after newline ""))))))
      (setf (tuatara.buffer:buffer-point buffer) end)
      (values first end))))

(defun latex-environment-name (buffer)
  "Ask for the name of an environment, the one used last offered first, then
those BUFFER uses, then the usual ones; the name typed, or refused when empty
or holding braces."
  (let* ((used (latex-environments-used buffer (tuatara.buffer:buffer-point buffer)))
         (names (remove-duplicates (append (and *latex-last-environment* (list *latex-last-environment*))
                                           used *latex-common-environments*)
                                   :test #'string= :from-end t))
         (name (string-trim " " (completing-read
                                 "Environment: "
                                 (mapcar (lambda (name)
                                           (make-candidate name :annotation (and (member name used :test #'string=)
                                                                                 "used here")))
                                         names)
                                 :keep-order t :default *latex-last-environment*))))
    (when (or (zerop (length name)) (find-if (lambda (char) (find char "{}%")) name)
              (find-if (lambda (char) (member char '(#\Newline #\Return))) name))
      (refuse "Not a name for an environment"))
    (setf *latex-last-environment* name)))

(defun latex-wrap-region (buffer begin end)
  "Put the lines the selection of BUFFER touches between the lines BEGIN and
END, indent them as the mode does, end the selection and leave point at the
end of the line END."
  (multiple-value-bind (start stop) (tuatara.buffer:buffer-region buffer)
    (let* ((newline (tuatara.buffer:buffer-newline buffer))
           (from (tuatara.buffer:buffer-line-start buffer start))
           (to (tuatara.buffer:buffer-line-end buffer (range-last-place buffer start stop)))
           (end-line (+ 2 (tuatara.buffer:buffer-line-number buffer to))))
      (tuatara.buffer:buffer-edit
       buffer (vector (tuatara.text:make-edit from from
                                              (tuatara.text:string-octets (concatenate 'string begin newline)))
                      (tuatara.text:make-edit to to
                                              (tuatara.text:string-octets (concatenate 'string newline end)))))
      (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)
      (let ((last (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line buffer end-line))))
        (indent-lines buffer from last :blank-lines t)
        (goto (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line buffer end-line)))))))

(define-command latex-insert-environment ()
  "Ask for the name of an environment and write its \\begin{NAME} and
\\end{NAME} on lines of their own, indented as the mode indents them, with point
on an empty line between. Names already used in the buffer are offered after
the last one given, then the usual ones (itemize, enumerate, figure, table,
equation, align and more); any other name can be typed. With the selection
active the lines it touches are put between them instead.
\\<latex-mode>\\[latex-insert-environment] in LaTeX buffers; the environment
still open is closed by \\[latex-close-environment]."
  (let* ((b (current-buffer))
         (name (latex-environment-name b))
         (begin (format nil "\\begin{~a}" name))
         (end (format nil "\\end{~a}" name)))
    (if (tuatara.buffer:buffer-mark-active-p b)
        (latex-wrap-region b begin end)
        (multiple-value-bind (first stop) (insert-lines-alone b (list begin "" end))
          (let ((line (tuatara.buffer:buffer-line-number b first)))
            (indent-lines b first stop :blank-lines t)
            (goto (tuatara.buffer:buffer-line-end b (tuatara.buffer:buffer-goto-line b (1+ line)))))))))

(define-command latex-close-environment ()
  "Write \\end{NAME} for the nearest \\begin{NAME} before point that no
\\end{NAME} closes yet, on a line of its own when the line has text, indented
as that \\begin is. Comments and the text of verbatim environments do not
count. It says so when every environment before point is closed.
\\<latex-mode>\\[latex-close-environment] in LaTeX buffers;
\\[latex-insert-environment] opens one."
  (let ((b (current-buffer)))
    (multiple-value-bind (name octet) (latex-open-environment b (tuatara.buffer:buffer-point b))
      (unless name (refuse "Every environment before point is closed"))
      (let* ((line (tuatara.buffer:buffer-line-start b octet))
             (indent (tuatara.buffer:buffer-string b :start line :end (+ line (line-indentation b line)))))
        (insert-lines-alone b (list (format nil "~a\\end{~a}" indent name)))))))

(defun install-latex ()
  "Give LaTeX buffers their keys: \\`C-c C-e' opens an environment and \\`C-c ]'
closes the open one; their commands work there alone."
  (commands-for-mode 'latex-mode "LaTeX buffers" 'latex-insert-environment 'latex-close-environment)
  (let ((map (mode-keymap 'latex-mode)))
    (define-key map "C-c C-e" 'latex-insert-environment)
    (define-key map "C-c ]" 'latex-close-environment)))

;;; Formulas shown as pictures

(defparameter *latex-math-environments*
  '("equation" "equation*" "align" "align*" "gather" "gather*" "multline" "multline*" "flalign" "flalign*"
    "alignat" "alignat*" "eqnarray" "eqnarray*" "displaymath" "math")
  "The environments of a LaTeX file shown as pictures, as formulas
\(\\[inline-pictures-mode]).")

(defparameter *latex-paragraph-reach* 65536
  "The most octets before and after a stretch of a LaTeX file looked through
for the blank line its paragraph begins or ends at, when finding its
formulas: a formula never goes past one.")

(defun latex-preamble (buffer)
  "Where BUFFER's body begins, after \\begin{document}, and the LaTeX of its
preamble, what is between its \\documentclass line and that, as two values;
0 and NIL for a file without \\begin{document} (a part another file takes
in), or one further than *LATEX-ENVIRONMENT-REACH* from the start. Kept
while the text up to the body is unchanged (UNCHANGED-BEFORE): typing in the
body reads it no more."
  (let ((version (tuatara.buffer:buffer-version buffer))
        (kept (tuatara.buffer:buffer-local buffer 'latex-preamble)))
    (when (and kept (not (eq (car kept) version))
               (let ((low (unchanged-before (car kept) version)))
                 (and low (>= low (if (plusp (second kept)) (second kept) *latex-environment-reach*)))))
      (setf (car kept) version))
    (unless (and kept (eq (car kept) version))
      (let* ((text (tuatara.buffer:buffer-string
                    buffer :end (tuatara.text:rope-char-start
                                 (tuatara.buffer:buffer-text buffer)
                                 (min (tuatara.buffer:buffer-size buffer) *latex-environment-reach*))))
             (begin (cl-ppcre:scan "(?m)^[^%\\n]*?\\\\begin\\{document\\}" text))
             (body (and begin (search "\\begin{document}" text :start2 begin)))
             (class (and body (cl-ppcre:scan "(?m)^[^%\\n]*?\\\\documentclass" text :end body)))
             (after-class (if class (or (position #\Newline text :start class) body) 0)))
        (setf kept (setf (tuatara.buffer:buffer-local buffer 'latex-preamble)
                         (list version
                               (if body (tuatara.text:string-octet-length text :end (+ body 16)) 0)
                               (and body (string-trim '(#\Newline) (subseq text (min after-class body) body))))))))
    (values (second kept) (third kept))))

(defun text-at-p (text position prefix &optional (limit (length text)))
  "True when TEXT holds the string PREFIX at POSITION, ending by LIMIT."
  (let ((end (+ position (length prefix))))
    (and (<= end limit) (string= prefix text :start2 position :end2 end))))

(defun latex-formula-end (text from close limit)
  "Where the formula of TEXT that begins at FROM ends, after its CLOSE (a
delimiter, or \\end{NAME}), its escaped characters and comments stepped
over; NIL when it does not end by LIMIT."
  (loop with i = from
        while (< i limit)
        do (let ((c (char text i)))
             (cond ((and (char= c #\\) (< (1+ i) limit) (find (char text (1+ i)) "\\%$"))
                    (if (and (string= close "$") (char= (char text (1+ i)) #\$))
                        (incf i 2)
                        (if (text-at-p text i close limit)
                            (return (+ i (length close)))
                            (incf i 2))))
                   ((char= c #\%)
                    (setf i (or (position #\Newline text :start i :end limit) limit)))
                   ((text-at-p text i close limit)
                    (return (+ i (length close))))
                   (t (incf i))))))

(defparameter *latex-opener-scanner*
  (cl-ppcre:create-scanner "\\\\[\\\\%$]|%|\\$\\$?|\\\\[\\[(]|\\\\begin\\{([^}]*)\\}")
  "Matches what the search for formulas stops at: an escaped backslash, percent
sign or dollar, a comment, $ or $$, \\[ or \\(, and \\begin{NAME} (the name as
group).")

(defun latex-opener (text start end name-start name-end)
  "What the match of *LATEX-OPENER-SCANNER* in TEXT from START to END begins, as
two values: how many characters its opener takes and what closes it, as
LATEX-FORMULA-END takes it; :COMMENT or :SKIP in place of the number for a
comment, or an environment whose text is not read (*LATEX-SKIPPED-ENVIRONMENTS*);
NIL for no formula, and the place to go on from as a third value."
  (let ((name (and name-start (subseq text name-start name-end))))
    (case (char text start)
      (#\% (values :comment nil))
      (#\$ (if (= 2 (- end start)) (values 2 "$$") (values 1 "$")))
      (t (case (char text (1+ start))
           (#\[ (values 2 "\\]"))
           (#\( (values 2 "\\)"))
           (#\b (cond ((member name *latex-math-environments* :test #'string=)
                       (values (- end start) (format nil "\\end{~a}" name)))
                      ((member name *latex-skipped-environments* :test #'string=)
                       (values :skip (format nil "\\end{~a}" name)))
                      (t (values nil nil (+ start 2)))))
           (t (values nil nil end)))))))

(defun latex-formulas (buffer start end)
  "The formulas BUFFER, a LaTeX file, shows as pictures among its lines (an
INLINE-PICTURE's source a FORMULA) that begin from octet START below END, in
order, and true as a second value: in its body (after \\begin{document},
LATEX-PREAMBLE), outside comments and the environments of
*LATEX-SKIPPED-ENVIRONMENTS*, those in $, $$, \\(, \\[ and the environments of
*LATEX-MATH-ENVIRONMENTS*; one alone on its lines centred on rows of its own,
any other in the columns it stands in. Drawn with the file's preamble, or
*FORMULA-PREAMBLE* when it has none. The text is read from the paragraph
START is in to the end of that of END, a formula never going past a blank
line."
  (multiple-value-bind (body preamble) (latex-preamble buffer)
    (let* ((size (tuatara.buffer:buffer-size buffer))
           (from (max body (tuatara.buffer:buffer-line-start buffer (min start size))))
           (preamble (or preamble *formula-preamble*))
           (found '()))
      (when (< from (min end size))
        (let* ((head-start (tuatara.buffer:buffer-line-start buffer (max body (- from *latex-paragraph-reach*))))
               (head (tuatara.buffer:buffer-string buffer :start head-start :end from))
               (blank (cl-ppcre:all-matches "\\n[ \\t]*\\n" head))
               (top (if blank
                        (- from (tuatara.text:string-octet-length head :start (second (last blank 2))))
                        head-start))
               ;; read to the end of END's line, then on to the end of its paragraph
               (middle (tuatara.buffer:buffer-line-end buffer (min end size)))
               (part (tuatara.buffer:buffer-string buffer :start top :end middle))
               (tail-end (tuatara.buffer:buffer-line-end buffer (min size (+ middle *latex-paragraph-reach*))))
               (text (concatenate 'string part (tuatara.buffer:buffer-string buffer :start middle :end tail-end)))
               (stop (or (cl-ppcre:scan "\\n[ \\t]*\\n" text :start (length part)) (length text)))
               (byte-at (tuatara.text:make-octet-counter text top)))
          ;; a formula ends before the paragraph it begins in does (LIMIT, worked out once a paragraph), and a
          ;; closer not found there is not looked for again in that paragraph (ABSENT): one pass a paragraph
          (loop with i = 0 and blank-start = -1 and limit = 0 and absent = '()
                while (< i stop)
                do (multiple-value-bind (match-start match-end starts ends)
                       (cl-ppcre:scan *latex-opener-scanner* text :start i :end stop)
                     (unless match-start (return))
                     (multiple-value-bind (open close go-on)
                         (latex-opener text match-start match-end
                                       (and starts (aref starts 0)) (and ends (aref ends 0)))
                       (setf i (or go-on match-end))
                       (cond ((eq open :comment)
                              (setf i (or (position #\Newline text :start match-start) (length text))))
                             ((eq open :skip)
                              (setf i (or (let ((at (search close text :start2 match-start)))
                                            (and at (+ at (length close))))
                                          (length text))))
                             (open
                              (when (>= match-start blank-start)
                                (multiple-value-bind (from to) (cl-ppcre:scan "\\n[ \\t]*\\n" text :start match-start)
                                  (setf blank-start (or from (length text))
                                        limit (if to (1- to) (length text))
                                        absent '())))
                              (let ((after (and (not (member close absent :test #'string=))
                                                (latex-formula-end text (+ match-start open) close limit))))
                                (if (null after)
                                    (progn (pushnew close absent :test #'string=)
                                           (setf i (+ match-start open)))
                                    (let* ((line (1+ (or (position #\Newline text :end match-start :from-end t) -1)))
                                           (line-end (or (position #\Newline text :start after) (length text)))
                                           (display (and (not (string= close "$")) (not (string= close "\\)"))
                                                         (tuatara.text:blank-text-p text line match-start)
                                                         (tuatara.text:blank-text-p text after line-end)))
                                           (begin (if display line match-start))
                                           (begin-octet (funcall byte-at begin)))
                                      (when (and (<= start begin-octet) (< begin-octet end))
                                        (push (make-inline-picture
                                               begin-octet (funcall byte-at (if display line-end after))
                                               (make-formula (subseq text match-start after) preamble
                                                             :inline (not display))
                                               :align (if display :center :left))
                                              found))
                                      (setf i after)))))))))))
      (values (nreverse found) t))))

(defmethod mode-enter ((mode latex-mode) buffer)
  "Have BUFFER show its formulas as pictures while \\[inline-pictures-mode]
is on there (LATEX-FORMULAS)."
  (call-next-method)
  (show-inline-pictures buffer 'latex-formulas))

(defmethod mode-exit ((mode latex-mode) buffer)
  "Let go of the formulas BUFFER showed as pictures."
  (forget-inline-pictures buffer)
  (call-next-method))
