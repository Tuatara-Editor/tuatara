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

(defun latex-text-marks (buffer start end)
  "The \\begin and \\end commands of BUFFER between octets START and END,
outside comments, as LATEX-ENVIRONMENT-MARKS gives them, the text there
holding no verbatim environment."
  (let* ((text (tuatara.buffer:buffer-string buffer :start start :end end))
         (marks '()) (at 0) (octet-at (tuatara.text:make-octet-counter text start)))
    (loop
      (multiple-value-bind (match-start match-end starts ends)
          (cl-ppcre:scan *latex-environment-scanner* text :start at)
        (unless match-start (return))
        (setf at (max match-end (1+ match-start)))
        (when (aref starts 0)
          (push (list (char= #\b (char text (aref starts 0))) (funcall octet-at match-start)
                      (subseq text (aref starts 1) (aref ends 1)))
                marks))))
    (nreverse marks)))

(defun latex-environment-marks (buffer spans start end)
  "The \\begin and \\end commands of BUFFER between octets START and END, outside
comments and the text of verbatim environments, SPANS as LATEX-SKIPPED-SPANS
gives them, as a list of (BEGINNING OCTET NAME) in text order: BEGINNING true
for \\begin, OCTET where the command starts. START is the start of a line, or
the end of a verbatim environment, never inside a comment. Only the text
between the verbatim environments is read."
  (let ((marks '())
        (low start)
        (k (latex-spans-before spans start))
        (around (latex-span-at spans start)))
    (when around
      (if (and (second around) (< (second around) end))
          (setf low (second around))
          (return-from latex-environment-marks '())))
    (loop
      (let* ((span (and (< k (fill-pointer spans)) (< (first (aref spans k)) end) (aref spans k)))
             (high (if span (first span) end)))
        (when (< low high)
          (setf marks (nconc marks (latex-text-marks buffer low high))))
        (if (and span (second span) (< (second span) end))
            (setf low (second span) k (1+ k))
            (return marks))))))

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
                                                                 (tuatara.text:octets-at-p window (second name) at n))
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

(defparameter *latex-skipped-at-once* (* 4 1024 1024)
  "The most octets of a LaTeX file LATEX-SKIPPED-SPANS reads for verbatim text
on the thread asking; more are read in the background.")

(defun latex-skipped-spans (buffer position)
  "The environments of BUFFER whose text is not read
\(*LATEX-SKIPPED-ENVIRONMENTS*) found before POSITION, and maybe after, as a
vector of (BEGIN END NAME) in text order: BEGIN the octet where its \\begin
starts, END the octet after its \\end, NIL while none was found. Kept with the
buffer and read on (LATEX-READ-SKIPPED) only from the line where reading
stopped or where the text was first changed since (UNCHANGED-BEFORE), so that
only the first use reads the text up to POSITION. What was read past the
changes is kept, moved with the text, once the changed lines read again end
outside every span as they did before. More than
*LATEX-SKIPPED-AT-ONCE* octets still to read are read in the background, to
the text's end (LATEX-READ-SKIPPED-LATER): NIL until that is done, with that
job as a second value. Refused when \\`C-g' stops the reading, what was read
kept."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (kept (tuatara.buffer:buffer-local buffer 'latex-skipped-spans)))
    (multiple-value-bind (low high growth)
        (and kept (if (eq (first kept) version) most-positive-fixnum (unchanged-before (first kept) version)))
      (unless low
        (setf kept (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-spans)
                         (list version 0 (make-array 16 :adjustable t :fill-pointer 0)))
              low most-positive-fixnum high nil))
      (let ((spans (third kept)))
        (labels ((cut (at)
                 ;; forget what was read from the line of AT on: the spans begun there, and the end of one going on
                 (let ((line (tuatara.buffer:buffer-line-start buffer (min at (tuatara.buffer:buffer-size buffer)))))
                   (when (< line (second kept))
                     (loop while (and (plusp (fill-pointer spans))
                                      (>= (first (aref spans (1- (fill-pointer spans)))) line))
                           do (vector-pop spans))
                     (let ((last (and (plusp (fill-pointer spans)) (aref spans (1- (fill-pointer spans))))))
                       (when (and last (second last) (> (second last) line))
                         (setf (second last) nil)))
                     (setf (second kept) line))))
                 (cut-and-resume (at)
                   ;; cut at AT, read again to the line after HIGH, and keep the spans read past it before when that
                   ;; reading ends outside every span, as the reading before did at the same text
                   (let* ((size (tuatara.buffer:buffer-size buffer))
                          (rope (tuatara.buffer:buffer-text buffer))
                          (again (and high (< high size) (min size (1+ (tuatara.text:rope-line-end rope high)))))
                          (before (and again (- again growth)))
                          (from (and again (latex-spans-before spans before)))
                          (span (and from (plusp from) (aref spans (1- from)))))
                     (if (or (null again) (>= before (second kept))
                             (and span (or (null (second span)) (> (second span) before))))
                         (cut at)
                         (let ((tail (subseq spans from)) (read (second kept)))
                           (cut at)
                           (when (<= (- again (second kept)) *latex-skipped-at-once*)
                             (let* ((stopped (latex-read-skipped rope (second kept) again spans))
                                    (last (and (plusp (fill-pointer spans)) (aref spans (1- (fill-pointer spans))))))
                               (setf (second kept) stopped)
                               (when (and (= stopped again) (not (and last (null (second last)))))
                                 (loop for (begin end name) across tail
                                       do (vector-push-extend (list (+ begin growth) (and end (+ end growth)) name)
                                                              spans))
                                 (setf (second kept) (+ read growth))))))))))
          (if high (cut-and-resume low) (cut low))
          (setf (first kept) version)
          (when (< (second kept) position)
            (cut (second kept))
            (when (> (- position (second kept)) *latex-skipped-at-once*)
              (return-from latex-skipped-spans (values nil (latex-read-skipped-later buffer kept))))
            (let ((stopped (latex-read-skipped (tuatara.buffer:buffer-text buffer) (second kept) position spans)))
              (setf (second kept) stopped)
              (when (< stopped position)
                (refuse "Stopped looking for verbatim text")))))
        spans))))

(defun latex-read-skipped-later (buffer kept)
  "The job reading BUFFER, a LaTeX file, for verbatim text in the background
from where KEPT, what LATEX-SKIPPED-SPANS keeps for it as the text is now,
was read to, to the text's end: the one already running, else one started.
Once it is done, what it found is kept in place of KEPT when it read further,
LATEX-SKIPPED-SPANS then making it agree with the text's changes made
meanwhile, and the frame drawn after shows the formulas it found. A job
ended and not yet taken in is the one running still. A job stopped or failed
is not started again for a frame, only for a command
\(LATEX-SKIPPED-SPANS-NOW): NIL then."
  (let ((running (tuatara.buffer:buffer-local buffer 'latex-skipped-job)))
    (cond ((eq running :given-up) nil)
          ((and running (member running (tuatara.runtime:jobs-of buffer))) running)
          (t (let ((version (first kept)) (from (second kept))
                   (rope (tuatara.buffer:buffer-text buffer))
                   ;; a copy: the spans kept are cut and read on meanwhile
                   (spans (let ((copy (make-array (max 16 (fill-pointer (third kept))) :adjustable t
                                                                                     :fill-pointer 0)))
                            (loop for span across (third kept) do (vector-push (copy-list span) copy))
                            copy)))
               (let ((job nil))
                 (flet ((own-p ()
                          ;; this job is the one the buffer keeps: one started after it is left alone
                          (eq (tuatara.buffer:buffer-local buffer 'latex-skipped-job) job)))
                   (setf job (work-later buffer "looking for verbatim text"
                                         (lambda ()
                                           (list version
                                                 (latex-read-skipped rope from (tuatara.text:rope-octet-length rope)
                                                                     spans)
                                                 spans))
                                         (lambda (found)
                                           (when (own-p)
                                             (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-job) nil))
                                           (let ((now (tuatara.buffer:buffer-local buffer 'latex-skipped-spans)))
                                             (when (or (null now) (> (second found) (second now)))
                                               (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-spans)
                                                     found))))
                                         :failed (lambda (words)
                                                   (when (own-p)
                                                     (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-job)
                                                           :given-up))
                                                   (message "~a" words)))
                         (tuatara.buffer:buffer-local buffer 'latex-skipped-job) job))))))))

(defun latex-skipped-spans-now (buffer position)
  "LATEX-SKIPPED-SPANS of BUFFER before POSITION, for a command: when they are
being read in the background, waited for, the editor reading keys meanwhile,
\\`C-g' giving up the waiting (refused then), the reading going on. A
reading given up before is tried again once; refused when it fails again."
  (when (eq (tuatara.buffer:buffer-local buffer 'latex-skipped-job) :given-up)
    (setf (tuatara.buffer:buffer-local buffer 'latex-skipped-job) nil))
  (loop
    (multiple-value-bind (spans job) (latex-skipped-spans buffer position)
      (when spans (return spans))
      (unless (wait-until-interruptibly (lambda () (not (tuatara.runtime:job-running-p job)))
                                        :message "Looking for verbatim text...")
        (refuse "Stopped waiting for the search for verbatim text, which goes on"))
      (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))
      ;; a reading that failed or was stopped is not started again: it would fail again
      (when (eq (tuatara.buffer:buffer-local buffer 'latex-skipped-job) :given-up)
        (refuse "Could not look for verbatim text")))))

(defun latex-spans-before (spans position)
  "How many of SPANS (LATEX-SKIPPED-SPANS) begin before POSITION."
  (let ((low 0) (high (fill-pointer spans)))
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (if (< (first (aref spans middle)) position)
                   (setf low (1+ middle))
                   (setf high middle))))
    low))

(defun latex-span-at (spans position)
  "The span of SPANS (LATEX-SKIPPED-SPANS) that has POSITION inside it, begun
before POSITION and not ended by it, or NIL."
  (let ((count (latex-spans-before spans position)))
    (and (plusp count)
         (let ((span (aref spans (1- count))))
           (and (or (null (second span)) (> (second span) position)) span)))))

(defun latex-open-environment (buffer position)
  "The environment still open at POSITION of BUFFER: the name and the octet
where the \\begin of the nearest \\begin not yet closed before POSITION starts,
as two values; NIL when each one is closed. Refused when none is found within
*TEXT-SCAN-LIMIT* octets. The text of an environment of
*LATEX-SKIPPED-ENVIRONMENTS* counts for nothing, however far back it begins
\(LATEX-SKIPPED-SPANS), and POSITION inside one has that one open."
  (let* ((spans (latex-skipped-spans-now buffer position))
         (inside (latex-span-at spans position)))
    (when inside
      (return-from latex-open-environment (values (third inside) (first inside))))
    (let ((end position)
          (limit (max 0 (- position *text-scan-limit*)))
          (width (* 64 1024))
          (depth 0))
      (loop
        (let ((start (tuatara.buffer:buffer-line-start buffer (max limit (- end width)))))
          ;; the marks of the stretch, the last first
          (dolist (mark (reverse (latex-environment-marks buffer spans start end)))
            (destructuring-bind (beginning octet name) mark
              (cond ((not beginning) (incf depth))
                    ((plusp depth) (decf depth))
                    (t (return-from latex-open-environment (values name octet))))))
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
    (loop for (beginning nil name) in (latex-environment-marks buffer (latex-skipped-spans-now buffer end) start end)
          when (and beginning (plusp (length name)))
            do (incf (cdr (or (assoc name counts :test #'string=) (car (push (cons name 0) counts))))))
    (mapcar #'car (stable-sort (nreverse counts) #'> :key #'cdr))))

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

(defparameter *latex-blank-line*
  (cl-ppcre:create-scanner "\\n[ \\t\\r]*\\n")
  "A blank line of a LaTeX file, from the line end before it to its own: only
spaces, tabs and carriage returns between, so that lines ended CR LF count.")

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
                        (if (string-at-p close text i limit)
                            (return (+ i (length close)))
                            (incf i 2))))
                   ((char= c #\%)
                    (setf i (or (position #\Newline text :start i :end limit) limit)))
                   ((string-at-p close text i limit)
                    (return (+ i (length close))))
                   (t (incf i))))))

(defparameter *latex-opener-scanner*
  (cl-ppcre:create-scanner "\\\\[\\\\%$]|%|\\$\\$?|\\\\[\\[(]|\\\\begin\\{([^}]*)\\}")
  "Matches what the search for formulas stops at: an escaped backslash, percent
sign or dollar, a comment, $ or $$, \\[ or \\(, and \\begin{NAME} (the name as
group).")

(defun latex-opener (text start end name-start name-end)
  "What the match of *LATEX-OPENER-SCANNER* in TEXT from START to END begins,
as two values: how many characters its opener takes and what closes it, as
LATEX-FORMULA-END takes it; :COMMENT or :SKIP in place of the number, and no
closer, for a comment, or an environment whose text is not read
\(*LATEX-SKIPPED-ENVIRONMENTS*); NIL for no formula, and the place to go on from
as a third value."
  (let ((name (and name-start (subseq text name-start name-end))))
    (case (char text start)
      (#\% (values :comment nil))
      (#\$ (if (= 2 (- end start)) (values 2 "$$") (values 1 "$")))
      (t (case (char text (1+ start))
           (#\[ (values 2 "\\]"))
           (#\( (values 2 "\\)"))
           (#\b (cond ((member name *latex-math-environments* :test #'string=)
                       (values (- end start) (format nil "\\end{~a}" name)))
                      ((member name *latex-skipped-environments* :test #'string=) (values :skip nil))
                      (t (values nil nil (+ start 2)))))
           (t (values nil nil end)))))))

(defun latex-paragraph-start (buffer from body)
  "The octet where the paragraph that has octet FROM of BUFFER, a LaTeX file,
begins: after the last blank line before FROM within *LATEX-PARAGRAPH-REACH*
octets, else that far back, not before octet BODY."
  (let* ((head-start (tuatara.buffer:buffer-line-start buffer (max body (- from *latex-paragraph-reach*))))
         (head (tuatara.buffer:buffer-string buffer :start head-start :end from))
         (blank (cl-ppcre:all-matches *latex-blank-line* head)))
    (if blank
        (- from (tuatara.text:string-octet-length head :start (second (last blank 2))))
        head-start)))

(defun latex-formula-picture (text match-start after close preamble byte-at start end)
  "The INLINE-PICTURE of the formula in TEXT from MATCH-START to AFTER, closed by CLOSE, drawn with PREAMBLE, if
it begins from octet START below END, else NIL. BYTE-AT turns a character index of TEXT into an octet. A formula
alone on its lines (any but $ and \\( ones) takes them whole and is centred; any other stands where it is."
  (let* ((line (1+ (or (position #\Newline text :end match-start :from-end t) -1)))
         (line-end (or (position #\Newline text :start after) (length text)))
         (display (and (not (string= close "$")) (not (string= close "\\)"))
                       (tuatara.text:blank-text-p text line match-start)
                       (tuatara.text:blank-text-p text after line-end))))
    (let ((begin (funcall byte-at (if display line match-start))))
      (when (and (<= start begin) (< begin end))
        (make-inline-picture begin (funcall byte-at (if display line-end after))
                             (make-formula (subseq text match-start after) preamble :inline (not display))
                             :align (if display :center :left))))))

(defun latex-formulas (buffer start end)
  "The formulas BUFFER, a LaTeX file, shows as pictures among its lines (an
INLINE-PICTURE's source a FORMULA) that begin from octet START below END, in
order, and true as a second value: in its body (after \\begin{document},
LATEX-PREAMBLE), outside comments and the environments of
*LATEX-SKIPPED-ENVIRONMENTS*, those in $, $$, \\(, \\[ and the environments of
*LATEX-MATH-ENVIRONMENTS*; one alone on its lines centred on rows of its own,
any other in the columns it stands in. Drawn with the file's preamble, or
*FORMULA-PREAMBLE* when it has none. The text is read from the paragraph
START is in (from the end of a verbatim text START is in) to the end of that of
END, a formula never going past a blank line. None, and NIL as the second
value, while the verbatim text before START is still looked for in the
background (LATEX-SKIPPED-SPANS)."
  (multiple-value-bind (body preamble) (latex-preamble buffer)
    (let* ((size (tuatara.buffer:buffer-size buffer))
           (from (max body (tuatara.buffer:buffer-line-start buffer (min start size))))
           (preamble (or preamble *formula-preamble*))
           (found '()))
      (when (< from (min end size))
        (let* (;; read to the end of END's line, then on to the end of its paragraph
               (middle (tuatara.buffer:buffer-line-end buffer (min end size)))
               (tail-end (tuatara.buffer:buffer-line-end buffer (min size (+ middle *latex-paragraph-reach*))))
               (paragraph (latex-paragraph-start buffer from body))
               ;; a paragraph begun inside a verbatim text is read from the end of that text, or not at all; none
               ;; known yet while the text before is read in the background
               (spans (or (latex-skipped-spans buffer tail-end) (return-from latex-formulas (values nil nil))))
               (inside (latex-span-at spans paragraph))
               (top (cond ((null inside) paragraph)
                          ((second inside) (second inside))
                          (t tail-end)))
               (middle (max top middle))
               (part (tuatara.buffer:buffer-string buffer :start top :end middle))
               (text (concatenate 'string part
                                  (tuatara.buffer:buffer-string buffer :start middle :end (max top tail-end))))
               (stop (or (cl-ppcre:scan *latex-blank-line* text :start (length part)) (length text)))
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
                              ;; on past the verbatim text as LATEX-SKIPPED-SPANS found it, or to the end
                              (let* ((octet (funcall byte-at match-start)) (span (latex-span-at spans (1+ octet))))
                                (when span
                                  (setf i (tuatara.text:string-octet-char-index
                                           text (- (or (second span) most-positive-fixnum) octet)
                                           :start match-start)))))
                             (open
                              (when (>= match-start blank-start)
                                (multiple-value-bind (from to)
                                    (cl-ppcre:scan *latex-blank-line* text :start match-start)
                                  (setf blank-start (or from (length text))
                                        limit (if to (1- to) (length text))
                                        absent '())))
                              (let ((after (and (not (member close absent :test #'string=))
                                                (latex-formula-end text (+ match-start open) close limit))))
                                (if (null after)
                                    (progn (pushnew close absent :test #'string=)
                                           (setf i (+ match-start open)))
                                    (let ((picture (latex-formula-picture text match-start after close preamble byte-at
                                                                          start end)))
                                      (when picture (push picture found))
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
