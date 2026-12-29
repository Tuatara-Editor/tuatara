;;;; lisp/export/formulas.lisp --- Formulas drawn by LaTeX, to be shown among the lines of a buffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A FORMULA (lisp/viewers/inline-pictures.lisp) is drawn by the first LaTeX
;;;; program of *LATEX-ENGINES* found, shut in the sandbox as an export's is but
;;;; shown nothing beyond TeX's own files and fonts, never run without the
;;;; sandbox. The formulas asked for while none is drawn are drawn together, each
;;;; on a page of its own (the preview package's tight pages), and each page is
;;;; drawn into pixels by the PDF view's program, at the size of the text of the
;;;; rows it is shown among, then cut to its ink and coloured as the text is. A
;;;; formula that fails with others is tried alone; one that fails alone is
;;;; shown as written.

(in-package #:tuatara.export)

(defparameter *formula-row-points* 12
  "How many of LaTeX's points a row of text stands for: formulas, set at 10
points, are drawn as large as text of 10 points with lines of 12 is, a row
as tall as such a line.")

(defparameter *formula-seconds* 20
  "The most processor seconds the LaTeX program drawing formulas may take in
one run, in place of an export's *LATEX-SANDBOX-SECONDS*: a run that takes
longer is ended, and its formulas are drawn again in halves, each given as
long, until the one that never ends is found alone.")

(defparameter *formula-largest* (* 4 1024 1024)
  "The most pixels a formula is drawn in; a page larger than that (a rule
drawn huge) is not drawn, and its formula is shown as written.")

(defparameter *formula-pdf-limit* (* 64 1024 1024)
  "The most octets of the PDF of formulas read.")

(defparameter *formula-memory* (* 64 1024 1024)
  "The most octets the formulas drawn for showing among lines of text are kept
in; past it, those shown least lately are let go of, and drawn again when
they come back into sight.")

(defvar *formula-images* (make-hash-table :test 'equal)
  "The formulas drawn, by the key FORMULA-LOOKUP-KEY gives: :PENDING while one is
asked for or drawn, the count of *INLINE-PICTURE-USES* it failed at when it
could not be, else (IMAGE . USED), USED the count it was last shown at.")

(defvar *formula-waiting* '()
  "The keys of the formulas asked for and not yet begun, the newest first.")

(defvar *formula-job* nil
  "The job drawing formulas now, or NIL.")

(defvar *formula-colour* (cons -1 nil)
  "The colour formulas are drawn in, the text's (the :default face's), kept
with the *FACE-GENERATION* it was read at.")

(defun formula-colour ()
  "The colour formulas are drawn in, the text's, as #RRGGBB."
  (unless (eql (car *formula-colour*) tuatara.display:*face-generation*)
    (setf *formula-colour* (cons tuatara.display:*face-generation*
                                 (tuatara.display:colour-hex (tuatara.display:resolve-face-spec :default)))))
  (cdr *formula-colour*))

(defun formula-lookup-key (source)
  "The key SOURCE, a FORMULA, is drawn and kept by: its preamble and text,
whether it is inside a line, the height of a row in pixels and the colour it
is drawn in; NIL where the frontend shows no pictures or its rows' size is
not known. The same key while those are unchanged (FORMULA-KEY of SOURCE)."
  (let ((frontend (and *editor* (editor-frontend *editor*))))
    (when (and frontend (tuatara.frontend:frontend-images-p frontend))
      (let ((height (nth-value 1 (tuatara.frontend:frontend-cell-pixels frontend)))
            (colour (formula-colour))
            (kept (formula-key source)))
        (when height
          (let ((height (round height)))
            (if (and kept (eql (fourth kept) height) (equal (fifth kept) colour))
                kept
                (setf (formula-key source)
                      (list (formula-preamble source) (formula-text source) (formula-inline source)
                            height colour)))))))))

(defvar *formulas-undrawable* nil
  "When the last formulas asked for could not be drawn at all (no LaTeX
program, no sandbox, no program drawing PDF pages): (ENGINES . TIME), the
value of *LATEX-ENGINES* then and the universal time; else NIL.")

(defparameter *formulas-undrawable-seconds* 60
  "How long formulas are not drawn again after nothing could draw them, while
*LATEX-ENGINES* is unchanged, so that no job is begun for each that comes
into sight; past it they are tried again, as a program may have been
installed meanwhile.")

(defun formulas-undrawable-p ()
  "True when formulas are not to be drawn now, nothing having been able to
draw them lately (*FORMULAS-UNDRAWABLE*)."
  (let ((undrawable *formulas-undrawable*))
    (and undrawable
         (equal (car undrawable) *latex-engines*)
         (< (- (get-universal-time) (cdr undrawable)) *formulas-undrawable-seconds*))))

(defun formula-entry (buffer source)
  "What is kept of SOURCE, a FORMULA, drawn: (IMAGE . USED), marked used now,
or NIL while it is drawn (begun now in a job of BUFFER's, with the formulas
asked for meanwhile, when it is not yet, nor stopped for BUFFER:
STOPPED-FOR-P) or could not be. A formula of a buffer whose text was
decrypted (TUATARA.IO:BUFFER-PLAINTEXT-P) is not drawn, as LaTeX reads it from
a file."
  (let* ((key (formula-lookup-key source))
         (entry (and key (gethash key *formula-images*))))
    (cond ((null key) nil)
          ((consp entry) (setf (cdr entry) (incf *inline-picture-uses*)) entry)
          ((or entry (formulas-undrawable-p) (stopped-for-p buffer :drawings-stopped key)
               (stopped-for-p buffer :formulas-unsettled key) (tuatara.io:buffer-plaintext-p buffer))
           nil)
          (t (setf (gethash key *formula-images*) :pending)
             (push key *formula-waiting*)
             (start-formula-job buffer)
             nil))))

(defmethod picture-source-size (buffer (source formula))
  "A formula's size once drawn (FORMULA-ENTRY); NIL meanwhile."
  (let ((entry (formula-entry buffer source)))
    (when entry
      (values :formula (tuatara.frontend:image-width (car entry)) (tuatara.frontend:image-height (car entry))))))

(defmethod picture-source-image (buffer (source formula) width height &optional place)
  "A formula drawn, at its own size whatever WIDTH and HEIGHT ask: the
frontend fits it into the cells it is given."
  (declare (ignore width height place))
  (car (formula-entry buffer source)))

(defmethod picture-source-words (buffer (source formula))
  "Where pictures cannot be shown, a formula is shown as written."
  (declare (ignore buffer))
  nil)

;;; Drawing them, in the background

(define-record (formula-job (:include decoding-job) (:constructor make-formula-job (buffer keys)) (:copier nil))
  "Formulas being drawn for BUFFER: KEYS, each as FORMULA-LOOKUP-KEY gives it,
IMAGES, once done, the picture drawn for each, or NIL for one that could not
be, UNDRAWABLE, true when nothing here could draw them, and UNSETTLED, true
when a test of a preamble ran out of time."
  (keys nil :documentation "The keys of the formulas FORMULA-JOB draws, each as FORMULA-LOOKUP-KEY gives it.")
  (images nil
          :documentation "The picture drawn for each formula of FORMULA-JOB once done, NIL for one that could not be
drawn.")
  (undrawable nil
              :documentation "True when FORMULA-JOB found no LaTeX program, sandbox or program drawing PDF pages
\(*FORMULAS-UNDRAWABLE*).")
  (unsettled nil
             :documentation "True when the test of a preamble of FORMULA-JOB ran out of time or was stopped, so that
none of its formulas could be drawn for now."))

(tuatara.runtime:define-job-words formula-job
    :doing "Drawing"
    :description (format nil "Drawing ~d formula~:p" (length (formula-job-keys job)))
    :verb "draw them"
    :left-words "nothing drawn")

(defparameter *formula-retry-seconds* 30
  "How long formulas whose drawing could not be settled (a test of their
preamble out of time, FORMULA-JOB-UNSETTLED) wait before they are tried
once more, the buffer's text unchanged.")

(defvar *formula-retry-due* nil
  "When formulas left unsettled are tried once more (FORMULA-RETRY-TICK), a
deadline (TUATARA.RUNTIME:DEADLINE-IN), or NIL when none wait.")

(defun formula-retry-tick (editor)
  "Wake the editor when formulas left unsettled are due to be tried once more
\(*FORMULA-RETRY-DUE*), so that the windows showing them ask for them again
though no key is pressed: the seconds until then, or NIL when none wait."
  (declare (ignore editor))
  (let ((due *formula-retry-due*))
    (cond ((null due) nil)
          ((tuatara.runtime:deadline-passed-p due) (setf *formula-retry-due* nil) nil)
          (t (tuatara.runtime:seconds-left due)))))

(pushnew 'formula-retry-tick *tick-functions*)

(defun formulas-unsettled (buffer keys)
  "Leave KEYS, formulas of BUFFER whose drawing could not be settled, for
*FORMULA-RETRY-SECONDS*, then try them once more; when they are unsettled
again, leave them until BUFFER's text changes and say so."
  (when (and keys (tuatara.buffer:live-buffer-p buffer))
    (if (tuatara.buffer:buffer-local buffer :formulas-retried)
        (progn (mark-stopped buffer :drawings-stopped keys)
               (message "Formulas in ~a not drawn: the LaTeX program took too long twice; they are tried again ~
once the text changes"
                        (tuatara.buffer:buffer-name buffer)))
        (progn (setf (tuatara.buffer:buffer-local buffer :formulas-retried) t
                     *formula-retry-due* (tuatara.runtime:deadline-in *formula-retry-seconds*))
               (mark-stopped buffer :formulas-unsettled keys *formula-retry-seconds*)))))

(defun start-formula-job (buffer)
  "Draw the formulas waiting (*FORMULA-WAITING*) in a job of BUFFER's, unless
one is being drawn: those asked for meanwhile wait for the next."
  (when (and *formula-waiting* (null *formula-job*))
    (let ((job (make-formula-job buffer (reverse *formula-waiting*))))
      (setf *formula-waiting* '() *formula-job* job)
      (tuatara.runtime:start-job-thread
       job (tuatara.runtime:carry-settings (append *decoding-carried-settings* *latex-carried-settings*
                                                   '(*formula-preamble*))
                                           (lambda (job)
                                             (setf (formula-job-images job) (draw-formula-keys job)
                                                   (formula-job-undrawable job) (and *formulas-undrawable* t))))
       :name "tuatara formulas"))))

(defmethod tuatara.runtime:job-take-in ((job formula-job))
  "Keep the formulas drawn, and that the others could not be; let go of those
shown least lately past *FORMULA-MEMORY*, and draw those asked for meanwhile,
or forget them when JOB's buffer is gone. The formulas of a job stopped
\(\\[keyboard-quit]) or failed are not drawn again for its buffer until the
buffer's text changes (STOPPED-FOR-P); those of one unsettled
\(FORMULA-JOB-UNSETTLED) are tried once more after a while (FORMULAS-UNSETTLED);
those of
one that found nothing here to draw them with are forgotten, to be drawn again
when next in sight once *FORMULAS-UNDRAWABLE-SECONDS* are past. The windows
show them at the next frame."
  (setf *formula-job* nil)
  (loop with status = (tuatara.runtime:job-status job)
        with settled = (and (eq status :done) (not (formula-job-unsettled job)))
        with kept = (and settled (not (formula-job-undrawable job)))
        for key in (formula-job-keys job)
        for rest = (formula-job-images job) then (cdr rest)
        for image = (and kept (car rest))
        do (cond (kept
                  (setf (gethash key *formula-images*)
                        (if image (cons image (incf *inline-picture-uses*)) (incf *inline-picture-uses*))))
                 ((eq (gethash key *formula-images*) :pending)
                  (remhash key *formula-images*)))
        if (and (eq status :done) (formula-job-unsettled job))
          collect key into unsettled
        else unless (or kept settled)
          collect key into stopped
        finally (mark-stopped (tuatara.runtime:job-buffer job) :drawings-stopped stopped)
                (formulas-unsettled (tuatara.runtime:job-buffer job) unsettled))
  ;; drawn, or found undrawable: a later out of time gets its own try again
  (when (and (eq (tuatara.runtime:job-status job) :done) (not (formula-job-unsettled job))
             (tuatara.buffer:live-buffer-p (tuatara.runtime:job-buffer job)))
    (setf (tuatara.buffer:buffer-local (tuatara.runtime:job-buffer job) :formulas-retried) nil))
  (forget-pictures-past *formula-memory* *formula-images*)
  (if (tuatara.buffer:live-buffer-p (tuatara.runtime:job-buffer job))
      (start-formula-job (tuatara.runtime:job-buffer job))
      ;; its buffer gone: those waiting are asked for again by whoever shows them next
      (progn (dolist (key *formula-waiting*) (remhash key *formula-images*))
             (setf *formula-waiting* '()))))

(defun draw-formula-keys (job)
  "The pictures of JOB's formulas, each drawn as its key says, in order, NIL
for one that could not be: those with the same preamble, row height and
colour drawn together."
  (let ((drawn (make-hash-table :test 'equal)))
    (loop for group in (let ((groups '()))
                         (dolist (key (formula-job-keys job) (nreverse groups))
                           (let ((group (assoc (list (first key) (fourth key) (fifth key)) groups :test #'equal)))
                             (if group (push key (cdr group))
                                 (push (list (list (first key) (fourth key) (fifth key)) key)
                                       groups)))))
          do (let ((keys (reverse (cdr group))))
               (destructuring-bind (preamble height colour) (car group)
                 (loop for key in keys
                       for image in (draw-formulas job preamble (mapcar #'second keys) height)
                       do (setf (gethash key drawn) (and image (formula-ink image colour (third key) height)))))))
    (mapcar (lambda (key) (gethash key drawn)) (formula-job-keys job))))

(defun formula-document (preamble texts)
  "The LaTeX document drawing TEXTS, formulas, each on a page of its own cut
to it, after PREAMBLE."
  (with-output-to-string (out)
    (format out "\\documentclass{article}~%~a~%\\usepackage[active,tightpage]{preview}~%~
                 \\setlength\\PreviewBorder{0pt}~%\\pagestyle{empty}~%\\begin{document}~%" preamble)
    (dolist (text texts)
      (format out "\\begin{preview}~a\\end{preview}~%" text))
    (format out "\\end{document}~%")))

(defparameter *formula-preambles-kept* 200
  "How many preambles tried for formulas are kept (*FORMULA-PREAMBLES-TRIED*);
past that all are forgotten, each tried again when next wanted.")

(defvar *formula-preambles-tried* (make-hash-table :test 'equal)
  "Whether each preamble tried for formulas lets a formula be drawn after it,
by (PATH PREAMBLE), the LaTeX program's path and the preamble: T, or when it
was last found not to (universal time). Read and written by the job drawing
formulas alone, one at a time.")

(defun formula-preamble-works-p (job engine preamble height)
  "True when a formula can be drawn for JOB after PREAMBLE by ENGINE, (NAME
. PATH), in rows HEIGHT pixels tall: found once by drawing one, and kept
\(*FORMULA-PREAMBLES-TRIED*), that it cannot for *FORMULAS-UNDRAWABLE-SECONDS*
alone, as a package it names may be installed. When that run was stopped or
ran out of time a second value, true, says that nothing is known yet."
  (let* ((key (list (cdr engine) preamble))
         (kept (gethash key *formula-preambles-tried*)))
    (if (or (eq kept t) (and kept (< (- (get-universal-time) kept) *formulas-undrawable-seconds*)))
        (eq kept t)
        (multiple-value-bind (pictures unsettled) (formula-pages job (cdr engine) (car engine) preamble '("$x$") height)
          (when (>= (hash-table-count *formula-preambles-tried*) *formula-preambles-kept*)
            (clrhash *formula-preambles-tried*))
          ;; a run stopped or out of time says nothing of the preamble: tried again next time
          (if unsettled
              (values (and (first pictures) t) t)
              (eq t (setf (gethash key *formula-preambles-tried*)
                          (if (first pictures) t (get-universal-time)))))))))

(defun draw-formulas (job preamble texts height)
  "TEXTS, formulas, drawn for JOB after PREAMBLE by the first LaTeX program
found, shut in, each as a picture as large as text in rows HEIGHT pixels tall
is (*FORMULA-ROW-POINTS*), black on white, in order, NIL for one that could not
be: those that fail together are tried again in halves, until the ones that
fail alone are found. After *FORMULA-PREAMBLE* instead when nothing can be
drawn after PREAMBLE (a file's own, naming files the sandbox does not show;
FORMULA-PREAMBLE-WORKS-P). All NIL where there is no LaTeX program, no sandbox,
or no program drawing PDF pages, or nothing can be drawn after
*FORMULA-PREAMBLE* either (a package it names not installed), each preamble
tried once with one formula rather than each formula alone. When a test of a
preamble ran out of time (a first run making TeX's font caches), all NIL as
well, JOB marked unsettled (FORMULA-JOB-UNSETTLED) rather than nothing being
drawn for a while."
  (let* ((engine (first (latex-engines-found)))
         (drawable (and engine (eq (tuatara.io:sandbox-status) :ready) (find-pdf-decoder))))
    (setf *formulas-undrawable* (and (not drawable) (cons *latex-engines* (get-universal-time))))
    (when drawable
      (let* ((unsettled nil)
             (preamble (find-if (lambda (tried)
                                  (multiple-value-bind (works not-known)
                                      (formula-preamble-works-p job engine tried height)
                                    (when not-known (setf unsettled t))
                                    works))
                                (remove-duplicates (list preamble *formula-preamble*) :test #'string= :from-end t))))
        (labels ((try (texts)
                   (let ((pictures (formula-pages job (cdr engine) (car engine) preamble texts height)))
                     (cond (pictures pictures)
                           ((rest texts) (let ((half (ceiling (length texts) 2)))
                                           (append (try (subseq texts 0 half)) (try (nthcdr half texts)))))
                           (t (list nil))))))
          (cond (preamble (try texts))
                ;; a test out of time says nothing of what can be drawn: these left until the text changes
                (unsettled (setf (formula-job-unsettled job) t)
                           (mapcar (constantly nil) texts))
                ;; not even the standard preamble draws: nothing here can, as without a LaTeX program
                (t (setf *formulas-undrawable* (cons *latex-engines* (get-universal-time)))
                   (mapcar (constantly nil) texts))))))))

(defun formula-pages (job path name preamble texts height)
  "TEXTS drawn by the LaTeX program NAME at PATH for JOB, shut in, as
DRAW-FORMULAS draws them, a picture for each, NIL for a page larger than
*FORMULA-LARGEST*; NIL when the program fails, takes longer than
*FORMULA-SECONDS*, or makes another number of pages, and then as a second value
true when it did not end by itself (stopped, or out of time). The program
writes in a directory of this drawing's own in the cache, deleted after, so
that two sessions drawing at once never share one."
  (let* ((parent (tuatara.io:ensure-private-directory
                  (tuatara.io:path-join (private-cache-directory "formulas/") (format nil "~a/" name))))
         (directory (tuatara.io:ensure-private-directory (tuatara.io:scratch-name parent "formulas")))
         (tex (tuatara.io:path-join directory "formulas.tex"))
         (pdf (tuatara.io:path-join directory "formulas.pdf")))
    (unwind-protect
         (progn
           (tuatara.io:replace-file tex (formula-document preamble texts))
           (multiple-value-bind (ended-well why outcome)
               (let ((*latex-sandbox-seconds* *formula-seconds*))
                 (run-shut-in job tex path (list "-interaction=nonstopmode" "-halt-on-error" "-no-shell-escape"
                                                 (concatenate 'string "-output-directory=" directory) tex)
                              directory :places (tex-program-places path directory)))
             (declare (ignore why))
             (unless ended-well
               (return-from formula-pages (values nil (and (member outcome '(:timeout :cancelled)) t))))
             (let* ((octets (handler-case (and (build-file-p pdf)
                                                  (tuatara.io:file-octets pdf :limit *formula-pdf-limit* :follow nil))
                              (tuatara.io:file-system-error () nil)))
                    (boxes (and octets (pdf-page-boxes octets)))
                    (scale (/ height *formula-row-points*)))
               (when (and boxes (= (length boxes) (length texts)))
                 ;; the PDF copied into memory once, for all its pages
                 (tuatara.io:call-with-memory-file
                  "tuatara-formulas" octets
                  (lambda (fd)
                    (loop for (nil (left bottom right top)) across boxes
                          for page from 1
                          for across = (max 1 (ceiling (* (- right left) scale)))
                          collect (and (<= (* across (max 1 (ceiling (* (- top bottom) scale)))) *formula-largest*)
                                       (decode-pdf-page fd page across -1
                                                        :cancel (tuatara.runtime:job-cancel job))))))))))
      (handler-case (tuatara.io:delete-tree (string-right-trim "/" directory))
        (tuatara.io:file-system-error () nil)))))

(defun formula-ink (image colour inline height)
  "IMAGE, a formula drawn black on white, as its ink in COLOUR (#RRGGBB) on
nothing, the paper let through, cut to the ink with a pixel round it; one
INLINE, inside a line, shorter than HEIGHT pixels, as tall as that, the ink
in the middle. With COLOUR NIL (a theme giving the text no colour of its
own), black ink on its white paper, the paper kept, so that it reads on any
ground."
  (multiple-value-bind (red green blue) (and colour (tuatara.display:parse-hex-colour colour))
    (let* ((width (tuatara.frontend:image-width image))
           (rows (tuatara.frontend:image-height image))
           (channels (tuatara.frontend:image-channels image))
           (pixels (tuatara.frontend:image-pixels image))
           (left width) (right -1) (top rows) (bottom -1))
      (declare (type (simple-array (unsigned-byte 8) (*)) pixels))
      (flet ((ink (x y)
               (let ((at (* channels (+ x (* y width)))))
                 (- 255 (floor (+ (aref pixels at) (aref pixels (+ at 1)) (aref pixels (+ at 2))) 3)))))
        (dotimes (y rows)
          (dotimes (x width)
            (when (plusp (ink x y))
              (setf left (min left x) right (max right x) top (min top y) bottom (max bottom y)))))
        (when (minusp right)
          (return-from formula-ink nil))
        (let* ((left (max 0 (1- left))) (top (max 0 (1- top)))
               (right (min (1- width) (1+ right))) (bottom (min (1- rows) (1+ bottom)))
               (across (1+ (- right left)))
               (down (1+ (- bottom top)))
               (tall (if (and inline (< down height)) height down))
               (above (floor (- tall down) 2))
               (out (make-array (* 4 across tall) :element-type '(unsigned-byte 8)
                                                   :initial-element (if red 0 255))))
          (loop for y from 0 below down
                do (loop for x from 0 below across
                         for to = (* 4 (+ x (* (+ y above) across)))
                         for ink = (ink (+ x left) (+ y top))
                         do (if red
                                (setf (aref out to) red (aref out (+ to 1)) green (aref out (+ to 2)) blue
                                      (aref out (+ to 3)) ink)
                                (setf (aref out to) (- 255 ink) (aref out (+ to 1)) (- 255 ink)
                                      (aref out (+ to 2)) (- 255 ink) (aref out (+ to 3)) 255))))
          (tuatara.frontend:make-image across tall 4 out))))))
