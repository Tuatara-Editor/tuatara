;;;; lisp/viewers/pdf-view.lisp --- A PDF shown page by page, drawn in the sandbox.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Visiting a PDF shows its pages, not its octets: a buffer of its own, named
;;;; as the file, whose picture is the page shown and whose text is the PDF's
;;;; text, pages marked. Each page is drawn when it is turned to, on a thread
;;;; of its own, by the program decode.lisp knows, shut in by the sandbox, as
;;;; wide as the zoom asks (fitted to the window, to its width, or larger); the
;;;; next page is drawn ahead, and the pages drawn last are kept. The page is
;;;; shown at its own size from a row and column of it, so that it scrolls. The
;;;; text is taken out once, in the background; what the PDF says of itself and
;;;; the files embedded in it too, on asking. The buffer visits no file, so
;;;; nothing saves over the PDF; C-u C-x C-f opens its octets. Where pictures
;;;; are not shown, the view is the text. The page and zoom of each PDF are
;;;; kept in the state directory, for the next time it is opened.

(in-package #:tuatara.defaults)

(define-major-mode pdf-view-mode special-mode
  "A PDF shown as its pages (\\[find-file] of a PDF), each drawn from the file
by a program shut in by the sandbox.
\\<pdf-view-mode>\\[pdf-view-next-page] and \\[pdf-view-previous-page] turn to
the next and the previous page (\\`<next>' and \\`<prior>' too).
\\[pdf-view-first-page] and \\[pdf-view-last-page] turn to the first and the
last. \\[pdf-view-goto-page] goes to a page by its number.
\\[pdf-view-page-top] shows the top of the page and \\[pdf-view-page-end] its
bottom. \\[pdf-view-scroll-down] and \\[pdf-view-scroll-up] scroll down and
up, on to the next or the previous page at its end. \\[pdf-view-scroll-right]
and \\[pdf-view-scroll-left] scroll across. \\[pdf-view-zoom-in] and
\\[pdf-view-zoom-out] zoom in and out, \\[pdf-view-zoom-reset] back,
\\[pdf-view-fit-page] fits the page in the window, \\[pdf-view-fit-width] its
width. \\[pdf-view-search] finds text and turns to its page;
\\[pdf-view-toggle-text] switches to the PDF's text, to read, search and copy,
where the keys move as in any text, and back; \\[pdf-view-toggle-dark] shows
the pages dark. \\[pdf-view-facts] says what the PDF says of itself,
\\[pdf-view-attachments] lists the files embedded in it. \\`q' closes. The
mode line says the page and the zoom. The buffer visits no file: nothing is
saved over the PDF, and \\[universal-argument] \\[find-file] opens its octets.
The page and zoom are kept for the next time the PDF is opened."
  :lighter "PDF" :interactive nil)

(defmethod mode-wraps-p ((mode pdf-view-mode))
  "A PDF is drawn as pictures of its pages: its lines never wrap."
  nil)

(defvar *pdf-view-keymap* (mode-keymap 'pdf-view-mode)
  "Keys of a PDF shown as its pages (pdf-view-mode's keymap).")

(defvar *pdf-view-override-keymap* (make-keymap :name "PDF view, before the modal keys")
  "Keys of a PDF's view that come before the modal keys: \\`C-s', which searches
its pages.")

(define-setting *pdf-view-dark-pages* nil
  "Whether a PDF's pages are shown dark.
White is shown as the theme's background, black as its text, the colours
between in proportion. \\<pdf-view-mode>\\[pdf-view-toggle-dark] turns it on
and off while the editor runs.
- t: dark.
- nil: as the PDF draws them."
  :values boolean)

(defparameter *pdf-view-text-limit* (* 64 1024 1024)
  "The most octets of a PDF's text its view takes out.")

(defparameter *pdf-view-memory* (* 256 1024 1024)
  "How much memory the pages a PDF's view keeps drawn may take, their dark
pictures counted too: past it, those farthest from the page shown are let go
of, so that turning back and on is at once.")

(defparameter *pdf-view-ahead* '(1 2 3 -1)
  "The pages a PDF's view draws besides the one shown, before you turn to
them, as steps from it: the next three and the one before.")

(defparameter *pdf-view-drawing-at-once* 2
  "How many pages a PDF's view draws at once, each on a processor of its own.")

(defparameter *pdf-view-zoom-step* 1.25
  "How much larger each zoom in makes the page, and smaller each zoom out.")

(defparameter *pdf-view-scroll-rows* 3
  "The rows of cells a PDF's page scrolls by, down or up.")

(defparameter *pdf-view-scroll-columns* 8
  "The columns of cells a PDF's page scrolls by, across.")

(defparameter *pdf-view-places-kept* 200
  "How many PDFs have their page and zoom kept for the next time.")

(define-record (pdf-view (:constructor make-pdf-view (path)) (:copier nil))
  "What a PDF's view (pdf-view-mode) knows: the PDF, the page shown and how it
is fitted, the pages drawn and the work drawing them, its text and marks.
Each slot says what it holds."
  (path nil :documentation "The path of the PDF of PDF-VIEW.")
  (stamp nil
         :documentation "The stamp of the file of PDF-VIEW as it was when its visit judged it (:VIEWED-STAMP of the
buffer made for it), or NIL.")
  (page 1 :documentation "The page of PDF-VIEW shown, counted from 1.")
  (pages nil :documentation "How many pages PDF-VIEW has, NIL until its text is taken out.")
  (info "" :documentation "What the :INFO program printed for PDF-VIEW, once its text is taken out.")
  (zoom :page :documentation "How the page of PDF-VIEW is fitted, :PAGE or :WIDTH.")
  (factor 1 :documentation "How much larger than the fit PDF-VIEW draws its page.")
  (top 0 :documentation "The row of cells of the page shown at the window's top, or :BOTTOM for the page's last rows.")
  (left 0 :documentation "The column of cells of the page shown at the window's left.")
  (images '() :documentation "The pages drawn for PDF-VIEW, each a PDF-PAGE-PICTURE, the last drawn first.")
  (jobs nil :documentation "The pages of PDF-VIEW being drawn, a list of jobs.")
  (text-job nil :documentation "The job taking out the text of PDF-VIEW, or NIL.")
  (stopped nil
           :documentation "The (PAGE WIDTH) shown when the drawing was stopped, not drawn again until another is wanted,
or NIL.")
  (last-search nil :documentation "The last text searched for in PDF-VIEW and where it was found.")
  (saved t :documentation "True when the page and zoom of PDF-VIEW are kept as they are.")
  (page-starts (make-array 0)
               :documentation "A vector of where in the text, in octets, each page of PDF-VIEW after the first begins.")
  (copy nil
        :documentation "The PDF-COPY of the octets of PDF-VIEW in memory that its programs read, made once, or NIL.")
  (lock (sb-thread:make-mutex :name "pdf view copy") :documentation "The mutex that guards the COPY of PDF-VIEW.")
  (maker nil
         :documentation "A function of the open file giving the descriptor of the copy, or NIL for
TUATARA.IO:SEALED-COPY.")
  (making (sb-thread:make-mutex :name "pdf view making")
          :documentation "A mutex held while the copy of PDF-VIEW is made.")
  (reading nil
           :documentation "A function of the buffer of PDF-VIEW showing the file read as text instead, or NIL for the
PDF's own text.")
  (words nil :documentation "What the line over PDF-VIEW calls the file shown, or NIL for a PDF document.")
  (spot nil
        :documentation "The place of a page last shown or clicked, (PAGE X Y), X and Y fractions from its top left.")
  (marked nil :documentation "The PDF-MARK placed on PDF-VIEW for a moment, or NIL.")
  (seen (make-array 0 :initial-element nil)
        :documentation "What PDF-VIEW was drawn and shown by at the last tick (PDF-VIEW-SEEN-P), a vector made
as long as that asks.")
  (ratio-of nil
            :documentation "The (INFO . RATIO) of the width of its pages over their height, with the INFO it was read
from (PDF-VIEW-RATIO).")
  (own-ratios (make-hash-table)
              :documentation "The width over the height of each page of PDF-VIEW drawn that is of another shape than
the first, by its number (PDF-VIEW-NOTE-SHAPE)."))

(define-record (pdf-page-picture (:constructor make-pdf-page-picture (page width image dark-generation dark))
                                 (:copier nil))
  "A page of a PDF drawn for its view, and its dark picture once made."
  (page 1 :read-only t :documentation "The page a PDF-PAGE-PICTURE shows, from 1.")
  (width 0 :read-only t :documentation "How many pixels wide a PDF-PAGE-PICTURE was drawn.")
  (image nil :read-only t :documentation "The picture of a PDF-PAGE-PICTURE, or NIL when it could not be drawn.")
  (dark-generation nil :documentation "The theme's colours (a face generation) the DARK picture was made for.")
  (dark nil :documentation "The dark picture of a PDF-PAGE-PICTURE once made, or NIL."))

(define-record (pdf-mark (:constructor make-pdf-mark (page box)) (:copier nil))
  "A place marked on a page of a PDF's view for a moment
\(PDF-VIEW-SHOW-PLACE), and the page's picture with the mark laid over it."
  (page nil :documentation "The page of PDF-MARK.")
  (box nil :documentation "The place marked as (LEFT TOP RIGHT BOTTOM), fractions of the page from its top left.")
  (until nil :documentation "The internal real time at which PDF-MARK is taken off, set once it is first shown.")
  (fitted nil :documentation "True once the time of PDF-MARK was set again on the page drawn for the window.")
  (scroll t :documentation "True until the view has scrolled PDF-MARK into sight.")
  (source nil :documentation "The picture of the page that the image of PDF-MARK is made from.")
  (image nil :documentation "The picture of the page with PDF-MARK laid over it."))

(define-record (pdf-view-job (:include decoding-job) (:constructor make-pdf-view-job (page width &optional buffer))
                            (:copier nil))
  "Work for a PDF's view on its thread: a page drawn, or the text taken out.
The text is a decoding job of the job runner, the pages are not
\(PDF-VIEW-START)."
  (page nil :documentation "The page PDF-VIEW-JOB draws, or NIL when it takes out the text.")
  (width nil :documentation "The width in pixels PDF-VIEW-JOB draws its page.")
  (image nil :documentation "The picture PDF-VIEW-JOB drew of its page.")
  (text nil :documentation "The text PDF-VIEW-JOB took out.")
  (notes nil :documentation "The notes PDF-VIEW-JOB took out with the text.")
  (info nil :documentation "The info PDF-VIEW-JOB took out with the text.")
  (result nil :documentation "The dark picture of the page, or where the pages begin for the text.")
  (done nil :documentation "True once PDF-VIEW-JOB is over.")
  (refusal nil
           :documentation "Why the file could not be read, when it was too large to give to a
decoder or gone, or NIL."))

(tuatara.runtime:define-job-words pdf-view-job
  :doing "Reading"
  :description (format nil "Reading ~a" (tuatara.runtime:job-buffer-name job))
  :verb "read it"
  :left-words "nothing read")

(defvar *pdf-views* '()
  "The buffers showing a PDF as its pages.")

(defun pdf-view-of (buffer)
  "The PDF-VIEW of BUFFER, or NIL when it shows no PDF."
  (and (live-buffer-p buffer) (tuatara.buffer:buffer-local buffer 'pdf-view)))

;;; Work in the background

(define-record (pdf-copy (:constructor make-pdf-copy (fd stamp)) (:copier nil))
  "A PDF's octets in memory, sealed (TUATARA.IO:SEALED-COPY), for its view's
programs to read; closed when the view needs it no more and the last reader
is done."
  (fd nil :documentation "The descriptor of the sealed copy of PDF-COPY.")
  (stamp nil :documentation "The stamp of the file when PDF-COPY was made.")
  (users 0 :documentation "How many are reading PDF-COPY.")
  (dropped nil
           :documentation "True once the view no longer needs PDF-COPY, which is closed when the last user is done."))

(defun pdf-copy-close-if-idle (view copy)
  "Close COPY, VIEW's, when it was dropped and no one reads it any more; called
with VIEW's lock held."
  (when (and (pdf-copy-dropped copy) (zerop (pdf-copy-users copy)))
    (ignoring-errors-reported ("closing the copy of ~a" (pdf-view-path view))
      (tuatara.io:close-sealed-copy (pdf-copy-fd copy)))))

(defun pdf-copy-release (view copy)
  "One user of COPY, VIEW's, done with it: closed when it was dropped and no one reads it."
  (sb-thread:with-mutex ((pdf-view-lock view))
    (decf (pdf-copy-users copy))
    (pdf-copy-close-if-idle view copy)))

(defun pdf-copy-drop (view)
  "VIEW needs its copy no more: closed now, or by its last user."
  (sb-thread:with-mutex ((pdf-view-lock view))
    (let ((copy (pdf-view-copy view)))
      (when (pdf-copy-p copy)
        (setf (pdf-copy-dropped copy) t)
        (pdf-copy-close-if-idle view copy))
      ;; work started after (an embedded file saved) makes a copy of its own, closed when done
      (setf (pdf-view-copy view) :dropped))))

(defun pdf-copy-taken (view fd stamp make)
  "The copy of VIEW's PDF, open as FD with STAMP, a user of it counted: the one
kept while the file is unchanged and the copy as it was made
\(TUATARA.IO:SEALED-COPY-INTACT-P), else a new one MAKE makes of FD, kept in its
place, the old one closed once its users are done; for a view no longer
needing one, a copy of its own, closed when done. A copy slow to make is never
made while VIEW's lock is held, so that the editor's thread never waits on
it."
  (loop
    (let* ((copy (sb-thread:with-mutex ((pdf-view-lock view)) (pdf-view-copy view)))
           (made (and (not (and (pdf-copy-p copy) (tuatara.io:same-content-p stamp (pdf-copy-stamp copy))
                                (tuatara.io:sealed-copy-intact-p (pdf-copy-fd copy))))
                      (funcall make fd))))
      (sb-thread:with-mutex ((pdf-view-lock view))
        (let ((now (pdf-view-copy view)))
          (cond ((and (eq now :dropped) made)
                 (let ((own (make-pdf-copy made stamp)))
                   (setf (pdf-copy-dropped own) t (pdf-copy-users own) 1)
                   (return own)))
                ;; dropped since it was looked at: made again, outside the lock
                ((eq now :dropped))
                (made
                 (when (pdf-copy-p now)
                   (setf (pdf-copy-dropped now) t)
                   (pdf-copy-close-if-idle view now))
                 (let ((new (make-pdf-copy made stamp)))
                   (setf (pdf-view-copy view) new (pdf-copy-users new) 1)
                   (return new)))
                (t (incf (pdf-copy-users now))
                   (return now))))))))

(defun call-with-pdf-copy (view function &key same-as)
  "Call FUNCTION with the descriptor of VIEW's PDF copied in memory, sealed:
the copy made the first time, and again when the file changed since. The
file is copied once for all the pages drawn, not for each. With SAME-AS, a
stamp, a file put in its place since that stamp was taken is refused
\(TUATARA.IO:CALL-WITH-FILE)."
  (let ((copy (tuatara.io:call-with-file
               (pdf-view-path view)
               (lambda (fd path size)
                 (declare (ignore size))
                 (let ((stamp (tuatara.io:fd-stamp fd path))
                       (make (or (pdf-view-maker view) #'tuatara.io:sealed-copy)))
                   ;; a copy slow to make (a document made a PDF) made once, by one thread at a time
                   (sb-thread:with-mutex ((pdf-view-making view))
                     (pdf-copy-taken view fd stamp make))))
               :same-as same-as)))
    (unwind-protect (funcall function (pdf-copy-fd copy))
      (pdf-copy-release view copy))))

(defun pdf-view-start (view job work)
  "Run WORK, a function of the open PDF of VIEW (its copy in memory,
CALL-WITH-PDF-COPY), for JOB on a thread of its own; what it returns goes to
JOB's RESULT, and JOB is DONE after; the editor is woken then, the view's
tick taking it in. Returns JOB. A JOB with a buffer, the text taken out, is
started by the job runner: \\[jobs-manager] lists it, \\[stop-job] and
\\[keyboard-quit] stop it, and the mode line lights P while it runs. The
pages are not: many are drawn and given up as you turn them, and the mode
line says the page."
  (let* ((editor *editor*)
         (same-as (pdf-view-stamp view))
         (run (tuatara.runtime:carry-settings
               *decoding-carried-settings*
               (lambda (&rest ignore)
                 (declare (ignore ignore))
                 (unwind-protect
                      (setf (pdf-view-job-result job)
                            (tuatara.runtime:ignoring-errors-reported ("drawing ~a" (pdf-view-path view))
                              (handler-case (call-with-pdf-copy view work :same-as same-as)
                                (tuatara.io:file-system-error (e)
                                  (setf (pdf-view-job-refusal job) (tuatara.io:file-system-error-reason e))
                                  nil))))
                   ;; however it ends, the job is over, the editor told
                   (publish (pdf-view-job-done job) t)
                   (when editor (wake-editor editor)))))))
    (if (tuatara.runtime:job-buffer job)
        (tuatara.runtime:start-job-thread job run :name "tuatara pdf view")
        (setf (pdf-view-job-thread job) (tuatara.runtime:make-guarded-thread run :name "tuatara pdf view")))
    job))

(define-record (pdf-view-task (:include tuatara.runtime:job)
                             (:constructor make-pdf-view-task (buffer words finish quiet))
                             (:copier nil))
  "Work for a PDF's view besides its pages and text, a job: WORDS, what it
does (reading what report.pdf says of itself); FINISH, a function of its
RESULT, takes that in on the editor's thread, the view killed meanwhile or
not; QUIET, true for work that only shows something, stopped without asking
when the view is killed."
  (words nil :documentation "What PDF-VIEW-TASK does, in words.")
  (finish nil :documentation "A function of the result that takes it in on the editor's thread.")
  (quiet nil
         :documentation "True when PDF-VIEW-TASK only shows something and is stopped without asking when the view is
killed.")
  (result nil :documentation "What PDF-VIEW-TASK gave, once it is done."))

(tuatara.runtime:define-job-words pdf-view-task
  :doing (pdf-view-task-words job)
  :description (pdf-view-task-words job)
  :verb (pdf-view-task-words job)
  :left-words "nothing done"
  ;; work that only shows something is stopped without asking
  :at-exit (if (pdf-view-task-quiet job) :quiet :stop))

(defmethod tuatara.runtime:job-take-in ((job pdf-view-task))
  "Hand the task's result to its FINISH; say how it ended when it did not end done."
  (if (eq (tuatara.runtime:job-status job) :done)
      (funcall (pdf-view-task-finish job) (pdf-view-task-result job))
      (message "~a: ~a" (pdf-view-task-words job) (tuatara.runtime:job-ending-words job))))

(defun pdf-view-task (view buffer words work finish &key quiet)
  "Run WORK, a function of the open PDF of VIEW, BUFFER's, in the background,
a job doing WORDS (QUIET as a PDF-VIEW-TASK has it); FINISH, a function of
its result, takes it in on the editor's thread, VIEW killed in between or not.
A file put in place of VIEW's since its visit judged it is refused
\(its STAMP), whichever buffer the task is for and whether VIEW's own is killed."
  (let ((same-as (pdf-view-stamp view)))
    (tuatara.runtime:start-job-thread
     (make-pdf-view-task buffer words finish quiet)
     (tuatara.runtime:carry-settings
      *decoding-carried-settings*
      (lambda (job)
        (setf (pdf-view-task-result job) (call-with-pdf-copy view work :same-as same-as))))
     :name "tuatara pdf view task")))

(defun pdf-view-start-text (view buffer)
  "Start taking VIEW's text out for BUFFER, with its pages' count and size."
  (let ((job (make-pdf-view-job nil nil buffer)))
    (setf (pdf-view-text-job view) job)
    (pdf-view-start view job
                    (lambda (fd)
                      (let ((*pdf-text-pages* 1000000))
                        (multiple-value-bind (text notes image info marks)
                            (decode-pdf fd :cancel (pdf-view-job-cancel job) :limit *pdf-view-text-limit*
                                           ;; the pages' size, for the first page to be drawn before the text is out
                                           :on-info (lambda (info) (publish (pdf-view-job-info job) info)))
                          (declare (ignore image))
                          (publish (pdf-view-job-info job) info)
                          (setf (pdf-view-job-text job) text
                                (pdf-view-job-notes job) notes
                                ;; where its pages begin, found here rather than on the editor's thread
                                (pdf-view-job-result job) (and text (text-page-starts text marks)))))))))

(defun pdf-view-start-page (view page width)
  "Start drawing PAGE of VIEW WIDTH pixels wide."
  (let ((job (make-pdf-view-job page width))
        (colours (and *pdf-view-dark-pages* (dark-colours))))
    (push job (pdf-view-jobs view))
    (pdf-view-start view job
                    (lambda (fd)
                      (let ((image (decode-pdf-page fd page width -1 :cancel (pdf-view-job-cancel job))))
                        (setf (pdf-view-job-image job) image)
                        ;; its dark picture made here too, for the theme as it was: no wait on the editor's thread
                        (and image colours (cons (first colours) (dark-image image colours))))))))

;;; Sizes

(defun picture-cell-pixels ()
  "The width and height in pixels of a cell of the frontend, as two values,
when it shows pictures (a PDF's pages, a terminal's pictures); else NIL."
  (let ((frontend (editor-frontend *editor*)))
    (and (tuatara.frontend:frontend-images-p frontend)
         (tuatara.frontend:frontend-cell-pixels frontend))))

(defun pdf-view-ratio (view &optional (page (pdf-view-page view)))
  "The width of PAGE of VIEW, the page shown unless given, over its height: its
own once it was drawn and found to be of another shape than the first
\(PDF-VIEW-NOTE-SHAPE), else the first page's, as its size says; that of A4
upright until it is known. The size is read again only when VIEW's INFO
changes, the pages' own shapes forgotten then."
  (let ((kept (pdf-view-ratio-of view)) (info (pdf-view-info view)))
    (unless (and kept (eq (car kept) info))
      (clrhash (pdf-view-own-ratios view))
      (setf kept (cons info (let ((size (page-size info)))
                              (if size (/ (first size) (second size)) (/ 210 297))))
            (pdf-view-ratio-of view) kept))
    (or (gethash page (pdf-view-own-ratios view)) (cdr kept))))

(defun pdf-view-note-shape (view page image)
  "Keep the shape of PAGE of VIEW as its picture IMAGE has it, when the page is
taken to be of another (PDF-VIEW-RATIO) by more than a pixel or two of its
height: it is then drawn again to fit the window by its own."
  (let ((width (tuatara.frontend:image-width image)) (height (tuatara.frontend:image-height image)))
    (when (> (abs (- height (/ width (pdf-view-ratio view page)))) 2)
      (setf (gethash page (pdf-view-own-ratios view)) (/ width height)))))

(defun pdf-view-width (buffer &optional (page (pdf-view-page (pdf-view-of buffer))))
  "The width in pixels PAGE of BUFFER, a PDF's view, the page shown unless
given, is drawn for its window and its zoom, a page fitted whole never taller
than the window; NIL when no window shows it or pictures are not shown. No
wider than the frontend can place, 297 cells either way."
  (let ((window (buffer-window buffer))
        (view (pdf-view-of buffer)))
    (multiple-value-bind (cell-width cell-height) (picture-cell-pixels)
      (when (and window cell-width)
        (let* ((box-width (* cell-width (max 1 (tuatara.display:window-width window))))
               (box-height (* cell-height (max 1 (tuatara.display:window-height window))))
               (ratio (pdf-view-ratio view page))
               (fitted (if (eq (pdf-view-zoom view) :width) box-width (min box-width (* box-height ratio))))
               (most (min (* 297 cell-width) (* 297 cell-height ratio) 8000)))
          (max 16 (floor (min most (* fitted (pdf-view-factor view))))))))))

(defun pdf-view-image-cells (image)
  "The columns and rows of cells IMAGE takes at its own size, as two values."
  (multiple-value-bind (cell-width cell-height) (picture-cell-pixels)
    (if cell-width
        (values (ceiling (tuatara.frontend:image-width image) cell-width)
                (ceiling (tuatara.frontend:image-height image) cell-height))
        (values 0 0))))

;;; Dark pages

(defvar *dark-colours* (cons -1 nil)
  "What dark pages are made with (DARK-COLOURS), kept with the
*FACE-GENERATION* it was worked out at.")

(defun dark-colours ()
  "What dark pages are made with now, as the theme's text and ground colours
give it: (FACE-GENERATION INK-RED INK-GREEN INK-BLUE PAPER-RED PAPER-GREEN
PAPER-BLUE), taken on the editor's thread for a drawing thread to use; NIL
when the theme gives no colours for them (the terminal's own, or none), the
pages then shown as they are. Worked out again only once a face changed."
  (let ((generation tuatara.display:*face-generation*))
    (unless (eql (car *dark-colours*) generation)
      (setf *dark-colours*
            (cons generation
                  (multiple-value-bind (fg bg) (tuatara.display:resolve-face-spec :default)
                    (let ((ink (tuatara.display:colour-hex fg)) (paper (tuatara.display:colour-hex bg)))
                      (when (and ink paper)
                        (multiple-value-bind (fr fg* fb) (tuatara.display:parse-hex-colour ink)
                          (multiple-value-bind (br bg* bb) (tuatara.display:parse-hex-colour paper)
                            (list generation fr fg* fb br bg* bb)))))))))
    (cdr *dark-colours*)))

(defun dark-image (image &optional (colours (dark-colours)))
  "IMAGE with its colours turned about: white as the theme's background, black
as its text, the colours between in proportion; COLOURS as DARK-COLOURS gives
them. Each octet looked up in a table made once a channel, so that a large
page takes little time."
  (destructuring-bind (generation fr fg fb br bg bb) colours
    (declare (ignore generation))
    (let* ((channels (tuatara.frontend:image-channels image))
           (from (tuatara.frontend:image-pixels image))
           (to (make-array (length from) :element-type '(unsigned-byte 8)))
           (tables (map 'vector (lambda (ink paper)
                                  (let ((table (make-array 256 :element-type '(unsigned-byte 8))))
                                    (dotimes (v 256 table)
                                      (setf (aref table v) (+ ink (round (* (- paper ink) v) 255))))))
                        (list fr fg fb) (list br bg bb)))
           (red (svref tables 0)) (green (svref tables 1)) (blue (svref tables 2)))
      (declare (type (simple-array (unsigned-byte 8) (*)) from to red green blue)
               (type (integer 1 4) channels)
               (optimize speed))
      (loop for i of-type fixnum from 0 below (- (length from) (1- channels)) by channels
            do (setf (aref to i) (aref red (aref from i))
                     (aref to (+ i 1)) (aref green (aref from (+ i 1)))
                     (aref to (+ i 2)) (aref blue (aref from (+ i 2))))
               (when (= channels 4) (setf (aref to (+ i 3)) (aref from (+ i 3)))))
      (tuatara.frontend:make-image (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)
                                   channels to))))

(define-record (pdf-picture-job (:include decoding-job) (:constructor make-pdf-picture-job (buffer make put))
                                (:copier nil))
  "A page's picture made again for BUFFER, a PDF's view, in the background
\(PDF-PICTURE-LATER): MAKE, a function of none, makes it; PUT, a function of
it, or of NIL when it was not made, keeps it on the editor's thread."
  (make nil :documentation "The function of none a PDF-PICTURE-JOB makes its picture with.")
  (put nil :documentation "The function a PDF-PICTURE-JOB's picture is kept with, on the editor's thread.")
  (result nil :documentation "The picture a PDF-PICTURE-JOB made, once done."))

(tuatara.runtime:define-job-words pdf-picture-job
  :doing "Colouring"
  :description "Colouring a page of the PDF"
  :verb "colour it"
  :left-words "the page shown as it was")

(defun pdf-picture-later (buffer make put)
  "Make a picture of a page of BUFFER, a PDF's view, with MAKE, a function of
none, in a job of BUFFER's, and keep it with PUT, a function of it, on the
editor's thread once made, the page then shown again. Stopped or failed, PUT
is called with NIL, and the page left as it is shown."
  (tuatara.runtime:start-job-thread (make-pdf-picture-job buffer make put)
                                    (lambda (job) (setf (pdf-picture-job-result job) (funcall make)))
                                    :name "tuatara pdf page"))

(defmethod tuatara.runtime:job-take-in ((job pdf-picture-job))
  "Keep the picture made, and show the page again with it; tell what keeps it
when none was made."
  (let ((buffer (tuatara.runtime:job-buffer job))
        (made (and (eq (tuatara.runtime:job-status job) :done) (pdf-picture-job-result job))))
    (funcall (pdf-picture-job-put job) made)
    (when (and made (pdf-view-of buffer))
      (pdf-view-show buffer))))

(defun pdf-view-shown-image (buffer entry)
  "The picture of ENTRY, one of the IMAGES of BUFFER's view, as it is shown:
dark while *PDF-VIEW-DARK-PAGES* and the theme gives colours for it, the
dark one made with it when it was drawn. When the theme's colours changed
since, it is made again in the background (PDF-PICTURE-LATER), the page
shown as it was meanwhile."
  (let ((colours (and *pdf-view-dark-pages* (dark-colours))))
    (if colours
        (let ((generation (first colours))
              (made (pdf-page-picture-dark-generation entry)))
          (unless (or (eql made generation) (equal made (cons :making generation)))
            (tuatara.runtime:debug-report :redisplay "pdf view: page ~d made dark for theme ~d"
                                          (pdf-page-picture-page entry) generation)
            (setf (pdf-page-picture-dark-generation entry) (cons :making generation))
            (let ((image (pdf-page-picture-image entry)))
              (pdf-picture-later buffer (lambda () (dark-image image colours))
                                 (lambda (dark)
                                   (when (equal (pdf-page-picture-dark-generation entry) (cons :making generation))
                                     ;; not made: begun again the next time the page is shown
                                     (setf (pdf-page-picture-dark-generation entry) (and dark generation))
                                     (when dark (setf (pdf-page-picture-dark entry) dark)))))))
          (or (pdf-page-picture-dark entry) (pdf-page-picture-image entry)))
        (pdf-page-picture-image entry))))

;;; Showing the page

(defun pdf-view-drawn (view page width)
  "The entry of VIEW's IMAGES of PAGE drawn WIDTH pixels wide, or failing that
drawn any width, or NIL; one that could not be drawn left out."
  (let ((drawn (remove-if-not (lambda (entry) (and (eql (pdf-page-picture-page entry) page)
                                                   (pdf-page-picture-image entry)))
                              (pdf-view-images view))))
    (or (find width drawn :key #'pdf-page-picture-width) (first drawn))))

(defun pdf-view-show (buffer)
  "Give BUFFER, a PDF's view, the picture of its page and where it is shown
from, the rows and columns scrolled kept within the page."
  (let* ((view (pdf-view-of buffer))
         (entry (pdf-view-drawn view (pdf-view-page view) (pdf-view-width buffer)))
         (window (buffer-window buffer)))
    (if (null entry)
        ;; the page on its way: the one before stays until it comes, so that nothing flashes
        ;; between them; one that could not be drawn, or none before, nothing (never the text)
        (when (find-if (lambda (e) (and (eql (pdf-page-picture-page e) (pdf-view-page view))
                                        (null (pdf-page-picture-image e))))
                       (pdf-view-images view))
          (setf (tuatara.buffer:buffer-local buffer :image) nil))
        (let* ((fitted (eql (pdf-page-picture-width entry) (pdf-view-width buffer)))
               (image (pdf-view-marked-image buffer view (pdf-view-shown-image buffer entry) fitted)))
          (unless (eq image (tuatara.buffer:buffer-local buffer :image))
            (tuatara.runtime:debug-report :redisplay
                                          (concatenate 'string "pdf view: page ~d shown, picture ~d, ~d pixels wide"
                                                       "~:[~; (drawn for ~d)~], ~:[as it is~;dark~], theme ~d")
                                          (pdf-view-page view)
                                          (tuatara.frontend:image-id image)
                                          (tuatara.frontend:image-width image)
                                          (not fitted) (pdf-page-picture-width entry)
                                          *pdf-view-dark-pages* tuatara.display:*face-generation*))
          (multiple-value-bind (columns rows) (pdf-view-image-cells image)
            ;; scrolled to a mark by the page as it is drawn for the window now, not one drawn for another width
            (when (and (pdf-view-marked view) fitted)
              (pdf-view-scroll-to-mark view window columns rows))
            (let ((last-top (max 0 (- rows (if window (tuatara.display:window-height window) rows))))
                  (last-left (max 0 (- columns (if window (tuatara.display:window-width window) columns)))))
              (setf (pdf-view-top view)
                    (if (eq (pdf-view-top view) :bottom) last-top (min (max 0 (pdf-view-top view)) last-top))
                    (pdf-view-left view) (min (max 0 (pdf-view-left view)) last-left)
                    (tuatara.buffer:buffer-local buffer :image) image
                    (tuatara.buffer:buffer-local buffer :image-offset)
                    (list (pdf-view-top view) (pdf-view-left view)))))))))

(defun pdf-view-take-in-text (buffer view job)
  "Give BUFFER, VIEW's, the text JOB took out, and VIEW its pages; say what
there is when there is no text, that JOB was stopped, or why the file could
not be read, that also in the echo area. In the text, point goes where the
page of a place shown meanwhile begins (PDF-VIEW-SHOW-PLACE), else where the
view's page does; in the pages, to the start."
  (let* ((text (pdf-view-job-text job))
         (info (or (pdf-view-job-info job) ""))
         (stopped (car (pdf-view-job-cancel job)))
         (refusal (pdf-view-job-refusal job))
         (name (tuatara.io:native-file-name (pdf-view-path view)))
         (notes (if stopped
                    (list (cons (substitute-command-keys ", stopped (\\[revert-buffer] reads it again)") :comment))
                    (pdf-view-job-notes job))))
    (setf (pdf-view-info view) info
          (pdf-view-pages view) (whole-number (info-field info "Pages"))
          (pdf-view-page-starts view) (or (pdf-view-job-result job) (make-array 0)))
    (set-made-text buffer (or text
                              (and refusal (format nil "~a was not read: ~a.~%" name refusal))
                              (format nil "~a ~:[has no text~;was not read~]~{~a~}.~%" name stopped
                                      (mapcar #'car notes))))
    (when (and refusal (not stopped))
      (message "~a was not read: ~a" name refusal))
    (setf (pdf-view-page view) (max 1 (min (pdf-view-page view) (or (pdf-view-pages view) (pdf-view-page view))))
          (tuatara.buffer:buffer-point buffer) (or (and (pdf-view-text-p buffer)
                                                        ;; a place shown before the text came: its page
                                                        (pdf-view-page-start view (if (pdf-view-spot view)
                                                                                      (first (pdf-view-spot view))
                                                                                      (pdf-view-page view))))
                                                   0)
          (tuatara.display:buffer-header-line buffer)
          (let* ((kind (format nil " ~a" (or (pdf-view-words view) "PDF document")))
                 (words (format nil "~a~{~a~}" kind (mapcar #'car notes)))
                 (spans (loop with at = (length kind)
                             for (note . face) in notes
                             when face collect (list at (+ at (length note)) face)
                             do (incf at (length note)))))
            (static-header-line words spans))
          (tuatara.buffer:buffer-local buffer :header-line-over-hex) t)
    ;; a document whose pages could not be made: read as text instead, or its octets when that is withheld
    (when (and (null (pdf-view-pages view)) (not stopped))
      (cond ((pdf-view-reading view)
             (message "~a could not be drawn as pages (the debug log says why): read as text"
                      (tuatara.io:native-file-name (pdf-view-path view)))
             (funcall (pdf-view-reading view) buffer))
            ((tuatara.buffer:buffer-local buffer :reading-withheld)
             (file-view-fall-to-octets
              buffer (format nil "~a could not be drawn as pages, and is not read as text, being from outside"
                             (tuatara.io:native-file-name (pdf-view-path view)))))))))

(defun pdf-view-seen-p (buffer view width)
  "True when nothing VIEW, BUFFER's, is drawn and shown by has changed since
the last time this was asked: its page, the WIDTH it is drawn at, where it is
scrolled, its pictures and jobs, its mark, the window showing it and its
size, the theme and dark pages; what they are now kept for the next time.
Nothing is made to ask it."
  (let ((seen (pdf-view-seen view)) (window (buffer-window buffer)) (i 0) (same t))
    (flet ((note (value)
             ;; one more value noted than the vector holds: it is made longer, once
             (when (>= i (length seen))
               (setf seen (replace (make-array (1+ i) :initial-element nil) seen)
                     (pdf-view-seen view) seen
                     same nil))
             (unless (eql (svref seen i) value)
               (setf (svref seen i) value same nil))
             (incf i)))
      (note (pdf-view-page view)) (note width) (note (pdf-view-top view)) (note (pdf-view-left view))
      (note (pdf-view-images view)) (note (pdf-view-jobs view)) (note (pdf-view-text-job view))
      (note (pdf-view-info view)) (note (pdf-view-stopped view)) (note (pdf-view-marked view)) (note window)
      (note (and window (tuatara.display:window-height window))) (note tuatara.display:*face-generation*)
      (note *pdf-view-dark-pages*))
    same))

(defun pdf-view-draw (buffer view)
  "Draw the page BUFFER's VIEW shows, then those around it
\(PDF-VIEW-WANTED-PAGES), as wide as its window and zoom ask, some at once;
stop those no longer wanted, let go of those past *PDF-VIEW-MEMORY*, and show
its page."
  (let* ((wanted (pdf-view-wanted-pages view))
         ;; the width of each: a page of another shape than the first is fitted by its own
         (widths (mapcar (lambda (page) (cons page (pdf-view-width buffer page))) wanted))
         (width (cdr (first widths))))
    ;; pages no longer wanted, or drawn for a width no longer asked, are not worth finishing
    (dolist (job (pdf-view-jobs view))
      (unless (and (member (pdf-view-job-page job) wanted)
                   (or (null width) (eql (cdr (assoc (pdf-view-job-page job) widths)) (pdf-view-job-width job))))
        (setf (car (pdf-view-job-cancel job)) t
              (pdf-view-jobs view) (remove job (pdf-view-jobs view)))))
    ;; the page shown first, then those ahead, as wide as the window and zoom ask now, some at once
    (when (and width (or (null (pdf-view-text-job view)) (plusp (length (pdf-view-info view))))
               (not (equal (pdf-view-stopped view) (list (pdf-view-page view) width))))
      (loop for (page . width) in widths
            do (when (and (< (length (pdf-view-jobs view)) *pdf-view-drawing-at-once*)
                          (not (pdf-view-drawn-as view page width))
                          (not (find page (pdf-view-jobs view) :key #'pdf-view-job-page)))
                 (pdf-view-start-page view page width))))
    (pdf-view-let-go view widths)
    (pdf-view-show buffer)))

(defun pdf-view-tick (editor)
  "Tick function: take in the pages drawn and the text taken out for the PDFs
shown, and, for each a window shows whose page, size or pictures changed
since the last tick (PDF-VIEW-SEEN-P), draw and show its page
\(PDF-VIEW-DRAW); keep the page and zoom of those changed a while ago; take a
place marked off its page once its moment is over. T while a page or a text
is being made, and once more after the text is taken in: its header line
takes a row of the window, so the page is fitted again to the rows left;
else the seconds until a mark is to be taken off, or NIL. A PDF a waiting
question is about is left as it is until the question is answered
\(BUFFER-HELD-BY-QUESTION-P)."
  (declare (ignore editor))
  (let ((working nil) (later nil))
    (dolist (buffer *pdf-views*)
      (let ((view (pdf-view-of buffer)))
        (cond
          ((null view) (setf *pdf-views* (remove buffer *pdf-views*)))
          ;; what was drawn and taken out for a PDF a waiting question is about waits for the answer
          ((buffer-held-by-question-p buffer))
          (t
           (let ((text (pdf-view-text-job view)))
             (when (and text (published (pdf-view-job-done text)))
               (setf (pdf-view-text-job view) nil
                     working t)
               (pdf-view-take-in-text buffer view text))
             ;; what pdfinfo said, while the text is still being taken out: enough to draw the pages
             (when (and text (not (pdf-view-job-done text)) (pdf-view-job-info text) (string= "" (pdf-view-info view)))
               (setf (pdf-view-info view) (pdf-view-job-info text)
                     (pdf-view-pages view) (whole-number (info-field (pdf-view-info view) "Pages")))))
           ;; the pages drawn, taken in
           (when (some #'pdf-view-job-done (pdf-view-jobs view))
             (dolist (job (reverse (pdf-view-jobs view)))
               (when (published (pdf-view-job-done job))
                 (setf (pdf-view-jobs view) (remove job (pdf-view-jobs view)))
                 (pdf-view-take-in-page view job))))
           (unless (or (null (buffer-window buffer)) (pdf-view-seen-p buffer view (pdf-view-width buffer)))
             (pdf-view-draw buffer view))
           (unless (pdf-view-saved view)
             (pdf-view-keep-place view))
           (when (or (pdf-view-jobs view) (pdf-view-text-job view))
             (setf working t))
           (let ((mark (pdf-view-marked view)))
             (when (and mark (pdf-mark-until mark))
               (let ((left (/ (- (pdf-mark-until mark) (get-internal-real-time)) internal-time-units-per-second)))
                 (if (plusp left)
                     (setf later (min (or later left) (float left)))
                     (progn (setf (pdf-view-marked view) nil)
                            (pdf-view-show buffer))))))))))
    (or working later)))

(defun pdf-view-take-in-page (view job)
  "Take in the page JOB drew for VIEW: kept among VIEW's IMAGES, in place of
one drawn as wide before; one that could not be drawn kept too, its picture
NIL, so that it is not tried again and again, and said when it is the page
shown. Its shape is kept when it is not the first page's (PDF-VIEW-NOTE-SHAPE)."
  (tuatara.runtime:debug-report :job "pdf view: page ~d drawn ~d pixels wide~:[, nothing drawn~;, picture ~:*~d~]"
                                (pdf-view-job-page job) (pdf-view-job-width job)
                                (and (pdf-view-job-image job) (tuatara.frontend:image-id (pdf-view-job-image job))))
  (unless (car (pdf-view-job-cancel job))
    (let ((page (pdf-view-job-page job)) (width (pdf-view-job-width job)))
      (setf (pdf-view-images view)
            (cons (let ((dark (and (pdf-view-job-image job) (pdf-view-job-result job))))
                    (make-pdf-page-picture page width (pdf-view-job-image job) (car dark) (cdr dark)))
                  (remove (pdf-view-drawn-as view page width) (pdf-view-images view))))
      (when (pdf-view-job-image job)
        (pdf-view-note-shape view page (pdf-view-job-image job)))
      (when (and (null (pdf-view-job-image job)) (eql page (pdf-view-page view)))
        (message "Page ~d could not be drawn (T shows its text)" page)))))

(defun pdf-view-wanted-pages (view)
  "The pages VIEW draws, the most wanted first: the one shown, then those
*PDF-VIEW-AHEAD* names, within its pages."
  (let ((page (pdf-view-page view)) (last (pdf-view-pages view)))
    (remove-duplicates
     (loop for step in (cons 0 *pdf-view-ahead*)
           for p = (+ page step)
           when (and (>= p 1) (or (null last) (<= p last))) collect p)
     :from-end t)))

(defun pdf-view-drawn-as (view page width)
  "The entry of VIEW's IMAGES of PAGE drawn WIDTH pixels wide, whether it
could be drawn or not; NIL when there is none."
  (find-if (lambda (entry) (and (eql (pdf-page-picture-page entry) page) (eql (pdf-page-picture-width entry) width)))
           (pdf-view-images view)))

(defun entry-octets (entry)
  "The memory ENTRY, one of a view's IMAGES, takes: its picture and its dark one."
  (flet ((size (image) (if image (length (tuatara.frontend:image-pixels image)) 0)))
    (+ (size (pdf-page-picture-image entry)) (size (pdf-page-picture-dark entry)))))

(defun pdf-view-let-go (view widths)
  "Let go of the pages VIEW keeps drawn past *PDF-VIEW-MEMORY*: those drawn
for another width than the page's of WIDTHS, (PAGE . WIDTH) each, or the shown
page's for one not among them, first, then those farthest from the page shown;
never the page shown as it is drawn now, nor more than 64 kept."
  (let* ((page (pdf-view-page view))
         (width (cdr (assoc page widths)))
         (ranked (sort (copy-list (pdf-view-images view)) #'<
                       :key (lambda (d)
                              (+ (abs (- (pdf-page-picture-page d) page))
                                 (if (eql (pdf-page-picture-width d)
                                          (cdr (or (assoc (pdf-page-picture-page d) widths) (assoc page widths))))
                                     0
                                     100000)))))
         (total 0) (kept '()))
    (loop for entry in ranked
          for count from 0
          do (incf total (entry-octets entry))
             (when (or (and (eql (pdf-page-picture-page entry) page) (eql (pdf-page-picture-width entry) width))
                       (and (<= total *pdf-view-memory*) (< count 64)))
               (push entry kept)))
    (when (< (length kept) (length (pdf-view-images view)))
      (setf (pdf-view-images view) (remove-if-not (lambda (d) (member d kept :test #'eq)) (pdf-view-images view))))))

(defun pdf-view-cancel-jobs (view &key text)
  "Stop the pages VIEW is drawing, forgetting them, and with TEXT the taking
out of its text too."
  (dolist (job (pdf-view-jobs view))
    (setf (car (pdf-view-job-cancel job)) t))
  (setf (pdf-view-jobs view) '())
  (let ((job (and text (pdf-view-text-job view))))
    (when job (setf (car (pdf-view-job-cancel job)) t))))

(defun pdf-view-forget (buffer)
  "Stop what is being made for BUFFER's PDF, when it is killed, and keep its
page and zoom for the next time."
  (let ((view (pdf-view-of buffer)))
    (when view
      (pdf-view-cancel-jobs view :text t)
      (unless (pdf-view-saved view) (pdf-view-keep-place view))
      (pdf-copy-drop view)
      (setf *pdf-views* (remove buffer *pdf-views*)))))

(defun pdf-view-quit ()
  "Keyboard-quit function: in a PDF's view, stop the pages being drawn, the
page shown not drawn again until you turn to another, zoom or read the PDF
again (\\[revert-buffer]); its text being taken out is a decoding job, which
STOP-DECODING stops."
  (let* ((buffer (current-buffer))
         (view (pdf-view-of buffer)))
    (when (and view (or (pdf-view-jobs view) (pdf-view-text-job view)))
      (pdf-view-cancel-jobs view)
      (setf (pdf-view-stopped view) (list (pdf-view-page view) (pdf-view-width buffer))))))

;;; The page and zoom of each PDF, for the next time

(defun parse-pdf-place-line (line)
  "The entry of the PDFs' places LINE writes, (PATH PAGE ZOOM FACTOR): the
page, page or width, the zoom factor and the PDF's path (STATE-LINE-PATH);
NIL for a line that makes no sense."
  (let* ((first (position #\Space line))
         (second (and first (position #\Space line :start (1+ first))))
         (third (and second (position #\Space line :start (1+ second)))))
    (when (and third (< (1+ third) (length line)) (whole-number line :end first :digits-only t :most-digits 18)
               (member (subseq line (1+ first) second) '("page" "width") :test #'string=))
      (let ((n (parse-decimal (subseq line (1+ second) third))))
        (list (state-line-path line (1+ third))
              (max 1 (parse-integer line :end first))
              (if (string= (subseq line (1+ first) second) "width") :width :page)
              (if (and n (< 0.05 n 20)) (float n) 1))))))

(defun pdf-place-line (entry)
  "The line of the PDFs' places for ENTRY, (PATH PAGE ZOOM FACTOR)."
  (destructuring-bind (path page zoom factor) entry
    (format nil "~d ~(~a~) ~,3f ~a" page zoom (float factor) (escape-path path))))

(define-state-list *pdf-places* "pdf-places" 'parse-pdf-place-line 'pdf-place-line '*pdf-view-places-kept*
  :path-of #'first :line-key (spaced-line-key 3 #'digits-word-p))

(defun read-pdf-places ()
  "The PDFs' places as kept: a list of (PATH PAGE ZOOM FACTOR), the latest
first (STATE-LIST-ENTRIES)."
  (state-list-entries *pdf-places*))

(defun pdf-view-keep-place (view)
  "Keep VIEW's page and zoom for the next time its PDF is opened: written in
the background, with what sessions side by side put there meanwhile
\(STATE-LIST-PUT); not for a copy of a file on another machine (REMOTE-COPY-P)."
  (setf (pdf-view-saved view) t)
  (unless (remote-copy-p (pdf-view-path view))
    (state-list-put *pdf-places* (list (list (pdf-view-path view) (pdf-view-page view)
                                             (pdf-view-zoom view) (pdf-view-factor view))))))

(defun pdf-view-changed (view)
  "Note that VIEW's page or zoom changed: kept once the view is left or next looked at."
  (setf (pdf-view-saved view) nil))

;;; Opening

(defun pdf-file-p (path)
  "True when the file at PATH is a PDF by its first octets (TUATARA.IO:FILE-HEAD),
whatever its name."
  (let ((head (tuatara.io:file-head path)))
    (and head (eq :pdf (nth-value 1 (tuatara.io:octets-kind head))))))

(defun pdf-view-visit (path show)
  "Show the PDF at PATH as its pages, with SHOW, a function of the buffer, when
it is a PDF by its octets and a program shut in by the sandbox can draw it;
the view already made for it, when there is one; at the page and zoom it was
left at. Returns the buffer, or NIL for a file visited as usual (not a PDF,
or nothing to draw it with, which is said)."
  (let ((native (file-view-path path)))
    (when (and native (pdf-file-p native)
               (file-view-can-draw-p native (find-pdf-decoder)
                                     (no-decoder-words "PDFs" *pdf-decoders*)))
      (file-view-show native *pdf-views* (lambda (b) (let ((v (pdf-view-of b))) (and v (pdf-view-path v))))
                      (lambda () (pdf-view-make native)) show))))

(defun pdf-view-make (native &key make reading words (zoom :page))
  "A new view of the PDF at NATIVE, at the page and zoom it was left at, else
at its first page fitted as ZOOM says (:page, the whole page in the window, or
:width, its width), its text being taken out. MAKE is its MAKER. READING and
WORDS are as a PDF-VIEW has them, for a document shown as the PDF made of it."
  (let ((buffer (make-file-view-buffer native
                                       'pdf-view-mode
                                       (format nil "Reading ~a...~%" (tuatara.io:native-file-name native))
                                       "its pages"))
        (view (let ((view (make-pdf-view native)))
                (setf (pdf-view-maker view) make (pdf-view-reading view) reading
                      (pdf-view-words view) words (pdf-view-zoom view) zoom)
                view))
        (place (find native (read-pdf-places) :key #'first :test #'equal)))
    (when place
      (destructuring-bind (page zoom factor) (rest place)
        (setf (pdf-view-page view) page (pdf-view-zoom view) zoom (pdf-view-factor view) factor)))
    (setf (pdf-view-stamp view) (tuatara.buffer:buffer-local buffer :viewed-stamp)
          (buffer-owned-keymap buffer 'pdf-view) *pdf-view-override-keymap*
          (tuatara.buffer:buffer-local buffer :refill) (lambda (buffer)
                                                         (pdf-view-reload buffer)
                                                         (message "Read ~a again" (tuatara.buffer:buffer-name buffer)))
          (tuatara.buffer:buffer-local buffer 'pdf-view) view)
    (push buffer *pdf-views*)
    (pdf-view-start-text view buffer)
    buffer))

(defun pdf-view-reload (buffer)
  "Read the PDF BUFFER shows again, as it is on disk now: its text and pages
taken out and drawn anew, at the same page (in its text, the page point is
on), zoom and place on the page (the last page, when it has fewer now), a
place marked or clicked forgotten. The page shown stays on screen until its
new picture comes."
  (let ((view (pdf-view-of buffer)))
    (when view
      (pdf-view-cancel-jobs view :text t)
      ;; in its text, the page point is on, where point goes once the text is read again
      (setf (pdf-view-page view) (pdf-view-page-now buffer)
            (pdf-view-images view) '()
            (pdf-view-info view) ""
            (pdf-view-stopped view) nil
            (pdf-view-spot view) nil
            (pdf-view-marked view) nil)
      (pdf-view-start-text view buffer))))

;;; Pages and text

(defun pdf-view-text-p (buffer)
  "True when BUFFER, a PDF's view, shows its text: turned to it, or pictures not shown."
  (or (tuatara.buffer:buffer-local buffer :image-hidden)
      (not (pictures-shown-p))))

(defun pdf-view-page-at (view end)
  "The page of VIEW's PDF whose text holds the line ending at octet END: one
more than the pages beginning before END (its PAGE-STARTS, by halves)."
  (let ((starts (pdf-view-page-starts view)))
    (1+ (tuatara.runtime:bisect (middle 0 (length starts)) (< (svref starts middle) end)))))

(defun text-page-starts (text marks)
  "Where in TEXT, a PDF's text (PDF-PAGES-TEXT), each page after the first
begins, in octets, as a vector: MARKS, the characters where the lines saying
so begin, PDF-PAGES-TEXT's second value, counted in octets."
  (map 'simple-vector (tuatara.text:make-octet-counter text) marks))

(defun pdf-view-text-page (buffer)
  "The page point is on in BUFFER, a PDF's view showing its text (PDF-VIEW-PAGE-AT)."
  (pdf-view-page-at (pdf-view-of buffer) (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-point buffer))))

(defun pdf-view-page-start (view page)
  "Where in VIEW's text PAGE begins, in octets; NIL for a page past those it has."
  (let ((starts (pdf-view-page-starts view)))
    (cond ((<= page 1) 0)
          ((<= (- page 2) (1- (length starts))) (svref starts (- page 2))))))

(defun pdf-view-go (page &key (top 0))
  "Show PAGE of the PDF in the current buffer, from its row TOP (:BOTTOM for
its last rows): in its pages, or in its text the line where the page begins."
  (let* ((buffer (current-buffer))
         (view (pdf-view-of buffer))
         (page (max 1 (min page (or (pdf-view-pages view) most-positive-fixnum)))))
    (if (pdf-view-text-p buffer)
        (let ((at (pdf-view-page-start view page)))
          (if at
              (goto at)
              (message "No page ~d in the text" page)))
        (progn
          (setf (pdf-view-page view) page (pdf-view-top view) top)
          (pdf-view-changed view)
          (pdf-view-show buffer)))
    page))

(defun pdf-view-page-now (buffer)
  "The page of BUFFER, a PDF's view, as shown: in its text, where point is."
  (if (pdf-view-text-p buffer)
      (pdf-view-text-page buffer)
      (pdf-view-page (pdf-view-of buffer))))

;; the modal keymaps are defined in a file loaded after this one
(declaim (special *tuatara-support-keymap*))

(defun pdf-view-usual (keys)
  "Do what KEYS do outside a PDF's view, as in the text of any buffer: the modal
support keys, then the global ones."
  (let* ((specs (tuatara.frontend:parse-key-sequence keys))
         (command (or (lookup-key *tuatara-support-keymap* specs)
                      (lookup-key *global-keymap* specs))))
    (when (and command (symbolp command) (not (eq command :undefined)) (fboundp command))
      (funcall command))))

(defmacro define-pdf-view-command (name keys doc &body body)
  "Define NAME, a command of a PDF's view documented by DOC, whose BODY runs
on the pages, and which in the text does what KEYS do in any text
\(PDF-VIEW-USUAL)."
  `(define-command ,name ()
     ,doc
     (let* ((buffer (current-buffer)) (view (pdf-view-of buffer)))
       (declare (ignorable view))
       (cond ((null view))
             ((and ,keys (pdf-view-text-p buffer)) (pdf-view-usual ,keys))
             (t ,@body)))))

(defun pdf-view-turn (buffer view step)
  "Turn BUFFER's VIEW of a PDF STEP pages on (back when negative) from the
page shown; at the last or the first page, say so."
  (let ((page (+ (pdf-view-page-now buffer) step)))
    (cond ((< page 1) (message "The first page"))
          ((and (pdf-view-pages view) (> page (pdf-view-pages view))) (message "The last page"))
          (t (pdf-view-go page)))))

(defun pdf-view-turn-shown (step text-keys)
  "Turn a PDF's view STEP pages on, back when negative (PDF-VIEW-TURN): the
current buffer's when it is one, else the first one a window shows, or say
that none is shown. In the current view's text, a key typed that is among
TEXT-KEYS, key descriptions, does what it does in any text instead
\(PDF-VIEW-USUAL); in the text otherwise, it goes to where the page begins,
from and at the point of the window showing it."
  (let* ((own (current-buffer))
         (window (and (not (pdf-view-of own))
                      (find-if (lambda (w) (pdf-view-of (tuatara.display:window-buffer w))) (editor-windows))))
         (buffer (if window (tuatara.display:window-buffer window) own))
         (typed (tuatara.frontend:key-sequence-description *this-command-keys*)))
    (cond ((not (pdf-view-of buffer)) (message "No PDF is shown"))
          ((and (eq buffer own) (pdf-view-text-p own) (member typed text-keys :test #'string=))
           (pdf-view-usual typed))
          ((null window) (pdf-view-turn buffer (pdf-view-of buffer) step))
          ;; the text in another window: turned from that window's own point, which it then keeps
          (t (let ((kept (tuatara.buffer:buffer-point buffer)))
               (setf (tuatara.buffer:buffer-point buffer) (tuatara.display:window-point window))
               (unwind-protect
                    (with-buffer-current (buffer)
                      (pdf-view-turn buffer (pdf-view-of buffer) step)
                      (setf (tuatara.display:window-point window) (tuatara.buffer:buffer-point buffer)))
                 (setf (tuatara.buffer:buffer-point buffer) kept)))))))

(define-command pdf-view-next-page ()
  "Turn to the next page of the PDF: the one in the current buffer, or else the
first one another window shows, so that a PDF beside the text it was made from
is read on without leaving that text. In the PDF's text it goes to where the
next page begins, but \\`l' and \\`C-f' move as they do in any text."
  (pdf-view-turn-shown 1 '("l" "C-f")))

(define-command pdf-view-previous-page ()
  "Turn to the page before in the PDF: the one in the current buffer, or else
the first one another window shows. In the PDF's text it goes to where the
page before begins, but \\`h' and \\`C-b' move as they do in any text."
  (pdf-view-turn-shown -1 '("h" "C-b")))

(define-pdf-view-command pdf-view-first-page "g h"
  "Turn to the first page of the PDF. In its text, move as \\`g h' does in any text."
  (pdf-view-go 1))

(define-pdf-view-command pdf-view-last-page "g l"
  "Turn to the last page of the PDF. In its text, move as \\`g l' does in any text."
  (if (pdf-view-pages view)
      (pdf-view-go (pdf-view-pages view))
      (message "The pages are still being counted")))

(define-pdf-view-command pdf-view-page-top "g g"
  "Show the top of the page. In its text, move as \\`g g' does in any text."
  (setf (pdf-view-top view) 0)
  (pdf-view-show buffer))

(define-pdf-view-command pdf-view-page-end "g e"
  "Show the bottom of the page. In its text, move as \\`g e' does in any text."
  (setf (pdf-view-top view) :bottom)
  (pdf-view-show buffer))

(define-pdf-view-command pdf-view-goto-page nil
  "Turn to a page of the PDF by its number, asked for; in its text, go to where it begins."
  (let* ((last (pdf-view-pages view))
         (typed (read-string (format nil "Go to page~@[ (1-~d)~]: " last)))
         (page (whole-number typed)))
    (if page
        (pdf-view-go page)
        (message "No page number: ~a" typed))))

(defun pdf-view-last-top (buffer view)
  "The row of the page shown in BUFFER, VIEW's, from which its last rows fill
the window: 0 for a page no taller than the window, or while it is not drawn
yet. A page fitted whole may be a pixel or two taller, which is nothing to
scroll."
  (let ((window (buffer-window buffer))
        (image (tuatara.buffer:buffer-local buffer :image)))
    (if (and image window)
        (let ((over (- (nth-value 1 (pdf-view-image-cells image)) (tuatara.display:window-height window)))
              (whole (and (not (eq (pdf-view-zoom view) :width)) (= 1 (pdf-view-factor view)))))
          (if (<= over (if whole 1 0)) 0 over))
        0)))

(define-pdf-view-command pdf-view-scroll-down "j"
  "Scroll the page down, and at its end on to the top of the next. In its
text, move as \\`j' does in any text."
  (let ((last-top (pdf-view-last-top buffer view)))
    (when (eq (pdf-view-top view) :bottom) (setf (pdf-view-top view) last-top))
    (cond ((< (pdf-view-top view) last-top)
           (setf (pdf-view-top view) (min last-top (+ (pdf-view-top view) *pdf-view-scroll-rows*)))
           (pdf-view-show buffer))
          ((and (pdf-view-pages view) (>= (pdf-view-page view) (pdf-view-pages view)))
           (message "The end of the last page"))
          (t (pdf-view-go (1+ (pdf-view-page view)))))))

(define-pdf-view-command pdf-view-scroll-up "k"
  "Scroll the page up, and at its top on to the end of the page before. In
its text, move as \\`k' does in any text."
  (when (eq (pdf-view-top view) :bottom)
    (setf (pdf-view-top view) (pdf-view-last-top buffer view)))
  (cond ((plusp (pdf-view-top view))
         (setf (pdf-view-top view) (max 0 (- (pdf-view-top view) *pdf-view-scroll-rows*)))
         (pdf-view-show buffer))
        ((<= (pdf-view-page view) 1)
         (message "The top of the first page"))
        (t (pdf-view-go (1- (pdf-view-page view)) :top :bottom))))

(define-command pdf-view-scroll-by-wheel ()
  "Scroll the page as the mouse wheel turned, as \\[pdf-view-scroll-down] and
\\[pdf-view-scroll-up] do: down for \\`<wheel-down>', on to the next page at
a page's end (each turn a page, the page fitted whole), up for
\\`<wheel-up>'. In its text, scroll as the wheel does in any text."
  (let* ((buffer (current-buffer))
         (key (editor-this-key *editor*))
         (up (and key (eq (tuatara.frontend:key-base key) :wheel-up))))
    (cond ((or (null (pdf-view-of buffer)) (pdf-view-text-p buffer)) (scroll-by-wheel))
          (up (pdf-view-scroll-up))
          (t (pdf-view-scroll-down)))))

(define-pdf-view-command pdf-view-scroll-right "L"
  "Scroll a page wider than the window to the right. In its text, move as \\`L' does in any text."
  (incf (pdf-view-left view) *pdf-view-scroll-columns*)
  (pdf-view-show buffer))

(define-pdf-view-command pdf-view-scroll-left "H"
  "Scroll a page wider than the window to the left. In its text, move as \\`H' does in any text."
  (setf (pdf-view-left view) (max 0 (- (pdf-view-left view) *pdf-view-scroll-columns*)))
  (pdf-view-show buffer))

(defun pdf-view-zoom-words (view)
  "VIEW's zoom as the mode line says it: fit page, fit width, or how large in per cent."
  (if (= 1 (pdf-view-factor view))
      (if (eq (pdf-view-zoom view) :width) "fit width" "fit page")
      (format nil "~d%" (round (* 100 (pdf-view-factor view))))))

(defun pdf-view-set-zoom (buffer view zoom factor)
  "Fit VIEW's pages, in BUFFER, as ZOOM says, :PAGE or :WIDTH, FACTOR times
larger; the page drawn anew for it."
  (setf (pdf-view-zoom view) zoom
        (pdf-view-factor view) (max 0.1 (min 10 factor))
        (pdf-view-left view) 0)
  (pdf-view-changed view)
  (pdf-view-show buffer)
  (message "Zoom: ~a" (pdf-view-zoom-words view)))

(define-pdf-view-command pdf-view-zoom-in nil
  "Draw the PDF's pages larger, by *PDF-VIEW-ZOOM-STEP*; scroll with
\\<pdf-view-mode>\\[pdf-view-scroll-down], \\[pdf-view-scroll-up],
\\[pdf-view-scroll-left] and \\[pdf-view-scroll-right]."
  (pdf-view-set-zoom buffer view (pdf-view-zoom view) (* (pdf-view-factor view) *pdf-view-zoom-step*)))

(define-pdf-view-command pdf-view-zoom-out nil
  "Draw the PDF's pages smaller, by *PDF-VIEW-ZOOM-STEP*."
  (pdf-view-set-zoom buffer view (pdf-view-zoom view) (/ (pdf-view-factor view) *pdf-view-zoom-step*)))

(define-pdf-view-command pdf-view-zoom-reset nil
  "Draw the PDF's pages at the size of the fit chosen again, page or width
(\\<pdf-view-mode>\\[pdf-view-fit-page], \\[pdf-view-fit-width]), no longer zoomed in or out."
  (pdf-view-set-zoom buffer view (pdf-view-zoom view) 1))

(define-pdf-view-command pdf-view-fit-page nil
  "Draw the PDF's pages as large as the window shows them whole."
  (pdf-view-set-zoom buffer view :page 1))

(define-pdf-view-command pdf-view-fit-width nil
  "Draw the PDF's pages as wide as the window, to scroll down."
  (pdf-view-set-zoom buffer view :width 1))

(define-pdf-view-command pdf-view-toggle-dark nil
  "Show the PDF's pages dark, white as the theme's background and black as its
text, or as they are again; for every PDF while the editor runs
(*PDF-VIEW-DARK-PAGES*)."
  (setf *pdf-view-dark-pages* (not *pdf-view-dark-pages*))
  (pdf-view-show buffer)
  (message "Pages ~:[as they are~;dark~]" *pdf-view-dark-pages*))

(define-command pdf-view-toggle-text (:cursors :once)
  "Switch the PDF's view between its pages and its text, to read, search and
copy; the text opens at the page shown, and the pages at the page point is on.
A Word document, an Excel workbook, a PowerPoint presentation or an
OpenDocument file shown as its pages is switched to it read as text, as an Org
note, and back with the same key; one from outside, opened safely, to the text of its pages instead."
  (let* ((buffer (current-buffer)) (view (pdf-view-of buffer)))
    (cond ((null view))
          ((pdf-view-reading view) (funcall (pdf-view-reading view) buffer))
          ((not (pictures-shown-p))
           (message "Pages are not shown here: the text it is"))
          (t (let ((page (pdf-view-page-now buffer))
                   (text (not (tuatara.buffer:buffer-local buffer :image-hidden))))
               (setf (tuatara.buffer:buffer-local buffer :image-hidden) text)
               (pdf-view-go page)
               (message "~:[Pages~;Text~], page ~d~:[~;; the text of its pages, the document not being read as ~
                         text, being from outside~]"
                        text page (and text (tuatara.buffer:buffer-local buffer :reading-withheld))))))))

(define-pdf-view-command pdf-view-search "C-s"
  "Find text in the PDF and turn to its page: from the page shown on, asked
for; again with nothing typed, the next place of the same text. Case is
ignored while the text has no capital letter, in every language (é finds É).
The search runs in the background, \\[keyboard-quit] stopping it. In its
text, search as \\`C-s' does in any text."
  (let* ((last (pdf-view-last-search view))
         (typed (read-string (format nil "Search the PDF~@[ (~a)~]: " (car last))))
         (query (if (and (string= typed "") last) (car last) typed))
         (rope (tuatara.buffer:buffer-text buffer)))
    (if (string= query "")
        (message "Nothing to search for")
        (let ((from (min (tuatara.text:rope-octet-length rope)
                         (if (and last (string= query (car last)) (string= typed ""))
                             (1+ (cdr last))
                             (or (pdf-view-page-start view (pdf-view-page view)) 0)))))
          (start-viewer-search
           buffer (format nil "~s" query)
           (lambda (stop)
             (matcher-search rope (make-pattern-matcher query :regex nil) from (tuatara.text:rope-octet-length rope)
                             :stop stop))
           (lambda (&optional found end)
             (cond ((eq end :stopped) (message "Search stopped"))
                   (found
                    (let ((page (pdf-view-page-at view (tuatara.buffer:buffer-line-end buffer found))))
                      (setf (pdf-view-last-search view) (cons query found))
                      (pdf-view-go page)
                      (message "Page ~d: ~a" page
                               (string-trim " " (tuatara.text:rope-string
                                                 rope :start (tuatara.buffer:buffer-line-start buffer found)
                                                      :end (tuatara.buffer:buffer-line-end buffer found))))))
                   (t
                    (setf (pdf-view-last-search view) (cons query -1))
                    (message "No more of ~s; \\[pdf-view-search] RET again searches from the start" query)))))))))

;;; A place on a page

(defparameter *pdf-view-mark-seconds* 1.5
  "How long a place shown on a PDF's page stays marked (PDF-VIEW-SHOW-PLACE).")

(defun marked-colours ()
  "The colours a mark on a page is laid over in, a list of two for
MARKED-IMAGE: the background colours of the faces :pdf-view-mark and
:default, as #RRGGBB or NIL; taken on the editor's thread."
  (list (tuatara.display:colour-hex (nth-value 1 (tuatara.display:resolve-face-spec :pdf-view-mark)))
        (tuatara.display:colour-hex (nth-value 1 (tuatara.display:resolve-face-spec :default)))))

(defun marked-image (image box &optional (colours (marked-colours)))
  "A copy of IMAGE with BOX, (LEFT TOP RIGHT BOTTOM) as fractions of it from
its top left, laid over in the background colour of the face :pdf-view-mark,
the page showing through; turned about (reverse video) where the theme gives
that face no colour. COLOURS are the faces' colours as MARKED-COLOURS gives
them."
  (let* ((width (tuatara.frontend:image-width image))
         (height (tuatara.frontend:image-height image))
         (channels (tuatara.frontend:image-channels image))
         (pixels (copy-seq (tuatara.frontend:image-pixels image)))
         (colour (first colours))
         (default (second colours)))
    (declare (type (simple-array (unsigned-byte 8) (*)) pixels))
    (destructuring-bind (left top right bottom) box
      (let ((x0 (max 0 (min (1- width) (floor (* left width)))))
            (x1 (max 1 (min width (ceiling (* right width)))))
            (y0 (max 0 (min (1- height) (floor (* top height)))))
            (y1 (max 1 (min height (ceiling (* bottom height))))))
        (setf x1 (max x1 (min width (+ x0 2))) y1 (max y1 (min height (+ y0 2))))
        (multiple-value-bind (red green blue)
            ;; the face's own colour only when it differs from the page's ground
            (and colour (not (equal colour default)) (>= channels 3) (tuatara.display:parse-hex-colour colour))
          (flet ((tint (i colour) (setf (aref pixels i) (round (+ (* 2 (aref pixels i)) (* 3 colour)) 5))))
            (loop for y from y0 below y1
                  do (loop for x from x0 below x1
                           for at = (* channels (+ x (* y width)))
                           do (if red
                                  (progn (tint at red) (tint (+ at 1) green) (tint (+ at 2) blue))
                                  (loop for i from at below (+ at (min channels 3))
                                        do (setf (aref pixels i) (- 255 (aref pixels i)))))))))))
    (tuatara.frontend:make-image width height channels pixels)))

(defun pdf-view-marked-image (buffer view image fitted)
  "IMAGE, the picture of the page VIEW, BUFFER's, shows, with the place marked
on it laid over it while the mark lasts (MARKED-IMAGE), made once for each
picture in the background (PDF-PICTURE-LATER), IMAGE alone shown meanwhile.
The mark's moment begins when it is first shown, and again when first shown
on a picture FITTED, drawn for the window as it is now, so that it ends even
when that picture never comes."
  (let ((mark (pdf-view-marked view)))
    (cond ((not (and mark (eql (pdf-mark-page mark) (pdf-view-page view)))) image)
          ((eq image (pdf-mark-source mark)) (pdf-mark-image mark))
          (t (when (or (null (pdf-mark-until mark)) (and fitted (not (pdf-mark-fitted mark))))
               (setf (pdf-mark-fitted mark) fitted
                     (pdf-mark-until mark) (+ (get-internal-real-time)
                                              (round (* *pdf-view-mark-seconds* internal-time-units-per-second)))))
             (setf (pdf-mark-source mark) image
                   (pdf-mark-image mark) image)
             (let ((box (pdf-mark-box mark)) (colours (marked-colours)))
               (pdf-picture-later buffer (lambda () (marked-image image box colours))
                                  (lambda (marked)
                                    (when (and marked (eq (pdf-mark-source mark) image))
                                      (setf (pdf-mark-image mark) marked)))))
             image))))

(defun pdf-view-scroll-to-mark (view window columns rows)
  "Scroll VIEW, shown in WINDOW, so that its mark is in sight, once, its page
COLUMNS by ROWS cells drawn: a third of the way down the window when it was
out of sight."
  (let ((mark (pdf-view-marked view)))
    (when (and window (pdf-mark-scroll mark) (eql (pdf-mark-page mark) (pdf-view-page view)))
      (setf (pdf-mark-scroll mark) nil)
      (destructuring-bind (left top right bottom) (pdf-mark-box mark)
        (declare (ignore right))
        (let* ((height (tuatara.display:window-height window))
               (width (tuatara.display:window-width window))
               (first-row (floor (* top rows)))
               (last-row (ceiling (* bottom rows)))
               (column (floor (* left columns)))
               (shown-top (if (eq (pdf-view-top view) :bottom) (max 0 (- rows height)) (pdf-view-top view))))
          (unless (and (<= shown-top first-row) (<= last-row (+ shown-top height)))
            (setf (pdf-view-top view) (max 0 (- first-row (floor height 3)))))
          (unless (<= (pdf-view-left view) column (+ (pdf-view-left view) width -1))
            (setf (pdf-view-left view) (max 0 (- column (floor width 4))))))))))

(defun pdf-view-show-place (buffer page left top right bottom)
  "Turn BUFFER, a PDF's view, to PAGE and show the place on it from LEFT, TOP
to RIGHT, BOTTOM, fractions of the page from its top left: scrolled into
sight and marked for *PDF-VIEW-MARK-SECONDS* in the face :pdf-view-mark, laid
over the page's picture. The place is the spot
\\<pdf-view-mode>\\[pdf-view-show-source] starts from after. Where pictures
are not shown, the view of the text goes to where the page begins. True when
the place is marked, NIL when only the page is shown."
  (let ((view (pdf-view-of buffer)))
    (setf (pdf-view-spot view) (list page (/ (+ left right) 2) (/ (+ top bottom) 2)))
    (if (pdf-view-text-p buffer)
        (progn (with-buffer-current (buffer) (pdf-view-go page))
               nil)
        (let ((same (eql page (pdf-view-page view))))
          (setf (pdf-view-marked view) (make-pdf-mark page (list left top right bottom)))
          (with-buffer-current (buffer) (pdf-view-go page :top (if same (pdf-view-top view) 0)))
          t))))

(defun pdf-view-place-shown (buffer)
  "The place BUFFER, a PDF's view, shows, as three values: the page and a
point on it as fractions of the page from its top left. On the pages,
the spot last shown or clicked when it is on the page shown and in sight,
else the middle of the window; in the text, the page point is on, its line's
place down the page's text."
  (let ((view (pdf-view-of buffer)))
    (if (pdf-view-text-p buffer)
        (let* ((page (pdf-view-text-page buffer))
               (start (or (pdf-view-page-start view page) 0))
               (end (or (pdf-view-page-start view (1+ page)) (tuatara.buffer:buffer-size buffer)))
               (first (tuatara.buffer:buffer-line-number buffer start))
               (lines (max 1 (- (tuatara.buffer:buffer-line-number buffer end) first))))
          (values page 0.5 (min 1 (/ (- (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer))
                                       first)
                                    lines))))
        (let ((image (tuatara.buffer:buffer-local buffer :image))
              (window (buffer-window buffer))
              (spot (pdf-view-spot view))
              (page (pdf-view-page view)))
          (if (not (and image window (numberp (pdf-view-top view))))
              (values page 0.5 0.5)
              (multiple-value-bind (columns rows) (pdf-view-image-cells image)
                (let* ((top (pdf-view-top view)) (left (pdf-view-left view))
                       (height (min rows (tuatara.display:window-height window)))
                       (width (min columns (tuatara.display:window-width window))))
                  (if (and spot (eql (first spot) page)
                           (<= top (* (third spot) rows) (+ top height))
                           (<= left (* (second spot) columns) (+ left width)))
                      (values page (second spot) (third spot))
                      (values page (/ (+ left (/ width 2)) (max 1 columns))
                                   (/ (+ top (/ height 2)) (max 1 rows)))))))))))

(defun pdf-view-place-at (buffer column row)
  "The place on the page BUFFER, a PDF's view, shows at screen cell COLUMN,
ROW, as three values: the page and the cell's middle as fractions of the page
from its top left; it becomes the spot
\\<pdf-view-mode>\\[pdf-view-show-source] starts from. NIL off the page, or
where its picture is not shown."
  (let* ((view (pdf-view-of buffer))
         (window (window-at-cell column row))
         (image (and view (not (pdf-view-text-p buffer)) (tuatara.buffer:buffer-local buffer :image)))
         (offset (tuatara.buffer:buffer-local buffer :image-offset)))
    (multiple-value-bind (cell-width cell-height) (picture-cell-pixels)
      (when (and image cell-width window (eq buffer (tuatara.display:window-buffer window)))
        (let ((fx (/ (* (+ (- column (tuatara.display:area-left window)) (or (second offset) 0) 1/2) cell-width)
                     (tuatara.frontend:image-width image)))
              (fy (/ (* (+ (- row (tuatara.display:window-text-top window)) (or (first offset) 0) 1/2) cell-height)
                     (tuatara.frontend:image-height image))))
          (when (and (<= 0 fx 1) (<= 0 fy 1))
            (setf (pdf-view-spot view) (list (pdf-view-page view) fx fy))
            (values (pdf-view-page view) fx fy)))))))

;;; What the PDF says of itself, and the files embedded in it

(define-pdf-view-command pdf-view-facts nil
  "Show what the PDF says of itself, as help: title, subject, author, the
programs that made it (creator and producer), when it was made and changed,
its version, encryption and what it allows, JavaScript, forms, pages and
their size, as its program reads them in the sandbox; the file's own name and
size first. The PDF's words may be false: they are what it says. For a
document shown as a PDF made of it (an Office document's pages), what the
document itself says, as \\[show-file-metadata] shows it, never what the PDF
made of it says."
  (let ((path (pdf-view-path view)))
    (if (pdf-view-maker view)
        (show-file-metadata)
        (progn
          (pdf-view-task view buffer (format nil "Reading what ~a says of itself" (tuatara.io:native-file-name path))
                         (lambda (fd)
                           (let ((spec (getf (find-pdf-decoder) :info)))
                             (and spec
                                  (multiple-value-bind (output outcome said)
                                      (tuatara.io:sandbox-run (first spec)
                                                              (cons "-isodates" (rest spec))
                                                              :input fd
                                                              :output-limit 65536)
                                    (if (eq outcome :done)
                                        ;; its File size is of what it read through a pipe: 0, not the file's
                                        ;; each field a line, the line breaks of the PDF's own words written out
                                        (format nil "~{~a~%~}"
                                                (mapcar #'escape-controls
                                                        (remove-if (lambda (field)
                                                                   (uiop:string-prefix-p "File size:" field))
                                                                   (info-fields (tuatara.text:lenient-string output)))))
                                        (sandbox-outcome-words outcome said :label (first spec)))))))
                         (lambda (facts)
                           (show-help (format-with-keys
                                       nil (concatenate 'string
                                                        "What ~a says of itself, read in the sandbox~%~%"
                                                        "File:           ~a~%"
                                                        "File size:      ~:d octets~%~%~a")
                                       (tuatara.io:native-file-name path)
                                       path
                                       (let ((stamp (tuatara.io:path-stamp path :failure nil)))
                                         (and stamp (tuatara.io:stamp-size stamp)))
                                       (or facts "Nothing could be read."))))
                         :quiet t)
          (message "Reading what ~a says of itself..." (tuatara.io:native-file-name path))))))

(define-major-mode pdf-attachments-mode special-mode
  "The files embedded in a PDF (\\<pdf-view-mode>\\[pdf-view-attachments] in
its view), one a line: \\<pdf-attachments-mode>\\[pdf-view-attachment-save] or
\\`RET' on one saves it where you say, taken out of the PDF in the sandbox and
never opened; \\[list-next-entry] and \\[list-previous-entry] go from one to
the next. \\[search-filter-regex] narrows the list to the files whose lines
match what is typed, as in every list, and the keys work on the file on the
line. Read-only; \\`q' closes."
  :lighter "Embedded" :interactive nil)

(defmethod list-entry-noun ((mode pdf-attachments-mode))
  "The list of a PDF's embedded files lists embedded files."
  "embedded file")

(defvar *pdf-attachments-keymap* (mode-keymap 'pdf-attachments-mode)
  "Keys of the list of a PDF's embedded files (pdf-attachments-mode's keymap).")

(defun embedded-names (listing)
  "The files a PDF holds, from LISTING, what its program printed of them (its
count, \"N embedded files\", then a line N: NAME each, N from 1 in turn), as a
list of (NUMBER NAME). A line of a name that does not read as the next
file's goes on with that name. As a second value, true when where one name
ends is in doubt: more lines read as files' than the count says, so that a
name holds a line that reads as another's, and the names may be split
otherwise than the files are."
  (let* ((lines (uiop:split-string listing :separator '(#\Newline)))
         (count (whole-number (first lines) :end (position #\Space (first lines))))
         (names '()) (taken 0) (numbered 0))
    ;; each name kept as its lines, the last first, joined once all are read
    (dolist (line (rest lines))
      (let* ((colon (position #\: line))
             (number (and colon (whole-number line :end colon))))
        (when (and number count (<= 1 number count)) (incf numbered))
        (cond ((and number (= number (1+ taken)))
               (incf taken)
               (push (list number (list (string-trim " " (subseq line (1+ colon))))) names))
              ((and names (plusp (length line)))
               (push line (second (first names)))))))
    (values (loop for (number parts) in (nreverse names)
                  collect (list number (format nil "~{~a~^ ~}" (reverse parts))))
            (and count (> numbered count)))))

(defun pdf-detach-program ()
  "The program that lists and takes out the files embedded in a PDF, the :DETACH
of the decoder in use; refused when the decoder has none."
  (or (getf (find-pdf-decoder) :detach)
      (refuse "The PDF decoder set has no program for embedded files (its :detach)")))

(define-pdf-view-command pdf-view-attachments nil
  "List the files embedded in the PDF, in a buffer beside it, as its program
reads them in the sandbox; there,
\\<pdf-attachments-mode>\\[pdf-view-attachment-save] saves one. For a
document shown as a PDF made of it (an Office document's pages), say that
what it holds is named in what it says of itself (\\[pdf-view-facts]): the
PDF made of it holds none of its files."
  (let* ((path (pdf-view-path view))
         (detach (if (pdf-view-maker view)
                     (progn (message "~a is shown as a PDF made of it, which holds none of its files: ~
                                      \\<pdf-view-mode>\\[pdf-view-facts] names what it holds"
                                     (tuatara.io:native-file-name path))
                            (return-from pdf-view-attachments nil))
                     (pdf-detach-program))))
    (pdf-view-task view buffer (format nil "Reading the files embedded in ~a" (tuatara.io:native-file-name path))
                   (lambda (fd)
                     (multiple-value-bind (output outcome said)
                         (tuatara.io:sandbox-run detach '("-list" "fd://0") :input fd :output-limit 1048576)
                       (if (eq outcome :done)
                           (multiple-value-bind (names doubtful) (embedded-names (tuatara.text:lenient-string output))
                             (if doubtful (list* :doubtful names) names))
                           (list :failed (sandbox-outcome-words outcome said :label detach)))))
                   (lambda (names &aux (doubtful (and (eq (first names) :doubtful) (pop names))))
                     (cond ((eq (first names) :failed)
                            (message "The embedded files could not be read: ~a" (second names)))
                           ((null names)
                            (message "~a has no embedded files" (tuatara.io:native-file-name path)))
                           (t
                            (let ((list (set-search-filtering (buffer-in-mode "*PDF embedded files*"
                                                                              'pdf-attachments-mode)
                                                              :nouns "embedded files")))
                              ;; another PDF's files, or these read again: shown whole
                              (drop-search-filters list)
                              (render-pieces list (mapcar (lambda (entry)
                                                            (format nil
                                                                    "~3d  ~a~%"
                                                                    (first entry)
                                                                    (escape-controls (second entry))))
                                                          names)
                                             :entries names :point :start)
                              (setf (tuatara.buffer:buffer-local list :sandboxed) t
                                    (buffer-given-directory list)
                                    (tuatara.io:parent-path path)
                                    (tuatara.buffer:buffer-local list 'pdf-attachments-view) view)
                              (display-buffer list :other t)
                              (message "~d embedded file~:p~:[~;, where one name ends in doubt (a name holds a ~
                                        line that reads as another's)~]: ~
                                        \\<pdf-attachments-mode>\\[pdf-view-attachment-save] saves the one on the line"
                                       (length names) doubtful)))))
                   :quiet t)
    (message "Reading the files embedded in ~a..." (tuatara.io:native-file-name path))))

(define-command pdf-view-attachment-save ()
  "Save the embedded file on the current line where you say, a new file, or
one there after asking: taken out of the PDF in the sandbox, as its program
reads it, and written as it is, never opened. Offered beside the PDF, or,
when the PDF is evidence (*EVIDENCE-DIRECTORIES*) or nothing may be written
beside it, where *COPY-OUT-DIRECTORY* says. Up to 64 MB. In a list narrowed by
search filters, the file on the line among those they leave."
  (visit-entry-at nil))

(defmethod visit-entry ((mode pdf-attachments-mode) list entry other)
  "Save ENTRY, the embedded file on the line of LIST, as
\\[pdf-view-attachment-save] does, OTHER or not."
  (declare (ignore other))
  (let ((view (tuatara.buffer:buffer-local list 'pdf-attachments-view)))
    (when view
      (destructuring-bind (number name) entry
        (let ((suggested (attachment-file-name name (format nil "attachment-~d" number)))
              (shown (escape-controls name))
              (detach (pdf-detach-program)))
          ;; where to offer it is found away from the editor's thread: a drive may not answer
          (copy-out-directory-later
           (pdf-view-path view)
           (lambda (directory)
             (let* ((typed (read-native-path (format nil "Save ~a to: " suggested) :kind :any
                                             :initial (concatenate 'string (abbreviated-path directory) suggested)
                                             :writing t))
                    (remote (and typed (remote-name-p typed)))
                    ;; a directory chosen: the file goes in it under the name suggested
                    (target (and typed
                                 (if (if remote
                                         (uiop:string-suffix-p typed "/")
                                         (eq (tuatara.io:path-kind typed) :directory))
                                     (concatenate 'string (tuatara.io:slash-ended typed) suggested)
                                     typed))))
               (when (and target
                          ;; on another machine nothing is written over: (2) and so on (COPY-OUT)
                          (or remote
                              (not (tuatara.io:path-stamp target))
                              (yes-or-no-p* (format nil "Replace ~a?" (tuatara.io:native-file-name target))
                                            :details (list (format nil "~a exists." target)))))
                 (pdf-view-task view list (format nil "Taking ~a out" shown)
                                (lambda (fd)
                                  (multiple-value-bind (output outcome said)
                                      (tuatara.io:sandbox-run
                                       "sh"
                                       (list "-c" "\"$2\" -save \"$1\" -o /tmp/embedded fd://0 && cat /tmp/embedded"
                                             "sh" (princ-to-string number) detach)
                                       :input fd :output-limit (* 64 1024 1024))
                                    (if (eq outcome :done)
                                        (handling-errors-reported ("saving ~a" target)
                                            (if remote
                                                ;; a directory there named without its / takes the name suggested
                                                (let ((into (if (eq :directory
                                                                    (multiple-value-bind (host there)
                                                                        (remote-name-parts target)
                                                                      (remote-kind (remote-attributes host there))))
                                                                (remote-join target suggested)
                                                                target)))
                                                  (multiple-value-bind (words written)
                                                      (copy-out into (constantly output))
                                                    (if written
                                                        (format nil "Saved ~a (~:d octets), not opened"
                                                                written (length output))
                                                        words)))
                                                (progn ;; the directory offered made only once a file is
                                                       ;; taken out to be saved in it
                                                       (when (and (null (tuatara.io:path-stamp directory))
                                                                  (tuatara.io:path-within-p target directory))
                                                         (tuatara.io:make-directory directory))
                                                       (keeping-untrusted ((pdf-view-path view) target)
                                                         (tuatara.io:replace-file target output))
                                                       (format nil "Saved ~a (~:d octets), not opened"
                                                               target (length output))))
                                          (error (e) (format nil "~a could not be saved: ~a" shown e)))
                                        (format nil "~a could not be taken out: ~a" shown
                                                (sandbox-outcome-words outcome said :label detach)))))
                                (lambda (said) (message "~a"
                                               (or said (format nil "~a could not be taken out" shown)))))
                 (message "Taking ~a out..." shown))))
           :buffer list))))))

;;; The mode line and the keys

(defun pdf-view-mode-line (editor buffer)
  "What the mode line of a PDF's view adds: the page, how many there are, and the zoom."
  (declare (ignore editor))
  (let ((view (pdf-view-of buffer)))
    (and view (format nil "Page ~d of ~:[?~;~:*~d~]~:[, ~a~;~*~]"
                      (pdf-view-page-now buffer) (pdf-view-pages view)
                      (pdf-view-text-p buffer) (pdf-view-zoom-words view)))))

(defun install-pdf-view ()
  "Bind the keys of a PDF's view, and have PDFs visited shown as their pages."
  (define-keys *pdf-view-keymap* '(("l" pdf-view-next-page) ("C-f" pdf-view-next-page) ("h" pdf-view-previous-page)
                                   ("C-b" pdf-view-previous-page) ("<next>" pdf-view-next-page)
                                   ("<prior>" pdf-view-previous-page) ("g h" pdf-view-first-page)
                                   ("g l" pdf-view-last-page) ("g g" pdf-view-page-top) ("g e" pdf-view-page-end)
                                   ("g p" pdf-view-goto-page) ("j" pdf-view-scroll-down) ("C-n" pdf-view-scroll-down)
                                   ("k" pdf-view-scroll-up) ("C-p" pdf-view-scroll-up)
                                   ("<wheel-down>" pdf-view-scroll-by-wheel) ("<wheel-up>" pdf-view-scroll-by-wheel)
                                   ("H" pdf-view-scroll-left) ("L" pdf-view-scroll-right) ("=" pdf-view-zoom-in)
                                   ("+" pdf-view-zoom-in) ("-" pdf-view-zoom-out) ("0" pdf-view-zoom-reset)
                                   ("p" pdf-view-fit-page) ("w" pdf-view-fit-width) ("T" pdf-view-toggle-text)
                                   ("d" pdf-view-toggle-dark) ("i" pdf-view-facts) ("a" pdf-view-attachments)))
  (define-key *pdf-view-override-keymap* "C-s" 'pdf-view-search)
  (entry-list-keys 'pdf-attachments-mode "*PDF embedded files*")
  (define-key *pdf-attachments-keymap* "s" 'pdf-view-attachment-save)
  (pushnew 'pdf-view-visit *file-views*)
  (pushnew 'pdf-view-visit *sandboxed-file-views*)
  (pushnew 'pdf-view-quit *keyboard-quit-functions*)
  (pushnew 'pdf-view-mode-line *mode-line-functions*)
  (pushnew 'pdf-view-forget tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'pdf-view-tick *tick-functions*))
