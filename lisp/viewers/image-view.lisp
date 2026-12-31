;;;; lisp/viewers/image-view.lisp --- An image file shown as its picture.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Visiting an image (PNG, JPEG, GIF, WebP, BMP, TIFF, ICO, HEIF, AVIF, JPEG
;;;; 2000, JPEG XL, a camera's raw file, told by its octets) shows its picture,
;;;; drawn by a program shut in by the sandbox (decode.lisp) in the background,
;;;; as large as the window allows, never larger than it is: a buffer of its
;;;; own, read only, with nothing to save. Zoomed (zoomed-view.lisp), the part
;;;; the window shows and some round it is drawn from the file at that size, the
;;;; picture shown before staying until it is there. hex-mode opens its octets, safely; O
;;;; opens it in the desktop's program. An SVG image is a text: it is visited as
;;;; one, its picture in rimu's preview. Where pictures are not shown, the
;;;; buffer says what the image is. A file keeping more pictures than the one
;;;; shown (a TIFF's pages, inner-pictures.lisp) shows the others with l and h.

(in-package #:tuatara.defaults)

(define-major-mode image-view-mode special-mode
  "An image file shown as its picture, drawn in the sandbox: read only,
nothing to save. \\<image-view-mode>\\[image-view-zoom-in] and
\\[image-view-zoom-out] zoom in and out, \\[image-view-zoom-reset] back to how
it opened, \\[image-view-fit-picture] fits all of it in the window,
\\[image-view-fit-width] its width; \\[image-view-scroll-down],
\\[image-view-scroll-up], \\[image-view-scroll-left] and
\\[image-view-scroll-right] scroll one larger than the window. The mode line
says how large it is shown, 100% being a pixel of the picture for each of the
screen. \\[image-view-next-picture] and \\[image-view-previous-picture] show
the next and previous picture the file keeps inside it (a TIFF's pages); \\[hex-mode] opens its octets, safely;
\\[open-externally] opens it in the desktop's program; \\`q' closes."
  :lighter "Image" :interactive nil)

(defmethod mode-wraps-p ((mode image-view-mode))
  "A picture is drawn, not laid out in lines: its lines never wrap."
  nil)

(defvar *image-view-keymap* (mode-keymap 'image-view-mode)
  "Keys of an image file shown as its picture (image-view-mode's keymap).")

(defparameter *image-view-largest* 4096
  "The most pixels across or down an image is drawn with: a larger one is drawn
this large, its proportions kept, and shown smaller to fit its window. Zoomed,
a part of about as many pixels as a square of that side is drawn at most, or
the window's when that is more.")

(defparameter *image-view-written-share* 3/2
  "How many times the pixels of its window a part of a picture zoomed is drawn
with at most where each is sent to another machine, a terminal's over SSH.")

(defparameter *image-view-most-zoom* 32
  "The most pixels of the screen, each way, a pixel of a picture is zoomed to.")

(defvar *image-views* '()
  "The buffers showing an image file as its picture.")

(define-record (image-part (:constructor make-image-part (size x y width height)) (:copier nil))
  "The part of a picture zoomed drawn for its view, or being drawn: SIZE, that
of the whole picture so zoomed (an IMAGE-VIEW's), and the WIDTH by HEIGHT
pixels from X and Y of it, which begin at a cell."
  (size nil :read-only t :documentation "The SIZE of the IMAGE-VIEW IMAGE-PART was drawn for.")
  (x 0 :read-only t :documentation "Where IMAGE-PART begins from the left, in pixels of the picture as zoomed.")
  (y 0 :read-only t :documentation "Where IMAGE-PART begins from the top, in pixels of the picture as zoomed.")
  (width 0 :read-only t :documentation "The width of IMAGE-PART in pixels.")
  (height 0 :read-only t :documentation "The height of IMAGE-PART in pixels.")
  (scale nil :documentation "How many pixels of the screen, each way, a pixel of the picture takes in IMAGE-PART.")
  (image nil :documentation "The picture drawn of IMAGE-PART, NIL until it is."))

(define-record (image-view (:include zoomed-view (zoom :own)) (:constructor make-image-view (path kind words))
                           (:copier nil))
  "What an image's buffer knows: how it is fitted, zoomed and scrolled (a
ZOOMED-VIEW); the image file's PATH, its KIND (as
TUATARA.IO:OCTETS-KIND tells it) and that in WORDS; the PICTURES it keeps
inside it, once read, the INDEX of the one asked for last and that of the one
SHOWN; its drawing JOB; the picture WANTED by a link or a key before the pictures were read; the picture
drawn WHOLE, the PART of it drawn zoomed, and what those are drawn by."
  (path nil :documentation "The path of the image file of IMAGE-VIEW.")
  (kind nil :documentation "The kind of IMAGE-VIEW's file, as TUATARA.IO:OCTETS-KIND tells it.")
  (words nil :documentation "The kind of IMAGE-VIEW's file in words.")
  (pictures :unread :documentation "The INNER-PICTURE records of IMAGE-VIEW's file, NIL for one picture only,
:UNREAD before its first drawing, or :UNASKED for a file from outside, whose pictures inside are read only once
asked for (by l, h or a link).")
  (left-out nil :documentation "What was left out of the pictures of IMAGE-VIEW's file, in words, or NIL.")
  (index 0 :documentation "The index from 0 among its pictures of the picture the line over IMAGE-VIEW names, or is
to name once it is drawn: the one shown, or another asked for that is on its way or could not be drawn.")
  (shown 0 :documentation "The index from 0 among its pictures of the picture IMAGE-VIEW shows.")
  (job nil :documentation "The IMAGE-DRAW-JOB drawing IMAGE-VIEW's picture now, or NIL.")
  (wanted nil :documentation "The picture asked of IMAGE-VIEW before its pictures were read: its index (from a
link), or (:STEP . COUNT), COUNT on from the one shown (from l or h).")
  (own nil :documentation "The width and height in pixels of the picture IMAGE-VIEW shows, upright, as a list; NIL
until it is drawn, or when that is not known.")
  (whole nil :documentation "The picture IMAGE-VIEW shows drawn whole, as (IMAGE . NOTES), or NIL.")
  (stamp nil :documentation "The STAMP the file of IMAGE-VIEW had when its picture was first drawn, or NIL before that:
nothing is drawn of a file changed since.")
  (size nil :documentation "The width and height in pixels the whole picture has as IMAGE-VIEW is zoomed, and those of
the cells it is scrolled by, as a list; NIL before it was shown so.")
  (part nil :documentation "The IMAGE-PART shown, or shown last, while IMAGE-VIEW is zoomed; NIL as it opened.")
  (stopped nil :documentation "True when a part of IMAGE-VIEW's picture was not drawn, stopped or failed: none is begun
until a key asks for it.")
  (room nil :documentation "The columns and rows of the window IMAGE-VIEW was last fitted to, as a list, or NIL."))

(defun image-view-of (buffer)
  "The IMAGE-VIEW of BUFFER, or NIL when it shows no image file."
  (and (live-buffer-p buffer) (tuatara.buffer:buffer-local buffer 'image-view)))

(define-record (image-draw-job (:include drawing-job) (:constructor make-image-draw-job (buffer view path))
                               (:copier nil))
  "VIEW's image, the file at PATH, being drawn for BUFFER, a drawing job:
RESULT, once done, (IMAGE . NOTES) as DECODE-IMAGE gives them; OWN, its size;
PICTURES, those the file keeps, when they were read with it; PART, what is
drawn of it when it is not drawn whole; STAMP, the file's."
  (view nil :documentation "The IMAGE-VIEW whose image IMAGE-DRAW-JOB draws.")
  (pictures :unread :documentation "The pictures IMAGE-DRAW-JOB read the file to keep, or :UNREAD.")
  (left nil :documentation "What was left out of those pictures, in words, or NIL.")
  (own nil :documentation "The size of the picture IMAGE-DRAW-JOB drew, (WIDTH HEIGHT) in pixels, or NIL.")
  (part nil :documentation "The IMAGE-PART IMAGE-DRAW-JOB draws, or NIL when it draws the picture whole.")
  (stamp nil :documentation "The STAMP the file had when IMAGE-DRAW-JOB read it, or NIL."))

(defun image-draw-job-failure-words (job)
  "Why JOB, an IMAGE-DRAW-JOB that ended with no picture, has none, in words."
  (if (eq (tuatara.runtime:job-status job) :stopped)
      "stopped"
      (or (drawing-job-failure job) "it could not be read")))

(defmethod tuatara.runtime:job-take-in ((job image-draw-job))
  "Give the image's buffer its picture (IMAGE-VIEW-SHOW), or say why there is
none; a drawing given up for another picture is let go. When the pictures
inside the file were to be read with it and were not (it was stopped, or
failed), they are left until asked for again, and a picture shown already
stays, why said. A part of it drawn zoomed is IMAGE-VIEW-TAKE-IN-PART's."
  (let* ((buffer (tuatara.runtime:job-buffer job))
         (view (image-draw-job-view job)))
    (when (and (image-view-of buffer) (eq job (image-view-job view)))
      (setf (image-view-job view) nil)
      (when (image-draw-job-part job)
        (return-from tuatara.runtime:job-take-in (image-view-take-in-part buffer view job)))
      (unless (eq (image-draw-job-pictures job) :unread)
        (setf (image-view-pictures view) (image-draw-job-pictures job)
              (image-view-left-out view) (image-draw-job-left job)))
      (when (eq (image-view-pictures view) :unread)
        (setf (image-view-pictures view) :unasked))
      (let ((wanted (shiftf (image-view-wanted view) nil))
            (read (listp (image-view-pictures view))))
        (cond ((and wanted (not read) (tuatara.buffer:buffer-local buffer :image))
               (message "The pictures inside ~a were not read: ~a" (tuatara.io:native-file-name (image-view-path view))
                        (image-draw-job-failure-words job))
               (return-from tuatara.runtime:job-take-in))
              ((and (consp wanted) read)
               (when (image-view-step-from buffer view (cdr wanted))
                 (return-from tuatara.runtime:job-take-in)))
              ;; the pictures not read, no picture shown yet: the failure said, not the picture asked for
              ((and (integerp wanted) (plusp wanted) read)
               (if (< wanted (length (image-view-pictures view)))
                   (return-from tuatara.runtime:job-take-in (image-view-start buffer view wanted))
                   (message "~a keeps no picture ~d" (tuatara.io:native-file-name (image-view-path view))
                            (1+ wanted))))))
      (let ((result (and (eq (tuatara.runtime:job-status job) :done) (drawing-job-result job))))
        ;; until another is there, all that is known is of the picture that stays shown
        (when (car result)
          (setf (image-view-shown view) (image-view-index view)
                (image-view-own view) (image-draw-job-own job)
                (image-view-stamp view) (image-draw-job-stamp job)))
        (image-view-show buffer view
                         (or result
                             (cons nil (list (cons (format nil ", not ~:[shown~;drawn~]: ~a"
                                                           (tuatara.buffer:buffer-local buffer :image)
                                                           (image-draw-job-failure-words job))
                                                   :comment)))))))))

(defun image-file-kind (native)
  "What the file at NATIVE is by its octets, as two values, a keyword and
words, when it is an image this view draws (one of *IMAGE-FORMATS*, not
SVG); else NIL."
  (multiple-value-bind (words kind) (ignoring-errors-reported ("finding what ~a is" native) (file-kind native))
    (and kind (not (eq kind :svg)) (assoc kind *image-formats*)
         (values kind words))))

(defun call-with-file-unchanged (function fd path stamp)
  "What FUNCTION, called with the STAMP of the file at PATH, open as file
descriptor (FD), returns. A FILE-SYSTEM-ERROR when the file is not as it was
when STAMP was taken, unless that is NIL, or changes while FUNCTION reads it,
as far as the system tells (TUATARA.IO:SAME-STATE-P): a picture of one file is
never shown as a part of another. The system does not tell a file written again
from one renamed, linked or given other permissions, so those are refused too."
  (flet ((unchanged (before)
           (let ((now (tuatara.io:fd-stamp fd path)))
             (unless (or (null before) (tuatara.io:same-state-p before now))
               (error 'tuatara.io:file-system-error
                      :operation "draw" :path path
                      :reason (format nil "the file on disk was changed or replaced since it was opened, or its name ~
                                           or permissions were; kill this buffer and open the file again")))
             now)))
    (let ((now (unchanged stamp)))
      (multiple-value-prog1 (funcall function now)
        (unchanged now)))))

(defun image-view-begin (buffer view work &optional part)
  "Have WORK, a function of the open file, of the cell that stops it and of its
job, returning (IMAGE . NOTES), draw VIEW's image, BUFFER's, or PART of it, in
the background, in place of the drawing under way; none is drawn of a file
changed since the first was (CALL-WITH-FILE-UNCHANGED)."
  (let ((job (make-image-draw-job buffer view (image-view-path view)))
        (known (image-view-stamp view)))
    (when (image-view-job view) (tuatara.runtime:job-stop (image-view-job view)))
    (setf (image-draw-job-part job) part
          (image-view-job view) job)
    (start-drawing-job job
                       (lambda (fd cancel)
                         (call-with-file-unchanged (lambda (stamp)
                                                     (setf (image-draw-job-stamp job) stamp)
                                                     (funcall work fd cancel job))
                                                   fd (image-draw-job-path job) known))
                       :name "tuatara image view")))

(defun image-view-picture (fd kind picture width height &rest how)
  "The picture of the image open as file descriptor (FD), of KIND, drawn no
larger than WIDTH by HEIGHT: PICTURE, one it keeps inside it, or its first when
NIL. HOW is DECODE-IMAGE's keywords and their values, and it returns what that
does."
  (if picture
      (apply #'inner-picture-image fd kind picture width height how)
      (apply #'decode-image fd kind width height how)))

(defun image-view-start (buffer view &optional (index (image-view-index view)))
  "Start drawing picture INDEX (from 0) of VIEW's image, BUFFER's, in the
background, its drawing of another stopped; the pictures it keeps inside it
read with the first, unless they are left until asked for (:UNASKED)."
  (let ((kind (image-view-kind view))
        (pictures (image-view-pictures view))
        (largest *image-view-largest*)
        (filled (picture-filler)))
    (setf (image-view-index view) index)
    (image-view-begin
     buffer view
     (lambda (fd cancel job)
       (let ((failure nil))
         (when (eq pictures :unread)
           (multiple-value-bind (kept why left) (inner-pictures fd nil kind)
             (setf pictures kept
                   failure why
                   (image-draw-job-left job) left
                   (image-draw-job-pictures job) kept)))
         (multiple-value-bind (image notes own)
             (image-view-picture fd kind (and (consp pictures) (nth index pictures)) largest largest :cancel cancel)
           (setf (image-draw-job-own job) own)
           ;; as large as it is, it is filled up to whole cells where only so it is shown pixel for pixel
           (when (and image (equal own (list (tuatara.frontend:image-width image)
                                             (tuatara.frontend:image-height image))))
             (setf image (funcall filled image)))
           (cons image (if failure
                           (append notes (list (cons (format nil "; ~a" failure) :comment)))
                           notes))))))))

(defun image-view-header-words (view)
  "What the header line of VIEW's buffer says: the file's kind, which of the
pictures inside it was asked for last (IMAGE-VIEW-INDEX), when it keeps more
than one, and what of them was left out."
  (let ((pictures (image-view-pictures view))
        (index (image-view-index view)))
    (format nil "~a~@[; ~a~]~@[; ~a~]" (image-view-words view)
            (and (consp pictures) (< index (length pictures))
                 (format nil "picture ~d of ~d: ~a" (1+ index) (length pictures)
                         (inner-picture-words (nth index pictures))))
            (and (listp pictures) (image-view-left-out view)))))

(defun image-view-ask-pictures (buffer view wanted)
  "Have the pictures inside VIEW's image, BUFFER's, left until asked for, read
now with a new drawing of the one shown, and WANTED, as IMAGE-VIEW-WANTED
takes it, shown once they are."
  (setf (image-view-pictures view) :unread
        (image-view-wanted view) wanted)
  (image-view-start buffer view))

(defun image-view-step-from (buffer view count)
  "Show the picture COUNT on from the one asked for last in VIEW, BUFFER's
image view, so that one that cannot be drawn is passed by, among those its file
keeps inside it that have pixels (not an empty layer), round from the last to
the first; true when a drawing of it began, else NIL, why said."
  (let* ((pictures (image-view-pictures view))
         (drawn (and (consp pictures)
                     (loop for picture in pictures for i from 0 when (inner-picture-source picture) collect i))))
    (cond ((null (rest drawn))
           (message "~a keeps no other picture~@[ among those read: ~a~]"
                    (tuatara.io:native-file-name (image-view-path view)) (image-view-left-out view))
           nil)
          (t (let ((at (or (position (image-view-index view) drawn) 0)))
               (image-view-start buffer view (nth (mod (+ at count) (length drawn)) drawn))
               t)))))

(defun image-view-step (count)
  "Show the picture COUNT on from the one shown in the image's view of the
current buffer (IMAGE-VIEW-STEP-FROM); for a file from outside, its pictures
inside are read first."
  (let* ((buffer (current-buffer))
         (view (image-view-of buffer))
         (pictures (and view (image-view-pictures view))))
    (cond ((null view) (message "Not an image's view"))
          ((eq pictures :unread) (message "The pictures inside it are still being read"))
          ((eq pictures :unasked) (image-view-ask-pictures buffer view (cons :step count)))
          (t (image-view-step-from buffer view count)))))

(define-command image-view-next-picture ()
  "Show the next picture the image file shown keeps inside it (a TIFF's next
page), after the last the first: the header line names which is shown."
  (image-view-step 1))

(define-command image-view-previous-picture ()
  "Show the previous picture the image file shown keeps inside it (a TIFF's
page before), before the first the last: the header line names which is
shown."
  (image-view-step -1))

(defmethod mode-link-search ((mode image-view-mode) buffer search)
  "Show the picture inside the image that SEARCH names (picture 2, as
\\[show-file-metadata] links to it); once its pictures are read, when they
are being read, or left until asked for."
  (let* ((view (image-view-of buffer))
         (pictures (and view (image-view-pictures view)))
         (index (and view (inner-picture-search-index search (if (listp pictures)
                                                                 (max 1 (length pictures))
                                                                 most-positive-fixnum)))))
    (cond ((null index) nil)
          ((eq pictures :unread) (setf (image-view-wanted view) index) t)
          ((eq pictures :unasked) (image-view-ask-pictures buffer view index) t)
          (t (image-view-start buffer view index) t))))

(defun image-view-visit (path show)
  "Show the image file at PATH as its picture, with SHOW, a function of the
buffer, when it is an image by its octets and a program shut in by the sandbox
can draw it; the buffer made for it already, when there is one. Where the frame
worked in shows no pictures, its octets, opened safely, at once, nothing drawn.
Returns the buffer, or NIL for a file visited as usual (not an image, or nothing
to draw it with, which is said)."
  (let ((native (file-view-path path)))
    (when native
      (multiple-value-bind (kind words) (image-file-kind native)
        (cond ((not kind) nil)
              ((and *editor* (not (pictures-shown-p)))
               (let ((octets (visit-path native :safe t :show #'identity)))
                 (setf (tuatara.buffer:buffer-local octets :octets-for-want-of-pictures) t)
                 (hex-view-on octets)
                 (funcall show octets)
                 (message "Pictures are not shown here: its octets, opened safely")
                 octets))
              ((file-view-can-draw-p native (find-image-decoder) (no-decoder-words "pictures" *image-decoders*))
               (file-view-show native *image-views*
                               (lambda (b) (let ((v (image-view-of b))) (and v (image-view-path v))))
                               (lambda () (image-view-make native kind words)) show)))))))

(defun image-view-make (native kind words)
  "A new buffer showing the image file at NATIVE, of KIND (WORDS), its picture
being drawn; the pictures inside a file Tuatara may not read itself
\(READ-HERE-P, asked of the buffer the visit is made from: from outside,
evidence, or from a list opened safely) are left until asked for."
  (let ((buffer (make-file-view-buffer native 'image-view-mode
                                       (substitute-command-keys
                                        (format nil "~a: ~a~%~%Pictures are not shown here: ~
                                                     \\[hex-mode] shows its octets.~%"
                                                (tuatara.io:native-file-name native) words))
                                       "its picture"))
        (view (make-image-view native kind words)))
    (unless (read-here-p native (current-buffer))
      (setf (image-view-pictures view) :unasked))
    (setf (tuatara.display:buffer-header-line buffer)
          (static-header-line (format nil " ~a" words))
          (tuatara.buffer:buffer-local buffer 'image-view) view)
    (push buffer *image-views*)
    (image-view-start buffer view)
    buffer))

(defun image-view-say (buffer view notes)
  "Say in the line over BUFFER, VIEW's, what its picture is, and NOTES about it
as DECODE-IMAGE gives them; returns that text."
  (let ((words (format nil "~a~{~a~}" (image-view-header-words view) (mapcar #'car notes))))
    (setf (tuatara.display:buffer-header-line buffer) (static-header-line (format nil " ~a" words)))
    words))

(defun image-view-show (buffer view result)
  "Give BUFFER, VIEW's, the picture in RESULT, (IMAGE . NOTES), what is said of
it in its header. With no picture, or where pictures are not shown, the
file's octets in its place, and why (FILE-VIEW-FALL-TO-OCTETS), the reason a
picture could not be drawn staying in the line over them; but when a picture is
shown already, another inside the file or one drawn before the file changed, it
stays, and the header says why."
  (destructuring-bind (image . notes) result
    (let ((words (image-view-say buffer view notes)))
      (cond ((and (null image) (tuatara.buffer:buffer-local buffer :image)
                  (or (plusp (image-view-index view)) (image-view-stamp view))))
            ((null image)
             ;; its text shown, no picture on its way, while the octets are opened
             (setf (tuatara.buffer:buffer-local buffer :picture-pending) nil
                   (tuatara.buffer:buffer-local buffer :picture-view) nil)
             (let ((why (picture-not-shown-words notes)))
               (file-view-fall-to-octets buffer (format nil "The picture could not be drawn (~a)" words)
                                         :header (format nil "Picture not shown: ~a" (or why words)))))
            ((not (pictures-shown-p))
             (file-view-fall-to-octets buffer "Pictures are not shown here"))
            (t (setf (image-view-whole view) result
                     (image-view-part view) nil
                     (image-view-stopped view) nil)
               ;; whole at first, though zoomed: the part of it asked for is drawn after it
               (image-view-show-whole buffer view)
               (image-view-settle buffer view))))))

(defun image-view-show-whole (buffer view)
  "Show BUFFER's picture as VIEW has it drawn whole, as large as each window
allows and never larger than it is."
  (setf (image-view-index view) (image-view-shown view))
  (destructuring-bind (image . notes) (image-view-whole view)
    (image-view-say buffer view notes)
    (setf (tuatara.buffer:buffer-local buffer :image) image
          (tuatara.buffer:buffer-local buffer :image-offset) nil)))

;;; Zoomed: how large the picture is, and the part of it drawn

(defun image-view-other-coming-p (view)
  "True while another picture of VIEW's file than the one shown is being drawn."
  (let ((job (image-view-job view)))
    (and job (not (image-draw-job-part job)) (/= (image-view-index view) (image-view-shown view)))))

(defun image-view-as-opened-p (view)
  "True when VIEW is neither zoomed nor fitted otherwise than it opened."
  (and (eq (image-view-zoom view) :own) (= 1 (image-view-factor view))))

(defun image-view-whole-scale (view window)
  "How many pixels of the screen, each way, a pixel of VIEW's picture takes
where it is shown whole, as it opened, in WINDOW: fewer than would fit when it
was drawn with fewer pixels than it has. NIL while that is not known."
  (let ((image (car (image-view-whole view))) (own (image-view-own view)))
    (when (and image own window (pictures-shown-p))
      (let ((scale (tuatara.frontend:frontend-picture-scale (editor-frontend *editor*) image
                                                            (tuatara.display:window-width window)
                                                            (tuatara.display:window-height window))))
        (and scale (* scale (/ (tuatara.frontend:image-drawn-width image) (first own))))))))

(defun image-view-scale (view window)
  "How many pixels of the screen, each way, a pixel of VIEW's picture is to
take as it is zoomed in WINDOW, and how many as it is fitted there alone, as two
values; NIL while its size is not known, or when WINDOW is NIL or pictures are
not shown. IMAGE-VIEW-SHOWN-SCALE is what is shown meanwhile."
  (multiple-value-bind (columns rows cell-width cell-height) (window-picture-room window)
    (when (and columns (image-view-own view))
      (destructuring-bind (own-width own-height) (image-view-own view)
        (let* ((zoom (image-view-zoom view))
               (fit (or (and (eq zoom :own) (image-view-whole-scale view window))
                        (/ (fitted-width zoom (/ own-width own-height) (* columns cell-width) (* rows cell-height))
                           own-width))))
          (values (* fit (image-view-factor view)) fit))))))

(defun image-view-shown-scale (buffer view window)
  "How many pixels of the screen, each way, a pixel of VIEW's picture takes in
what WINDOW, one of BUFFER's, shows now, be it drawn for another zoom than the
one asked for; NIL when that is not known."
  (let ((part (image-view-part view)) (own (image-view-own view)) (image (tuatara.buffer:buffer-local buffer :image)))
    (cond ((or (null own) (null image)) nil)
          ((and part (eq image (image-part-image part))) (image-part-scale part))
          ((eq image (car (image-view-whole view))) (image-view-whole-scale view window)))))

(defun image-view-visible-cells (view)
  "The columns and rows of cells the window VIEW was last fitted to shows of a
zoomed picture at most, as two values."
  (destructuring-bind (cell-width cell-height) (cddr (image-view-size view))
    (multiple-value-bind (columns rows) (picture-most-cells cell-width cell-height)
      (values (min columns (first (image-view-room view))) (min rows (second (image-view-room view)))))))

(defun image-view-last-place (view)
  "The row and the column of cells of VIEW's picture as it is zoomed from which
its last ones fill the window, as two values, 0 where it is no larger than that."
  (destructuring-bind (width height cell-width cell-height) (image-view-size view)
    (multiple-value-bind (columns rows) (image-view-visible-cells view)
      (values (max 0 (- (ceiling height cell-height) rows))
              (max 0 (- (ceiling width cell-width) columns))))))

(defun middle-of-shown (at visible cell size)
  "Where, as a fraction of it, the middle of what is shown of something lies:
it is SIZE pixels long and shown from its cell AT on, in VISIBLE cells of CELL
pixels."
  (/ (+ (* at cell) (/ (min size (* visible cell)) 2)) size))

(defun cell-for-middle (middle visible cell size)
  "The cell from which something is to be shown for MIDDLE, a fraction of it, to
be in the middle: the other way about from MIDDLE-OF-SHOWN."
  (round (- (* middle size) (/ (min size (* visible cell)) 2)) cell))

(defun image-view-take-size (view size room)
  "Have VIEW's picture be of SIZE in a window of ROOM, as IMAGE-VIEW-SIZE and
IMAGE-VIEW-ROOM hold them: what was in the middle of the window stays there, and
the window within the picture."
  (let ((middle (and (image-view-size view)
                     (destructuring-bind (width height cell-width cell-height) (image-view-size view)
                       (multiple-value-bind (columns rows) (image-view-visible-cells view)
                         (list (middle-of-shown (image-view-left view) columns cell-width width)
                               (middle-of-shown (image-view-top view) rows cell-height height)))))))
    (setf (image-view-size view) size
          (image-view-room view) room)
    (when middle
      (destructuring-bind (width height cell-width cell-height) size
        (multiple-value-bind (columns rows) (image-view-visible-cells view)
          (setf (image-view-left view) (cell-for-middle (first middle) columns cell-width width)
                (image-view-top view) (cell-for-middle (second middle) rows cell-height height)))))
    (multiple-value-call #'hold-scrolled view (image-view-last-place view))))

(defun image-view-wanted-part (view)
  "The IMAGE-PART to draw for what the window shows of VIEW's picture as it is
zoomed: all of it, or half a window more on each side, less where that would
be more pixels than *IMAGE-VIEW-LARGEST* allows; where each picture is sent to
another machine, no more than *IMAGE-VIEW-WRITTEN-SHARE* times the window."
  (destructuring-bind (width height cell-width cell-height) (image-view-size view)
    (multiple-value-bind (visible-columns visible-rows) (image-view-visible-cells view)
      (let* ((all-columns (ceiling width cell-width))
             (all-rows (ceiling height cell-height))
             (most (let ((most (/ (expt *image-view-largest* 2) (* cell-width cell-height))))
                     (if (tuatara.frontend:frontend-pictures-written-p (editor-frontend *editor*))
                         (min most (* *image-view-written-share* visible-columns visible-rows))
                         most)))
             (most-cells (multiple-value-list (picture-most-cells cell-width cell-height)))
             (columns (min all-columns (first most-cells)))
             (rows (min all-rows (second most-cells))))
        (when (> (* columns rows) most)
          (setf columns (min columns (* 2 visible-columns))
                rows (min rows (* 2 visible-rows)))
          (let ((share (sqrt (/ most (* columns rows)))))
            (when (< share 1)
              (setf columns (max (min columns visible-columns) (floor (* columns share)))
                    rows (max (min rows visible-rows) (floor (* rows share)))))))
        (flet ((from (at visible count all)
                 (max 0 (min (- all count) (- at (floor (- count visible) 2))))))
          (let ((x (* cell-width (from (image-view-left view) visible-columns columns all-columns)))
                (y (* cell-height (from (image-view-top view) visible-rows rows all-rows))))
            (make-image-part (image-view-size view) x y
                             (min (* columns cell-width) (- width x)) (min (* rows cell-height) (- height y)))))))))

(defun image-part-spare (part view)
  "How many cells of PART lie past what the window shows of VIEW's picture, on
the side with the fewest, among those where the picture goes on past PART: less
than 0 when some of what is to be shown is not in it, NIL when PART goes to
the picture's own edges."
  (destructuring-bind (width height cell-width cell-height) (image-view-size view)
    (multiple-value-bind (columns rows) (image-view-visible-cells view)
      (let ((least nil))
        (flet ((side (goes-on cells)
                 (when goes-on (setf least (if least (min least cells) cells)))))
          (let ((left (image-view-left view)) (top (image-view-top view))
                (x (image-part-x part)) (y (image-part-y part))
                (right (+ (image-part-x part) (image-part-width part)))
                (bottom (+ (image-part-y part) (image-part-height part))))
            (side (plusp x) (- left (floor x cell-width)))
            (side (plusp y) (- top (floor y cell-height)))
            (side (< right width) (- (floor right cell-width) left columns))
            (side (< bottom height) (- (floor bottom cell-height) top rows))))
        least))))

(defun image-view-part-to-draw (view)
  "The IMAGE-PART to be drawn now of VIEW's picture zoomed, when none is drawn
at its size, or the window comes near the edge of the one that is, so that
scrolling on seldom waits; else NIL."
  (let ((part (image-view-part view))
        (wanted (image-view-wanted-part view)))
    (if (and part (equal (image-part-size part) (image-view-size view)))
        (let ((spare (image-part-spare part view)) (most (image-part-spare wanted view)))
          (and spare (< spare (if most (floor most 2) 1))
               wanted))
        wanted)))

(defun image-view-show-part (buffer view)
  "Show in BUFFER the part drawn of VIEW's picture zoomed, from where it is
scrolled to, or as near as the part goes; while none is drawn at the size
zoomed to, what was shown stays."
  (let ((part (image-view-part view)))
    (when (and part (equal (image-part-size part) (image-view-size view)))
      (destructuring-bind (cell-width cell-height) (cddr (image-view-size view))
        (multiple-value-bind (columns rows) (image-view-visible-cells view)
          (flet ((from (at start length cell visible)
                   (max 0 (min (- at (floor start cell)) (- (ceiling length cell) visible)))))
            (setf (tuatara.buffer:buffer-local buffer :image) (image-part-image part)
                  (tuatara.buffer:buffer-local buffer :image-offset)
                  (list (from (image-view-top view) (image-part-y part) (image-part-height part) cell-height rows)
                        (from (image-view-left view) (image-part-x part) (image-part-width part) cell-width
                              columns)))))))))

(defun image-view-settle (buffer view)
  "Bring what BUFFER shows in line with how VIEW, its, is zoomed and scrolled,
and with its window: as it opened, the picture drawn whole; else the part of it
drawn at that size, begun in the background when it is not there. A drawing
for another size is given up, one for this size left to end. Nothing is done
while the picture itself is on its way."
  (let* ((window (buffer-window buffer))
         (asked (image-view-scale view window))
         (scale (and asked (drawable-scale asked)))
         (job (image-view-job view)))
    (when (and scale (or (null job) (image-draw-job-part job)))
      (let* ((cells (multiple-value-list (window-picture-room window)))
             (room (subseq cells 0 2))
             (size (append (mapcar (lambda (own) (made-size own scale)) (image-view-own view)) (cddr cells))))
        (unless (and (equal size (image-view-size view)) (equal room (image-view-room view)))
          (image-view-take-size view size room)))
      (when (and job (or (image-view-as-opened-p view)
                         (not (equal (image-part-size (image-draw-job-part job)) (image-view-size view)))))
        (setf (image-view-job view) nil)
        (tuatara.runtime:job-stop job))
      (cond ((not (image-view-as-opened-p view))
             (image-view-show-part buffer view)
             (let ((wanted (and (null (image-view-job view)) (not (image-view-stopped view))
                                (image-view-part-to-draw view))))
               (when wanted (image-view-start-part buffer view wanted scale))))
            (t (setf (image-view-part view) nil)
               (image-view-show-whole buffer view))))))

(defun image-view-start-part (buffer view part scale)
  "Start drawing PART of VIEW's picture, BUFFER's, zoomed to SCALE, as
DRAWABLE-SCALE gives it, in the background, from the file, in the sandbox,
nothing else of the file read."
  (setf (image-part-scale part) scale
        (image-view-index view) (image-view-shown view))
  (destructuring-bind (own-width own-height) (image-view-own view)
    (destructuring-bind (width height &rest cell) (image-part-size part)
      (declare (ignore cell))
      (let ((kind (image-view-kind view))
            (picture (and (consp (image-view-pictures view)) (nth (image-view-shown view) (image-view-pictures view))))
            (filled (picture-filler))
            (drawn (make-picture-part own-width own-height width height (image-part-x part) (image-part-y part)
                                      scale)))
        (image-view-begin buffer view
                          (lambda (fd cancel job)
                            (declare (ignore job))
                            (multiple-value-bind (image notes)
                                (image-view-picture fd kind picture (image-part-width part) (image-part-height part)
                                                    :part drawn :cancel cancel)
                              (cons (and image (funcall filled image)) notes)))
                          part)))))

(defun image-view-take-in-part (buffer view job)
  "Show the part of VIEW's picture, BUFFER's, that JOB drew; when it drew none,
what is shown stays, the line over it saying why, and no other is begun until a
key asks. A part the window was scrolled out of meanwhile is let go when the
one shown still holds what the window shows."
  (destructuring-bind (&optional image . notes) (and (eq (tuatara.runtime:job-status job) :done)
                                                     (drawing-job-result job))
    (let ((part (image-draw-job-part job))
          (shown (image-view-part view)))
      (cond ((null image)
             (setf (image-view-stopped view) t)
             ;; in place of the size asked for, which the echo area may still say
             (message "Not drawn at this size; what was shown stays")
             (image-view-say buffer view
                             (or notes (list (cons (format nil ", not drawn at this size: ~a"
                                                           (image-draw-job-failure-words job))
                                                   :comment)))))
            (t (setf (image-part-image part) image)
               (image-view-say buffer view notes)
               (unless (and shown
                            (equal (image-part-size shown) (image-view-size view))
                            (minusp (or (image-part-spare part view) 0))
                            (not (minusp (or (image-part-spare shown view) 0))))
                 (setf (image-view-part view) part))))
      (image-view-settle buffer view))))

(defun image-view-tick (editor)
  "Tick function: fit the pictures shown zoomed to their windows again when
those changed (IMAGE-VIEW-SETTLE). One shown as it opened is fitted as it is
painted."
  (declare (ignore editor))
  (dolist (buffer *image-views*)
    (let ((view (image-view-of buffer)))
      (when (and view (not (image-view-as-opened-p view)))
        (multiple-value-bind (columns rows cell-width cell-height) (window-picture-room (buffer-window buffer))
          (let ((room (image-view-room view)) (cells (cddr (image-view-size view))))
            (when (and columns
                       (not (and (eql columns (first room)) (eql rows (second room))
                                 (eql cell-width (first cells)) (eql cell-height (second cells)))))
              (setf (image-view-stopped view) nil)
              (image-view-settle buffer view)))))))
  nil)

;;; Zooming and scrolling

(defun image-view-zoom-words (view scale fitted)
  "SCALE, how many pixels of the screen a pixel of VIEW's picture takes, in
words, in per cent; and, when FITTED, how the picture is fitted, if
\\[image-view-fit-picture] or \\[image-view-fit-width] did that. It is 100%
only where each pixel takes one: next to that, as many decimals are given as
tell them apart."
  (let* ((share (* 100 scale))
         (digits (cond ((< share 10) 1)
                       ((or (= share 100) (/= (round share) 100)) 0)
                       ;; the largest picture drawn is 65536 pixels wide: one more or less is seen in the third
                       (t (or (loop for digits from 1 to 3
                                    unless (= (round (* share (expt 10 digits))) (* 100 (expt 10 digits)))
                                      return digits)
                              0)))))
    (format nil "~@[~a, ~]~a%"
            (and fitted (= 1 (image-view-factor view))
                 (case (image-view-zoom view) (:page "fit picture") (:width "fit width")))
            (if (zerop digits) (round share) (format nil "~,vf" digits share)))))

(defun image-view-step-zoom (view window zoom times)
  "Have VIEW's picture, shown in WINDOW and fitted as ZOOM says, drawn TIMES
larger, stopping where one pixel of it takes one of the screen, and so again
until it is of another size in pixels, as a small picture may not be after one
step. NIL, and VIEW as it was, when it goes no further."
  (let ((before (image-view-factor view)))
    (flet ((size (scale)
             (mapcar (lambda (own) (made-size own (drawable-scale scale))) (image-view-own view))))
      (loop with shown = (size (image-view-scale view window))
            do (multiple-value-bind (scale fit) (image-view-scale view window)
                 (let ((new (* scale times)) (drawn (drawable-scale scale)) (factor (image-view-factor view)))
                   (set-zoomed view zoom (/ (if (or (< drawn 1 new) (> drawn 1 new)) 1 new) fit)
                               (max 1 (/ *image-view-most-zoom* fit)))
                   (cond ((not (equal shown (size (image-view-scale view window)))) (return t))
                         ((= factor (image-view-factor view))
                          (setf (image-view-factor view) before)
                          (return nil)))))))))

(defun image-view-set-zoom (buffer view zoom &optional (times nil))
  "Fit VIEW's picture, BUFFER's, as ZOOM says (as a ZOOMED-VIEW has it), shown
from its top left; or, with TIMES, make it that many times larger than it is
now, its middle kept, stopping where one pixel of it takes one of the screen.
How large it then is, and that it goes no further, is said. While another
picture is on its way it is not made larger: how large that is is not known."
  (let ((window (buffer-window buffer)) (last nil) (coming (image-view-other-coming-p view)))
    (setf (image-view-stopped view) nil)
    (cond ((null times)
           (set-zoomed view zoom 1)
           (setf (image-view-top view) 0 (image-view-left view) 0 (image-view-size view) nil))
          ((and (not coming) (image-view-scale view window))
           (setf last (not (image-view-step-zoom view window zoom times)))))
    (image-view-settle buffer view)
    (multiple-value-bind (scale fit) (image-view-scale view window)
      (if (or coming (null scale))
          (message (if (image-view-job view)
                       "The picture is still being drawn"
                       "The picture cannot be zoomed: its size is not known"))
          (message "Zoom: ~a~@[, ~a~]~:[~;, being drawn~]"
                   (image-view-zoom-words view (if (image-view-as-opened-p view) scale (drawable-scale scale)) t)
                   (and times
                        (cond ((and (> times 1) (or last (>= scale (max fit *image-view-most-zoom*)))) "the largest")
                              ((and (< times 1) (or last (<= (image-view-factor view) 0.1))) "the smallest")))
                   (image-view-job view))))))

(defun image-view-scroll (buffer view rows columns)
  "Scroll VIEW's picture, BUFFER's, ROWS rows down and COLUMNS columns to the
right, up and to the left when negative; at its edge, or while another picture
is on its way, say so."
  (let ((window (buffer-window buffer)))
    ;; fitted otherwise while another was on its way, which then could not be drawn
    (unless (image-view-size view) (image-view-settle buffer view))
    (cond ((image-view-other-coming-p view) (message "The picture is still being drawn"))
          ((or (null window) (null (image-view-size view)) (null (image-view-own view)) (image-view-as-opened-p view))
           (message "The whole picture is shown"))
          (t (multiple-value-bind (last-top last-left) (image-view-last-place view)
               (let ((left (image-view-left view)))
                 (cond ((if (zerop rows)
                            (/= left (setf (image-view-left view) (max 0 (min last-left (+ left columns)))))
                            (scroll-zoomed-rows view rows last-top))
                        (setf (image-view-stopped view) nil)
                        (image-view-settle buffer view))
                       ((and (zerop last-top) (zerop last-left)) (message "The whole picture is shown"))
                       (t (message "The ~a of the picture"
                                   (cond ((plusp rows) "bottom") ((minusp rows) "top")
                                         ((plusp columns) "right edge") (t "left edge")))))))))))

(defmacro define-image-view-command (name doc &body body)
  "Define NAME, a command of a picture's view documented by DOC, whose BODY
runs with BUFFER and VIEW bound to the current buffer and its IMAGE-VIEW."
  `(define-view-command ,name image-view-of "Not an image's view" ,doc ,@body))

(define-image-view-command image-view-zoom-in
  "Show the picture larger, by *ZOOM-STEP*, what is in the middle of the window
staying there. It is drawn anew from the file, with the detail it has at that
size; past 100%, where each of its pixels takes one of the screen's, its pixels
are shown larger. \\<image-view-mode>\\[image-view-scroll-down],
\\[image-view-scroll-up], \\[image-view-scroll-left] and
\\[image-view-scroll-right] scroll it."
  (image-view-set-zoom buffer view (image-view-zoom view) *zoom-step*))

(define-image-view-command image-view-zoom-out
  "Show the picture smaller, by *ZOOM-STEP*, what is in the middle of the
window staying there."
  (image-view-set-zoom buffer view (image-view-zoom view) (/ *zoom-step*)))

(define-image-view-command image-view-zoom-reset
  "Show the picture as it opened again: as large as the window allows, never
larger than it is."
  (image-view-set-zoom buffer view :own))

(define-image-view-command image-view-fit-picture
  "Show all of the picture as large as the window allows, a small one larger
than it is."
  (image-view-set-zoom buffer view :page))

(define-image-view-command image-view-fit-width
  "Show the picture as wide as the window, from its top, to scroll down."
  (image-view-set-zoom buffer view :width))

(define-image-view-command image-view-scroll-down
  "Scroll a picture larger than the window down."
  (image-view-scroll buffer view *zoom-scroll-rows* 0))

(define-image-view-command image-view-scroll-up
  "Scroll a picture larger than the window up."
  (image-view-scroll buffer view (- *zoom-scroll-rows*) 0))

(define-image-view-command image-view-scroll-right
  "Scroll a picture larger than the window to the right."
  (image-view-scroll buffer view 0 *zoom-scroll-columns*))

(define-image-view-command image-view-scroll-left
  "Scroll a picture larger than the window to the left."
  (image-view-scroll buffer view 0 (- *zoom-scroll-columns*)))

(define-image-view-command image-view-scroll-by-wheel
  "Scroll a picture larger than the window as the mouse wheel turned: down for
\\`<wheel-down>', up for \\`<wheel-up>'."
  (image-view-scroll buffer view (if (wheel-turned-up-p) (- *zoom-scroll-rows*) *zoom-scroll-rows*) 0))

(defun image-view-mode-line (editor buffer)
  "What the mode line of a picture's view adds: how large what its window shows
of the picture is, as it is shown, not as it is still to be drawn."
  (declare (ignore editor))
  (let* ((view (image-view-of buffer))
         (window (or *mode-line-window* (buffer-window buffer)))
         (scale (and view (image-view-shown-scale buffer view window))))
    (when scale
      (let ((part (image-view-part view)))
        (image-view-zoom-words view scale
                               ;; fitted to this window, and drawn so
                               (and part (eq window (buffer-window buffer))
                                    (eq (tuatara.buffer:buffer-local buffer :image) (image-part-image part))
                                    (equal (image-part-size part) (image-view-size view))))))))

(defun image-view-forget (buffer)
  "Forget BUFFER, killed, among the images shown; its drawing, a job of its, is stopped with it."
  (setf *image-views* (remove buffer *image-views*)))

(defun install-image-view ()
  "Have image files visited shown as their pictures, and bind the keys of
their view."
  (define-keys *image-view-keymap* '(("O" open-externally)
                                     ("l" image-view-next-picture) ("C-f" image-view-next-picture)
                                     ("h" image-view-previous-picture) ("C-b" image-view-previous-picture)
                                     ("j" image-view-scroll-down) ("C-n" image-view-scroll-down)
                                     ("k" image-view-scroll-up) ("C-p" image-view-scroll-up)
                                     ("<wheel-down>" image-view-scroll-by-wheel)
                                     ("<wheel-up>" image-view-scroll-by-wheel)
                                     ("H" image-view-scroll-left) ("L" image-view-scroll-right)
                                     ("=" image-view-zoom-in) ("+" image-view-zoom-in) ("-" image-view-zoom-out)
                                     ("0" image-view-zoom-reset) ("p" image-view-fit-picture)
                                     ("w" image-view-fit-width)))
  (pushnew 'image-view-mode-line *mode-line-functions*)
  (pushnew 'image-view-tick *tick-functions*)
  (pushnew 'image-view-visit *file-views*)
  (pushnew 'image-view-visit *sandboxed-file-views*)
  (pushnew 'image-view-forget tuatara.buffer:*kill-buffer-functions*))
