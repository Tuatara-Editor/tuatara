;;;; lisp/viewers/image-view.lisp --- An image file shown as its picture.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Visiting an image (PNG, JPEG, GIF, WebP, BMP, TIFF, ICO, HEIF, AVIF, JPEG
;;;; 2000, JPEG XL, a camera's raw file, told by its octets) shows its picture,
;;;; drawn by a program shut in by the sandbox (decode.lisp) in the background,
;;;; as large as the window allows, never larger than it is: a buffer of its
;;;; own, read only, with nothing to save. hex-mode opens its octets, safely; O
;;;; opens it in the desktop's program. An SVG image is a text: it is visited as
;;;; one, its picture in rimu's preview. Where pictures are not shown, the
;;;; buffer says what the image is. A file keeping more pictures than the one
;;;; shown (a TIFF's pages, inner-pictures.lisp) shows the others with n and p.

(in-package #:tuatara.defaults)

(define-major-mode image-view-mode special-mode
  "An image file shown as its picture, drawn in the sandbox: read only,
nothing to save. \\<image-view-mode>\\[image-view-next-picture] and
\\[image-view-previous-picture] show the next and previous picture the file
keeps inside it (a TIFF's pages); \\[hex-mode] opens its octets, safely;
\\[open-externally] opens it in the desktop's program; \\`q' closes."
  :lighter "Image" :interactive nil)

(defmethod mode-wraps-p ((mode image-view-mode))
  "A picture is drawn, not laid out in lines: its lines never wrap."
  nil)

(defvar *image-view-keymap* (mode-keymap 'image-view-mode)
  "Keys of an image file shown as its picture (image-view-mode's keymap).")

(defparameter *image-view-largest* 4096
  "The most pixels across or down an image is drawn with: a larger one is drawn
this large, its proportions kept, and shown smaller to fit its window.")

(defvar *image-views* '()
  "The buffers showing an image file as its picture.")

(define-record (image-view (:constructor make-image-view (path kind words)) (:copier nil))
  "What an image's buffer knows: the image file's PATH, its KIND (as
TUATARA.IO:OCTETS-KIND tells it) and that in WORDS; the PICTURES it keeps
inside it, once read, and the INDEX of the one shown; its drawing JOB; the
picture WANTED by a link or a key before the pictures were read."
  (path nil :documentation "The path of the image file of IMAGE-VIEW.")
  (kind nil :documentation "The kind of IMAGE-VIEW's file, as TUATARA.IO:OCTETS-KIND tells it.")
  (words nil :documentation "The kind of IMAGE-VIEW's file in words.")
  (pictures :unread :documentation "The INNER-PICTURE records of IMAGE-VIEW's file, NIL for one picture only,
:UNREAD before its first drawing, or :UNASKED for a file from outside, whose pictures inside are read only once
asked for (by n, p or a link).")
  (left nil :documentation "What was left out of the pictures of IMAGE-VIEW's file, in words, or NIL.")
  (index 0 :documentation "The index from 0 among its pictures of the picture IMAGE-VIEW shows.")
  (job nil :documentation "The IMAGE-DRAW-JOB drawing IMAGE-VIEW's picture now, or NIL.")
  (wanted nil :documentation "The picture asked of IMAGE-VIEW before its pictures were read: its index (from a
link), or (:STEP . COUNT), COUNT on from the one shown (from n or p)."))

(defun image-view-of (buffer)
  "The IMAGE-VIEW of BUFFER, or NIL when it shows no image file."
  (and (live-buffer-p buffer) (tuatara.buffer:buffer-local buffer 'image-view)))

(define-record (image-draw-job (:include drawing-job) (:constructor make-image-draw-job (buffer view path))
                               (:copier nil))
  "VIEW's image, the file at PATH, being drawn for BUFFER, a drawing job:
RESULT, once done, (IMAGE . NOTES) as DECODE-IMAGE gives them; PICTURES,
those the file keeps, when they were read with it."
  (view nil :documentation "The IMAGE-VIEW whose image IMAGE-DRAW-JOB draws.")
  (pictures :unread :documentation "The pictures IMAGE-DRAW-JOB read the file to keep, or :UNREAD.")
  (left nil :documentation "What was left out of those pictures, in words, or NIL."))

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
stays, why said."
  (let* ((buffer (tuatara.runtime:job-buffer job))
         (view (image-draw-job-view job)))
    (when (and (image-view-of buffer) (eq job (image-view-job view)))
      (setf (image-view-job view) nil)
      (unless (eq (image-draw-job-pictures job) :unread)
        (setf (image-view-pictures view) (image-draw-job-pictures job)
              (image-view-left view) (image-draw-job-left job)))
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
      (image-view-show buffer view
                       (or (and (eq (tuatara.runtime:job-status job) :done) (drawing-job-result job))
                           (cons nil (list (cons (format nil ", not shown: ~a" (image-draw-job-failure-words job))
                                                 :comment))))))))

(defun image-file-kind (native)
  "What the file at NATIVE is by its octets, as two values, a keyword and
words, when it is an image this view draws (one of *IMAGE-FORMATS*, not
SVG); else NIL."
  (multiple-value-bind (words kind) (ignoring-errors-reported ("finding what ~a is" native) (file-kind native))
    (and kind (not (eq kind :svg)) (assoc kind *image-formats*)
         (values kind words))))

(defun image-view-start (buffer view &optional (index (image-view-index view)))
  "Start drawing picture INDEX (from 0) of VIEW's image, BUFFER's, in the
background, its drawing of another stopped; the pictures it keeps inside it
read with the first, unless they are left until asked for (:UNASKED)."
  (let ((old (image-view-job view))
        (job (make-image-draw-job buffer view (image-view-path view)))
        (kind (image-view-kind view))
        (pictures (image-view-pictures view))
        (largest *image-view-largest*))
    (when old (tuatara.runtime:job-stop old))
    (setf (image-view-index view) index
          (image-view-job view) job)
    (start-drawing-job job
                       (lambda (fd cancel)
                         (let ((failure nil))
                           (when (eq pictures :unread)
                             (multiple-value-bind (kept why left) (inner-pictures fd nil kind)
                               (setf pictures kept
                                     failure why
                                     (image-draw-job-left job) left
                                     (image-draw-job-pictures job) kept)))
                           (multiple-value-bind (image notes)
                               (if (consp pictures)
                                   (inner-picture-image fd kind (nth index pictures) largest largest :cancel cancel)
                                   (decode-image fd kind largest largest :cancel cancel))
                             (cons image (if failure
                                             (append notes (list (cons (format nil "; ~a" failure) :comment)))
                                             notes)))))
                       :name "tuatara image view")))

(defun image-view-header-words (view)
  "What the header line of VIEW's buffer says: the file's kind, which of the
pictures inside it is shown, when it keeps more than one, and what of them was
left out."
  (let ((pictures (image-view-pictures view))
        (index (image-view-index view)))
    (format nil "~a~@[; ~a~]~@[; ~a~]" (image-view-words view)
            (and (consp pictures) (< index (length pictures))
                 (format nil "picture ~d of ~d: ~a" (1+ index) (length pictures)
                         (inner-picture-words (nth index pictures))))
            (and (listp pictures) (image-view-left view)))))

(defun image-view-ask-pictures (buffer view wanted)
  "Have the pictures inside VIEW's image, BUFFER's, left until asked for, read
now with a new drawing of the one shown, and WANTED, as IMAGE-VIEW-WANTED
takes it, shown once they are."
  (setf (image-view-pictures view) :unread
        (image-view-wanted view) wanted)
  (image-view-start buffer view))

(defun image-view-step-from (buffer view count)
  "Show the picture COUNT on from the one VIEW, BUFFER's image view, shows,
among those its file keeps inside it that have pixels (not an empty layer),
round from the last to the first; true when a drawing of it began, else
NIL, why said."
  (let* ((pictures (image-view-pictures view))
         (drawn (and (consp pictures)
                     (loop for picture in pictures for i from 0 when (inner-picture-source picture) collect i))))
    (cond ((null (rest drawn))
           (message "~a keeps no other picture~@[ among those read: ~a~]"
                    (tuatara.io:native-file-name (image-view-path view)) (image-view-left view))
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

(defun image-view-set-header (buffer words)
  "Show WORDS in the line over BUFFER, a picture's view."
  (setf (tuatara.display:buffer-header-line buffer) (static-header-line (format nil " ~a" words))))

(defun image-view-show (buffer view result)
  "Give BUFFER, VIEW's, the picture in RESULT, (IMAGE . NOTES), what is said of
it in its header. With no picture, or where pictures are not shown, the
file's octets in its place, and why (FILE-VIEW-FALL-TO-OCTETS), the reason a
picture could not be drawn staying in the line over them; but a
picture inside the file past the first that cannot be drawn leaves the one
shown, and the header says why."
  (destructuring-bind (image . notes) result
    (let ((words (format nil "~a~{~a~}" (image-view-header-words view) (mapcar #'car notes))))
      (cond ((and (null image) (plusp (image-view-index view)) (tuatara.buffer:buffer-local buffer :image))
             (image-view-set-header buffer words))
            ((null image)
             ;; its text shown, no picture on its way, while the octets are opened
             (setf (tuatara.buffer:buffer-local buffer :picture-pending) nil
                   (tuatara.buffer:buffer-local buffer :picture-view) nil)
             (let ((why (picture-not-shown-words notes)))
               (file-view-fall-to-octets buffer (format nil "The picture could not be drawn (~a)" words)
                                         :header (format nil "Picture not shown: ~a" (or why words)))))
            ((not (pictures-shown-p))
             (file-view-fall-to-octets buffer "Pictures are not shown here"))
            (t (image-view-set-header buffer words)
               (setf (tuatara.buffer:buffer-local buffer :image) image))))))

(defun image-view-forget (buffer)
  "Forget BUFFER, killed, among the images shown; its drawing, a job of its, is stopped with it."
  (setf *image-views* (remove buffer *image-views*)))

(defun install-image-view ()
  "Have image files visited shown as their pictures, and bind O there, n and
p to step through the pictures inside one."
  (define-key *image-view-keymap* "O" 'open-externally)
  (define-key *image-view-keymap* "n" 'image-view-next-picture)
  (define-key *image-view-keymap* "p" 'image-view-previous-picture)
  (pushnew 'image-view-visit *file-views*)
  (pushnew 'image-view-visit *sandboxed-file-views*)
  (pushnew 'image-view-forget tuatara.buffer:*kill-buffer-functions*))
