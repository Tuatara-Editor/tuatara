;;;; lisp/viewers/zoomed-view.lisp --- What a PDF's view and a picture's share: fitting, zooming and scrolling.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A page of a PDF (pdf-view.lisp) and a picture (image-view.lisp) are fitted
;;;; to their window, made larger or smaller by steps, and scrolled by cells
;;;; when they are larger than it. How far they are zoomed and scrolled is kept
;;;; in a ZOOMED-VIEW, which the record of each view includes, and worked out
;;;; here. What is drawn for it, and when, is each view's own.

(in-package #:tuatara.defaults)

(defparameter *zoom-step* 1.25
  "How much larger each zoom in makes a PDF's page or a picture, and smaller
each zoom out.")

(defparameter *zoom-scroll-rows* 3
  "The rows of cells a PDF's page or a picture scrolls by, down or up.")

(defparameter *zoom-scroll-columns* 8
  "The columns of cells a PDF's page or a picture scrolls by, across.")

(defparameter *picture-most-side* 16384
  "The most pixels either way of a picture drawn: as many as DECODED-IMAGE takes.")

(define-record (zoomed-view (:constructor nil) (:copier nil))
  "How the view of a PDF or of a picture is fitted, zoomed and scrolled."
  (zoom :page :documentation "How what ZOOMED-VIEW shows is fitted to its window: :PAGE, all of it, :WIDTH, its width,
or :OWN, all of it but never larger than it is.")
  (factor 1 :documentation "How much larger than the fit ZOOMED-VIEW draws what it shows.")
  (top 0 :documentation "The row of cells of what ZOOMED-VIEW shows at the window's top, or :BOTTOM for its last rows.")
  (left 0 :documentation "The column of cells of what ZOOMED-VIEW shows at the window's left."))

(defun picture-cell-pixels ()
  "The width and height in pixels of a cell of the frontend, as two values,
when it shows pictures (a PDF's pages, a terminal's pictures); else NIL."
  (let ((frontend (editor-frontend *editor*)))
    (and (tuatara.frontend:frontend-images-p frontend)
         (tuatara.frontend:frontend-cell-pixels frontend))))

(defun picture-most-cells (cell-width cell-height)
  "The most columns and rows of cells of CELL-WIDTH by CELL-HEIGHT pixels of a
picture shown at its own size, as two values: as many as the frontend takes
\(TUATARA.FRONTEND:FRONTEND-PICTURE-CELLS), no more than *PICTURE-MOST-SIDE*."
  (let ((most (tuatara.frontend:frontend-picture-cells (editor-frontend *editor*)))
        (columns (floor *picture-most-side* cell-width))
        (rows (floor *picture-most-side* cell-height)))
    (values (min columns (or most columns)) (min rows (or most rows)))))

(defun picture-filler ()
  "A function that makes a picture, drawn to be shown at its own size, ready
for the frontend, for a job to call on it in the background: whole cells large
where the frontend draws pictures in cells
\(TUATARA.FRONTEND:IMAGE-IN-WHOLE-CELLS), else as it is, as with no
editor running."
  (multiple-value-bind (cell-width cell-height) (and *editor* (picture-cell-pixels))
    (if (and cell-width (tuatara.frontend:frontend-picture-cells (editor-frontend *editor*)))
        (lambda (image) (tuatara.frontend:image-in-whole-cells image cell-width cell-height))
        #'identity)))

(defun window-picture-room (window)
  "The columns and rows of cells WINDOW has for a picture and the width and
height in pixels of a cell, as four values; NIL when WINDOW is NIL or pictures
are not shown."
  (multiple-value-bind (cell-width cell-height) (picture-cell-pixels)
    (when (and window cell-width)
      (values (max 1 (tuatara.display:window-width window)) (max 1 (tuatara.display:window-height window))
              cell-width cell-height))))

(defun fitted-width (zoom ratio width height)
  "How wide something RATIO times as wide as it is high is, fitted to WIDTH by
HEIGHT as ZOOM says, :PAGE or :WIDTH."
  (if (eq zoom :width) width (min width (* height ratio))))

(defun set-zoomed (view zoom factor &optional (most 10))
  "Have VIEW fitted as ZOOM says and drawn FACTOR times larger, a tenth at
least and MOST at most."
  (setf (zoomed-view-zoom view) zoom
        (zoomed-view-factor view) (max 0.1 (min most factor))))

(defun hold-scrolled (view last-top last-left)
  "Keep where VIEW is scrolled to within what it shows, whose last rows begin
at LAST-TOP and last columns at LAST-LEFT."
  (setf (zoomed-view-top view)
        (if (eq (zoomed-view-top view) :bottom) last-top (min (max 0 (zoomed-view-top view)) last-top))
        (zoomed-view-left view) (min (max 0 (zoomed-view-left view)) last-left)))

(defun scroll-zoomed-rows (view rows last-top)
  "Scroll VIEW ROWS rows down, up when negative, what it shows having its last
rows from LAST-TOP on: true when it moved, NIL when it was at the end already."
  (when (eq (zoomed-view-top view) :bottom) (setf (zoomed-view-top view) last-top))
  (let ((top (zoomed-view-top view)))
    (when (if (plusp rows) (< top last-top) (plusp top))
      (setf (zoomed-view-top view) (if (plusp rows) (min last-top (+ top rows)) (max 0 (+ top rows)))))))

(defun wheel-turned-up-p ()
  "True when the key typed is the mouse wheel turned up."
  (let ((key (editor-this-key *editor*)))
    (and key (eq (tuatara.frontend:key-base key) :wheel-up))))

(defmacro define-view-command (name view-of refusal doc &body body)
  "Define NAME, a command of a view of files documented by DOC, whose BODY runs
with BUFFER and VIEW bound to the current buffer and its view, as VIEW-OF, a
function's name, gives it; elsewhere REFUSAL, a text or NIL, is said."
  `(define-command ,name ()
     ,doc
     (let* ((buffer (current-buffer)) (view (,view-of buffer)))
       (declare (ignorable view))
       ,(if refusal `(if view (progn ,@body) (message ,refusal)) `(when view ,@body)))))
