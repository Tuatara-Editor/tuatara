;;;; src/command/rectangle.lisp --- The selection as a rectangle: its corners, columns and rows.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.command)

(defun rectangle-live-p (buffer)
  "True while BUFFER's selection is a rectangle: the block of columns between
point and the mark on each line from one to the other."
  (and (tuatara.buffer:buffer-local buffer :rectangle) (tuatara.buffer:buffer-mark-active-p buffer)))

(defun end-rectangle (buffer)
  "Make BUFFER's selection, if it has one, plain again."
  (setf (tuatara.buffer:buffer-local buffer :rectangle) nil
        (tuatara.buffer:buffer-local buffer :rectangle-point) nil))

(defun rectangle-point-column (buffer)
  "The column on the screen of the corner of BUFFER's rectangle at point:
point's own, or one further right when a motion took the corner past the end
of a short line. With no rectangle, point's column on the screen."
  (let* ((p (tuatara.buffer:buffer-point buffer))
         (column (tuatara.display:buffer-screen-column buffer p))
         (kept (tuatara.buffer:buffer-local buffer :rectangle-point)))
    (if (and kept (rectangle-live-p buffer) (= (car kept) p) (> (cdr kept) column))
        (cdr kept)
        column)))

(defun keep-rectangle-column (buffer column)
  "While BUFFER's selection is a rectangle, stand its corner at point in
COLUMN, past the end of point's line when that is shorter."
  (when (rectangle-live-p buffer)
    (setf (tuatara.buffer:buffer-local buffer :rectangle-point)
          (cons (tuatara.buffer:buffer-point buffer) column))))

(defun rectangle-rows (buffer point mark &key (from 0) (to most-positive-fixnum)
                                             (point-column (tuatara.display:buffer-screen-column buffer point)))
  "The rows of the rectangle with corners POINT and MARK in BUFFER, top
first, each (START END START-COLUMN END-COLUMN). START and END are the byte
span of its columns on the screen on that line, cut short where the line is, a
tab across an edge in it. START-COLUMN and END-COLUMN are the columns that span
starts and ends at (outside the rectangle's where a tab crosses its edge,
inside where a wide character does). Only the rows of lines between FROM and
TO. POINT-COLUMN is the column of the corner at POINT, when that is past the
end of its line. The text is read once (TUATARA.TEXT:MAP-LINE-SLICES)."
  (let ((low (min point mark)) (high (max point mark)))
    (when (and (<= from high) (>= to low))
      (let* ((c1 point-column)
             (c2 (tuatara.display:buffer-screen-column buffer mark))
             (left (min c1 c2)) (right (max c1 c2))
             (top (tuatara.buffer:buffer-line-start buffer (max low from)))
             (bottom (tuatara.buffer:buffer-line-start buffer (min high to)))
             (rows '()))
        (apply #'tuatara.text:map-line-slices (lambda (line start end start-column end-column line-end)
                                                (declare (ignore line line-end))
                                                (push (list start end start-column end-column) rows))
               (tuatara.buffer:buffer-text buffer) top (1+ bottom) left right
               (tuatara.display:buffer-slice-keys buffer))
        (nreverse rows)))))

(defun rectangle-columns (buffer)
  "Two values: the left and right columns on the screen of BUFFER's rectangle."
  (let ((a (rectangle-point-column buffer))
        (b (tuatara.display:buffer-screen-column buffer (tuatara.buffer:buffer-mark buffer))))
    (values (min a b) (max a b))))

(defun region-rectangle-rows (buffer &key (from 0) (to most-positive-fixnum))
  "The rows of BUFFER's rectangle, as RECTANGLE-ROWS gives them."
  (rectangle-rows buffer (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-mark buffer)
                  :from from :to to :point-column (rectangle-point-column buffer)))
