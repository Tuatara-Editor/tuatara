;;;; lisp/org/latex-pictures.lisp --- Pictures LaTeX cannot take, made into PNG for the enhanced export.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; xelatex and lualatex take PNG, JPEG and PDF pictures. The enhanced export
;;;; gives them any other picture Tuatara can show (SVG, WebP, GIF, BMP, TIFF,
;;;; HEIF, AVIF, ICO) as a PNG: the picture is turned into pixels by the
;;;; program that shows pictures, shut in the sandbox (DECODE-IMAGE), and the
;;;; pixels written here as a PNG in the cache, kept while the picture is
;;;; unchanged. The PNG's pixels are compressed.

(in-package #:tuatara.defaults)

(defparameter *latex-picture-largest* 2400
  "The most pixels a side of a picture made into PNG for the enhanced export
has: a page's width at 300 dots an inch.")

(defparameter *latex-picture-kinds* '(:png :jpeg :pdf)
  "The kinds of picture (TUATARA.IO:OCTETS-KIND's keywords) the LaTeX programs
take as they are.")

(defun png-octets (image)
  "IMAGE, a TUATARA.FRONTEND:IMAGE of 3 or 4 channels, as the octets of a PNG
file: its rows, each with no filter, compressed (TUATARA.IO:ZLIB-DEFLATE). The
rows are put together once, in one array of their size."
  (let* ((width (tuatara.frontend:image-width image))
         (height (tuatara.frontend:image-height image))
         (channels (tuatara.frontend:image-channels image))
         (pixels (coerce (tuatara.frontend:image-pixels image) 'tuatara.text:octets))
         (row (* width channels))
         (raw (tuatara.text:make-octets (* height (1+ row))))
         (header (tuatara.text:make-octets 13)))
    (dotimes (y height)
      (replace raw pixels :start1 (+ (* y (1+ row)) 1) :start2 (* y row) :end2 (* (1+ y) row)))
    (tuatara.text:octets-put-integer header width 4 :at 0 :big-endian t)
    (tuatara.text:octets-put-integer header height 4 :at 4 :big-endian t)
    (replace header (list 8 (if (= channels 4) 6 2) 0 0 0) :start1 8)
    (let ((parts (list (coerce '(137 80 78 71 13 10 26 10) 'tuatara.text:octets)
                       (png-chunk-octets "IHDR" header)
                       (png-chunk-octets "IDAT" (tuatara.io:zlib-deflate raw))
                       (png-chunk-octets "IEND" (tuatara.text:make-octets 0)))))
      (let ((out (tuatara.text:make-octets (reduce #'+ parts :key #'length))) (at 0))
        (dolist (part parts out)
          (replace out part :start1 at)
          (incf at (length part)))))))

(defparameter *office-picture-kinds* '(:png :jpeg :gif :bmp :tiff :webp)
  "The kinds of picture (TUATARA.IO:OCTETS-KIND) a template or a note made from an office file keeps.")

(defparameter *note-picture-limit* (* 64 1024 1024)
  "The most octets a picture may have to be put in a Word document, or to be
saved with the note made of a LaTeX document; a larger one is left a mention.")

(defun latex-pictures-directory ()
  "Where the pictures made into PNG for the enhanced export are kept, for you
alone: latex/pictures/ in the cache directory. Those not used for a day are
deleted when another is made (LATEX-PICTURE)."
  (private-cache-directory "latex/pictures/"))

(defun png-sixteen-bit-p (path)
  "True when the file at PATH, a PNG, has 16 bits for each colour (its
header's bit depth), which not every PDF reader draws once in a PDF."
  (let ((head (flet ((head (fd name size)
                       (declare (ignore size))
                       (tuatara.io:read-fd-octets fd :path name :size-hint 32 :most 32)))
                (ignoring-errors-reported ("reading the head of ~a" path)
                                          (tuatara.io:call-with-file path #'head)))))
    (and head (>= (length head) 25) (= 16 (aref head 24)))))

(defun latex-picture (path)
  "The picture at PATH as the LaTeX programs can take it: PATH itself for a
PNG of 8 bits a colour, a JPEG or a PDF; else a PNG of 8 bits a colour made
of it in the sandbox (kept in LATEX-PICTURES-DIRECTORY while PATH is
unchanged, and marked as used each time it is taken); as a second value why
there is none (NIL then)."
  (multiple-value-bind (words kind why) (file-kind path)
    (declare (ignore words))
    (cond (why (values nil (format nil "~a cannot be read: ~a" (tuatara.io:native-file-name path) why)))
          ((and (member kind *latex-picture-kinds*) (not (and (eq kind :png) (png-sixteen-bit-p path)))) path)
          ((not (assoc kind *image-formats*))
           (values nil (format nil "~a is no picture Tuatara can show" (tuatara.io:native-file-name path))))
          (t
           (let* ((stamp (tuatara.io:path-stamp path))
                  ;; named by a digest of the picture's path, size and time, so that no other file's is taken
                  (png (tuatara.io:path-join (latex-pictures-directory)
                                             (format nil "~a.png"
                                                     (text-digest-name (format nil "~a ~a ~a" path
                                                                               (tuatara.io:stamp-size stamp)
                                                                               (tuatara.io:stamp-mtime stamp)))))))
             (if (tuatara.io:path-stamp png)
                 (progn (ignoring-errors-reported ("marking ~a as used" png) (tuatara.io:touch-path png))
                        png)
                 (multiple-value-bind (image notes)
                     (tuatara.io:call-with-file path (lambda (fd name size)
                                                       (declare (ignore name size))
                                                       ;; a drawing drawn for print, not at its own small size
                                                       (decode-image fd kind *latex-picture-largest*
                                                                     *latex-picture-largest*
                                                                     :density (and (eq kind :svg) 300))))
                   (if image
                       (progn (forget-old-copies (latex-pictures-directory))
                              (tuatara.io:replace-file png (png-octets image))
                              png)
                       (values nil (format nil "~a could not be made into a picture LaTeX takes~{~a~}"
                                           (tuatara.io:native-file-name path) (mapcar #'car notes)))))))))))
