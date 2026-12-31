;;;; test/image-zoom.lisp --- A picture's view zoomed, fitted and scrolled.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test image-zoom
  :description "A picture shown zoomed, fitted to its window's width or whole, and scrolled, with the keys of
a PDF's view: the part the window shows drawn from the file at that size, in the background and the sandbox,
what was shown staying meanwhile.")

(defun zoom-session (file steps &key (cell-pixels '(10 20)) (width 60) (height 23) picture-cells pictures-written)
  "Visit FILE, a picture, in an editor session whose windows show pictures, and
go through STEPS, each keys to type or a function of the picture's buffer and
its view, waiting before each until nothing is being drawn. The frontend's
pictures are a terminal's of PICTURE-CELLS cells at most when that is given, and
sent to another machine with PICTURES-WRITTEN. Returns the
frontend, the buffer and its view, as they are at the end."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels
                                                     :picture-cells picture-cells
                                                     :pictures-written pictures-written))
        (scratch (tuatara.buffer:find-buffer "*scratch*"))
        (buffer nil))
    (image-forget)
    (when scratch (tuatara.buffer:kill-buffer scratch))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (labels ((drawn (f)
               (declare (ignore f))
               (notany #'tuatara.defaults::image-draw-job-p tuatara.runtime:*jobs*))
             (next (steps)
               (session-awaited
                #'drawn
                :then (list (lambda ()
                              (setf buffer (or buffer (first tuatara.defaults::*image-views*)))
                              (when steps
                                (if (functionp (first steps))
                                    (funcall (first steps) buffer (tuatara.defaults::image-view-of buffer))
                                    (queue-test-keys f (list (first steps))))
                                (tuatara.frontend.fake:fake-queue-event f (next (rest steps)))))))))
      (tuatara.frontend.fake:fake-queue-keys f (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file))))
      (tuatara.frontend.fake:fake-queue-event f (next steps))
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (tuatara.buffer:find-buffer "*scratch*")))
    (values f buffer (and buffer (tuatara.defaults::image-view-of buffer)))))

(defun magick-pixels (&rest arguments)
  "The pixels ImageMagick, given ARGUMENTS, writes as red, green and blue octets."
  (coerce (uiop:run-program (append (list "magick") arguments (list "-depth" "8" "rgb:-"))
                            :output (lambda (stream) (alexandria:read-stream-content-into-byte-vector stream))
                            :element-type '(unsigned-byte 8) :external-format :latin-1)
          '(simple-array (unsigned-byte 8) (*))))

(defun shown-against-whole (buffer view whole &key (room '(600 420)) (cell '(10 20)))
  "The largest difference between a colour BUFFER's window, ROOM pixels large
with cells of CELL, shows of VIEW's picture zoomed and that of WHOLE, the red,
green and blue octets of all of it at that size, at the place VIEW says; NIL
when something the window has room for is not shown."
  (destructuring-bind (width height &rest rest) (tuatara.defaults::image-view-size view)
    (declare (ignore rest))
    (let* ((image (tuatara.buffer:buffer-local buffer :image))
           (offset (tuatara.buffer:buffer-local buffer :image-offset))
           (channels (tuatara.frontend:image-channels image))
           (pixels (tuatara.frontend:image-pixels image))
           (across (tuatara.frontend:image-width image))
           (left (* (first cell) (tuatara.defaults::image-view-left view)))
           (top (* (second cell) (tuatara.defaults::image-view-top view)))
           (from-left (* (first cell) (second offset)))
           (from-top (* (second cell) (first offset)))
           (worst 0))
      (loop for y from 0 below (min (second room) (- height top)) by 7
            do (loop for x from 0 below (min (first room) (- width left)) by 3
                     do (unless (and (< (+ from-left x) across)
                                     (< (+ from-top y) (tuatara.frontend:image-height image)))
                          (return-from shown-against-whole nil))
                        (dotimes (c 3)
                          (setf worst (max worst
                                           (abs (- (aref pixels (+ c (* channels
                                                                        (+ (* (+ from-top y) across) from-left x))))
                                                   (aref whole (+ c (* 3 (+ (* (+ top y) width) left x)))))))))))
      worst)))

(defun mode-line-showing (f text)
  "True when the last frame of F shows TEXT in one of its rows."
  (some (lambda (row) (search text row)) (tuatara.frontend.fake:fake-screen f)))

(defun ruled-picture (file width height &rest arguments)
  "Write FILE, a picture of WIDTH by HEIGHT pixels, lines one pixel wide of
different colours at uneven distances both ways, and numbers between: a part of
it one pixel off is another picture. ARGUMENTS are given to ImageMagick last."
  (let ((pixels (fill (tuatara.text:make-octets (* 3 width height)) 255)))
    (flet ((paint (x y red green blue)
             (replace pixels (list red green blue) :start1 (* 3 (+ x (* y width))))))
      (loop for x = 0 then (+ x 2 (mod (* 7 x) 11)) while (< x width)
            do (dotimes (y height) (paint x y (mod x 251) 0 0)))
      (loop for y = 0 then (+ y 3 (mod (* 5 y) 7)) while (< y height)
            do (dotimes (x width) (paint x y 0 (mod y 241) 200))))
    (uiop:with-temporary-file (:pathname raw)
      (alexandria:write-byte-vector-into-file pixels raw :if-exists :supersede)
      (uiop:run-program (append (list "magick" "-size" (format nil "~dx~d" width height) "-depth" "8"
                                      (format nil "rgb:~a" (namestring raw)))
                                arguments (list (namestring file)))))))

(defun whole-made-smaller (file width height scale)
  "The pixels of the picture FILE, WIDTH by HEIGHT, all of it made smaller at
once by ImageMagick, each pixel SCALE, a fraction, of one: its edge goes on past
it to where a pixel of it and one of it made smaller begin together."
  (flet ((size (across down) (format nil "~dx~d" across down)))
    (let* ((step (denominator scale))
           (across (* step (ceiling width step))) (down (* step (ceiling height step))))
      (magick-pixels file "+repage" "-virtual-pixel" "edge" "-filter" "point"
                     "-set" "option:distort:viewport" (format nil "~a+0+0" (size across down))
                     "-distort" "SRT" "0" "+repage" "-filter" "Lanczos"
                     "-resize" (format nil "~a!" (size (* across scale) (* down scale)))
                     "-crop" (format nil "~a+0+0" (size (ceiling (* width scale)) (ceiling (* height scale))))
                     "+repage"))))

(define-test (image-zoom detail-of-the-file)
  ;; zoomed in, what is shown is the file's own detail at that size: to the pixel what ImageMagick makes of the whole
  ;; picture at once, whatever the scale and wherever it is scrolled to; past its real size its pixels, larger
  (with-test-directory (dir)
    (let ((ruled (namestring (merge-pathnames "ruled.png" dir)))
          (few (namestring (merge-pathnames "few.png" dir))))
      (ruled-picture ruled 1801 1203 "-repage" "+40+60")
      ;; its colours in a palette
      (uiop:run-program (list "magick" ruled "+repage" "+dither" "-colors" "200" (format nil "PNG8:~a" few)))
      (loop for (file scale) in (append (mapcar (lambda (scale) (list ruled scale))
                                                '(5/4 137/100 1 2 7/2 62/100 9/10 41/100 1/3 97/100 201/256))
                                        (mapcar (lambda (scale) (list few scale)) '(2 151/236 1/3)))
        do
        (let ((seen '()) (whole nil))
          (flet ((look (buffer view)
                   (destructuring-bind (width height &rest rest) (tuatara.defaults::image-view-size view)
                     (declare (ignore rest))
                     (is = (if (< scale 1) (ceiling (* scale 1801)) (round (* scale 1801))) width)
                     (setf whole (or whole
                                     (if (< scale 1)
                                         (whole-made-smaller file 1801 1203 scale)
                                         (magick-pixels file "+repage" "-sample" (format nil "~dx~d!" width height)))))
                     (push (shown-against-whole buffer view whole) seen))))
            ;; parts small enough that several are drawn
            (let ((tuatara.defaults::*image-view-largest* 800))
              (zoom-session file (list (lambda (buffer view)
                                         (setf (tuatara.defaults::image-view-factor view)
                                               (/ scale (tuatara.defaults::image-view-whole-scale
                                                         view (tuatara.command:buffer-window buffer))))
                                         (tuatara.defaults::image-view-settle buffer view))
                                       #'look "j j j L" #'look "j j j j j j j L L L" #'look
                                       (format nil "~{~a ~}" (append (make-list 90 :initial-element "j")
                                                                     (make-list 40 :initial-element "L")))
                                       #'look "k k k H H" #'look)))
            (is = 5 (length seen))
            ;; made smaller, a rounding of a colour's last bit is let pass; not made smaller, nothing
            (true (every (lambda (worst) (and worst (<= worst (if (< scale 1) 1 0)))) seen)
                  "~a at ~a: the parts differ from the whole by ~a" file scale (reverse seen))))))))

(define-test (image-zoom whole-and-part-weighed-alike)
  ;; a picture made smaller at once, as it opens, and as a part that is all of it have the same colours, however its
  ;; own are kept
  (with-test-directory (dir)
    (let ((ruled (namestring (merge-pathnames "ruled.png" dir))))
      (ruled-picture ruled 1200 800)
      (loop for (name . arguments) in '(("direct.png") ("palette.png" "+dither" "-colors" "200" "-type" "Palette")
                                        ("clear.png" "-alpha" "set" "-channel" "A" "-evaluate" "multiply" "0.5"))
            do (let ((file (namestring (merge-pathnames name dir))))
                 (uiop:run-program (append (list "magick" ruled) arguments (list file)))
                 (flet ((drawn (&rest how)
                          (tuatara.frontend:image-pixels
                           (tuatara.io:call-with-file
                            file (lambda (fd path size)
                                   (declare (ignore path size))
                                   (values (apply #'tuatara.defaults::decode-image fd :png 600 400 how)))))))
                   (is equalp (drawn)
                       (drawn :part (tuatara.defaults::make-picture-part 1200 800 600 400 0 0 1/2)) "~a" name)))))))

(define-test (image-zoom scale-drawn)
  ;; the size drawn is the nearest below the one asked for of which a whole number of pixels stands for no more
  ;; than 256 of the picture's, never larger; a size no smaller than the picture is drawn as asked
  (dolist (asked '(1/2 62/100 9/10 97/100 255/256 257/258 9999/10000 1/3 1/255 1/256 1/257 1/70000 0.61803))
    (let ((scale (tuatara.defaults::drawable-scale asked)))
      (true (<= 0 (- (rational asked) scale) 1/256) "~a" asked)
      (true (plusp scale))
      (true (or (<= (denominator scale) 256) (< asked 1/256)) "~a" asked)
      (true (or (< asked 1/256)
                (= scale (loop for step from 1 to 256 maximize (/ (floor (rational asked) (/ step)) step))))
            "~a" asked)))
  (dolist (asked '(1 5/4 32)) (is = asked (tuatara.defaults::drawable-scale asked)))
  (is equal '(1117 1801 2251 1 1)
      (list (tuatara.defaults::made-size 1801 62/100) (tuatara.defaults::made-size 1801 1)
            (tuatara.defaults::made-size 1801 5/4) (tuatara.defaults::made-size 1 1/200)
            (tuatara.defaults::made-size 1 1))))

(define-test (image-zoom edges-not-repeated)
  ;; a program that cannot draw a picture's edge again past it is given one piece to cut, in the picture, and draws
  ;; the parts at its right and bottom edges less than a pixel from where they are in the whole
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "ruled.png" dir)))
          (tuatara.defaults::*image-decoders*
            (mapcar (lambda (decoder) (list* :repeats-edges nil decoder)) tuatara.defaults::*image-decoders*)))
      (ruled-picture file 1801 1203)
      (dolist (scale '(62/100 201/256 1/3))
        (let* ((width (ceiling (* 1801 scale))) (height (ceiling (* 1203 scale)))
               (part (tuatara.defaults::make-picture-part 1801 1203 width height (- width 300) (- height 200) scale))
               (cut (tuatara.defaults::picture-part-cut part 300 200 1 nil)))
          (flet ((well-cut-p (spans own start)
                   (let* ((span (first spans))
                          (from (tuatara.defaults::part-span-from span))
                          (count (tuatara.defaults::part-span-count span))
                          (at (tuatara.defaults::part-span-at span)))
                     (and (null (rest spans)) (zerop (tuatara.defaults::part-span-past span))
                          (= own (+ from count))
                          (= (tuatara.defaults::part-span-made span)
                             (+ at (tuatara.defaults::part-span-length span)))
                          (< (abs (- (+ from (* at (/ count (tuatara.defaults::part-span-made span))))
                                     (/ start scale)))
                             (/ 1 scale))))))
            (true (well-cut-p (tuatara.defaults::part-cut-columns cut) 1801 (- width 300)) "~a: ~a" scale cut)
            (true (well-cut-p (tuatara.defaults::part-cut-rows cut) 1203 (- height 200)) "~a: ~a" scale cut))
          (multiple-value-bind (image notes)
              (tuatara.io:call-with-file file (lambda (fd path size)
                                                (declare (ignore path size))
                                                (tuatara.defaults::decode-image fd :png 300 200 :part part)))
            (true image "~a: ~a" scale notes)))))))

(define-test (image-zoom large-picture-made-smaller)
  ;; a part of a large picture see-through in places, of a size that has no divisor, is drawn a little smaller than it
  ;; is without the rest of it, which there is no memory for: at the bottom right, in the middle
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "large.png" dir))) (width 7307) (height 5477))
      (uiop:run-program (list "magick" "-size" (format nil "~dx~d" width height) "xc:#33669980"
                              "-define" "png:compression-level=1" file))
      (dolist (asked '(8/10 9/10 97/100))
        (let* ((scale (tuatara.defaults::drawable-scale asked))
               (across (tuatara.defaults::made-size width scale)) (down (tuatara.defaults::made-size height scale)))
          (loop for (x y) in (list (list (- across 2400) (- down 1500)) '(1000 1000))
                do (multiple-value-bind (image notes)
                       (tuatara.io:call-with-file file
                                                  (lambda (fd path size)
                                                    (declare (ignore path size))
                                                    (tuatara.defaults::decode-image
                                                     fd :png 2400 1500
                                                     :part (tuatara.defaults::make-picture-part
                                                            width height across down x y scale))))
                     (true image "at ~a: ~a" asked notes)
                     (when image
                       (is = 2400 (tuatara.frontend:image-width image))
                       ;; as see-through to its last pixel, no edge of another colour
                       (is equalp #(#x33 #x66 #x99 #x80)
                           (subseq (tuatara.frontend:image-pixels image) (- (* 4 2400 1500) 4)))))))))))

(defun jpeg-on-its-side (plain file)
  "Write to FILE the JPEG at PLAIN with an EXIF saying its camera held it on
its side: orientation 6, turned a quarter to the right to be upright."
  (let ((octets (alexandria:read-file-into-byte-vector plain)))
    (alexandria:write-byte-vector-into-file
     (concatenate '(vector (unsigned-byte 8)) (subseq octets 0 2)
                  '(#xFF #xE1 0 34 69 120 105 102 0 0 77 77 0 42 0 0 0 8 0 1 1 18 0 3 0 0 0 1 0 6 0 0 0 0 0 0)
                  (subseq octets 2))
     file :if-exists :supersede)))

(define-test (image-zoom turned-photo)
  ;; a JPEG its camera held turned: the part shown is cut from the picture upright, at each fraction it is decoded at
  (with-test-directory (dir)
    (let ((plain (namestring (merge-pathnames "plain.jpg" dir)))
          (file (namestring (merge-pathnames "turned.jpg" dir)))
          (seen '()))
      (uiop:run-program (list "magick" "-seed" "3" "-size" "2401x1600" "plasma:green-yellow" "-quality" "97" plain))
      (jpeg-on-its-side plain file)
      (flet ((look (buffer view)
               (is equal '(1600 2401) (tuatara.defaults::image-view-own view))
               (destructuring-bind (width height &rest rest) (tuatara.defaults::image-view-size view)
                 (declare (ignore rest))
                 (push (shown-against-whole
                        buffer view (magick-pixels file "-auto-orient" "-resize" (format nil "~dx~d!" width height)))
                       seen))))
        (zoom-session file (list "w" #'look "j j j j j j" #'look "= = =" #'look "= = L j" #'look))
        (is = 4 (length seen))
        (dolist (each seen) (true (and each (<= each 12)) "~a" seen))))))

(define-test (image-zoom turned-nearly-square)
  ;; a large photo decoded at a half comes out square: its EXIF, not its shape, then says it was turned, so that it
  ;; is zoomed to its full detail; one that was not turned keeps its size
  (with-test-directory (dir)
    (let ((plain (namestring (merge-pathnames "plain.jpg" dir)))
          (turned (namestring (merge-pathnames "turned.jpg" dir))))
      (uiop:run-program (list "magick" "-size" "8200x8199" "gradient:red-blue" "-quality" "80" plain))
      (jpeg-on-its-side plain turned)
      (loop for (file own) in `((,plain (8200 8199)) (,turned (8199 8200)))
            do (multiple-value-bind (f buffer view)
                   (zoom-session file (list "w" "= = = = = = = =") :width 160)
                 (declare (ignore buffer))
                 (is equal own (tuatara.defaults::image-view-own view))
                 (false (tuatara.defaults::image-view-stopped view))
                 (is equal (tuatara.defaults::image-view-size view)
                     (tuatara.defaults::image-part-size (tuatara.defaults::image-view-part view)))
                 (false (tuatara.frontend.fake:fake-frame-showing f "of another size than before")))))))

(define-test (image-zoom fits)
  ;; p shows all of it as large as the window has room for, w its width from its top, 0 as it opened, which draws
  ;; nothing anew
  (with-test-directory (dir)
    (let ((small (merge-pathnames "small.png" dir)) (tall (merge-pathnames "tall.png" dir)))
      (uiop:run-program (list "magick" "-size" "60x30" "gradient:red-blue" (namestring small)))
      (uiop:run-program (list "magick" "-size" "300x3000" "gradient:red-blue" (namestring tall)))
      (let ((opened nil) (sizes '()))
        (flet ((size (buffer view)
                 (push (append (subseq (tuatara.defaults::image-view-size view) 0 2)
                               (tuatara.buffer:buffer-local buffer :image-offset))
                       sizes)))
          (multiple-value-bind (f buffer view)
              (zoom-session small (list (lambda (buffer view)
                                          (declare (ignore view))
                                          (setf opened (tuatara.buffer:buffer-local buffer :image)))
                                        "p" #'size "w" #'size "0"))
            (is equal '((600 300 0 0) (600 300 0 0)) sizes)
            (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: fit picture, 1000%"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: fit width, 1000%"))
            (true (mode-line-showing f "100%"))
            (is eq opened (tuatara.buffer:buffer-local buffer :image))
            (false (tuatara.buffer:buffer-local buffer :image-offset))
            (false (tuatara.defaults::image-view-part view)))
          (setf sizes '())
          (zoom-session tall (list "w" #'size "j" #'size "k k" #'size))
          (is equal '((600 6000 0 0) (600 6000 3 0) (600 6000 0 0)) sizes))))))

(define-test (image-zoom real-size-said-only-of-it)
  ;; 100% is said only where each pixel of the picture takes one of the screen's
  (with-test-directory (dir)
    (let ((file (merge-pathnames "wide.png" dir)))
      (uiop:run-program (list "magick" "-size" "601x300" "gradient:red-blue" (namestring file)))
      (let ((f (zoom-session file (list "w"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: fit width, 99.6%"))
        (true (mode-line-showing f "fit width, 99.6%"))
        (false (mode-line-showing f "100%")))
      ;; as it opened, and at its own size
      (true (mode-line-showing (zoom-session file '()) "99.8%"))
      (true (mode-line-showing (zoom-session file '("w" "=")) "100%")))
    ;; so near to it that the size drawn is the next below: = stops there too
    (let ((file (merge-pathnames "near.png" dir)))
      (uiop:run-program (list "magick" "-size" "3001x40" "gradient:red-blue" (namestring file)))
      (true (mode-line-showing (zoom-session file '("w" "=") :width 300) "100%"))))
  (let ((view (tuatara.defaults::make-image-view "x.png" :png "PNG")))
    (loop for (scale . words) in '((1 . "100%") (255/256 . "99.6%") (601/600 . "100.2%") (4000/4001 . "99.98%")
                                   (65536/65535 . "100.002%") (199/200 . "99.5%") (1/3 . "33%") (1/20 . "5.0%")
                                   (1.0 . "100%") (101/100 . "101%"))
          do (is string= words (tuatara.defaults::image-view-zoom-words view scale nil)))))

(define-test (image-zoom ends-said)
  ;; the ends of the zoom, and of the picture, are said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)))
      (uiop:run-program (list "magick" "-size" "900x700" "gradient:red-blue" (namestring file)))
      (flet ((many (key count) (format nil "~{~a~^ ~}" (make-list count :initial-element key))))
        (multiple-value-bind (f buffer view)
            (zoom-session file (list "j" (many "=" 40) (many "k" 1) (many "+" 1)))
          (declare (ignore buffer))
          (true (tuatara.frontend.fake:fake-frame-showing f "The whole picture is shown"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: 3200%, the largest"))
          (is = (* 32 900) (first (tuatara.defaults::image-view-size view))))
        (multiple-value-bind (f buffer view) (zoom-session file (list (many "-" 40)))
          (declare (ignore buffer))
          (true (tuatara.frontend.fake:fake-frame-showing f "the smallest"))
          (is = 52 (first (tuatara.defaults::image-view-size view))))
        (let ((f (zoom-session file (list "= = = = = =" (many "k" 30) (many "j" 60) (many "H" 30) (many "L" 60)))))
          (dolist (words '("top" "bottom" "left edge" "right edge"))
            (true (tuatara.frontend.fake:fake-frame-showing f (format nil "The ~a of the picture" words)))))))))

(define-test (image-zoom each-key-changes-the-picture)
  ;; each - makes even a picture of a few pixels another size, until it says that it goes no further, and = so back
  (with-test-directory (dir)
    (dolist (size '("5x4" "1x1" "3x2" "40x1"))
      (let ((file (namestring (merge-pathnames (format nil "few-~a.png" size) dir))) (sizes '()))
        (uiop:run-program (list "magick" "-size" size "xc:#336699" file))
        (flet ((look (buffer view)
                 (declare (ignore buffer))
                 (push (subseq (tuatara.defaults::image-view-size view) 0 2) sizes)))
          (let ((f (zoom-session file (loop repeat 24 append (list "-" #'look)))))
            (setf sizes (reverse sizes))
            (true (tuatara.frontend.fake:fake-frame-showing f "the smallest") "~a" size)
            ;; once one is as the one before, the end is reached
            (is equal (remove-duplicates sizes :test #'equal)
                (subseq sizes 0 (1+ (or (position (first (last sizes)) sizes :test #'equal) 0))) "~a: ~a" size sizes)
            (when (string/= size "40x1") (is equal '(1 1) (first (last sizes)) "~a" size)))
          (setf sizes '())
          (zoom-session file (append (loop repeat 24 collect "-") (loop repeat 6 append (list "=" #'look))))
          (is = 6 (length (remove-duplicates sizes :test #'equal)) "~a: ~a" size sizes))))))

(define-test (image-zoom odd-shapes)
  ;; one pixel, a line across and a line down are zoomed and fitted as any, their colours their own
  (with-test-directory (dir)
    (dolist (size '("1x1" "4000x1" "1x4000" "2x2" "30000x3"))
      (let ((file (namestring (merge-pathnames (format nil "odd-~a.png" size) dir))))
        (uiop:run-program (list "magick" "-size" size "xc:#336699" file))
        (dolist (steps '(("p") ("w") ("= = = = = = = = = =") ("- - - - - - -") ("w = j L" "p - -")))
          (multiple-value-bind (f buffer view) (zoom-session file steps)
            (false (tuatara.defaults::image-view-stopped view) "~a ~a" size steps)
            (let ((image (tuatara.buffer:buffer-local buffer :image)))
              ;; one pixel is as small as it goes, and stays as it opened
              (if (and (string= size "1x1") (char= #\- (char (first steps) 0)))
                  (true (tuatara.frontend.fake:fake-frame-showing f "the smallest"))
                  (true (tuatara.defaults::image-view-part view) "~a ~a" size steps))
              (is equalp #(#x33 #x66 #x99) (subseq (tuatara.frontend:image-pixels image) 0 3) "~a ~a" size steps)
              (true (<= (* (tuatara.frontend:image-width image) (tuatara.frontend:image-height image))
                        (expt tuatara.defaults::*image-view-largest* 2))
                    "~a ~a" size steps))))))))

(defun span-well-cut-p (span own start scale step larger)
  "True when SPAN, a PART-SPAN of a picture's OWN rows or columns, lies in the
picture, begins and ends at a STEP of them, one of SCALE's, past the picture's
end if need be, and keeps what lies from START of it made smaller, none so near
an end of what is cut that its colour could be another. With LARGER, true when
only the pixels shown are cut."
  (let* ((from (tuatara.defaults::part-span-from span)) (count (tuatara.defaults::part-span-count span))
         (past (tuatara.defaults::part-span-past span)) (made (tuatara.defaults::part-span-made span))
         (at (tuatara.defaults::part-span-at span)) (length (tuatara.defaults::part-span-length span))
         (spare (if (= scale 1) 0 4)))
    (and (plusp count) (plusp length) (<= 0 from (+ from count) own)
         (if larger
             (= count made length)
             (and (zerop (mod from step)) (zerop (mod (+ count past) step))
                  (<= 0 past (1- step))
                  (or (zerop past) (= own (+ from count)))
                  (= made (* scale (+ count past)))
                  (= (* scale from) (- start at))
                  (>= at (if (zerop from) 0 spare))
                  (>= (- made at length) (if (>= (+ from count past) own) 0 spare)))))))

(define-test (image-zoom part-bounded)
  ;; the part drawn is never more than *IMAGE-VIEW-LARGEST* allows, holds what the window shows and lies in the
  ;; picture, whatever the size and place; what it is cut from the file by lies in the picture too, and begins and
  ;; ends where a pixel of the picture begins with one of it made smaller
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir))
          (*random-state* (sb-ext:seed-random-state 11))
          (wrong '()))
      (alexandria:write-byte-vector-into-file *tiny-png* file)
      (zoom-session
       file
       (list (lambda (buffer view)
               (let ((tuatara.defaults::*image-view-largest* 700))
                 (setf (tuatara.defaults::image-view-room view)
                       (subseq (multiple-value-list
                                (tuatara.defaults::window-picture-room (tuatara.command:buffer-window buffer)))
                               0 2))
                 (loop repeat 3000
                       do (let* ((own-width (1+ (random (expt 10 (1+ (random 5))))))
                                 (own-height (1+ (random (expt 10 (1+ (random 5))))))
                                 (scale (/ (1+ (random 3200)) (1+ (random 1000))))
                                 (scale (tuatara.defaults::drawable-scale scale))
                                 (width (tuatara.defaults::made-size own-width scale))
                                 (height (tuatara.defaults::made-size own-height scale))
                                 (shrink (if (> scale 1/2) 1 2)))
                            (setf (tuatara.defaults::image-view-size view) (list width height 10 20)
                                  (tuatara.defaults::image-view-top view) (random (1+ (ceiling height 20)))
                                  (tuatara.defaults::image-view-left view) (random (1+ (ceiling width 10))))
                            (multiple-value-call #'tuatara.defaults::hold-scrolled view
                              (tuatara.defaults::image-view-last-place view))
                            (let* ((part (tuatara.defaults::image-view-wanted-part view))
                                   (x (tuatara.defaults::image-part-x part)) (y (tuatara.defaults::image-part-y part))
                                   (w (tuatara.defaults::image-part-width part))
                                   (h (tuatara.defaults::image-part-height part))
                                   (cut (tuatara.defaults::picture-part-cut
                                         (tuatara.defaults::make-picture-part own-width own-height width height x y
                                                                              scale)
                                         w h shrink t)))
                              (flet ((cut-well-p (own start length spans)
                                       (let* ((own (ceiling own shrink)) (scale (* scale shrink))
                                              (step (denominator scale)) (at start))
                                         (and (<= 1 (length spans) 2)
                                              (or (tuatara.defaults::part-cut-larger cut)
                                                  (= length (reduce #'+ spans
                                                                    :key #'tuatara.defaults::part-span-length)))
                                              (every (lambda (span)
                                                       (prog1 (span-well-cut-p span own at scale step
                                                                               (tuatara.defaults::part-cut-larger cut))
                                                         (incf at (tuatara.defaults::part-span-length span))))
                                                     spans)))))
                                (unless (and (<= 0 x (+ x w) width) (<= 0 y (+ y h) height)
                                             (<= (* w h) (max (* 700 700) (* 2 600 440)))
                                             (not (minusp (or (tuatara.defaults::image-part-spare part view) 0)))
                                             (cut-well-p own-width x w (tuatara.defaults::part-cut-columns cut))
                                             (cut-well-p own-height y h (tuatara.defaults::part-cut-rows cut)))
                                  (push (list own-width own-height scale x y w h cut) wrong))))))
                 (setf (tuatara.defaults::image-view-size view) nil)))))
      (false wrong "~a of 3000, such as ~a" (length wrong) (first wrong)))))

(define-test (image-zoom program-of-a-drawing-taken-over-ends)
  ;; a zoom that takes over from a drawing, and C-g, end the program drawing it at once, not when it is done
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)) (outcomes '()) (jobs '()))
      (uiop:run-program (list "magick" "-size" "1200x800" "gradient:red-blue" (namestring file)))
      (labels ((ended (job)
                 (let ((cancel (tuatara.runtime:job-cancel job)))
                   (loop repeat 250 until (assoc cancel outcomes) do (sleep 0.02))
                   (cdr (assoc cancel outcomes))))
               (slow (work)
                 ;; the programs run while a part is drawn sleep instead, for far longer than the test waits
                 (let ((run #'tuatara.io:sandbox-run))
                   (with-functions-replaced
                       ((tuatara.io:sandbox-run
                         (lambda (program arguments &rest keys)
                           (declare (ignore program arguments))
                           (let ((outcome (nth-value 1 (funcall run "sleep" (list "60")
                                                                :cancel (getf keys :cancel) :seconds 60))))
                             (push (cons (getf keys :cancel) outcome) outcomes)
                             (values nil :cancelled "")))))
                     (funcall work)))))
        (zoom-session file
                      (list (lambda (buffer view)
                              (slow (lambda ()
                                      (dotimes (k 2)
                                        (tuatara.defaults::image-view-set-zoom buffer view :own 2)
                                        (push (tuatara.defaults::image-view-job view) jobs)
                                        (sleep 0.3))
                                      (tuatara.runtime:job-stop (first jobs))
                                      (is eq :cancelled (ended (second jobs)))
                                      (is eq :cancelled (ended (first jobs))))))))))))

(define-test (image-zoom says-what-is-shown)
  ;; the mode line gives the size of what is on the screen, not of what is asked for: while a drawing runs, when none
  ;; came, in a window larger than the picture is drawn, and in each of two windows
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)))
      (uiop:run-program (list "magick" "-size" "1200x800" "gradient:red-blue" (namestring file)))
      (flet ((words (buffer)
               (tuatara.defaults::image-view-mode-line tuatara.command:*editor* buffer)))
        (let ((f (zoom-session file
                               (list (lambda (buffer view)
                                       (is string= "50%" (words buffer))
                                       (tuatara.defaults::image-view-set-zoom buffer view :own 2)
                                       (is string= "50%" (words buffer)))
                                     (lambda (buffer view)
                                       (declare (ignore view))
                                       (is string= "100%" (words buffer))
                                       (delete-file file))
                                     "= ="
                                     (lambda (buffer view)
                                       (true (tuatara.defaults::image-view-stopped view))
                                       (is string= "100%" (words buffer)))))))
          (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: 100%, being drawn"))
          (true (mode-line-showing f "100%"))
          (false (mode-line-showing f "156%")))
        (uiop:run-program (list "magick" "-size" "1200x800" "gradient:red-blue" (namestring file)))
        ;; drawn with fewer pixels than the window has room for
        (let ((tuatara.defaults::*image-view-largest* 300))
          (true (mode-line-showing (zoom-session file '()) "Image  25%"))
          (true (tuatara.frontend.fake:fake-frame-showing (zoom-session file '("=")) "Zoom: 31%")))
        ;; two windows of one picture as it opened
        (let ((f (zoom-session file '("C-x 3 C-u 1 0 C-x }") :width 120)) (shown '()))
          (dolist (image (tuatara.frontend.fake:fake-images f))
            (destructuring-bind (picture row column columns rows offset) image
              (declare (ignore row column offset))
              (push (round (* 100 (tuatara.frontend:image-fit-scale picture (* 10 columns) (* 20 rows)))) shown)))
          (is = 2 (length (remove-duplicates shown)))
          (dolist (share shown)
            (true (mode-line-showing f (format nil "Image  ~d%" share)))))))))

(define-test (image-zoom file-changed-since)
  ;; a file changed since it was opened, by another put in its place or written over, even at its old size and time, or
  ;; while it is read: said, and nothing of it is drawn as if of the picture shown
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)))
      (labels ((made (path size)
                 (uiop:run-program (list "magick" "-size" size "gradient:red-blue" (namestring path))))
               (replaced ()
                 (let ((other (merge-pathnames "other.png" dir)))
                   (made other "2400x1600")
                   (rename-file other file)))
               (written-over ()
                 ;; one octet of its pixels, its size and time as they were
                 (let ((time (file-write-date file)))
                   (with-open-file (out file :direction :output :if-exists :overwrite
                                             :element-type '(unsigned-byte 8))
                     (file-position out (floor (file-length out) 2))
                     (write-byte 7 out))
                   (sb-posix:utime file (- time #.(encode-universal-time 0 0 0 1 1 1970 0))
                                   (- time #.(encode-universal-time 0 0 0 1 1 1970 0)))))
               (kept (change)
                 (made file "1200x800")
                 (let ((shown nil) (part nil))
                   (multiple-value-bind (f buffer view)
                       (zoom-session file (list "=" (lambda (buffer view)
                                                      (setf shown (tuatara.buffer:buffer-local buffer :image)
                                                            part (tuatara.defaults::image-view-part view))
                                                      (funcall change))
                                                "= = = = ="))
                     (is eq shown (tuatara.buffer:buffer-local buffer :image))
                     (is eq part (tuatara.defaults::image-view-part view))
                     (true (tuatara.frontend.fake:fake-frame-showing f "the file on disk was changed or replaced"))
                     (true (mode-line-showing f "62%"))))))
        (kept #'replaced)
        (kept #'written-over)
        ;; nor the same file with other permissions, which the system does not tell from one written again: said so
        (kept (lambda () (sb-posix:chmod (namestring file) #o600)))
        ;; while it is read
        (made file "1200x800")
        (let ((draw #'tuatara.defaults::decode-image) (opened nil))
          (multiple-value-bind (f buffer view)
              (zoom-session file
                            (list (lambda (buffer view)
                                    (setf opened (tuatara.buffer:buffer-local buffer :image))
                                    (with-functions-replaced
                                        ((tuatara.defaults::decode-image
                                          (lambda (&rest arguments)
                                            (written-over)
                                            (apply draw arguments))))
                                      (tuatara.defaults::image-view-set-zoom buffer view :own 2)
                                      (wait-for-job (tuatara.defaults::image-view-job view))))))
            (declare (ignore view))
            (is eq opened (tuatara.buffer:buffer-local buffer :image))
            (true (tuatara.frontend.fake:fake-frame-showing f "the file on disk was changed or replaced"))))
        ;; another page of a file changed since is not drawn either
        (let ((pages (merge-pathnames "pages.tif" dir)) (opened nil))
          (three-page-tiff pages)
          (multiple-value-bind (f buffer)
              (zoom-session pages (list (lambda (buffer view)
                                          (declare (ignore view))
                                          (setf opened (tuatara.buffer:buffer-local buffer :image))
                                          (let ((other (merge-pathnames "other.tif" dir)))
                                            (three-page-tiff other)
                                            (rename-file other pages)))
                                        "l")
                            :width 160)
            (is eq opened (tuatara.buffer:buffer-local buffer :image))
            (true (tuatara.frontend.fake:fake-frame-showing
                   f "not drawn: the file on disk was changed or replaced"))))))))

(define-test (image-zoom whole-cells)
  ;; where pictures are drawn in cells, one shown at its own size is whole cells large, transparent pixels filling
  ;; the last, and says how large it is without them; elsewhere it is as drawn
  (let* ((pixels (coerce (loop for i below (* 3 7 5) collect (mod i 256)) '(simple-array (unsigned-byte 8) (*))))
         (image (tuatara.frontend:make-image 7 5 3 pixels))
         (filled (tuatara.frontend:image-in-whole-cells image 4 3))
         (octets (tuatara.frontend:image-pixels filled)))
    (is equal '(8 6 4 7 5) (list (tuatara.frontend:image-width filled) (tuatara.frontend:image-height filled)
                                 (tuatara.frontend:image-channels filled)
                                 (tuatara.frontend:image-drawn-width filled)
                                 (tuatara.frontend:image-drawn-height filled)))
    (dotimes (y 6)
      (dotimes (x 8)
        (is equalp (if (and (< x 7) (< y 5))
                       (concatenate 'vector (subseq pixels (* 3 (+ x (* 7 y))) (* 3 (+ 1 x (* 7 y)))) #(255))
                       #(0 0 0 0))
            (subseq octets (* 4 (+ x (* 8 y))) (* 4 (+ 1 x (* 8 y)))))))
    (is eq filled (tuatara.frontend:image-in-whole-cells filled 4 3))
    (is = 7 (tuatara.frontend:image-drawn-width (tuatara.frontend:image-like filled (copy-seq octets)))))
  (with-test-directory (dir)
    (let ((file (merge-pathnames "ruled.png" dir)))
      (ruled-picture file 1203 805)
      (flet ((ends (cells)
               (nth-value 1 (zoom-session file (list "w = = = = =" (format nil "~{~a ~}"
                                                                         (append (make-list 90 :initial-element "j")
                                                                                 (make-list 40 :initial-element "L"))))
                                          :picture-cells cells))))
        (let ((image (tuatara.buffer:buffer-local (ends 297) :image)))
          (is equal '(0 0) (list (mod (tuatara.frontend:image-width image) 10)
                                 (mod (tuatara.frontend:image-height image) 20)))
          (false (= (tuatara.frontend:image-width image) (tuatara.frontend:image-drawn-width image))))
        (let ((image (tuatara.buffer:buffer-local (ends nil) :image)))
          (is = (tuatara.frontend:image-width image) (tuatara.frontend:image-drawn-width image))))
      ;; a small one opened as large as it is stays so: 100%, not stretched to its cells
      (ruled-picture file 203 105)
      (multiple-value-bind (f buffer) (zoom-session file '() :picture-cells 297)
        (is = 210 (tuatara.frontend:image-width (tuatara.buffer:buffer-local buffer :image)))
        (true (mode-line-showing f "Image  100%"))))))

(define-test (image-zoom pdf-page-in-whole-cells)
  ;; a terminal is given a PDF's page, zoomed or not, light or dark, in whole cells too
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (dark tuatara.defaults::*pdf-view-dark-pages*))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two")) file)
      (unwind-protect
           (dolist (keys '(nil "= =" "w" "d"))
             (pdf-forget)
             (let* ((f (pdf-session file nil keys :cell-pixels '(9 19) :picture-cells 297))
                    (image (first (first (last-images f)))))
               (true image)
               (when image
                 (is equal '(0 0) (list (mod (tuatara.frontend:image-width image) 9)
                                        (mod (tuatara.frontend:image-height image) 19)))
                 ;; the page itself is not, one way or the other
                 (false (and (= (tuatara.frontend:image-drawn-width image) (tuatara.frontend:image-width image))
                             (= (tuatara.frontend:image-drawn-height image) (tuatara.frontend:image-height image)))))))
        (setf tuatara.defaults::*pdf-view-dark-pages* dark)
        (pdf-forget)))))

(define-test (image-zoom as-many-cells-as-shown)
  ;; a window more than 297 columns wide is filled; a terminal has no more cells of a picture than it can number, and
  ;; the size said is that; what is sent to another machine is little more than the window
  (with-test-directory (dir)
    (let ((file (merge-pathnames "wide.png" dir)))
      (uiop:run-program (list "magick" "-size" "9000x1000" "gradient:red-blue" (namestring file)))
      (flet ((drawn (view) (tuatara.defaults::image-part-width (tuatara.defaults::image-view-part view)))
             (pixels (view)
               (let ((part (tuatara.defaults::image-view-part view)))
                 (* (tuatara.defaults::image-part-width part) (tuatara.defaults::image-part-height part)))))
        (true (<= 4000 (drawn (nth-value 2 (zoom-session file '("w = =") :width 400)))))
        (true (<= (drawn (nth-value 2 (zoom-session file '("w = =") :width 400 :picture-cells 297))) 2970))
        ;; 40 cells of 10 pixels for 9000 pixels
        (true (mode-line-showing (zoom-session file '() :width 60 :picture-cells 40) "Image  4.4%"))
        (uiop:run-program (list "magick" "-size" "4000x3000" "gradient:red-blue" (namestring file)))
        (let ((here (pixels (nth-value 2 (zoom-session file '("= = = = =")))))
              (away (pixels (nth-value 2 (zoom-session file '("= = = = =") :pictures-written t)))))
          (true (<= away (* 3/2 600 460)))
          (true (<= (* 600 400) away))
          (true (> here (* 3 away))))))))

(define-test (image-zoom drawing-taken-over)
  ;; until the new drawing is there the old stays; a zoom meanwhile takes over from the one under way, a scroll lets
  ;; it end; killed meanwhile, the drawing is stopped
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)))
      (uiop:run-program (list "magick" "-size" "2400x1600" "gradient:red-blue" (namestring file)))
      (multiple-value-bind (f buffer view)
          (zoom-session
           file
           (list (lambda (buffer view)
                   (let ((opened (tuatara.buffer:buffer-local buffer :image)))
                     (flet ((zoom () (tuatara.defaults::image-view-set-zoom buffer view :own 2)))
                       (zoom)
                       (let ((first (tuatara.defaults::image-view-job view)))
                         (true first)
                         (is eq opened (tuatara.buffer:buffer-local buffer :image))
                         (tuatara.defaults::image-view-scroll buffer view 3 0)
                         (is eq first (tuatara.defaults::image-view-job view))
                         (zoom)
                         (isnt eq first (tuatara.defaults::image-view-job view))
                         (true (car (tuatara.runtime:job-cancel first)))
                         (is eq opened (tuatara.buffer:buffer-local buffer :image))))))))
        (declare (ignore f buffer))
        (is = 2400 (first (tuatara.defaults::image-view-size view)))
        (is equal (tuatara.defaults::image-view-size view)
            (tuatara.defaults::image-part-size (tuatara.defaults::image-view-part view))))
      (let ((job nil))
        (zoom-session file (list (lambda (buffer view)
                                   (tuatara.defaults::image-view-set-zoom buffer view :own 2)
                                   (setf job (tuatara.defaults::image-view-job view))
                                   (tuatara.buffer:kill-buffer buffer))))
        (true (car (tuatara.runtime:job-cancel job)))
        (false tuatara.defaults::*image-views*)))))

(define-test (image-zoom stopped-until-a-key)
  ;; a drawing stopped, or failed, leaves what is shown, why in the line over it, and is not begun again until a key
  ;; asks
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)) (opened nil))
      (uiop:run-program (list "magick" "-size" "1200x800" "gradient:red-blue" (namestring file)))
      (multiple-value-bind (f buffer view)
          (zoom-session file
                        (list (lambda (buffer view)
                                (setf opened (tuatara.buffer:buffer-local buffer :image))
                                (tuatara.defaults::image-view-set-zoom buffer view :own 2)
                                (tuatara.runtime:job-stop (tuatara.defaults::image-view-job view)))
                              (lambda (buffer view)
                                (true (tuatara.defaults::image-view-stopped view))
                                (true (search "stopped" (funcall (tuatara.display:buffer-header-line buffer) nil)))
                                (tuatara.defaults::image-view-settle buffer view)
                                (false (tuatara.defaults::image-view-job view))
                                (is eq opened (tuatara.buffer:buffer-local buffer :image)))
                              "0"
                              (lambda (buffer view)
                                (declare (ignore view))
                                (false (search "stopped" (funcall (tuatara.display:buffer-header-line buffer) nil))))
                              "= ="))
        (true (tuatara.frontend.fake:fake-frame-showing f "not drawn at this size: stopped"))
        (false (mode-line-showing f "stopped"))
        (true (tuatara.defaults::image-view-part view))
        (isnt eq opened (tuatara.buffer:buffer-local buffer :image)))
      ;; the file replaced by another since: said, nothing of the other shown
      (let ((tuatara-user:*untrusted-directories* (list (namestring dir))))
        (multiple-value-bind (f buffer view)
            (zoom-session file (list (lambda (buffer view)
                                       (declare (ignore view))
                                       (setf opened (tuatara.buffer:buffer-local buffer :image))
                                       (let ((other (namestring (merge-pathnames "other.png" dir))))
                                         (uiop:run-program (list "magick" "-size" "1200x800" "xc:white" other))
                                         (rename-file other file)))
                                     "="))
          (declare (ignore f))
          (is eq opened (tuatara.buffer:buffer-local buffer :image))
          (true (tuatara.defaults::image-view-stopped view)))))))

(define-test (image-zoom window-changed)
  ;; the window made smaller, or split: the picture is fitted to it again as it is zoomed, its middle kept; two
  ;; windows show one as it opened, each as large as fits
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)) (before nil) (middle nil) (columns nil))
      (uiop:run-program (list "magick" "-size" "2000x1500" "gradient:red-blue" (namestring file)))
      (flet ((middle-of (view columns)
               (destructuring-bind (width &rest rest) (tuatara.defaults::image-view-size view)
                 (declare (ignore rest))
                 (/ (+ (* 10 (tuatara.defaults::image-view-left view)) (* 5 columns)) width))))
        (multiple-value-bind (f buffer view)
            (zoom-session file (list "w = = = L L" (lambda (buffer view)
                                                     (declare (ignore buffer))
                                                     (setf before (tuatara.defaults::image-view-size view)
                                                           middle (middle-of view 60)))
                                     "C-x 3"
                                     (lambda (buffer view)
                                       (declare (ignore view))
                                       (setf columns (tuatara.display:window-width
                                                      (tuatara.command:buffer-window buffer))))))
          (declare (ignore f buffer))
          (true (< columns 40))
          (true (< (first (tuatara.defaults::image-view-size view)) (first before)))
          (true (< (abs (- middle (middle-of view columns))) 1/50))
          (is equal (tuatara.defaults::image-view-size view)
              (tuatara.defaults::image-part-size (tuatara.defaults::image-view-part view))))
        (let ((images (tuatara.frontend.fake:fake-images (zoom-session file (list "C-x 3")))))
          (is = 2 (length images))
          (is equal '(nil nil) (mapcar #'sixth images))
          (is eq (first (first images)) (first (second images))))))))

(define-test (image-zoom next-picture-keeps-the-zoom)
  ;; the pictures inside a file are zoomed as the first: l goes on with the same zoom, p fits all of it
  (with-test-directory (dir)
    (let ((file (merge-pathnames "pages.tif" dir)))
      (three-page-tiff file)
      (multiple-value-bind (f buffer view) (zoom-session file (list "p" "l") :width 160)
        (declare (ignore buffer))
        (true (tuatara.frontend.fake:fake-frame-showing f "picture 2 of 3: page 2 of 3, 32 × 24"))
        (is equal '(32 24) (tuatara.defaults::image-view-own view))
        (is equalp #(#x99 #x33 #x66)
            (subseq (tuatara.frontend:image-pixels
                     (tuatara.defaults::image-part-image (tuatara.defaults::image-view-part view)))
                    0 3)))
      ;; from outside, zooming reads nothing else of the file
      (let ((tuatara-user:*untrusted-directories* (list (namestring dir))) (view nil))
        (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::inner-pictures)
                               (setf view (nth-value 2 (zoom-session file (list "= = j" "w" "0")))))))
        (is eq :unasked (tuatara.defaults::image-view-pictures view))))))

(defun damage-tiff-page (path page)
  "Give page PAGE (from 0) of the TIFF at PATH a compression there is none of,
so that it is listed among its pages but cannot be drawn."
  (let* ((octets (coerce (alexandria:read-file-into-byte-vector path) 'tuatara.text:octets))
         (little (= 73 (aref octets 0)))
         (ifd nil))
    (loop repeat page do (setf ifd (nth-value 2 (tuatara.io:tiff-entries octets :ifd ifd))))
    (let ((at (fifth (first (tuatara.io:tiff-entries octets :ifd ifd :tags '(259))))))
      ;; 65000, a number no program has
      (setf (aref octets at) (if little #xE8 #xFD) (aref octets (1+ at)) (if little #xFD #xE8)))
    (alexandria:write-byte-vector-into-file octets path :if-exists :supersede)))

(define-test (image-zoom next-picture-not-drawn)
  ;; the next page cannot be drawn: the one shown stays, and is scrolled and zoomed as before, the line over it naming
  ;; the page that is meant; the page after the damaged one is reached
  (with-test-directory (dir)
    (let ((file (merge-pathnames "pages.tif" dir)) (zoomed nil))
      (three-page-tiff file)
      (damage-tiff-page file 1)
      (labels ((header (buffer) (funcall (tuatara.display:buffer-header-line buffer) nil))
               (said () (tuatara.command:editor-message tuatara.command:*editor*))
               (not-drawn (buffer view)
                 (true (search "picture 2 of 3" (header buffer)))
                 (true (search "not shown" (header buffer)))
                 (is equal '(64 48) (tuatara.defaults::image-view-own view)))
               (first-shown (buffer view)
                 (is = 0 (tuatara.defaults::image-view-shown view))
                 (is equal (tuatara.defaults::image-view-size view)
                     (tuatara.defaults::image-part-size (tuatara.defaults::image-view-part view)))
                 (is eq (tuatara.defaults::image-part-image (tuatara.defaults::image-view-part view))
                     (tuatara.buffer:buffer-local buffer :image))))
        (multiple-value-bind (f buffer view)
            (zoom-session
             file
             (list "w" (lambda (buffer view) (first-shown buffer view)) "l" #'not-drawn "j"
                   (lambda (buffer view)
                     (first-shown buffer view)
                     (is = 3 (tuatara.defaults::image-view-top view))
                     (is = 3 (first (tuatara.buffer:buffer-local buffer :image-offset)))
                     (setf zoomed (tuatara.defaults::image-view-size view)))
                   "="
                   (lambda (buffer view)
                     (first-shown buffer view)
                     (true (< (first zoomed) (first (tuatara.defaults::image-view-size view))))
                     (true (search "picture 1 of 3" (header buffer)))
                     (false (search "not shown" (header buffer)))
                     ;; while the other is on its way
                     (let ((factor (tuatara.defaults::image-view-factor view)))
                       (tuatara.defaults::image-view-step-from buffer view 1)
                       (tuatara.defaults::image-view-scroll buffer view 3 0)
                       (is equal "The picture is still being drawn" (said))
                       (tuatara.defaults::image-view-set-zoom buffer view :width 2)
                       (is equal "The picture is still being drawn" (said))
                       (is = factor (tuatara.defaults::image-view-factor view))
                       (tuatara.defaults::image-view-set-zoom buffer view :width)))
                   #'not-drawn "j"
                   (lambda (buffer view)
                     (first-shown buffer view)
                     (is = 3 (tuatara.defaults::image-view-top view)))
                   "l" #'not-drawn "l")
             :width 160)
          (declare (ignore f))
          (is = 2 (tuatara.defaults::image-view-shown view))
          (true (search "picture 3 of 3" (header buffer)))
          (false (search "not shown" (header buffer))))))))

(define-test (image-zoom large-jpeg-within-memory)
  ;; a JPEG too large to be decoded whole in *PICTURE-MEMORY* is drawn from a fraction of it, and that is said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "large.jpg" dir))
          (part (tuatara.defaults::make-picture-part 8000 6000 8000 6000 0 0 1)))
      (uiop:run-program (list "magick" "-size" "8000x6000" "gradient:red-blue" "-quality" "80" (namestring file)))
      (is equal '(1 1) (multiple-value-list (tuatara.defaults::jpeg-shrink part 1000000)))
      (let ((tuatara.defaults::*picture-memory* (* 1200 1024 1024)))
        (is equal '(1 2) (multiple-value-list (tuatara.defaults::jpeg-shrink part 1000000)))
        (is equal '(8 2) (multiple-value-list
                          (tuatara.defaults::jpeg-shrink
                           (tuatara.defaults::make-picture-part 8000 6000 900 675 0 0 9/80) 1000000)))
        (multiple-value-bind (f buffer view)
            (zoom-session file (list (format nil "~{~a ~}" (make-list 12 :initial-element "="))) :width 160)
          (declare (ignore buffer))
          (true (tuatara.frontend.fake:fake-frame-showing f "drawn from 1/2 of its width and height"))
          (true (tuatara.defaults::image-view-part view)))))))

(define-test (image-zoom wheel-and-still)
  ;; the wheel scrolls as j and k do; ticks while nothing changes do nothing
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)) (tops '()))
      (uiop:run-program (list "magick" "-size" "2000x1500" "gradient:red-blue" (namestring file)))
      (flet ((top (buffer view)
               (declare (ignore buffer))
               (push (tuatara.defaults::image-view-top view) tops)))
        (zoom-session file (list "w = =" #'top "<wheel-down> <wheel-down>" #'top "<wheel-up>" #'top "C-p" #'top
                                 (lambda (buffer view)
                                   (declare (ignore buffer view))
                                   (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::image-view-settle)
                                                          (dotimes (k 20)
                                                            (tuatara.defaults::image-view-tick nil)))))))))
      (destructuring-bind (first down up again) (reverse tops)
        (is equal '(6 3 0) (list (- down first) (- up first) (- again first)))))))
