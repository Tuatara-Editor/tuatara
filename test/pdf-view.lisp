;;;; test/pdf-view.lisp --- A PDF visited, shown as its pages.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test pdf-view
  :description "Visiting a PDF shows its pages, each drawn in the sandbox as large as the window allows,
l and h turning them, g l and g h to the last and the first, g p to one by number, j and k scrolling
on from page to page, = - p w zooming, d dark, C-s finding text. T switches to its text, where the keys
move as in any text. I says what it says of itself, a lists and saves its embedded files. The mode line
says the page, the zoom and Sandboxed. The page and zoom are kept for the next time. Where pictures are
not shown, the text. A safe visit opens its octets.")

(defun pdf-views-busy-p ()
  "True while a PDF's view draws its pages, takes its text out or does other work in the background."
  (or (some (lambda (b) (let ((view (tuatara.defaults::pdf-view-of b)))
                          (and view
                               (or (tuatara.defaults::pdf-view-jobs view)
                                   (tuatara.defaults::pdf-view-text-job view)))))
            tuatara.defaults::*pdf-views*)
      (some #'tuatara.defaults::pdf-view-task-p tuatara.runtime:*jobs*)))

(defun after-pdf-views (function &optional (start (get-internal-real-time)))
  "A step of a session (QUEUE-TEST-KEYS): FUNCTION called once the PDFs' views
are done with what they make in the background, or after 20 seconds."
  (lambda ()
    (if (and (pdf-views-busy-p) (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
        (progn (sleep 0.02)
               (tuatara.frontend.fake:fake-queue-event (tuatara.command:editor-frontend tuatara.command:*editor*)
                                                        (after-pdf-views function start)))
        (funcall function))))

(defun pdf-session (file first then &key cell-pixels picture-cells (width 120) (height 30))
  "Visit FILE with C-x C-f in an editor session, typing FIRST, then, once what
the PDF's views make in the background is done, THEN (keys, or steps as
QUEUE-TEST-KEYS takes them); CELL-PIXELS has the frontend show pictures, as a
terminal, of PICTURE-CELLS cells at most, when that is given. Returns the
frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels
                                                     :picture-cells picture-cells))
        (start (get-internal-real-time)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (tuatara.frontend.fake:fake-queue-keys f
                                           (format nil
                                                   "C-x C-f C-a C-k ~a RET~@[ ~a~]"
                                                   (rimu-typed (namestring file)) first))
    (labels ((check ()
               (if (and (pdf-views-busy-p) (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
                   (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'check))
                   (when then (queue-test-keys f then)))))
      (tuatara.frontend.fake:fake-queue-event f #'check))
    (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                            :buffer (tuatara.buffer:find-buffer "*scratch*")))))

(defun pdf-forget (&key (places t))
  "Kill the PDF views earlier sessions left, and with PLACES forget the pages
and zooms kept for the next time."
  (dolist (b (copy-list tuatara.defaults::*pdf-views*))
    (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
  (when places
    (progn
      (tuatara.defaults::finish-state-writes)
      (uiop:delete-file-if-exists (tuatara.defaults::state-list-path tuatara.defaults::*pdf-places*)))))

(defun last-images (f)
  "The pictures of the last frame F painted that had any, each (IMAGE ROW COLUMN COLUMNS ROWS)."
  (find-if #'identity (tuatara.frontend.fake:fake-image-history f)))

(define-test (pdf-view pages)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two" "Page three")) file)
      ;; its first page, drawn for the window; the mode line says the page, PDF and Sandboxed
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil nil :cell-pixels '(10 20))
        (is string= "report.pdf"
            (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 3"))
        (true (tuatara.frontend.fake:fake-frame-showing f "PDF"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Sandboxed"))
        (true (tuatara.frontend.fake:fake-frame-showing f "PDF document, 3 pages"))
        (let ((put (first (last-images f))))
          (true put)
          (is = 3/2 (/ (tuatara.frontend:image-width (first put)) (tuatara.frontend:image-height (first put))))
          ;; as large as the window allows: its 28 rows of 20 pixels, the page wider than high
          (true (> (tuatara.frontend:image-height (first put)) 500)))
        ;; no octets or text under the page
        (false (tuatara.frontend.fake:fake-frame-showing f "%PDF"))
        ;; nothing changed to save: killing it asks nothing, and there is nothing to undo
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (false (tuatara.buffer:buffer-modified-p buffer))
          (false (tuatara.buffer:buffer-undo-stack buffer))))
      ;; l and h turn the pages; past the ends, said
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil "l" :cell-pixels '(10 20))
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 3, fit page")))
      (pdf-forget)
      (let ((f (pdf-session file nil "g l l" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3"))
        (true (tuatara.frontend.fake:fake-frame-showing f "The last page")))
      (pdf-forget)
      (let ((f (pdf-session file nil "g l g h h" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3"))
        (true (tuatara.frontend.fake:fake-frame-showing f "The first page")))
      (pdf-forget)
      (let ((f (pdf-session file nil "g p 3 RET" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3")))
      ;; the pages drawn differ: page 2 is not page 1
      (pdf-forget)
      (let* ((f (pdf-session file nil "l" :cell-pixels '(10 20)))
             (images (remove-duplicates (loop for frame in (tuatara.frontend.fake:fake-image-history f)
                                              append (mapcar #'first frame)))))
        (true (>= (length images) 2)))
      ;; T: its text, where <next> goes to where the next page begins, j a line as in any text; T again, the pages at
      ;; that page
      (pdf-forget)
      (let ((f (pdf-session file nil "T <next>" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Hello from page one"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Text, page 1"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 3"))
        (false (tuatara.frontend.fake:fake-images f)))
      (pdf-forget)
      (let ((f (pdf-session file nil "T <next> T" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Pages, page 2"))
        (true (tuatara.frontend.fake:fake-images f)))
      (pdf-forget))))

(define-test (pdf-view pages-from-a-copy-on-the-drive)
  ;; a PDF copied to the drive for its decoders, not memory, is drawn and its text read as one in memory
  ;; is, the decoders kept from changing permissions (the guarded seccomp filter)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (tuatara-user:*sandbox-memory-copy-limit* 0))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two")) file)
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil nil :cell-pixels '(10 20))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2"))
        (true (first (last-images f)))
        (let ((view (tuatara.defaults::pdf-view-of
                     (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
          (true (and view (tuatara.defaults::pdf-copy-p (tuatara.defaults::pdf-view-copy view))
                     (tuatara.io::disk-copy-p (tuatara.defaults::pdf-copy-fd (tuatara.defaults::pdf-view-copy view)))))))
      (pdf-forget))))

(define-test (pdf-view pages-turned-from-another-buffer)
  ;; one command turns the pages: of the PDF in the current buffer, or else of the one another window
  ;; shows; in the text, l moves as in any text, <next> goes to where the next page begins
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("One" "Two" "Three")) file)
      (false (tuatara.command:find-command 'tuatara.defaults::pdf-view-next-page-anywhere))
      (false (tuatara.command:find-command 'tuatara.defaults::pdf-view-previous-page-anywhere))
      (pdf-forget)
      (multiple-value-bind (f editor)
          (pdf-session file nil "C-x 3 C-x b * s c r a t c h * RET M-x p d f - v i e w - n e x t - p a g e RET"
                       :cell-pixels '(10 20))
        (let ((shown (find-if #'tuatara.defaults::pdf-view-of
                              (mapcar #'tuatara.display:window-buffer (tuatara.command:editor-windows editor)))))
          (true shown)
          (is equal "*scratch*" (tuatara.buffer:buffer-name
                                 (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (is = 2 (and shown (tuatara.defaults::pdf-view-page (tuatara.defaults::pdf-view-of shown)))))
        (false (tuatara.frontend.fake:fake-frame-showing f "No PDF is shown")))
      ;; where pictures are not shown, its text: the window showing it goes to where the page begins,
      ;; and again on the next, from its own point
      (pdf-forget)
      (multiple-value-bind (f editor)
          (pdf-session file nil (list "C-x 3 C-x b * s c r a t c h * RET M-x p d f - v i e w - n e x t - p a g e RET"
                                      "M-x p d f - v i e w - n e x t - p a g e RET"))
        (declare (ignore f))
        (let ((window (find-if (lambda (w) (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer w)))
                               (tuatara.command:editor-windows editor))))
          (true window)
          (when window
            (is = (tuatara.defaults::pdf-view-page-start
                   (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer window)) 3)
                (tuatara.display:window-point window)))))
      (pdf-forget)
      (let ((f (run-keys "M-x p d f - v i e w - n e x t - p a g e RET" :text "" :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing f "No PDF is shown")))
      (let ((f (pdf-session file nil "T l" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Text, page 1"))
        (false (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 3")))
      (pdf-forget))))

(define-test (pdf-view one-copy)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("One" "Two" "Three")) file)
      (pdf-forget)
      ;; the PDF copied in memory once for its text and all its pages, closed with the view
      (multiple-value-bind (f editor) (pdf-session file nil "l l" :cell-pixels '(10 20))
        (declare (ignore f))
        (let* ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
               (view (tuatara.defaults::pdf-view-of buffer))
               (copy (tuatara.defaults::pdf-view-copy view)))
          (true (tuatara.defaults::pdf-copy-p copy))
          (is = 0 (tuatara.defaults::pdf-copy-users copy))
          (true (tuatara.io::sealed-p (tuatara.defaults::pdf-copy-fd copy)))
          (tuatara.buffer:kill-buffer buffer)
          (false (tuatara.io::sealed-p (tuatara.defaults::pdf-copy-fd copy))))))))

(define-test (pdf-view drawn-ahead-and-kept)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets (loop for i from 1 to 12 collect (format nil "Page ~d" i))) file)
      ;; on page 5: it, the next three and the one before drawn, before they are turned to
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil "g p 5 RET" :cell-pixels '(10 20))
        (declare (ignore f))
        (let ((view (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
          (loop repeat 200
                while (tuatara.defaults::pdf-view-jobs view)
                do (sleep 0.02) (tuatara.defaults::pdf-view-tick nil))
          (true (subsetp '(4 5 6 7 8) (mapcar #'tuatara.defaults::pdf-page-picture-page
                                              (tuatara.defaults::pdf-view-images view))))
          (is equal '(5 6 7 8 4) (tuatara.defaults::pdf-view-wanted-pages view))))
      ;; past the memory allowed: the farthest let go of, never the page shown
      (let* ((image (lambda () (tuatara.frontend:make-image 10 10 3 (make-array 300 :element-type '(unsigned-byte 8)))))
             (view (tuatara.defaults::make-pdf-view "x.pdf"))
             (tuatara.defaults::*pdf-view-memory* 1000))
        (setf (tuatara.defaults::pdf-view-page view) 5
              (tuatara.defaults::pdf-view-images view)
              (loop for p in '(1 9 5 6 4)
                    collect (tuatara.defaults::make-pdf-page-picture p 100 (funcall image) nil nil)))
        (tuatara.defaults::pdf-view-let-go view '((5 . 100)))
        (is equal '(5 6 4) (mapcar #'tuatara.defaults::pdf-page-picture-page (tuatara.defaults::pdf-view-images view)))
        (setf tuatara.defaults::*pdf-view-memory* 0)
        (tuatara.defaults::pdf-view-let-go view '((5 . 100)))
        (is equal '(5) (mapcar #'tuatara.defaults::pdf-page-picture-page (tuatara.defaults::pdf-view-images view))))
      (pdf-forget))))

(define-test (pdf-view never-its-text-between-pages)
  ;; pages turned faster than they are drawn: the page before stays, or nothing, never the text in its place
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Zebra one" "Zebra two" "Zebra three" "Zebra four" "Zebra five")) file)
      (pdf-forget)
      (let ((f (pdf-session file nil "l l l l h h h" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-images f))
        (false (tuatara.frontend.fake:fake-frame-showing f "Zebra")))
      ;; the text itself still with T
      (pdf-forget)
      (let ((f (pdf-session file nil "T" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Zebra one")))
      (pdf-forget))))

(define-test (pdf-view pages-not-drawn)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two" "Page three")) file)
      ;; a page its program cannot draw: said, and not tried again and again
      (pdf-forget)
      (let ((tuatara.defaults::*pdf-decoders*
              (list (append '(:page ("sh" "-c" "exit 1")) (first tuatara.defaults::*pdf-decoders*))))
            (start (get-internal-real-time)))
        (multiple-value-bind (f editor) (pdf-session file nil "j" :cell-pixels '(10 20))
          ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
          (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 could not be drawn"))
          (let ((view (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
            (false (tuatara.defaults::pdf-view-jobs view))
            (true (find 1 (tuatara.defaults::pdf-view-images view) :key #'tuatara.defaults::pdf-page-picture-page)))))
      ;; where the pages begin in the text, in octets, characters of more than one octet before; a page's own
      ;; words reading as the line that marks a page are no page's start
      (multiple-value-bind (text marks) (tuatara.defaults::pdf-pages-text "One page only")
        (is equalp #() (tuatara.defaults::text-page-starts text marks)))
      (multiple-value-bind (text marks)
          (tuatara.defaults::pdf-pages-text (format nil "é one ── Page 7 ──~%── Page 8 ──~%~ctwo~%~cthree~c"
                                                    #\Page #\Page #\Page))
        (is equalp (vector (search (tuatara.text:string-octets (format nil "~%── Page 2"))
                                   (tuatara.text:string-octets text) :from-end t)
                           (search (tuatara.text:string-octets (format nil "~%── Page 3"))
                                   (tuatara.text:string-octets text) :from-end t))
            (map 'vector #'1- (tuatara.defaults::text-page-starts text marks))))
      ;; k k before the page before is drawn: on to its end, then up from there, no error
      (pdf-forget)
      (multiple-value-bind (f editor) (run-keys "l k k k"
                                                :file (namestring file)
                                                :width 120
                                                :height 20
                                                :cell-pixels '(10 20))
        (declare (ignore editor))
        (false (tuatara.frontend.fake:fake-frame-showing f "error"))
        (false (tuatara.frontend.fake:fake-frame-showing f "is not of type")))
      (pdf-forget))))

(define-test (pdf-view fitted-page-fits)
  ;; a page fitted whole takes no more rows than its window has, at any height: nothing to
  ;; scroll, j turns the page
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("one" "two")) file)
      (loop for (width height) in '((60 20) (200 12) (200 17) (200 23) (200 29) (200 34) (200 41))
            do (pdf-forget)
               (multiple-value-bind (f editor) (pdf-session file nil "j"
                                                            :cell-pixels '(10 20)
                                                            :width width
                                                            :height height)
                 (let ((shown (first (last-images f)))
                       (rows (tuatara.display:window-height (tuatara.command:editor-window editor))))
                   (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 2") "~dx~d" width height)
                   (true shown)
                   (when shown
                     (true (<= (fifth shown) rows) "~d rows in a window of ~d" (fifth shown) rows)))))
      ;; a fitted page a pixel taller than its window still leaves nothing to scroll
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil nil :cell-pixels '(10 20) :width 200 :height 20)
        (declare (ignore f))
        (let* ((window (tuatara.command:editor-window editor))
               (buffer (tuatara.display:window-buffer window))
               (height (1+ (* 20 (tuatara.display:window-height window)))))
          (setf (tuatara.buffer:buffer-local buffer :image)
                (tuatara.frontend:make-image 10 height 3 (make-array (* 30 height) :element-type '(unsigned-byte 8))))
          (let ((tuatara.command:*editor* editor))
            (is = 0 (tuatara.defaults::pdf-view-last-top buffer (tuatara.defaults::pdf-view-of buffer))))))
      (pdf-forget))))

(define-test (pdf-view text-and-octets)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two")) file)
      ;; where pictures are not shown: the text, the same keys going from page to page
      (pdf-forget)
      (let ((f (pdf-session file nil "<next>")))
        (true (tuatara.frontend.fake:fake-frame-showing f "Hello from page one"))
        (true (tuatara.frontend.fake:fake-frame-showing f "── Page 2 ──"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 2"))
        (false (tuatara.frontend.fake:fake-images f)))
      ;; a PDF the editor is started with shows its pages too
      (pdf-forget)
      (multiple-value-bind (f editor) (run-keys "" :file (namestring file) :width 120 :height 20 :cell-pixels '(10 20))
        (declare (ignore f))
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.defaults::pdf-view-of buffer))))
      ;; M-x hex-mode in the view: the PDF's own octets, opened safely, in the hex view
      (pdf-forget)
      (multiple-value-bind (f editor) (pdf-session file nil "M-x h e x - m o d e RET" :cell-pixels '(10 20))
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.display:hex-view-p buffer))
          (true (tuatara.io:safe-visit-p buffer))
          (true (tuatara.frontend.fake:fake-frame-showing f "00000000  25 50 44 46"))
          (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf's octets, opened safely"))
          (tuatara.buffer:kill-buffer buffer)))
      ;; a safe visit opens its octets, not the view
      (pdf-forget)
      (multiple-value-bind (f editor)
          (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                    :width 120
                    :height 20
                    :cell-pixels '(10 20))
        (declare (ignore f))
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.buffer:buffer-file buffer))
          (false (tuatara.defaults::pdf-view-of buffer))
          (tuatara.buffer:kill-buffer buffer)))
      ;; no sandbox: the octets, and why
      (pdf-forget)
      (let ((tuatara-user:*sandbox* nil))
        (multiple-value-bind (f editor) (pdf-session file nil nil :cell-pixels '(10 20))
          (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf opens as octets: decoding is off"))
          (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
            (false (tuatara.defaults::pdf-view-of buffer))
            (tuatara.buffer:kill-buffer buffer))))
      (tuatara.io:sandbox-status :again t)
      (pdf-forget))))

(define-test (pdf-view zoom-and-scroll)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two")) file)
      (flet ((widest (f) (reduce #'max (loop for frame in (tuatara.frontend.fake:fake-image-history f)
                                             append (mapcar (lambda (put) (tuatara.frontend:image-width (first put))) frame))
                                 :initial-value 0)))
        ;; = draws the page larger, - smaller, w as wide as the window, p whole again
        (pdf-forget)
        (let* ((fit (widest (pdf-session file nil nil :cell-pixels '(10 20) :width 60 :height 20)))
               (f (progn (pdf-forget) (pdf-session file nil "= =" :cell-pixels '(10 20) :width 60 :height 20))))
          (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2, 156%"))
          (true (> (widest f) fit)))
        (pdf-forget)
        (let ((f (pdf-session file nil "w" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "fit width")))
        (pdf-forget)
        (let ((f (pdf-session file nil "= p" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: fit page")))
        ;; 0: back to the fit chosen, not zoomed
        (pdf-forget)
        (let ((f (pdf-session file nil "w = = 0" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Zoom: fit width")))
        ;; zoomed in, j scrolls the page down, shown from a lower row; at its end on to the next page
        (pdf-forget)
        (let ((f (pdf-session file "= = = =" "j" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (find-if (lambda (frame) (some (lambda (put) (and (sixth put) (plusp (first (sixth put))))) frame))
                         (tuatara.frontend.fake:fake-image-history f))))
        (pdf-forget)
        (let ((f (pdf-session file nil "j" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 2")))
        (pdf-forget)
        (let ((f (pdf-session file nil "l k" :cell-pixels '(10 20) :width 60 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2")))
        ;; zoomed in, g e shows the page's bottom, g g its top
        (flet ((top-shown (f) (let ((put (first (tuatara.frontend.fake:fake-images f)))) (and put (first (sixth put))))))
          (pdf-forget)
          (let ((f (pdf-session file "= = = =" "g e" :cell-pixels '(10 20) :width 60 :height 20)))
            (true (plusp (top-shown f)))
            (true (tuatara.frontend.fake:fake-frame-showing f "Page 1 of 2")))
          (pdf-forget)
          (let ((f (pdf-session file "= = = = g e" "g g" :cell-pixels '(10 20) :width 60 :height 20)))
            (is = 0 (top-shown f))))
        (pdf-forget)))))

(define-test (pdf-view dark-search-facts)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (dark tuatara.defaults::*pdf-view-dark-pages*))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello from page one" "And page two" "Page three")) file)
      ;; d: the page dark, its white the theme's ground
      (unwind-protect
           (progn
             (pdf-forget)
             (let* ((f (pdf-session file nil "d" :cell-pixels '(10 20)))
                    (image (first (first (tuatara.frontend.fake:fake-images f)))))
               (true (tuatara.frontend.fake:fake-frame-showing f "Pages dark"))
               (false (= 255 (aref (tuatara.frontend:image-pixels image) 0)))))
        (setf tuatara.defaults::*pdf-view-dark-pages* dark))
      ;; a dark page is made again when the theme's colours change, not kept from before, and in the
      ;; background: the page shown as it was until it comes
      (let* ((image (tuatara.frontend:make-image 1 1 3 (coerce '(255 255 255) '(simple-array (unsigned-byte 8) (*)))))
             (entry (tuatara.defaults::make-pdf-page-picture 1 1 image nil nil))
             (tuatara.defaults::*pdf-view-dark-pages* t)
             (later '()))
        (sb-int:encapsulate 'tuatara.defaults::pdf-picture-later 'held
                            (lambda (f buffer make put) (declare (ignore f buffer)) (push (cons make put) later)))
        (unwind-protect
             (flet ((made () (loop for (make . put) in (shiftf later '()) do (funcall put (funcall make)))))
               (is eq image (tuatara.defaults::pdf-view-shown-image nil entry))
               (is eq image (tuatara.defaults::pdf-view-shown-image nil entry))
               (is = 1 (length later))
               (made)
               (let ((first (tuatara.defaults::pdf-view-shown-image nil entry)))
                 (false (eq first image))
                 (is eq first (tuatara.defaults::pdf-view-shown-image nil entry))
                 (incf tuatara.display:*face-generation*)
                 (is eq first (tuatara.defaults::pdf-view-shown-image nil entry))
                 (made)
                 (false (eq first (tuatara.defaults::pdf-view-shown-image nil entry)))))
          (sb-int:unencapsulate 'tuatara.defaults::pdf-picture-later 'held)))
      ;; the colours turned about: white the ground, black the ink, grey between, alpha kept
      (let ((dark (tuatara.defaults::dark-image
                   (tuatara.frontend:make-image 3 1 4
                                                (coerce '(255 255 255 9 0 0 0 200 255 0 51 255)
                                                        '(simple-array (unsigned-byte 8) (*))))
                   (list 0 200 210 220 10 20 30))))
        (is equalp #(10 20 30 9 200 210 220 200 10 210 182 255) (tuatara.frontend:image-pixels dark)))
      ;; a page drawn while pages are dark comes with its dark picture, made while it was drawn
      (unwind-protect
           (progn
             (pdf-forget)
             (setf tuatara.defaults::*pdf-view-dark-pages* t)
             (multiple-value-bind (f editor) (pdf-session file nil "l" :cell-pixels '(10 20))
               (declare (ignore f))
               (let* ((view (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                      (entry (find 3 (tuatara.defaults::pdf-view-images view)
                                   :key #'tuatara.defaults::pdf-page-picture-page)))
                 (true entry)
                 (is eql tuatara.display:*face-generation*
                     (tuatara.defaults::pdf-page-picture-dark-generation entry)))))
        (setf tuatara.defaults::*pdf-view-dark-pages* dark))
      ;; C-s: the page the text is on, and the line
      (pdf-forget)
      (let ((f (pdf-session file nil (cons "C-s p a g e SPC t w o RET" (after-jobs)) :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2: And page two"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 3")))
      ;; again with nothing typed: the next place, case ignored, on to the last page
      (pdf-forget)
      (let ((f (pdf-session file nil (loop for keys in '("C-s p a g e RET" "C-s RET" "C-s RET" "C-s RET")
                                           append (cons keys (after-jobs)))
                            :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3: "))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3")))
      ;; i: what it says of itself, beside it
      (pdf-forget)
      (let ((f (pdf-session file "i" nil :cell-pixels '(10 20) :width 160)))
        (true (tuatara.frontend.fake:fake-frame-showing f "What report.pdf says of itself"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Pages:"))
        (true (tuatara.frontend.fake:fake-frame-showing f "PDF version:"))
        ;; the file's own size, not the 0 of what its program read through a pipe
        (false (tuatara.frontend.fake:fake-frame-showing f "0 bytes")))
      (pdf-forget))))

(define-test (pdf-view embedded-files)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (saved (merge-pathnames "note.txt" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("../note.txt" "secret inside")) file)
      ;; a: listed beside it; s on it saves it where asked, by a plain name, not opened
      (pdf-forget)
      (let ((f (pdf-session file "a" "C-x o s RET" :cell-pixels '(10 20) :width 160)))
        (true (tuatara.frontend.fake:fake-frame-showing f "1 embedded file"))
        (true (tuatara.frontend.fake:fake-frame-showing f "../note.txt"))
        (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
        (is string= "secret inside" (alexandria:read-file-into-string saved)))
      ;; the PDF's view killed before the saving: saved all the same, and said
      (delete-file saved)
      (pdf-forget)
      (let ((f (pdf-session file "a" "C-x k C-x o s RET" :cell-pixels '(10 20) :width 160)))
        (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Saved "))
        (false (find "report.pdf" tuatara.buffer:*buffers* :key #'tuatara.buffer:buffer-name :test #'string=)))
      ;; a name with a line of its own in it: one file still, never another made up
      (multiple-value-bind (names doubtful)
          (tuatara.defaults::embedded-names (format nil "2 embedded files~%1: a~%7: forged~%~%2: b~%~%"))
        (is equal '((1 "a 7: forged") (2 "b")) names)
        (false doubtful))
      ;; one that reads as the next file's: where one name ends is said to be in doubt
      (true (nth-value 1 (tuatara.defaults::embedded-names
                          (format nil "2 embedded files~%1: a~%2: invoice.pdf~%2: real.exe~%"))))
      ;; a PDF with none says so
      (pdf-forget)
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello")) file :if-exists :supersede)
      (let ((f (pdf-session file "a" nil :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf has no embedded files")))
      (pdf-forget))))

(define-test (pdf-view embedded-files-by-the-decoders-program)
  ;; the files embedded in a PDF are listed by the program *pdf-decoders* names for it, not by one named elsewhere
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (tuatara.defaults::*pdf-decoders*
            (let ((poppler (copy-list (first tuatara.defaults::*pdf-decoders*))))
              (setf (getf poppler :detach) "false")
              (list poppler))))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (pdf-forget)
      (let ((f (pdf-session file "a" nil :cell-pixels '(10 20) :width 160)))
        (false (tuatara.frontend.fake:fake-frame-showing f "1 embedded file")))
      (pdf-forget))))

(define-test (pdf-view embedded-files-need-the-decoders-program)
  ;; a decoder set with no program for embedded files is refused in words, whatever else it has
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (tuatara.defaults::*pdf-decoders*
            (let ((poppler (copy-list (first tuatara.defaults::*pdf-decoders*))))
              (remf poppler :detach)
              (list poppler))))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (pdf-forget)
      (let ((f (pdf-session file "a" nil :cell-pixels '(10 20) :width 160)))
        (true (message-says f "no program for embedded files"))
        ;; a document shown as a PDF made of it has none there, and says where they are named, whatever the decoder
        (pdf-forget)
        (let ((f (pdf-session file "a" (list (lambda ()
                                               (let ((buffer (tuatara.buffer:find-buffer "report.pdf")))
                                                 (setf (tuatara.defaults::pdf-view-maker
                                                        (tuatara.defaults::pdf-view-of buffer))
                                                       #'identity)))
                                             "a")
                              :cell-pixels '(10 20) :width 160)))
          (true (message-says f "holds none of its files")))
        (false (tuatara.frontend.fake:fake-frame-showing f "note.txt")))
      (pdf-forget))))

(define-test (pdf-view embedded-file-replaced-refused)
  ;; a PDF from outside replaced at its path after its embedded files were listed: saving one takes nothing
  ;; out of the file put in its place, its view killed meanwhile or not
  (dolist (kill-view '(nil t))
    (with-test-directory (dir)
      (with-test-directory (trusted)
        (let ((file (namestring (merge-pathnames "report.pdf" dir)))
              (other (namestring (merge-pathnames "other.pdf" dir)))
              (saved (merge-pathnames "note.txt" trusted))
              (untrusted tuatara-user:*untrusted-directories*))
          (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside"))
                                                  file)
          (alexandria:write-byte-vector-into-file (pdf-octets '("Other") :attachment '("note.txt" "put in its place"))
                                                  other)
          ;; set, not bound: the saving is done on a thread of its own
          (setf tuatara-user:*untrusted-directories* (list (namestring dir)))
          (unwind-protect
               (progn
                 (pdf-forget)
                 (let ((f (pdf-session file "a"
                                       (list (lambda ()
                                               (rename-file other file)
                                               ;; its view gone too: the list still knows the file it was made for
                                               (when kill-view
                                                 (tuatara.buffer:kill-buffer
                                                  (tuatara.buffer:find-buffer "report.pdf"))))
                                             (format nil "C-x o s C-a C-k ~a RET" (rimu-typed (namestring trusted)))
                                             (after-pdf-views (lambda () nil)) :tick)
                                       :cell-pixels '(10 20) :width 160)))
                   (false (probe-file saved))
                   (true (message-says f "another file now") "view killed: ~a" kill-view)))
            (setf tuatara-user:*untrusted-directories* untrusted)
            (pdf-forget)))))))

(define-test (pdf-view embedded-file-not-taken-out-leaves-no-directory)
  ;; a file that cannot be taken out makes no directory for it: the one offered stays unmade
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (offered (namestring (merge-pathnames "taken-out/" dir)))
          (tuatara.defaults::*pdf-decoders* (list (copy-list (first tuatara.defaults::*pdf-decoders*)))))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (sb-int:encapsulate 'tuatara.defaults::copy-out-directory 'offered
                          (lambda (f &rest arguments) (declare (ignore f arguments)) offered))
      (unwind-protect
           (progn
             (pdf-forget)
             (let ((f (pdf-session file "a"
                                   (list (lambda ()
                                           (setf (getf (first tuatara.defaults::*pdf-decoders*) :detach) "false"))
                                         "C-x o s RET" (after-pdf-views (lambda () nil)) :tick)
                                   :cell-pixels '(10 20) :width 160)))
               (true (tuatara.frontend.fake:fake-frame-showing f "could not be taken out"))
               (false (probe-file offered))))
        (sb-int:unencapsulate 'tuatara.defaults::copy-out-directory 'offered)
        (pdf-forget)))))

(define-test (pdf-view embedded-files-list-kind)
  ;; the list of embedded files is a list whose entries are opened: RET, l and o save the file on the line
  (is eq :entries (tuatara.defaults::list-kind 'tuatara.defaults::pdf-attachments-mode))
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (saved (merge-pathnames "note.txt" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (dolist (key '("RET" "l" "o"))
        (pdf-forget)
        (pdf-session file "a" (format nil "C-x o ~a RET" key) :cell-pixels '(10 20) :width 160)
        (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)) "~a" key)
        (when (probe-file saved) (delete-file saved)))
      (pdf-forget))))

(define-test (pdf-view attachment-saved-untrusted)
  ;; a file taken out of a PDF from outside and saved into a trusted directory stays untrusted
  (with-test-directory (dir)
    (with-test-directory (trusted)
      (let ((file (merge-pathnames "report.pdf" dir))
            (saved (merge-pathnames "note.txt" trusted))
            (untrusted tuatara-user:*untrusted-directories*))
        (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
        ;; set, not bound: the saving is done on a thread of its own
        (setf tuatara-user:*untrusted-directories* (list (namestring dir)))
        (unwind-protect
             (progn
               (pdf-forget)
               (pdf-session file "a" (format nil "C-x o s C-a C-k ~a RET" (rimu-typed (namestring trusted)))
                            :cell-pixels '(10 20) :width 160)
               (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
               (true (tuatara.defaults::untrusted-path-p (namestring saved))))
          (setf tuatara-user:*untrusted-directories* untrusted)
          (pdf-forget))))))

(define-test (pdf-view attachment-offered-beside-untrusted)
  ;; the embedded file of a PDF from outside is offered beside it, and stays untrusted there
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (saved (merge-pathnames "note.txt" dir))
          (untrusted tuatara-user:*untrusted-directories*))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (setf tuatara-user:*untrusted-directories* (list (namestring dir)))
      (unwind-protect
           (progn
             (pdf-forget)
             (pdf-session file "a" "C-x o s RET" :cell-pixels '(10 20) :width 160)
             (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
             (true (tuatara.defaults::untrusted-path-p (namestring saved))))
        (setf tuatara-user:*untrusted-directories* untrusted)
        (pdf-forget)))))

(define-test (pdf-view attachment-directory-found-in-the-background)
  ;; where an embedded file is offered is worked out away from the editor's thread, a drive that does not answer
  ;; never holding it, and the question comes up as soon as it is known
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (saved (merge-pathnames "note.txt" dir))
          (here sb-thread:*current-thread*)
          (threads '()))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (sb-int:encapsulate 'tuatara.defaults::copy-out-directory 'seen
                          (lambda (function &rest arguments)
                            (push sb-thread:*current-thread* threads)
                            (apply function arguments)))
      (unwind-protect
           (progn
             (pdf-forget)
             (pdf-session file "a" "C-x o s RET" :cell-pixels '(10 20) :width 160)
             (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
             (true threads)
             (false (member here threads)))
        (sb-int:unencapsulate 'tuatara.defaults::copy-out-directory 'seen)
        (pdf-forget)))))

(define-test (pdf-view attachment-offered-away-from-evidence)
  ;; a PDF in an evidence directory: its embedded file is offered elsewhere, one outside it beside it
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "report.pdf" dir)))
          (evidence tuatara-user:*evidence-directories*))
      (is string= (tuatara.io:native (namestring dir)) (tuatara.defaults::copy-out-directory file))
      (setf tuatara-user:*evidence-directories* (list (namestring dir)))
      (unwind-protect
           (let ((offered (tuatara.defaults::copy-out-directory file)))
             (false (tuatara.io:path-within-p offered (namestring dir)) "~a" offered))
        (setf tuatara-user:*evidence-directories* evidence)))))

(define-test (pdf-view attachment-of-evidence-lands-where-the-setting-says)
  ;; a PDF's directory named as evidence while its view is open: RET at the question for its embedded file writes it
  ;; in the directory *copy-out-directory* names, whatever the setting no longer used says, and the PDF is as it was
  (with-test-directory (dir)
    (let* ((case (ensure-directories-exist (merge-pathnames "case/" dir)))
           (chosen (ensure-directories-exist (merge-pathnames "chosen place/" dir)))
           (unused (ensure-directories-exist (merge-pathnames "unused/" dir)))
           (file (namestring (merge-pathnames "report.pdf" case)))
           (octets (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")))
           (saved (merge-pathnames "note.txt" chosen))
           (settings (list tuatara-user:*evidence-directories* tuatara-user:*copy-out-directory*
                           tuatara-user:*copy-out-evidence-directory*))
           (before nil))
      (alexandria:write-byte-vector-into-file octets file)
      (unwind-protect
           (progn
             (setf tuatara-user:*copy-out-directory* (namestring chosen)
                   tuatara-user:*copy-out-evidence-directory* (namestring unused))
             (pdf-forget)
             (pdf-session file "a"
                          (list (lambda ()
                                  (setf before (tuatara.io:path-stamp file)
                                        tuatara-user:*evidence-directories* (list (namestring case))))
                                "C-x o s RET")
                          :cell-pixels '(10 20) :width 160)
             (true (wait-until (lambda () (probe-file saved)) 10) "no copy in ~a" chosen)
             (is string= "secret inside" (file-text saved))
             (is equal '() (uiop:directory-files unused))
             (is equalp (list (uiop:ensure-pathname file)) (uiop:directory-files case))
             (is equalp before (tuatara.io:path-stamp file))
             (is equalp octets (alexandria:read-file-into-byte-vector file)))
        (setf (values tuatara-user:*evidence-directories* tuatara-user:*copy-out-directory*
                      tuatara-user:*copy-out-evidence-directory*)
              (values-list settings))
        (pdf-forget)))))

(define-test (pdf-view embedded-files-narrowed)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file
       (pdf-octets '("Hello")
                   :attachments '(("budget.xlsx" "numbers") ("minutes.txt" "the minutes") ("photo.jpg" "picture")))
       file)
      (flet ((listed (then)
               (pdf-forget)
               (let ((f (pdf-session file "a" then :cell-pixels '(10 20) :width 160)))
                 (values (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*PDF embedded files*")) f)))
             (saved-files ()
               (sort (mapcar #'file-namestring (uiop:directory-files dir)) #'string<)))
        ;; narrowed by a name, as every list is
        (let ((text (listed "C-x o C-x / s m i n u t e s RET")))
          (true (search "Filtered by minutes: 1 of 3" text) text)
          (true (search "minutes.txt" text))
          (false (search "budget.xlsx" text))
          (false (search "photo.jpg" text)))
        ;; C-x / r shows them all again
        (let ((text (listed "C-x o C-x / s m i n u t e s RET C-x / r")))
          (false (search "Filtered by" text))
          (true (search "budget.xlsx" text))
          (true (search "photo.jpg" text)))
        ;; s saves the file on the line among those the filter leaves, that one only
        (listed "C-x o C-x / s p h o t o RET n s RET")
        (let ((saved (merge-pathnames "photo.jpg" dir)))
          (true (loop repeat 200 thereis (probe-file saved) do (sleep 0.02)))
          (is string= "picture" (alexandria:read-file-into-string saved))
          (is equal '("photo.jpg" "report.pdf") (saved-files))
          (delete-file saved))
        ;; what is typed after C-x / s is the pattern: s a v e RET saves nothing
        (multiple-value-bind (text f) (listed "C-x o C-x / s s a v e RET")
          (true (search "Filtered by save: 0 of 3" text) text)
          (dolist (name '("budget.xlsx" "minutes.txt" "photo.jpg"))
            (false (tuatara.frontend.fake:fake-frame-showing f (format nil "Save ~a to:" name))))
          (sleep 0.2)
          (is equal '("report.pdf") (saved-files))))
      (pdf-forget))))

(define-test (pdf-view kept-for-next-time)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("One" "Two" "Three")) file)
      ;; left at page 3, fit width: opened there again
      (pdf-forget)
      (pdf-session file nil "g l w" :cell-pixels '(10 20))
      (pdf-forget :places nil)
      (let ((f (pdf-session file nil nil :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3, fit width")))
      (pdf-forget)
      ;; a path of the file relative to the directory stood in finds it a PDF all the same
      (let ((tuatara-user:*no-file-directory* (namestring dir)))
        (let ((buffer (tuatara.defaults::pdf-view-visit "report.pdf" #'identity)))
          (true buffer)
          (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (pdf-view pdf-in-odd-directories)
  ;; a PDF in a directory whose name holds [ ] and *: shown, its view standing in that directory
  (with-test-directory (dir)
    (let* ((directory (concatenate 'string (tuatara.io:native dir) "papers [1]*/"))
           (file (concatenate 'string directory "report.pdf")))
      (sb-posix:mkdir directory #o700)
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello")) (sb-ext:parse-native-namestring file))
      (pdf-forget)
      (let ((buffer (tuatara.defaults::pdf-view-visit file #'identity)))
        (unwind-protect
             (progn
               (true buffer)
               (when buffer
                 (is string= directory (tuatara.buffer:buffer-local buffer :directory))))
          (when buffer (tuatara.buffer:kill-buffer buffer))))
      (pdf-forget))))

(define-test (pdf-view search-case-as-everywhere)
  ;; C-s in a PDF reads case as every search does: ignored while no capital is typed, and
  ;; heeded once one is
  (with-test-directory (dir)
    (let ((file (merge-pathnames "birds.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("tui one" "kea two" "Tui three")) file)
      (pdf-forget)
      (let ((f (pdf-session file nil (cons "C-s T u i RET" (after-jobs)) :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3: Tui three")))
      (pdf-forget)
      (let ((f (pdf-session file nil (append (cons "C-s t u i RET" (after-jobs)) (cons "C-s RET" (after-jobs)))
                            :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3: Tui three")))
      (pdf-forget))))

(define-test (pdf-view wheel-turns-the-pages)
  ;; the mouse wheel scrolls the pages as j and k do: the page fitted whole, a turn a page
  (with-test-directory (dir)
    (let ((file (merge-pathnames "wheel.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("one" "two" "three")) file)
      (pdf-forget)
      (let ((f (pdf-session file nil "<wheel-down> <wheel-down>" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 3 of 3")))
      (pdf-forget)
      (let ((f (pdf-session file nil "g l <wheel-up>" :cell-pixels '(10 20))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Page 2 of 3")))
      (pdf-forget))))

(define-test (pdf-view damaged-data-read-quietly)
  ;; damaged zlib data is no octets, and text that is not UTF-8 is read as Latin-1: what a
  ;; damaged PDF holds at every turn, so nothing for the debug log even while debug mode is on
  (drain-debug-reports)
  (unwind-protect
       (let ((packed (coerce #(120 156 255 255 255 0 1 2) 'tuatara.text:octets))
             (text (coerce #(75 101 97 233 104 117 116) 'tuatara.text:octets)))
         (tuatara.runtime:set-debug t)
         (false (tuatara.defaults::zlib-octets packed 0 (length packed)))
         (fail (tuatara.defaults::zlib-octets packed 0 (length packed) :errors t) 'tuatara.io:zip-error)
         (is string= (format nil "Kea~chut" (code-char 233)) (tuatara.defaults::octets-text text 0 (length text)))
         (is equal '() (debug-texts)))
    (drain-debug-reports)))

(define-test (pdf-view stopped-by-quit)
  ;; a decoder that does not end: a job while it runs, ended with its sandbox by C-g, and said so
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (mark "31.4159")
          (listed nil)
          (gone nil))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello")) file)
      (pdf-forget)
      (let ((tuatara.defaults::*pdf-decoders* (list (list :name "stuck" :info (list "sleep" mark)
                                                          :text (list "sleep" mark) :page (list "sleep" mark))))
            (tuatara-user:*sandbox-seconds* 60))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                                 (lambda ()
                                   (loop repeat 500 until (plusp (processes-running mark)) do (sleep 0.02))
                                   (setf listed (some (lambda (job) (and (typep job 'tuatara.defaults::pdf-view-job)
                                                                         (tuatara.runtime:job-running-p job)))
                                                      tuatara.runtime:*jobs*)))
                                 "C-g"
                                 (lambda () (setf gone (gone-within mark 3)) (sleep 0.2))
                                 :tick :tick)
                           :width 120 :height 20)
               (true listed "the decoder listed as a job")
               (true gone "the decoder ended by C-g")
               (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf was not read, stopped"))
               (let ((view (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer
                                                          (tuatara.command:editor-window editor)))))
                 (false (tuatara.defaults::pdf-view-jobs view))))
          (pdf-forget)
          (true (gone-within mark 5)))))))

(define-test (pdf-view too-large-said)
  ;; a file larger than a decoder is given opens as octets, and why is said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello")) file)
      (pdf-forget)
      (let ((tuatara-user:*sandbox-input-limit* 100)
            (size (tuatara.text:octets-words (length (pdf-octets '("Hello"))) :binary t)))
        (multiple-value-bind (f editor) (pdf-session file nil nil :width 240)
          (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf opens as octets: it is "))
          (true (tuatara.frontend.fake:fake-frame-showing
                 f (format nil "it is ~a, more than the 100 B a decoder is given: set *sandbox-input-limit* above ~
                                its size, or to nil, to have it read"
                           size)))
          (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
            (false (tuatara.defaults::pdf-view-of buffer))
            (tuatara.buffer:kill-buffer buffer))))
      (pdf-forget))))

(define-test (pdf-view too-large-said-when-read-again)
  ;; a PDF grown past what a decoder is given since it was opened: read again, it says why, in the
  ;; buffer and the echo area, never only that it has no text
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "report.pdf" dir))
           (small (pdf-octets '("Hello")))
           (limit (+ (length small) 10)))
      (alexandria:write-byte-vector-into-file small file)
      (pdf-forget)
      (flet ((read-done ()
               (tuatara.runtime:wait-until
                (lambda () (notany (lambda (job) (and (typep job 'tuatara.defaults::pdf-view-job)
                                                      (tuatara.runtime:job-running-p job)))
                                   tuatara.runtime:*jobs*))
                20)))
        (let ((tuatara-user:*sandbox-input-limit* limit))
          (multiple-value-bind (f editor)
              (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                              (lambda () (read-done))
                              :tick
                              (lambda ()
                                (alexandria:write-byte-vector-into-file
                                 (pdf-octets (list (make-string (* 2 limit) :initial-element #\a))) file
                                 :if-exists :supersede))
                              (format nil "M-x ~a RET" (rimu-typed "revert-buffer"))
                              (lambda () (read-done))
                              :tick :tick)
                        :width 240 :height 20)
            (let* ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
                   (text (tuatara.buffer:buffer-string buffer))
                   (messages (tuatara.buffer:find-buffer "*Messages*")))
              (true (search "report.pdf was not read: it is " text) text)
              (true (search (format nil "more than the ~a a decoder is given: set *sandbox-input-limit* above its size"
                                    (tuatara.text:octets-words limit :binary t))
                            text)
                    text)
              (false (search "has no text" text))
              (true (tuatara.frontend.fake:fake-frame-showing f "report.pdf was not read: it is "))
              (true (and messages (search "report.pdf was not read: it is "
                                          (tuatara.buffer:buffer-string messages))))
              (tuatara.buffer:kill-buffer buffer)))))
      (pdf-forget))))

(define-test (pdf-view still-view-left-alone)
  ;; ticks while nothing about a view changes draw nothing and show nothing again
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)) (shown nil))
      (alexandria:write-byte-vector-into-file (pdf-octets '("One" "Two")) file)
      (pdf-forget)
      (pdf-session file nil
                   (list (lambda ()
                           (let ((count 0))
                             (sb-int:encapsulate 'tuatara.defaults::pdf-view-show 'count
                                                 (lambda (function &rest arguments)
                                                   (incf count)
                                                   (apply function arguments)))
                             (unwind-protect (dotimes (k 20) (tuatara.defaults::pdf-view-tick nil))
                               (sb-int:unencapsulate 'tuatara.defaults::pdf-view-show 'count))
                             (setf shown count))))
                   :cell-pixels '(10 20))
      (is eql 0 shown)
      (pdf-forget))))

;; a file taken out of a PDF replaces a symbolic link to no file put at its name: nothing is made where it led
(define-test (pdf-view attachment-never-through-a-link)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir))
          (saved (namestring (merge-pathnames "note.txt" dir)))
          (gone (namestring (merge-pathnames "gone.txt" dir))))
      (alexandria:write-byte-vector-into-file (pdf-octets '("Hello") :attachment '("note.txt" "secret inside")) file)
      (sb-posix:symlink gone saved)
      (unwind-protect
           (progn
             (pdf-forget)
             (pdf-session file "a" "C-x o RET RET" :cell-pixels '(10 20) :width 160)
             ;; PROBE-FILE finds a link to no file: wait for the file in its place
             (true (loop repeat 200 thereis (eq :regular (tuatara.io:path-kind saved :follow nil)) do (sleep 0.02)))
             (false (tuatara.io:path-kind gone :follow nil)))
        (pdf-forget)))))

(define-test (pdf-view text-read-again-at-its-page)
  ;; the PDF's text read again (revert-buffer) keeps point on the page it was on
  (with-test-directory (dir)
    (let ((file (merge-pathnames "report.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("First page" "Second page" "Third page")) file)
      (pdf-forget)
      (multiple-value-bind (f editor)
          (pdf-session file nil (list "M->" (format nil "M-x ~a RET" (rimu-typed "revert-buffer"))
                                      (after-pdf-views (lambda () nil)) :tick))
        (declare (ignore f))
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
              (tuatara.command:*editor* editor))
          (is = 3 (tuatara.defaults::pdf-view-page-now buffer))))
      (pdf-forget))))

(defun pdf-with-second-page (box)
  "The octets of a PDF of three pages 300 by 200 points, the second of BOX instead, \"[0 0 900 200]\" say."
  (let* ((octets (pdf-octets '("One" "Two" "Three")))
         (box-of-all (tuatara.text:string-octets "[0 0 300 200]"))
         (first (search box-of-all octets)))
    (replace octets (tuatara.text:string-octets box) :start1 (search box-of-all octets :start2 (1+ first)))))

(define-test (pdf-view each-page-fitted-by-its-own-shape)
  ;; a page wider, or taller, than the first is drawn as large as fits the window, and neither past it
  (with-test-directory (dir)
    (loop for box in '("[0 0 900 200]" "[0 0 100 200]")
          for name in '("wide.pdf" "tall.pdf")
          do (let ((file (merge-pathnames name dir)))
               (alexandria:write-byte-vector-into-file (pdf-with-second-page box) file)
               (pdf-forget)
               (multiple-value-bind (f editor) (pdf-session file nil "l" :cell-pixels '(10 20))
                 (declare (ignore f))
                 (let* ((window (tuatara.command:editor-window editor))
                        (view (tuatara.defaults::pdf-view-of (tuatara.display:window-buffer window))))
                   (loop repeat 300
                         while (tuatara.defaults::pdf-view-jobs view)
                         do (sleep 0.02) (tuatara.defaults::pdf-view-tick nil))
                   (let* ((drawn (find 2 (tuatara.defaults::pdf-view-images view)
                                       :key #'tuatara.defaults::pdf-page-picture-page))
                          (image (tuatara.defaults::pdf-page-picture-image drawn))
                          (width (tuatara.frontend:image-width image)) (height (tuatara.frontend:image-height image))
                          (most-wide (* 10 (tuatara.display:window-width window)))
                          (most-high (* 20 (tuatara.display:window-height window))))
                     (is = 2 (tuatara.defaults::pdf-view-page view))
                     (true (<= width most-wide))
                     (true (<= height (+ 2 most-high)))
                     (true (or (> width (* 0.95 most-wide)) (> height (* 0.95 most-high)))
                           "~d by ~d in ~d by ~d" width height most-wide most-high))))))
    (pdf-forget)))

(define-test (pdf-view picture-not-made-asked-for-again)
  ;; a page's dark picture whose making was stopped is not taken to be under way for ever: what asked is told
  (let* ((told :nothing)
         (buffer (tuatara.buffer:make-buffer "stopped.pdf" :text ""))
         (job (tuatara.defaults::make-pdf-picture-job buffer (constantly nil) (lambda (made) (setf told made)))))
    (unwind-protect
         (progn (setf (tuatara.runtime:job-status job) :stopped)
                (tuatara.runtime:job-take-in job)
                (is eq nil told))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (pdf-view facts-say-why-there-are-none)
  ;; the program reading what a PDF says of itself, or its files, ran out of time: said so, not left blank
  (with-test-directory (dir)
    (let ((file (merge-pathnames "slow.pdf" dir)))
      (alexandria:write-byte-vector-into-file (pdf-octets '("One")) file)
      (dolist (key '("i" "a"))
        (pdf-forget)
        (let ((f (pdf-session file nil
                              (list (lambda ()
                                      (sb-int:encapsulate 'tuatara.io:sandbox-run 'slow
                                                          (lambda (old &rest arguments)
                                                            (declare (ignore old arguments))
                                                            (values (tuatara.text:make-octets 0) :timeout ""))))
                                    key
                                    (after-pdf-views (constantly nil)))
                              :cell-pixels '(10 20))))
          (sb-int:unencapsulate 'tuatara.io:sandbox-run 'slow)
          (true (tuatara.frontend.fake:fake-frame-showing f "was stopped after") "~a" key)))
      (pdf-forget))))
