;;;; test/drawn-once.lisp --- What every frame shows worked out once a frame: line numbers, the modal mode line.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test drawn-once
  :description "The gutter's line numbers find the window's current line once a frame, not once a row; the
modal mode line makes nothing while it stays the same.")

(define-test (drawn-once line-numbers-a-frame)
  ;; the window's current line is looked up for the frame, not for each row's number
  (multiple-value-bind (f editor)
      (run-keys (list "M-x d i s p l a y - r e l a t i v e - l i n e - n u m b e r s - m o d e RET" "C-n C-n")
                :text (format nil "~{~a~%~}" (loop for i below 200 collect i)))
    (declare (ignore f))
    (let* ((window (tuatara.command:editor-window editor))
           (frame (tuatara.defaults::line-numbers-prepare editor window nil))
           (calls 0))
      (sb-int:encapsulate 'tuatara.io:buffer-known-line-number 'counted
                          (lambda (function &rest arguments) (incf calls) (apply function arguments)))
      (unwind-protect
           (progn
             (is equal '("2" "3" "3") (loop for line in '(0 2 5)
                                            collect (tuatara.defaults::line-numbers-cell editor window nil line frame)))
             (dotimes (line 100) (tuatara.defaults::line-numbers-cell editor window nil line frame)))
        (sb-int:unencapsulate 'tuatara.io:buffer-known-line-number 'counted))
      (is = 0 calls))))

(define-test (drawn-once line-numbers-counted-on)
  ;; each row's number is counted on from the row before, not looked up afresh,
  ;; and lines hidden by a fold are passed over
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "" :text (format nil "~{l~a~%~}" (loop for i below 200 collect i)) :height 12)
      (declare (ignore f))
      (let* ((window (tuatara.command:editor-window editor))
             (b (tuatara.display:window-buffer window))
             (calls 0))
        (tuatara.display:fold-region b (tuatara.buffer:buffer-line-end b (tuatara.buffer:buffer-goto-line b 2))
                                     (tuatara.buffer:buffer-line-end b (tuatara.buffer:buffer-goto-line b 6)))
        (setf (tuatara.display:window-start window) 0)
        (tuatara.display:window-layout window)
        (sb-int:encapsulate 'tuatara.io:buffer-known-line-number 'counted
                            (lambda (function &rest arguments) (incf calls) (apply function arguments)))
        (unwind-protect
             (let ((cells (tuatara.command::gutter-cells editor window (tuatara.display:window-rows window))))
               (is equal '("1" "2" "3" "8" "9" "10")
                   (loop for row in cells repeat 6
                         collect (string-trim " " (car (first row))))))
          (sb-int:unencapsulate 'tuatara.io:buffer-known-line-number 'counted))
        ;; the first row's, and the line point is on
        (true (<= calls 2) "~d line numbers looked up for a frame" calls)))))

(define-test (drawn-once modal-mode-line-kept)
  (multiple-value-bind (f editor) (run-keys "" :text "kia ora")
    (declare (ignore f))
    (let ((window (tuatara.command:editor-window editor)))
      (tuatara.defaults::modal-mode-line editor window)
      (let ((modal (least-bytes (lambda () (tuatara.defaults::modal-mode-line editor window)) 2000))
            (default (least-bytes (lambda () (tuatara.defaults::default-mode-line editor window)) 2000)))
        (true (< modal (+ default 32)) "~,1f octets a mode line, ~,1f for the default under it" modal default)
        (is eq (tuatara.defaults::modal-mode-line editor window) (tuatara.defaults::modal-mode-line editor window))))))

(tuatara.modes:define-major-mode modal-kept-mode tuatara.defaults::text-mode
  "A mode for the tests: a parent whose modal class the test changes."
  :interactive nil)

(tuatara.modes:define-major-mode modal-kept-child-mode modal-kept-mode
  "A mode for the tests: a child that inherits its parent's modal class."
  :interactive nil)

(define-test (drawn-once modal-class-known-once)
  (let ((mode (make-instance 'modal-kept-child-mode)))
    (is eq :editing (tuatara.modes:mode-modal-class mode))
    (true (< (least-bytes (lambda () (tuatara.modes:mode-modal-class mode)) 2000) 1)
          "a mode's modal class is looked up, not worked out again")
    (unwind-protect
         (progn
           (tuatara.modes:register-major-mode 'modal-kept-mode 'tuatara.defaults::text-mode "Changed."
                                              :modal-class :support)
           (is eq :support (tuatara.modes:mode-modal-class mode)))
      (tuatara.modes:register-major-mode 'modal-kept-mode 'tuatara.defaults::text-mode
                                         "A mode for the tests: a parent whose modal class the test changes."))
    (is eq :editing (tuatara.modes:mode-modal-class mode))))

(define-test (drawn-once gutter-cells-padded-when-the-row-is-made)
  ;; a gutter cell is its text and the spaces before it apart, so that a number is not copied into a
  ;; padded string every frame
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "" :text (format nil "~{l~a~%~}" (loop for i below 30 collect i)) :height 12)
      (declare (ignore f))
      (let* ((window (tuatara.command:editor-window editor))
             (cells (tuatara.command::gutter-cells editor window (tuatara.display:window-rows window)))
             (first-row (first cells)))
        (destructuring-bind (text pad &rest face) (first first-row)
          (declare (ignore face))
          (true (stringp text))
          (true (integerp pad)))
        ;; the separating column is the last piece
        (is equal '(" " 0) (car (last first-row)))
        (is = (tuatara.display:window-margin window)
            (loop for (text pad) in first-row sum (+ pad (length text))))))))

;; the bar beside the rows a question acts on finds the first of its stretches shown once a frame, then
;; moves on through them row by row, however many there are
(define-test (drawn-once asked-scope-bar-once-a-frame)
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "" :text (format nil "~{l~a~%~}" (loop for i below 20000 collect i)) :height 40)
      (declare (ignore f))
      (let* ((window (tuatara.command:editor-window editor))
             (b (tuatara.display:window-buffer window))
             (rows (tuatara.display:window-rows window))
             ;; a stretch on every other line of the buffer
             (pieces (loop for line from 0 below 20000 by 2
                           for start = (tuatara.buffer:buffer-goto-line b line)
                           collect (cons start (1+ start))))
             (calls 0))
        (tuatara.defaults::with-asked-scope (b pieces)
          (sb-int:encapsulate 'tuatara.defaults::first-piece-after 'counted
                              (lambda (function &rest arguments) (incf calls) (apply function arguments)))
          (unwind-protect
               (let ((cells (tuatara.command::gutter-cells editor window rows)))
                 (is equal '(t nil t nil)
                     (loop for row in cells repeat 4
                           collect (string= (car (car (last row))) tuatara.defaults::*asked-scope-bar*))))
            (sb-int:unencapsulate 'tuatara.defaults::first-piece-after 'counted))
          (is = 1 calls)
          ;; with no scope the separating column makes nothing, the line numbers' cells alone (82
          ;; octets a row measured); with one, a list cell a row marked
          (let ((with (least-bytes (lambda () (tuatara.command::gutter-cells editor window rows)) 200))
                (without (let ((tuatara.defaults::*asked-scope* nil))
                           (least-bytes (lambda () (tuatara.command::gutter-cells editor window rows)) 200))))
            (true (<= without (+ (* 88 (length rows)) 128)) "~,1f octets a frame without a scope, ~d rows"
                  without (length rows))
            (true (<= (- with without) (+ (* 16 (length rows)) 256)) "~,1f octets a frame, ~,1f without"
                  with without)))))))

;; the scope's two views over 100 million lines, a frame's worth of rows in the middle of the read-only
;; test file: thousands of stretches spread through it, and a rectangle over all of it
(define-test (drawn-once asked-scope-frame-at-100-million-lines)
  (let ((path (concatenate 'string *large-test-files* "gigantic.csv"))
        (tuatara-user:*line-numbers-default* :absolute))
    (if (not (probe-file path))
        (skip "gigantic.csv is not here" (true nil))
        (multiple-value-bind (f editor) (run-keys "" :file path :width 160 :height 50)
          (declare (ignore f))
          (let* ((window (tuatara.command:editor-window editor))
                 (b (tuatara.display:window-buffer window))
                 (size (tuatara.buffer:buffer-size b))
                 (rope (tuatara.buffer:buffer-text b))
                 (middle (tuatara.text:rope-line-start rope (floor size 2)))
                 ;; a stretch of ten octets every 64 KB of the file, some 175,000 of them
                 (stretches (loop for at from 0 below size by 65536
                                  collect (cons at (min size (+ at 10)))))
                 (block (tuatara.defaults::make-block-scope 0 size 3 9 nil nil 8)))
            (setf (tuatara.display:window-start window) middle)
            (tuatara.display:window-layout window)
            (let ((rows (tuatara.display:window-rows window)))
              (true (< 40 (length rows)))
              (dolist (scope (list stretches block))
                (tuatara.defaults::with-asked-scope (b scope)
                  (flet ((frame ()
                           (tuatara.defaults::asked-scope-highlights editor window rows)
                           (tuatara.command::gutter-cells editor window rows)))
                    (frame)
                    (let ((best most-positive-fixnum) (bytes 0))
                      (dotimes (i 20)
                        (multiple-value-bind (result seconds consed) (measuring (frame))
                          (declare (ignore result))
                          (when (< seconds best) (setf best seconds bytes consed))))
                      ;; the views' part of a frame's 2 ms of layout, and a few KB
                      (true (< best 0.001) "~,3f ms a frame for ~:[stretches~;a block~]"
                            (* 1000 best) (tuatara.defaults::block-scope-p scope))
                      (true (< bytes 65536) "~:d octets a frame for ~:[stretches~;a block~]"
                            bytes (tuatara.defaults::block-scope-p scope))))))))))))

(define-test (drawn-once past-text-line-once-a-frame)
  ;; the line after the text is found once a frame, each row's number only compared with it
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor) (run-keys "" :text (format nil "~{~a~%~}" (loop for i below 200 collect i)))
      (declare (ignore f))
      (let* ((window (tuatara.command:editor-window editor))
             (calls 0)
             (frame (progn
                      (sb-int:encapsulate 'tuatara.defaults::past-text-line-p 'counted
                                          (lambda (function &rest arguments) (incf calls) (apply function arguments)))
                      (tuatara.defaults::line-numbers-prepare editor window nil))))
        (unwind-protect
             (progn
               (dotimes (line 100) (tuatara.defaults::line-numbers-cell editor window nil line frame))
               (is string= "~" (tuatara.defaults::line-numbers-cell editor window nil 200 frame))
               (is string= "200" (tuatara.defaults::line-numbers-cell editor window nil 199 frame)))
          (sb-int:unencapsulate 'tuatara.defaults::past-text-line-p 'counted))
        (true (<= calls 1) "~d calls" calls)))))

(define-test (drawn-once row-found-past-blank-rows)
  ;; a row that only moved is found among the rows drawn before, blank rows below one drawn tall among them
  (let ((drawn (tuatara.command::make-drawn-rows))
        (starts '(0 10 nil nil nil 30 40 nil)))
    (setf (tuatara.command::drawn-rows-before drawn)
          (map 'vector (lambda (start)
                         (let ((row (tuatara.command::make-drawn-row)))
                           (setf (tuatara.command::drawn-row-start row) start)
                           row))
               starts)
          (tuatara.command::drawn-rows-before-count drawn) (length starts))
    (loop for start in starts
          for i from 0
          when start
            do (is eq (svref (tuatara.command::drawn-rows-before drawn) i)
                   (tuatara.command::drawn-row-starting drawn start)))
    (false (tuatara.command::drawn-row-starting drawn 20))
    (false (tuatara.command::drawn-row-starting drawn 50))))

(define-test (drawn-once side-by-side-rows-put-together-once)
  ;; screen rows shared by windows side by side are put together again only when a piece of them changed
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 12))
        (b (let ((old (tuatara.buffer:find-buffer "*side-by-side*"))) (when old (tuatara.buffer:kill-buffer old))
             (tuatara.buffer:make-buffer "*side-by-side*"
                                         :text (format nil "~{l~a~%~}" (loop for i below 50 collect i)))))
        (calls nil))
    (tuatara.frontend.fake:fake-queue-keys f "C-x 3")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let ((editor tuatara.command:*editor*) (counted 0))
           (tuatara.command::redisplay editor)
           (sb-int:encapsulate 'tuatara.command::fit-to-columns 'counted
                               (lambda (function &rest arguments) (incf counted) (apply function arguments)))
           (unwind-protect (tuatara.command::redisplay editor)
             (sb-int:unencapsulate 'tuatara.command::fit-to-columns 'counted))
           (setf calls counted))))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :buffer b)
    (is eql 0 calls "~a pieces fitted again in a frame that changed nothing" calls)
    (tuatara.buffer:kill-buffer b)))
