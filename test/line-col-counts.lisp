;;;; test/line-col-counts.lisp --- Line and column numbers count from where the settings say.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test line-col-counts
  :description "Every line or column number shown or typed counts from *line-number-start* and *column-number-start*, a number from a command counting otherwise read as *line-col-count-dwim* says.")

(defmacro with-counts ((line column &optional (dwim t)) &body body)
  "Run BODY with lines counted from LINE, columns from COLUMN and
*LINE-COL-COUNT-DWIM* DWIM."
  `(let ((tuatara-user:*line-number-start* ,line)
         (tuatara-user:*column-number-start* ,column)
         (tuatara-user:*line-col-count-dwim* ,dwim))
     ,@body))

(define-test (line-col-counts the-pair)
  (with-counts (1 1)
    (is = 1 (tuatara:user-count-number 0 :line))
    (is = 8 (tuatara:user-count-number 7 :column))
    (is = 0 (tuatara:user-count-index 1 :line))
    (is = 7 (tuatara:user-count-index 8 :column))
    ;; 0 is no line of one's own count; from a command counting from 0 it is its first
    (fail (tuatara:user-count-index 0 :line) tuatara.runtime:refusal)
    (is = 0 (tuatara:user-count-index 0 :column :from 0))
    ;; a number in both counts is read in the person's
    (is = 0 (tuatara:user-count-index 1 :column :from 0))
    (fail (tuatara:user-count-index -1 :line) tuatara.runtime:refusal)
    (fail (tuatara:user-count-index -1 :column :from 0) tuatara.runtime:refusal)
    ;; past the end, with a count given
    (is = 4 (tuatara:user-count-index 5 :line :below 5))
    (fail (tuatara:user-count-index 6 :line :below 5) tuatara.runtime:refusal))
  (with-counts (1 1 nil)
    ;; refused, saying why, never taken as something else
    (let ((said (handler-case (progn (tuatara:user-count-index 0 :column :from 0) nil)
                  (tuatara.runtime:refusal (refused) (princ-to-string refused)))))
      (true (and said (search "*line-col-count-dwim* is nil" said)) "~a" said))
    (is = 0 (tuatara:user-count-index 1 :column :from 0)))
  (with-counts (0 0)
    (is = 0 (tuatara:user-count-number 0 :line))
    (is = 7 (tuatara:user-count-number 7 :column))
    (is = 0 (tuatara:user-count-index 0 :line))
    (is = 3 (tuatara:user-count-index 3 :column :from 1))
    (fail (tuatara:user-count-index -1 :line) tuatara.runtime:refusal))
  ;; only 0 and 1 are taken
  (fail (tuatara.runtime:set-setting 'tuatara-user:*line-number-start* 2) tuatara.runtime:refusal)
  (fail (tuatara.runtime:set-setting 'tuatara-user:*column-number-start* -1) tuatara.runtime:refusal))

(define-test (line-col-counts mode-line)
  (let ((text (format nil "abc~%defgh~%")))
    (with-counts (1 1)
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-n C-f C-f" :text text :width 80) "L2 C3")))
    (with-counts (0 0)
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-n C-f C-f" :text text :width 80) "L1 C2")))))

(define-test (line-col-counts gutter-numbers)
  (let ((text (format nil "a~%b~%c~%")))
    (dolist (start '(1 0))
      (with-counts (start 1)
        (multiple-value-bind (f editor) (run-keys "M-x d i s p l a y - l i n e - n u m b e r s - m o d e RET C-n"
                                                  :text text :width 80)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f (format nil "~d a" start)))
          (true (tuatara.frontend.fake:fake-frame-showing f (format nil "~d c" (+ start 2)))))))))

(define-test (line-col-counts goto-line)
  (let ((text (format nil "zero~%one~%two~%three~%")))
    (flet ((line-after (keys)
             (multiple-value-bind (f editor) (run-keys keys :text text :width 80)
               (values (tuatara.buffer:buffer-line-number (session-buffer editor) (session-point editor)) f))))
      (with-counts (1 1)
        (is = 2 (line-after "M-g g 3 RET"))
        (multiple-value-bind (line f) (line-after "C-n M-g g 0 RET")
          (is = 1 line "a line below the first is refused, point left where it was")
          (true (tuatara.frontend.fake:fake-frame-showing f "No line 0"))))
      (with-counts (0 1)
        (is = 3 (line-after "M-g g 3 RET"))
        (is = 0 (line-after "C-n M-g g 0 RET"))))))

(define-test (line-col-counts start-places)
  (with-test-directory (dir)
    (let ((a (namestring (put-file (merge-pathnames "a.txt" dir) (lines-saying-their-number 20)))))
      ;; point-in gives the line from 1 and the column from 0
      (with-counts (1 1)
        (session-from-arguments (list "+7:6" a) :directory dir)
        (is equal '(7 5) (point-in a))
        (kill-buffers-visiting dir)
        (let ((f (session-from-arguments (list "+0" a) :directory dir)))
          (is equal '(1 0) (point-in a))
          (true (tuatara.frontend.fake:fake-frame-showing f "No line 0")))
        (kill-buffers-visiting dir))
      (with-counts (0 0)
        (session-from-arguments (list "+7:6" a) :directory dir)
        (is equal '(8 6) (point-in a))
        (kill-buffers-visiting dir)
        (session-from-arguments (list "+0:0" a) :directory dir)
        (is equal '(1 0) (point-in a))
        (kill-buffers-visiting dir)))))

(define-test (line-col-counts start-places-through-the-daemon)
  ;; line 0 and column 0 go to the editor as typed, told apart from none
  (let ((box (tuatara.frontend::make-outbox)))
    (tuatara.frontend::put-request box (tuatara.frontend:make-request
                                        :directory "/" :files (list (list "/a" 0 0) (list "/b" nil nil)
                                                                    (list "/c" 12 nil))))
    (let ((inbox (tuatara.frontend::make-inbox nil :client :octets (tuatara.frontend::outbox-octets box)
                                                        :end (tuatara.frontend::outbox-fill box))))
      (setf (tuatara.frontend::inbox-stop inbox) (tuatara.frontend::outbox-fill box))
      (is equal '(("/a" 0 0) ("/b" nil nil) ("/c" 12 nil))
          (tuatara.frontend:request-files (tuatara.frontend::take-request inbox))))))

(define-test (line-col-counts csv-columns)
  (let ((text (format nil "n,x,y~%a,b,c~%")))
    (with-records (f buffer path) ('() :text text)
      (with-counts (1 1)
        (is string= "col 1 n" (tuatara.defaults::csv-column-words buffer (search "a,b" text)))
        (is string= "col 3 y" (tuatara.defaults::csv-column-words buffer (search "c" text :from-end t))))
      (with-counts (1 0)
        (is string= "col 0 n" (tuatara.defaults::csv-column-words buffer (search "a,b" text)))))
    ;; the mode line follows the setting as it changes, at the same point
    (let ((offered '(("n" 0 "a") ("x" 1 "b") ("y" 2 "c"))))
      (with-counts (1 1)
        (is = 0 (tuatara.defaults::answered-field "$1" offered nil))
        (is = 2 (tuatara.defaults::answered-field "3" offered nil))
        (fail (tuatara.defaults::answered-field "$0" offered nil) tuatara.runtime:refusal))
      (with-counts (1 0)
        (is = 0 (tuatara.defaults::answered-field "$0" offered nil))
        (is = 2 (tuatara.defaults::answered-field "$2" offered nil))))))

(define-test (line-col-counts csv-mode-line-follows)
  (let ((path (records-file (format nil "n,x~%a,b~%"))))
    (unwind-protect
         (progn
           (with-counts (1 1)
             (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-n" :file path :width 80) "col 1 n")))
           (with-counts (1 0)
             (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-n" :file path :width 80) "col 0 n"))))
      (kill-buffers-visiting (namestring path))
      (ignore-errors (delete-file path)))))

(define-test (line-col-counts places-in-words)
  (let* ((b (tuatara.buffer:make-buffer "*line-col-counts*" :text (format nil "ab~%cd~%")))
         (rope (tuatara.buffer:buffer-text b)))
    (unwind-protect
         (progn
           (with-counts (1 1)
             (true (search "column=2" (tuatara.defaults::cursor-position-text b 4)))
             (is string= "on line 2" (tuatara.defaults::split-where rope 4)))
           (with-counts (0 0)
             (true (search "column=1" (tuatara.defaults::cursor-position-text b 4)))
             (is string= "on line 1" (tuatara.defaults::split-where rope 4)))
           (tuatara.buffer:narrow-buffer b 3 5)
           (with-counts (1 1) (is string= "line 2" (tuatara.defaults::narrowed-words b)))
           (with-counts (0 1) (is string= "line 1" (tuatara.defaults::narrowed-words b))))
      (tuatara.buffer:kill-buffer b)))
  ;; describe-char's place
  (dolist (start '(1 0))
    (with-counts (start start)
      (true (tuatara.frontend.fake:fake-frame-showing
             (run-keys "C-n C-f M-x d e s c r i b e - c h a r RET"
                       :text (format nil "ab~%cd~%") :width 100 :height 20)
             (format nil "line ~d, column ~d" (+ start 1) (+ start 1)))))))

(define-test (line-col-counts lists-of-places)
  ;; the diagnostics of a buffer and the lines a search of files found, path:line:col and path:line:
  (let ((b (tuatara.buffer:make-buffer "*line-col-lists*" :text (format nil "ab~%cd~%")))
        (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope "") (vector "a.txt") (vector 0) "/r/")))
    (unwind-protect
         (flet ((diagnostic ()
                  (first (tuatara.lsp::buffer-diagnostic-piece b (tuatara.lsp::make-diagnostic 4 5 1 "bad" "x"))))
                (found ()
                  (tuatara.command:candidate-string
                   (first (tuatara.defaults::line-candidates corpus (list (list 0 3 0 "text")))))))
           (with-counts (1 1)
             (true (search "*line-col-lists*:2:2" (diagnostic)) "~a" (diagnostic))
             (is string= "a.txt:3: text" (found)))
           (with-counts (0 0)
             (true (search "*line-col-lists*:1:1" (diagnostic)) "~a" (diagnostic))
             (is string= "a.txt:2: text" (found))))
      (tuatara.buffer:kill-buffer b))))
