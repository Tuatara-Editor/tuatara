;;;; test/csv-column.lisp --- A CSV or TSV shown in columns: csv-column-mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test csv-column
  :description "csv-column-mode: fields padded to their column's widest, quoted fields
holding separators and line breaks, tabs and other separators, widths that
stand still while scrolling, a field cut at the limit, point in the real
text, edits, carriage returns, a revert, the header kept at the top, a
filter, two windows, scrolling sideways, straight moves read once, a wide
file's window and header kept, the header read no further than its reach, a
changed line ending; and the display's replacements counted when scrolled
sideways.")

(defun csv-column-session (text keys &key (name "data.csv") (width 60) (height 8) (on t) hide)
  "Run KEYS on a file NAME holding TEXT, csv-column-mode on in every buffer
when ON, each separator shown as a blank when HIDE. Five values: the screen's
text rows, blanks at their ends left out; the cursor (ROW . COLUMN); the
buffer's text; its point; and the fake frontend."
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames name dir))))
      (alexandria:write-string-into-file text path)
      (let ((tuatara-user:*global-csv-column-mode* on)
            (tuatara-user:*csv-column-hide-separator* hide))
        (multiple-value-bind (f editor) (run-keys keys :file path :width width :height height)
          (values (loop for row below (- height 2)
                        collect (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f row)))
                  (tuatara.frontend.fake:fake-cursor f)
                  (session-text editor)
                  (tuatara.buffer:buffer-point (session-buffer editor))
                  f))))))

(define-modal-test (csv-column padded)
  (let ((text (format nil "id,name,price~%1,Alice,3.5~%22,Bo,10~%")))
    (multiple-value-bind (rows cursor shown) (csv-column-session text "")
      (is equal '("id, name,  price" "1,  Alice, 3.5" "22, Bo,    10") (subseq rows 0 3))
      (is equal '(0 . 0) cursor)
      ;; the text itself is as written
      (is string= text shown))
    ;; off, as written
    (is equal '("id,name,price" "1,Alice,3.5") (subseq (csv-column-session text "" :on nil) 0 2))
    ;; the mode line says so
    (let ((tuatara-user:*global-csv-column-mode* t))
      (true (tuatara.frontend.fake:fake-frame-showing
             (with-test-directory (dir)
               (let ((path (namestring (merge-pathnames "m.csv" dir))))
                 (alexandria:write-string-into-file text path)
                 (run-keys "" :file path :width 60 :height 8)))
             "Columns")))))

(define-modal-test (csv-column quoted-fields)
  ;; a quoted separator is no field's end; a quoted line break goes on with the field, the line after
  ;; set in the same columns
  (let ((text (format nil "a,b,c~%\"x, y\",2,3~%\"multi~%line\",22,3~%")))
    (is equal '("a,      b,  c" "\"x, y\", 2,  3" "\"multi" "line\",  22, 3")
        (subseq (csv-column-session text "") 0 4))))

(define-modal-test (csv-column separators)
  ;; a tab is shown as blanks alone
  (is equal '("a    bb" "ccc  d") (subseq (csv-column-session (format nil "a~cbb~%ccc~cd~%" #\Tab #\Tab) ""
                                                             :name "data.tsv")
                                         0 2))
  ;; a semicolon, as detected
  (is equal '("a;    b" "long; c") (subseq (csv-column-session (format nil "a;b~%long;c~%") "") 0 2))
  ;; a colon, as set
  (let ((tuatara-user:*csv-separator* #\:))
    (is equal '("a:    b" "long: c") (subseq (csv-column-session (format nil "a:b~%long:c~%") "") 0 2))))

(define-modal-test (csv-column steady-widths)
  ;; narrow lines first, a wide one further down: once it has been seen the columns stay as wide
  (let ((text (format nil "~{~a~%~}" (append (loop for i below 3000 collect "a,b") (list "wide,c")))))
    (is equal "a, b" (first (csv-column-session text "")))
    ;; at the end of the text, where point's place is asked for past it
    (true (member "wide, c" (csv-column-session text "M->") :test (function equal)))
    (is equal "a,    b" (first (csv-column-session text (list "M->" :tick "M-<"))))
    ;; turned off and on again: measured afresh
    (is equal "a, b" (first (csv-column-session text (list "M->" :tick "M-<" :tick
                                                           (typed "csv-column-mode" "csv-column-mode")))))))

(define-modal-test (csv-column cut-field)
  ;; a field wider than the limit: cut a column short of it, the sign in that column, the rest in the text
  (let ((tuatara-user:*csv-column-limit* 6)
        (text (format nil "abcdefghij,x~%a,y~%")))
    (multiple-value-bind (rows cursor shown) (csv-column-session text "")
      (declare (ignore cursor))
      (is equal '("abcde…, x" "a,      y") (subseq rows 0 2))
      (is string= text shown))))

(define-modal-test (csv-column point-in-the-text)
  ;; l walks the text: the separator, then the next field's first character where its column begins
  (let ((text (format nil "id,name~%1,x~%")))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "l l")
      (declare (ignore rows shown))
      (is = 2 point)
      (is equal '(0 . 2) cursor))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "l l l")
      (declare (ignore rows shown))
      (is = 3 point)
      (is equal '(0 . 4) cursor))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "j l l")
      (declare (ignore rows shown))
      (is = 10 point)
      (is equal '(1 . 4) cursor))))

(define-modal-test (csv-column edits)
  ;; typed into a field: the text changes, the columns widen with it
  (let ((text (format nil "a,b~%cc,d~%")))
    (multiple-value-bind (rows cursor shown) (csv-column-session text "i x x x C-g")
      (declare (ignore cursor))
      (is string= (format nil "xxxa,b~%cc,d~%") shown)
      (is equal '("xxxa, b" "cc,   d") (subseq rows 0 2)))
    ;; made narrower: the columns stay as wide
    (multiple-value-bind (rows cursor shown) (csv-column-session text "j d")
      (declare (ignore cursor))
      (is string= (format nil "a,b~%c,d~%") shown)
      (is equal '("a,  b" "c,  d") (subseq rows 0 2)))))

(define-test (csv-column replacements-counted-when-scrolled)
  ;; the text shown in place of a stretch counts among the columns a row scrolled sideways leaves out
  (let ((rope (tuatara.text:string->rope "abcdef")))
    (flet ((shown (hscroll)
             (coerce (tuatara.display:row-string
                      (aref (tuatara.display:layout rope 0 20 1 :hscroll hscroll :hidden (list (list 1 2 "XYZW" nil)))
                            0))
                     'string)))
      (is string= "aXYZWcdef" (shown 0))
      (is string= "ZWcdef" (shown 3))
      (is string= "cdef" (shown 5))
      (is string= "def" (shown 6))))
  ;; two in a row, the second beginning where the first ends: both shown
  (is string= "aXYd" (coerce (tuatara.display:row-string
                              (aref (tuatara.display:layout (tuatara.text:string->rope "abcd") 0 20 1
                                                            :hidden (list (list 1 2 "X" nil) (list 2 3 "Y" nil)))
                                    0))
                             'string)))

(defun csv-column-lines (count line &optional last)
  "COUNT lines of LINE, then LAST when given, each ended by a newline."
  (format nil "~{~a~%~}" (append (loop repeat count collect line) (and last (list last)))))

(define-modal-test (csv-column straight-moves-read-once)
  ;; C-n and C-f down and along the text are answered from the window's reading, never read again
  (let ((text (csv-column-lines 3000 "alpha,beta,gamma,delta,epsilon,zeta,eta,theta")))
    (dolist (key '("C-n" "C-f"))
      (true (< (nth-value 1 (counting-calls (tuatara.defaults::csv-column-measure)
                              (csv-column-session text (loop repeat 40 collect key) :width 160 :height 50)))
               6)
            "~a" key))))

(define-modal-test (csv-column window-asks-for-its-lines)
  ;; a window cutting its lines asks for no more than the lines it can show; one wrapping them, as far as it reaches
  (let ((asked '()))
    (with-test-directory (dir)
      (let ((path (namestring (merge-pathnames "w.csv" dir))))
        (alexandria:write-string-into-file (csv-column-lines 3000 "a,b") path)
        (let ((tuatara-user:*global-csv-column-mode* t))
          (multiple-value-bind (f editor) (run-keys "" :file path :width 60 :height 8)
            (declare (ignore f))
            (let ((buffer (session-buffer editor)))
              (sb-int:encapsulate 'tuatara.defaults::csv-column-replacements 'asked
                                  (lambda (original buffer start end)
                                    (push (list start end) asked)
                                    (funcall original buffer start end)))
              (unwind-protect
                   (progn (tuatara.display::window-hidden buffer 0 60 6 nil nil)
                          (is equal '((0 28)) asked)
                          (setf asked '())
                          (tuatara.display::window-hidden buffer 0 60 6 nil t)
                          (is equal (list (list 0 (* 8 60 6))) asked))
                (sb-int:unencapsulate 'tuatara.defaults::csv-column-replacements 'asked)))))))))

(define-modal-test (csv-column header-alone-measured)
  ;; with the header kept at the top, its own record is measured, not the records after it
  (let ((text (csv-column-lines 1000 "1,2" "wideword,c")))
    (is equal "a, b" (first (csv-column-session (format nil "a,b~%~a" text) "C-x / L")))))

(define-modal-test (csv-column cut-tail-point)
  ;; point in the hidden rest of a cut field: the cursor on the ellipsis standing for it
  (let ((tuatara-user:*csv-column-limit* 6))
    (multiple-value-bind (rows cursor shown point) (csv-column-session (format nil "abcdefghij,x~%a,y~%")
                                                                       "l l l l l l l")
      (declare (ignore shown))
      (is equal "abcde…, x" (first rows))
      (is = 7 point)
      (is equal '(0 . 5) cursor))))

(define-modal-test (csv-column filtered-lines-aligned)
  ;; a filter leaves lines apart: a wide field on a later one widens the columns of those above it too
  (let ((rows (csv-column-session (format nil "a,b~%zz,1~%zz,2~%wideword,c~%")
                                  "C-x / h RET z z RET")))
    ;; the hidden lines' sign after the first
    (is equal '("a,        b..." "wideword, c") (subseq rows 0 2))))

(define-modal-test (csv-column filtered-stretches-asked-again)
  ;; measured afresh, the later stretch widening the column: the first stretch's separator padded to it as well
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "f.csv" dir)))
          (tuatara-user:*global-csv-column-mode* t)
          (tuatara-user:*csv-column-hide-separator* nil))
      (alexandria:write-string-into-file (format nil "a,b~%zz,1~%zz,2~%wideword,c~%") path)
      (multiple-value-bind (f editor) (run-keys "C-x / h RET z z RET" :file path :width 60 :height 8)
        (declare (ignore f))
        (let ((buffer (session-buffer editor)))
          (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::csv-column-state) nil)
          (is equal ",        " (third (find 1 (tuatara.display::window-hidden buffer 0 60 6) :key #'first))))))))

(define-modal-test (csv-column two-windows-aligned)
  ;; the lower window shows a wide field the upper does not: both set in the same columns at once
  (let ((rows (csv-column-session (csv-column-lines 300 "a,b" "wide,c") "C-x 2 C-x o M->" :height 16)))
    (is equal "a,    b" (first rows))))

(define-modal-test (csv-column header-line-padded)
  ;; the header kept at the top is set in the columns of the rows under it
  (let ((rows (csv-column-session (format nil "id,name~%~a" (csv-column-lines 40 "1,Alice")) "C-x / L M->"
                                  :height 10)))
    (is equal "id, name" (first rows))
    (is equal "1,  Alice" (second rows))))

(define-modal-test (csv-column carriage-returns)
  ;; lines ended by a carriage return and a newline
  (is equal '("id, name" "1,  Alice")
      (subseq (csv-column-session (format nil "id,name~c~%1,Alice~c~%" #\Return #\Return) "") 0 2)))

(define-modal-test (csv-column revert-measures-afresh)
  ;; the file read again: its columns measured afresh
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "r.csv" dir)))
          (tuatara-user:*global-csv-column-mode* t)
          (tuatara-user:*csv-column-hide-separator* nil))
      (alexandria:write-string-into-file (csv-column-lines 3000 "a,b" "wide,c") path)
      (flet ((wait () (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*) do (sleep 0.01))))
        (let ((f (run-keys (list "M->" :tick "M-<" :tick
                                 (lambda () (alexandria:write-string-into-file (csv-column-lines 3000 "a,b" "wido,c")
                                                                               path :if-exists :supersede))
                                 (typed "revert-buffer") #'wait :tick :tick)
                           :file path :width 60 :height 8)))
          (is equal "a, b" (tuatara.frontend.fake:fake-screen-line f 0)))))))

(define-modal-test (csv-column sideways)
  ;; scrolled sideways in a window narrower than a record: the cursor always on the character at point
  (let ((text (format nil "aaaa,bbbb,cccc,dddd,eeee,ffff,gggg~%a,b,c,d,e,f,g~%")))
    (dolist (count '(12 25 33))
      (multiple-value-bind (rows cursor shown point) (csv-column-session text (loop repeat count collect "l")
                                                                         :width 20)
        (declare (ignore shown))
        (let ((row (nth (car cursor) rows)))
          (true (< (cdr cursor) (length row)) "~a" count)
          (is char= (char text point) (char row (cdr cursor)) "~a" count))))
    ;; the end of the line, then back to its start
    (multiple-value-bind (rows cursor) (csv-column-session text "C-e" :width 20)
      (is char= #\g (char (first rows) (1- (cdr cursor)))))
    (is eql 0 (search "aaaa, bbbb, cccc," (first (csv-column-session text "C-e C-a" :width 20))))))

(define-modal-test (csv-column off-keeps-layouts)
  ;; switched off, the buffer shows nothing in place of its text: its windows keep their layouts
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "o.csv" dir))))
      (alexandria:write-string-into-file (format nil "a,b~%") path)
      (dolist (on '(nil t))
        (let ((tuatara-user:*global-csv-column-mode* on))
          (multiple-value-bind (f editor) (run-keys "" :file path :width 60 :height 8)
            (declare (ignore f))
            (is eq on (tuatara.display:buffer-replacements-p (session-buffer editor)))))))))
;; a wide numeric TSV with the header kept at the top: the window and the header row stay kept, read once
(define-modal-test (csv-column wide-window-and-header-kept)
  (let* ((line (format nil "~{~a~^~c~}" (loop repeat 1000 collect 1 collect #\Tab)))
         (header (format nil "~{c~a~^~c~}" (loop for i below 1000 collect i collect #\Tab)))
         (text (format nil "~a~%~a" header (csv-column-lines 100 line)))
         (counting nil)
         (calls 0))
    (sb-int:encapsulate 'tuatara.defaults::csv-column-measure 'wide
                        (lambda (original &rest arguments)
                          (when counting (incf calls))
                          (apply original arguments)))
    (unwind-protect
         (csv-column-session text (list "C-x / L" "C-v" :tick (lambda () (setf counting t)) "C-n" :tick "C-n" :tick)
                             :name "wide.tsv" :width 200 :height 60)
      (sb-int:unencapsulate 'tuatara.defaults::csv-column-measure 'wide))
    (is = 0 calls)))

(define-modal-test (csv-column header-measure-bounded)
  ;; a header whose quote is never closed: no more than its own reach read for it
  (let ((spans '()))
    (sb-int:encapsulate 'tuatara.defaults::csv-column-measure 'header
                        (lambda (original state buffer from stop limit &rest keys &key one)
                          (when one (push (- stop from) spans))
                          (apply original state buffer from stop limit keys)))
    (unwind-protect
         (csv-column-session (format nil "\"a,b~%~a" (csv-column-lines 20000 "1,2")) "C-x / L")
      (sb-int:unencapsulate 'tuatara.defaults::csv-column-measure 'header))
    (true spans)
    (true (every (lambda (span) (<= span 65536)) spans) "~a" spans)))

(define-test (csv-column long-record-read-once)
  ;; a record longer than is read of one: a stretch reaching past that is read once, then held; one wholly past it is
  ;; given nothing, and nothing is read; the record after it is read as any
  (let* ((reach tuatara.defaults::+csv-column-reach+)
         (line (format nil "~v@{~a~:*~}" (floor (* 2 reach) 10) "abcdefghi,"))
         (buffer (tuatara.buffer:make-buffer "long.csv" :text (format nil "~a~%a,b~%" line)))
         (past (+ 2 (length line))))
    (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::csv-mode)
    (flet ((reads (start end)
             (nth-value 1 (counting-calls (tuatara.defaults::csv-column-measure)
                            (tuatara.defaults::csv-column-replacements buffer start end)))))
      (reads 0 100)
      (let ((first (reads (- reach 100) (+ reach 100))))
        (true (<= first 1) "~a" first))
      (is = 0 (reads (- reach 100) (+ reach 100)))
      (is = 0 (reads (- reach 50) (+ reach 200)))
      (is = 0 (reads (+ reach 5000) (+ reach 5400)))
      (is eq '() (tuatara.defaults::csv-column-replacements buffer (+ reach 5000) (+ reach 5400)))
      (is = 1 (reads (1- past) (+ past 2)))
      (true (tuatara.defaults::csv-column-replacements buffer (1- past) (+ past 2))))))

(define-modal-test (csv-column line-ending-read-again)
  ;; the line ending changed, the text as it was: read again, not answered from the reading before
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "e.csv" dir)))
          (tuatara-user:*global-csv-column-mode* t))
      (alexandria:write-string-into-file (format nil "a,b~c~%cc,d~c~%" #\Return #\Return) path)
      (multiple-value-bind (f editor) (run-keys "" :file path :width 60 :height 8)
        (declare (ignore f))
        (let ((buffer (session-buffer editor)))
          (tuatara.defaults::csv-column-replacements buffer 0 12)
          (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::csv-column-measure)
                                 (tuatara.defaults::csv-column-replacements buffer 0 12))))
          (setf (tuatara.buffer:buffer-line-ending buffer)
                (if (tuatara.buffer:buffer-crlf-p buffer) :lf :crlf))
          (is = 1 (nth-value 1 (counting-calls (tuatara.defaults::csv-column-measure)
                                 (tuatara.defaults::csv-column-replacements buffer 0 12)))))))))

(define-modal-test (csv-column refused-in-a-safe-visit)
  ;; a CSV opened safely has no major mode: the refusal says so, not that it is no CSV
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "s.csv" dir))))
      (alexandria:write-string-into-file (format nil "a,b~%1,2~%") path)
      (unwind-protect
           (let ((f (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET M-x ~{~a~^ ~} RET" (rimu-typed path)
                                      (map 'list #'string "csv-column-mode"))
                              :width 80)))
             (true (tuatara.frontend.fake:fake-frame-showing f "does not work in a file opened safely"))
             (false (tuatara.frontend.fake:fake-frame-showing f "outside CSV and TSV")))
        (kill-buffers-visiting dir)))))

(define-modal-test (csv-column widen-column)
  ;; the column at point shown whole, the others as they were; again, cut at the limit once more
  (let ((tuatara-user:*csv-column-limit* 6)
        (text (format nil "abcdefghij,klmnopqrst~%a,y~%")))
    (multiple-value-bind (rows cursor shown) (csv-column-session text "C-c C-w")
      (declare (ignore cursor))
      (is equal '("abcdefghij, klmno…" "a,          y") (subseq rows 0 2))
      (is string= text shown))
    (is equal '("abcde…, klmno…" "a,      y") (subseq (csv-column-session text "C-c C-w C-c C-w") 0 2))
    ;; in the second column: that one alone
    (is equal '("abcde…, klmnopqrst" "a,      y") (subseq (csv-column-session text "j l l C-c C-w") 0 2))
    ;; turned off: nothing to widen, said so
    (let ((tuatara-user:*global-csv-column-mode* nil))
      (with-test-directory (dir)
        (let ((path (namestring (merge-pathnames "n.csv" dir))))
          (alexandria:write-string-into-file text path)
          (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-c C-w" :file path :width 60 :height 8)
                                                          "not set in columns")))))))

(define-modal-test (csv-column widen-header-whole)
  ;; the header kept at the top: its field in the column shown whole measured whole too
  (let ((tuatara-user:*csv-column-limit* 6))
    (is equal "a-long-name, b"
        (first (csv-column-session (format nil "a-long-name,b~%~a" (csv-column-lines 40 "1,2")) "C-x / L C-c C-w")))))

(define-modal-test (csv-column widen-dropped)
  ;; the mode turned off and on again, or the file reverted: the column cut at the limit again
  (let ((tuatara-user:*csv-column-limit* 6)
        (text (format nil "abcdefghij,x~%a,y~%")))
    (is equal "abcdefghij, x" (first (csv-column-session text "C-c C-w")))
    (is equal "abcde…, x"
        (first (csv-column-session text (list "C-c C-w" :tick (typed "csv-column-mode" "csv-column-mode")))))
    (with-test-directory (dir)
      (let ((path (namestring (merge-pathnames "w.csv" dir)))
            (tuatara-user:*global-csv-column-mode* t)
            (tuatara-user:*csv-column-hide-separator* nil))
        (alexandria:write-string-into-file text path)
        (flet ((wait () (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*) do (sleep 0.01))))
          (let ((f (run-keys (list "C-c C-w" :tick
                                   (lambda () (alexandria:write-string-into-file (format nil "abcdefghiJ,x~%a,y~%")
                                                                                 path :if-exists :supersede))
                                   (typed "revert-buffer") #'wait :tick :tick)
                             :file path :width 60 :height 8)))
            (is equal "abcde…, x" (tuatara.frontend.fake:fake-screen-line f 0))))))))

(define-modal-test (csv-column widen-reads-the-window-alone)
  ;; a column shown whole on a file ten times longer: the octets read for its window the same
  (flet ((octets-read (lines)
           (let ((read 0))
             (sb-int:encapsulate 'tuatara.defaults::csv-column-measure 'octets
                                 (lambda (original state buffer from stop limit &rest keys)
                                   (incf read (- stop from))
                                   (apply original state buffer from stop limit keys)))
             (let ((rows (unwind-protect
                              (csv-column-session
                               (csv-column-lines lines "2026-12-15,The quick brown fox jumps over the lazy dog.,x")
                               (list "l l l l l l l l l l l l C-c C-w" :tick "M->" :tick "M-<" :tick "C-n C-n")
                               :width 100 :height 20)
                           (sb-int:unencapsulate 'tuatara.defaults::csv-column-measure 'octets))))
               ;; shown whole
               (is equal "2026-12-15, The quick brown fox jumps over the lazy dog., x" (first rows))
               read))))
    (let ((small (octets-read 3000))
          (large (octets-read 30000)))
      (true (plusp small))
      (is = small large))))

(define-modal-test (csv-column separator-hidden)
  ;; each separator a blank, as column -t prints the file; the text as written, quotes shown
  (true tuatara-user:*csv-column-hide-separator*)
  (let ((text (format nil "id,name,price~%1,Alice,3.5~%22,Bo,10~%\"x, y\",z,1~%")))
    (multiple-value-bind (rows cursor shown) (csv-column-session text "" :hide t)
      (declare (ignore cursor))
      (is equal '("id      name   price" "1       Alice  3.5" "22      Bo     10" "\"x, y\"  z      1")
          (subseq rows 0 4))
      (is string= text shown)))
  ;; a tab, a blank either way
  (is equal '("a    bb" "ccc  d") (subseq (csv-column-session (format nil "a~cbb~%ccc~cd~%" #\Tab #\Tab) ""
                                                             :name "data.tsv" :hide t)
                                         0 2))
  ;; the setting turned off: the separators shown again
  (is equal "id, name"
      (first (csv-column-session (format nil "id,name~%1,x~%")
                                 (list :tick (lambda () (setf tuatara-user:*csv-column-hide-separator* nil)) :tick)
                                 :hide t))))

(define-modal-test (csv-column point-on-hidden-separator)
  ;; point on a separator shown as a blank: the cursor on that blank, the separator still in the text
  (let ((text (format nil "id,name~%1,x~%")))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "l l" :hide t)
      (is = 2 point)
      (is equal '(0 . 2) cursor)
      (is equal "id  name" (first rows))
      (is char= #\Space (char (first rows) (cdr cursor)))
      (is char= #\, (char shown point)))
    ;; deleted there, the separator goes from the text
    (multiple-value-bind (rows cursor shown) (csv-column-session text "l l d" :hide t)
      (declare (ignore cursor))
      (is string= (format nil "idname~%1,x~%") shown)
      (is equal '("idname" "1       x") (subseq rows 0 2)))))

(define-modal-test (csv-column search-through-hidden-separator)
  ;; search sees the separators shown as blanks: a match across one, and one on it alone
  (let ((text (format nil "id,name~%1,x~%")))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "C-s d , n RET" :hide t)
      (declare (ignore rows shown))
      (is = 4 point)
      (is equal '(0 . 5) cursor))
    (multiple-value-bind (rows cursor shown point) (csv-column-session text "j C-s , RET" :hide t)
      (declare (ignore shown))
      (is = 10 point)
      (is equal '(1 . 4) cursor)
      (is equal "1   x" (second rows)))))

(define-test (csv-column wide-blanks-kept)
  ;; the blanks after a separator in a wide column are made once, however many blanks they are
  (let ((state (tuatara.defaults::make-csv-column-state 0 44)))
    (dolist (pad '(3 100 4000))
      (let ((first (tuatara.defaults::csv-column-blanks state pad "")))
        (is = pad (length first))
        (is eq first (tuatara.defaults::csv-column-blanks state pad "") "~d blanks" pad)))
    ;; another mark: made afresh
    (is string= ",   " (tuatara.defaults::csv-column-blanks state 3 ","))))

(define-test (csv-column wide-blanks-bounded)
  ;; blanks of every length up to a column shown whole: what is kept grows with the most blanks, not their sum
  (let ((state (tuatara.defaults::make-csv-column-state 0 44)))
    (is equal '() (loop for pad from 1 to 4096
                        for text = (tuatara.defaults::csv-column-blanks state pad ",")
                        unless (and (= (1+ pad) (length text)) (char= #\, (char text 0))
                                    (= pad (count #\Space text)))
                          collect pad))
    ;; the characters kept: each text's own, or once those of the text it is a piece of
    (let ((held (let ((shared '()))
                  (+ (loop for text across (tuatara.defaults::csv-column-state-blanks state)
                           when text
                             sum (let ((whole (array-displacement text)))
                                   (cond ((null whole) (length text))
                                         ((member whole shared) 0)
                                         (t (push whole shared) (length whole)))))))))
      (true (<= held (* 2 4097)) "~:d characters kept" held))))

(define-modal-test (csv-column widen-separator-hidden)
  ;; the separators shown as blanks: the column shown whole and cut again, padded the same way
  (let ((tuatara-user:*csv-column-limit* 6)
        (text (format nil "abcdefghij,klmnopqrst~%a,y~%")))
    (is equal '("abcde…  klmno…" "a       y") (subseq (csv-column-session text "" :hide t) 0 2))
    (is equal '("abcdefghij  klmno…" "a           y") (subseq (csv-column-session text "C-c C-w" :hide t) 0 2))
    (is equal '("abcde…  klmno…" "a       y") (subseq (csv-column-session text "C-c C-w C-c C-w" :hide t) 0 2))))

(define-modal-test (csv-column widen-dropped-with-separator)
  ;; another separator set, then the comma again: the column cut at the limit again
  (let ((tuatara-user:*csv-column-limit* 6)
        (text (format nil "abcdefghij,x~%a,y~%")))
    (is equal "abcde…, x"
        (first (csv-column-session text (list "C-c C-w" :tick "C-c C-s s e m i c o l o n RET" :tick
                                              "C-c C-s c o m m a RET" :tick))))))

(define-modal-test (csv-column widen-cut-at-most)
  ;; a field wider than a column shown whole may be: cut there, the rest an ellipsis
  (let ((text (format nil "~a,x~%a,y~%" (make-string 5000 :initial-element #\z))))
    (with-test-directory (dir)
      (let ((path (namestring (merge-pathnames "c.csv" dir)))
            (tuatara-user:*global-csv-column-mode* t))
        (alexandria:write-string-into-file text path)
        (multiple-value-bind (f editor) (run-keys "C-c C-w" :file path :width 60 :height 8)
          (declare (ignore f))
          (let* ((buffer (session-buffer editor))
                 (state (tuatara.defaults::csv-column-state buffer))
                 (shown (tuatara.defaults::csv-column-replacements buffer 0 (length text))))
            (is = 4096 (aref (tuatara.defaults::csv-column-state-widths state) 0))
            (is equal (list 4095 5000 "…") (subseq (first shown) 0 3))))))))

(define-modal-test (csv-column widen-tsv-and-quotes)
  ;; a TSV, and a record whose quoted fields hold a separator and a line break: the column at point shown whole
  (let ((tuatara-user:*csv-column-limit* 6))
    (is equal '("abcdefghij  x" "a           y")
        (subseq (csv-column-session (format nil "abcdefghij~cx~%a~cy~%" #\Tab #\Tab) "C-c C-w" :name "w.tsv") 0 2))
    ;; point on the third line, in the record begun on the second: its first column
    (is equal '("\"ab,cdefghij\",  x" "\"multi" "linewidefield\", y")
        (subseq (csv-column-session (format nil "\"ab,cdefghij\",x~%\"multi~%linewidefield\",y~%") "j j C-c C-w")
                0 3))))

(defun csv-column-face-columns (spans face)
  "The screen columns of a row that SPANS, its (START END FACE) spans, give
FACE, alone or among others."
  (loop for (start end span-face) in spans
        when (if (listp span-face) (member face span-face) (eq face span-face))
          append (loop for column from start below end collect column)))

(define-modal-test (csv-column faces-across-hidden-separator)
  ;; a selection, a rectangle, two cursors' selections and the search's matches over a separator shown as a blank
  (let ((text (format nil "id,name~%1,xy~%")))
    (flet ((spans (keys row)
             (aref (tuatara.frontend.fake:fake-spans (nth-value 4 (csv-column-session text keys :hide t))) row)))
      ;; v from i to n: the blanks standing for the separator selected too
      (is equal '(0 1 2 3 4) (csv-column-face-columns (spans "v l l l l" 0) :region))
      ;; a rectangle over both rows, the column at point in it: i to a, 1 to y
      (is equal '(0 1 2 3 4 5) (csv-column-face-columns (spans "m v j l l l l" 0) :region))
      (is equal '(0 1 2 3 4 5) (csv-column-face-columns (spans "m v j l l l l" 1) :region))
      ;; a cursor added below: each row's selection over its separator
      (let ((keys "t v l l l l"))
        (is equal '(0 1 2 3 4) (append (csv-column-face-columns (spans keys 0) :region)
                                       (csv-column-face-columns (spans keys 0) :region-secondary)))
        (is equal '(0 1 2 3 4 5) (append (csv-column-face-columns (spans keys 1) :region)
                                         (csv-column-face-columns (spans keys 1) :region-secondary))))
      ;; a search for the comma: its match on the separator's blanks, the current one and the other
      (is equal '(2 3) (csv-column-face-columns (spans "C-s , RET" 0) :search-current))
      (is equal '(1 2 3) (csv-column-face-columns (spans "C-s , RET" 1) :search-other)))))

(define-test (csv-column starts-kept-while-no-width-changes)
  ;; where the columns begin is worked out again when a width has grown or a column was added, not for each stretch
  (let* ((state (tuatara.defaults::make-csv-column-state 0 44))
         (widths (tuatara.defaults::csv-column-state-widths state))
         (starts (progn (vector-push-extend 3 widths) (vector-push-extend 4 widths)
                        (tuatara.defaults::csv-column-starts state)))
         (gap tuatara.defaults::+csv-column-gap+))
    (is equal (list 0 (+ 3 gap)) (coerce starts 'list))
    ;; kept: what is there stays, though it is put out of step here
    (setf (aref starts 1) 99)
    (is = 99 (aref (tuatara.defaults::csv-column-starts state) 1))
    (vector-push-extend 0 widths)
    (is equal (list 0 (+ 3 gap) (+ 7 gap gap)) (coerce (tuatara.defaults::csv-column-starts state) 'list))
    (setf (aref widths 0) 5)
    (incf (tuatara.defaults::csv-column-state-stamp state))
    (is = (+ 5 gap) (aref (tuatara.defaults::csv-column-starts state) 1))))
