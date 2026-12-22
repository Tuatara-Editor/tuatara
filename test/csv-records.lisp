;;;; test/csv-records.lisp --- A CSV read where its text is kept: records over lines, fields, the header, the separator.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test csv-records
  :description "CSV records and fields read from the text where it is kept, nothing copied: record ends and
starts against a scan of the string, colouring without copying rows, record starts kept over edits, a
field read no further than asked, a quoted header over lines, the separator read as a filter matches.")

(defun csv-test-text (records)
  "RECORDS records of CSV, some fields quoted, some quotes doubled, some with
line breaks inside, the same each time."
  (let ((*random-state* (sb-ext:seed-random-state 360)))
    (with-output-to-string (o)
      (dotimes (i records)
        (dotimes (k (1+ (random 5)))
          (when (plusp k) (write-char #\, o))
          (case (random 6)
            (0 (format o "\"a,~d\"" i))
            (1 (format o "\"line~%break\""))
            (2 (format o "\"say \"\"hi\"\"\""))
            (t (format o "v~d" (random 1000)))))
        (terpri o)))))

(defun string-record-end (text start)
  "Where the record of TEXT from START ends, read from the string: the first
newline outside double quotes, or the end."
  (let ((quoted nil))
    (loop for i from start below (length text)
          do (case (char text i)
               (#\" (setf quoted (not quoted)))
               (#\Newline (unless quoted (return-from string-record-end i)))))
    (length text)))

(define-test (csv-records field-values-unquoted)
  ;; a quoted value without its quotes, a doubled quote inside read as one
  (flet ((value (text) (tuatara.defaults::csv-field-value text 0 (length text))))
    (is string= "plain" (value "plain"))
    (is string= "a b" (value (format nil "\"a b\"~c" #\Return)))
    (is string= "say \"hi\"" (value "\"say \"\"hi\"\"\""))
    (is string= "\"" (value "\"\"\"\""))
    (is string= "" (value "\"\""))))

(define-test (csv-records field-read-as-written-spaces-and-all)
  ;; spaces about a field are part of it, as RFC 4180 has them, and a quote after a space is a plain character;
  ;; filters, sorting and the header read the same
  (flet ((value (text) (tuatara.defaults::csv-field-value text 0 (length text))))
    (is string= " plain " (value " plain "))
    (is string= " \"a b\" " (value " \"a b\" ")))
  (let ((buffer (tuatara.buffer:make-buffer "spaces.csv" :text (format nil "id, name~%1, b~%"))))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::csv-mode)
           (is equal '("id" " name") (tuatara.defaults::csv-header-names buffer))
           (let ((seen '()))
             (funcall (tuatara.defaults::record-fields-each
                       (tuatara.defaults::mode-record-fields (tuatara.modes:buffer-major-mode buffer) buffer))
                      "1, b" 4 1 (lambda (text start end) (push (subseq text start end) seen)))
             (is equal '(" b") seen)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (csv-records ends-and-starts-agree)
  ;; every record's end and start, read where the text is kept, as a scan of the string has them
  (let* ((text (csv-test-text 400))
         (rope (tuatara.text:string->rope text)))
    (loop for start = 0 then (1+ end)
          for end = (string-record-end text start)
          while (< start (length text))
          do (is = end (tuatara.defaults::csv-record-end rope start))
             ;; each line of the record: its record starts where the record does
             (loop for line = start then (1+ (position #\Newline text :start line))
                   while (< line end)
                   do (is = start (tuatara.defaults::rope-record-start rope line))))))

(define-test (csv-records quote-opens-at-a-field-start-with-a-delimiter)
  ;; told the delimiter, a quote opens a field only where one begins, two in one are one quote,
  ;; and the quote may be another octet
  (let* ((text (csv-test-text 400))
         (rope (tuatara.text:string->rope text)))
    (loop for start = 0 then (1+ end)
          for end = (string-record-end text start)
          while (< start (length text))
          do (is = end (tuatara.defaults::csv-record-end rope start :delimiter 44))
             (is = start (tuatara.defaults::rope-record-start rope start :delimiter 44))))
  (let ((rope (tuatara.text:string->rope (format nil "a,5\" pipe~%b,c~%\"x~%y\",\"say \"\"~%\"\"\"~%"))))
    ;; the stray quote in 5" opens nothing
    (is = 9 (tuatara.defaults::csv-record-end rope 0 :delimiter 44))
    (is = 10 (tuatara.defaults::rope-record-start rope 10 :delimiter 44))
    ;; a quoted field over a line end, then one whose doubled quotes stand before line ends
    (is = 31 (tuatara.defaults::csv-record-end rope 14 :delimiter 44))
    (is = 14 (tuatara.defaults::rope-record-start rope 17 :delimiter 44))
    (is = 14 (tuatara.defaults::rope-record-start rope 28 :delimiter 44)))
  (let ((rope (tuatara.text:string->rope (format nil "'a~%b';c~%d~%"))))
    (is = 7 (tuatara.defaults::csv-record-end rope 0 :quote 39 :delimiter 59))
    (is = 0 (tuatara.defaults::rope-record-start rope 3 :quote 39 :delimiter 59))))

(defun least-bytes (function &optional (times 100))
  "The least of three runs' octets consed by calling FUNCTION TIMES times, a call's share."
  (loop repeat 3
        minimize (let ((before (bytes-consed)))
                   (dotimes (i times) (funcall function))
                   (/ (- (bytes-consed) before) times))))

(define-test (csv-records rows-coloured-without-copying)
  ;; a long row of few fields is coloured from the text where it is kept: what is made is its colours alone
  (let* ((row (format nil
                      "~a,~a,\"~a\",~a~%"
                      (make-string 600 :initial-element #\a)
                      (make-string 600 :initial-element #\b)
                      (make-string 600 :initial-element #\c) (make-string 400 :initial-element #\d)))
         (rope (tuatara.text:string->rope row))
         (end (1- (length row))))
    (true (< (least-bytes (lambda () (tuatara.defaults::csv-scan rope 0 end 44 0 nil))) 1000))
    (true (< (least-bytes (lambda () (tuatara.defaults::csv-sparse-scan rope 0 end 44 nil))) 1000))
    (true (< (least-bytes (lambda () (tuatara.defaults::csv-record-end rope 0))) 200))))

(define-test (csv-records colouring-cost-per-row)
  ;; colouring a window of records costs the same for each row, however many rows it shows
  (flet ((per-row (n)
           (let ((text (with-output-to-string (o)
                         (dotimes (i n) (format o "~{~d~^,~}~%" (loop for j below 30 collect j))))))
             (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET" :text text :width 120 :height (+ n 3))
               (declare (ignore f))
               (let* ((window (tuatara.command:editor-window editor))
                      (buffer (tuatara.display:window-buffer window))
                      (rows (tuatara.display:window-rows window))
                      (mode (tuatara.modes:buffer-major-mode buffer)))
                 (true (<= n (length rows)))
                 (/ (least-seconds (lambda ()
                                     (dotimes (i 5)
                                       ;; the colours kept from the call before forgotten
                                       (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::csv-colours) nil)
                                       (tuatara.defaults::mode-syntax-highlights mode buffer rows))))
                    n))))))
    (let ((few (per-row 100)) (many (per-row 1000)))
      (true (< many (+ 0.00001 (* 3 few))) "~,2fµs a row of 100, ~,2fµs a row of 1,000" (* 1e6 few) (* 1e6 many)))))

(define-test (csv-records starts-kept-over-edits)
  ;; the record starts found are kept for the text before an edit: finding a record near
  ;; one found before reads a little, not the megabyte back, after typing further on
  (let* ((text (with-output-to-string (o) (dotimes (i 200000) (format o "~d,\"x~%y\",z~%" i))))
         (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "csv") :text text))
         (line (tuatara.buffer:buffer-line-start buffer (floor (length text) 2))))
    (unwind-protect
         (let ((fresh (least-seconds (lambda ()
                                       (setf (tuatara.buffer:buffer-local buffer
                                                                          'tuatara.defaults::csv-record-start) nil)
                                       (dotimes (i 10)
                                         (setf (tuatara.buffer:buffer-local buffer
                                                                            'tuatara.defaults::csv-record-start) nil)
                                         (tuatara.defaults::csv-record-start buffer line)))))
               (after-edit (least-seconds (lambda ()
                                            (dotimes (i 10)
                                              (tuatara.buffer:buffer-insert buffer
                                                                            (tuatara.buffer:buffer-size buffer)
                                                                            "w")
                                              (tuatara.defaults::csv-record-start buffer line))))))
           (is = (tuatara.defaults::rope-record-start (tuatara.buffer:buffer-text buffer) line)
               (tuatara.defaults::csv-record-start buffer line))
           (true (< after-edit (+ 0.002 (/ fresh 5))) "~,4fs after edits, ~,4fs from nothing kept" after-edit fresh))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (csv-records field-read-no-further)
  ;; a field near the start of a long record is found without reading the rest
  (let* ((text (format nil "~{~a~^,~}" (loop for i below 256 collect (make-string 40 :initial-element #\v))))
         (length (length text)))
    (is equal (list 41 81) (multiple-value-list (tuatara.defaults::csv-field-bounds text 0 length 44 1)))
    (is equal (list nil 256) (multiple-value-list (tuatara.defaults::csv-field-bounds text 0 length 44 300)))
    (let ((near (least-seconds (lambda () (dotimes (i 2000) (tuatara.defaults::csv-field-bounds text 0 length 44 1)))))
          (far (least-seconds (lambda ()
                                (dotimes (i 2000) (tuatara.defaults::csv-field-bounds text 0 length 44 255))))))
      (true (< near (+ 0.001 (/ far 10))) "~,4fs for field 1, ~,4fs for field 255" near far))))

(define-test (csv-records header-over-lines)
  ;; a header whose quoted name holds a line break is one record: its names whole, the
  ;; records after it
  (let* ((text (format nil "\"bird~%name\",place~%kiwi,Akaroa~%tui,Raglan~%"))
         (rope (tuatara.text:string->rope text)))
    (is = (search "kiwi" text) (tuatara.defaults::records-start rope 1 #'tuatara.defaults::csv-record-end))
    (with-records (f buffer path) ('() :text text)
      (is equal (list (format nil "bird~%name") "place") (tuatara.defaults::csv-header-names buffer)))
    (with-records (f buffer path) ('("C-x / s t u i RET") :text text)
      (is equal (list "\"bird" "name\",place" "tui,Raglan") (records-shown buffer)))))

(define-test (csv-records header-kept-over-edits-below)
  ;; the names of the columns are read once: an edit below the header keeps them, one in it
  ;; or a new separator reads them again
  (with-records (f buffer path) ('() :text (format nil "name,place~%kiwi,Akaroa~%"))
    (let ((reads 0))
      (is string= "place" (tuatara.defaults::csv-header-name buffer 1))
      (sb-int:encapsulate 'tuatara.defaults::csv-header-names 'reads
                          (lambda (fn buffer) (incf reads) (funcall fn buffer)))
      (unwind-protect
           (progn
             (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) "tui,Raglan")
             (is string= "place" (tuatara.defaults::csv-header-name buffer 1))
             (is = 0 reads)
             (tuatara.buffer:buffer-insert buffer 4 "s")
             (is string= "names" (tuatara.defaults::csv-header-name buffer 0))
             (is = 1 reads)
             (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) 59)
             (is string= "names,place" (tuatara.defaults::csv-header-name buffer 0))
             (is = 2 reads))
        (sb-int:unencapsulate 'tuatara.defaults::csv-header-names 'reads)))))

(define-test (csv-records separator-read-as-matched)
  ;; a filter by a column kept before the separator is changed cuts records by the new one
  (with-records (f buffer path) ('() :text (format nil "a;b~%1;x~%2;y~%"))
    (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) 44)
    (let ((fields (tuatara.defaults::mode-record-fields (tuatara.modes:buffer-major-mode buffer) buffer)))
      (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) 59)
      (is string= "x" (tuatara.defaults::record-field-value fields "1;x" 1)))))

(define-test (csv-records sorted-by-a-column)
  ;; sort-fields in a file of records asks for the column and sorts whole records, a
  ;; quoted line break and all, the header staying first
  (is string= (format nil "NAME,CITY~%Amy,Auckland~%Bob,Nelson~%Zed,\"Nelson~%North\"~%")
      (list-records-after "C-x h M-x s o r t - f i e l d s RET C I T Y RET"
                          (format nil "NAME,CITY~%Zed,\"Nelson~%North\"~%Amy,Auckland~%Bob,Nelson~%")))
  (is string= (format nil "N,V~%a,9~%b,10~%c,\"100\"~%")
      (list-records-after "C-x h M-x s o r t - n u m e r i c - f i e l d s RET 2 RET"
                          (format nil "N,V~%b,10~%c,\"100\"~%a,9~%")))
  (is string= (format nil "N,V~%c,\"100\"~%b,10~%a,9~%")
      (list-records-after "C-x h M-x s o r t - n u m e r i c - f i e l d s - r e v e r s e RET V RET"
                          (format nil "N,V~%b,10~%c,\"100\"~%a,9~%")))
  ;; a count names the field elsewhere: in a file of records it turns nothing round
  (is string= (format nil "N,V~%a,9~%b,10~%c,\"100\"~%")
      (list-records-after "C-x h C-u 2 M-x s o r t - n u m e r i c - f i e l d s RET V RET"
                          (format nil "N,V~%b,10~%c,\"100\"~%a,9~%")))
  ;; elsewhere the fields are apart by blanks, from 1
  (is string= (lines-text "x 1" "y 2") (sorted-text "M-x s o r t - f i e l d s RET" (lines-text "y 2" "x 1"))))

(define-test (csv-records sorted-by-a-field-a-line-each)
  ;; a file of records a line each, a password file or the hosts file, sorts by its named field
  (is string= (format nil "bob:x:2:2::/a:/bin/sh~%amy:x:1:1::/b:/bin/sh~%")
      (list-records-after "C-x h M-x s o r t - f i e l d s RET h o m e RET"
                          (format nil "amy:x:1:1::/b:/bin/sh~%bob:x:2:2::/a:/bin/sh~%")
                          :mode "etc-passwd-generic-mode"))
  (is string= (format nil "10.0.0.2 a~%10.0.0.1 b~%")
      (list-records-after "C-x h M-x s o r t - f i e l d s RET n a m e RET"
                          (format nil "10.0.0.1 b~%10.0.0.2 a~%") :mode "hosts-generic-mode")))

(define-test (csv-records columns-of-one-name)
  ;; each of two columns with one heading can be chosen
  (let ((offered '(("amount" 0 "1") ("amount" 1 "2") ("city" 2 "x"))))
    (dolist (n '(1 2 3))
      (with-functions-replaced ((tuatara.command:completing-read
                                 (lambda (prompt candidates &rest keys)
                                   (declare (ignore prompt keys))
                                   (tuatara.command:candidate-result (nth n candidates)))))
        (is eql (1- n) (values (tuatara.defaults::read-offered-field offered nil "Column: ")))))
    (is eql 0 (tuatara.defaults::answered-field "amount" offered nil))
    (is eql 1 (tuatara.defaults::answered-field "$2" offered nil))))

(define-test (csv-records environment-values)
  ;; a comment right after the equals sign leaves no value; an escaped quote ends none
  (loop for (line value) in '(("KEY=a b # c" "a b") ("KEY= # comment" "") ("KEY=#a" "#a") ("KEY=" "")
                              ("KEY=\"a\\\"b\" # c" "a\\\"b") ("KEY='a\\' b" "a\\") ("export KEY=\"a b\"" "a b"))
        do (is string= value
               (tuatara.defaults::dotenv-each line (length line) 1
                                              (lambda (text start end) (subseq text start end)))
               "~a" line)))

(define-test (csv-records stray-quote-in-a-field)
  ;; a quote inside a field, as in 12" for inches, opens no quoted field: the records after it
  ;; stay apart for filters, the column at point, the fields read and the sparse colours
  (let ((text (format nil "n,x,y~%a,12\" pipe,b~%c,d,e~%")))
    (with-records (f buffer path) ('("C-x / s c RET") :text text)
      (is equal '("n,x,y" "c,d,e") (records-shown buffer)))
    (with-records (f buffer path) ('() :text text)
      (is string= "col 1 n" (tuatara.defaults::csv-column-words buffer (search "c,d" text))))
    (let ((line (format nil "a,12\" pipe,b")))
      (is = 3 (tuatara.defaults::csv-field-spans line 0 (length line) 44
                                                 (make-array 0 :element-type 'fixnum)))
      (is equal '((1 2 :csv-separator) (10 11 :csv-separator))
          (tuatara.defaults::csv-sparse-scan (tuatara.text:string->rope line) 0 (length line) 44 nil)))
    (let ((line (format nil "\"a,\"\"b\"\"\",c")))
      (is = 2 (tuatara.defaults::csv-field-spans line 0 (length line) 44
                                                 (make-array 0 :element-type 'fixnum)))
      (is equal '((0 9 :string) (9 10 :csv-separator))
          (tuatara.defaults::csv-sparse-scan (tuatara.text:string->rope line) 0 (length line) 44 nil)))))

(define-test (csv-records colours-read-once)
  ;; a frame with nothing changed is given the colours of the frame before, not read again;
  ;; an edit reads them afresh
  (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET" :text (format nil "a,b~%c,d~%"))
    (declare (ignore f))
    (let* ((window (tuatara.command:editor-window editor))
           (buffer (tuatara.display:window-buffer window))
           (rows (tuatara.display:window-rows window))
           (mode (tuatara.modes:buffer-major-mode buffer))
           (first (tuatara.defaults::mode-syntax-highlights mode buffer rows)))
      (true (first first))
      (is eq (first first) (first (tuatara.defaults::mode-syntax-highlights mode buffer rows)))
      (tuatara.buffer:buffer-insert buffer 0 "z")
      (isnt eq (first first) (first (tuatara.defaults::mode-syntax-highlights mode buffer rows))))))

(define-test (csv-records colours-kept-for-every-window)
  ;; the colours of each set of rows asked for are kept, as many as two windows on the buffer with their header
  ;; lines ask for in turn: a frame with nothing changed reads none of them again
  (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET" :text (format nil "a,b~%c,d~%e,f~%g,h~%"))
    (declare (ignore f))
    (let* ((window (tuatara.command:editor-window editor))
           (buffer (tuatara.display:window-buffer window))
           (rows (tuatara.display:window-rows window))
           (mode (tuatara.modes:buffer-major-mode buffer))
           (sets (loop for i below 4 collect (subseq rows i (1+ i))))
           (first (mapcar (lambda (set) (first (tuatara.defaults::mode-syntax-highlights mode buffer set))) sets)))
      (true (every #'identity first))
      (true (every #'eq first (mapcar (lambda (set) (first (tuatara.defaults::mode-syntax-highlights mode buffer set)))
                                      sets))))))

(define-test (csv-records separator-after-a-quote-in-a-heading)
  ;; a quote inside a heading is a plain character: it hides no separator after it
  (flet ((detected (line)
           (multiple-value-bind (octet found) (tuatara.defaults::detect-delimiter (tuatara.text:string->rope line))
             (list (code-char octet) found))))
    (is equal '(#\; t) (detected "Size 12\";Price;Qty"))
    (is equal '(#\Tab t) (detected (format nil "a\"b~cc~cd" #\Tab #\Tab)))
    ;; those in a quoted field hide theirs, its quotes doubled or not
    (is equal '(#\; t) (detected "x;\"a,b,c\";y"))
    (is equal '(#\; t) (detected "x;\"a \"\"b,c,d\";y"))
    (is equal '(#\, nil) (detected "\"a;b\""))))

(define-test (csv-records scanned-a-part-at-a-time)
  ;; split anywhere, as a wrapped line is into rows, a record's columns are read as they are whole
  (dolist (line '("12\" pipe,b,c" "\"a \"\"q\"\", b\",c\",\"\",d" "\"x\"\"y\",\"z\""))
    (let* ((rope (tuatara.text:string->rope line)) (size (tuatara.text:rope-octet-length rope)))
      (flet ((end-of (values) (subseq values 1)))
        (loop with whole = (end-of (multiple-value-list (tuatara.defaults::csv-scan rope 0 size 44 0 nil)))
              for split from 0 to size
              do (multiple-value-bind (ranges field quoted closed)
                     (tuatara.defaults::csv-scan rope 0 split 44 0 nil)
                   (declare (ignore ranges))
                   (is equal whole
                       (end-of (multiple-value-list
                                (tuatara.defaults::csv-scan rope split size 44 field quoted :closed closed)))
                       "~a split at ~d" line split)))))))
