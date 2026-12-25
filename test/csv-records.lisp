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

(define-test (csv-records sorted-without-a-header-after-a-mark)
  ;; a byte-order mark stays first, no part of the record that changes places
  (let ((tuatara-user:*csv-header* nil) (mark (code-char #xFEFF)))
    (is string= (format nil "~aAmy,1~%Bob,2~%Zed,3~%" mark)
        (list-records-after "C-x h M-x s o r t - f i e l d s RET 1 RET" (format nil "~aZed,3~%Amy,1~%Bob,2~%" mark)))))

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

(define-test (csv-records lone-return-in-a-crlf-file)
  ;; in a file of carriage returns and newlines, a return no newline follows ends its line alone: work over lines
  ;; writes what comes after it once
  (let ((text (format nil "ab~acd~a~%ef~a~a~%" #\Return #\Return #\Return #\Return)))
    (flet ((after ()
             (session-text
              (nth-value 1 (run-keys-in-turns
                            (list (lambda ()
                                    (let ((b (tuatara.command:current-buffer)))
                                      (tuatara.defaults::rewrite-lines
                                       b 0 (tuatara.buffer:buffer-size b) "Upcasing"
                                       (lambda (text length) (string-upcase (subseq text 0 length)))
                                       (constantly ""))))
                                  "")
                            :text text :crlf t)))))
      (is string= (string-upcase text) (after))
      (is string= (string-upcase text)
          (let ((tuatara.defaults::*rewrite-threshold* 0)) (after))))))

;;; Records rewritten whole (REWRITE-LINES with :ENDS)

(defun picker (state)
  "A function of N giving a number from 0 below N, the same row of them for the same STATE."
  (lambda (n)
    (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
    (mod (ash state -8) n)))

(defun random-csv-text (pick)
  "A CSV text of a header and some records made with PICK (PICKER): fields plain or quoted, quotes doubled, line
breaks of either kind inside; in one of three, quotes and separators anywhere, a quoted field perhaps left open."
  (let ((both (format nil "~c~%" #\Return)) (wild (zerop (funcall pick 3))))
    (with-output-to-string (o)
      (format o "n,v,w~%")
      (dotimes (i (funcall pick 14))
        (if wild
            (dotimes (k (funcall pick 6))
              (write-string (elt (list "a" "bc" "," "\"" "\"\"" ",\"" "\"," (string #\Newline) both (string #\Return))
                                 (funcall pick 10))
                            o))
            (dotimes (k (1+ (funcall pick 3)))
              (when (plusp k) (write-char #\, o))
              (write-string (elt (list "" "a" "k" "z" "\"b,c\"" "\"d\"\"\"" (format nil "\"e~%,\"\"~%f\"")
                                       (format nil "\"g~a\"" both) "\"\"")
                                 (funcall pick 9))
                            o)))
        (unless (and (= i 5) (zerop (funcall pick 4)))
          (write-string (if (zerop (funcall pick 3)) both (string #\Newline)) o))))))

(defun csv-text-records (text crlf)
  "The records of TEXT in order, read by CSV-RECORD-END: a list of (TEXT LINE-END) each, the line end CR LF where
CRLF has it so; as a second value the place from which on none is told, a quoted field left open there, or NIL."
  (let ((rope (tuatara.text:string->rope text)) (out '()) (at 0))
    (loop while (< at (length text))
          do (multiple-value-bind (end after open) (tuatara.defaults::csv-record-end rope at :delimiter 44)
               (when open (return-from csv-text-records (values (nreverse out) at)))
               (let ((end (tuatara.text:rope-line-text-end rope at end crlf)))
                 (push (list (subseq text at end) (subseq text end after)) out))
               (setf at after)))
    (nreverse out)))

(defun record-fate (text length)
  "What the tests here make of a record: gone with a z in it, kept with a k, else in capitals with a mark after."
  (let ((record (subseq text 0 length)))
    (cond ((find #\z record) nil)
          ((find #\k record) t)
          (t (concatenate 'string (string-upcase record) "!")))))

(defun records-rewritten (text crlf)
  "TEXT with each of its records given what RECORD-FATE says, by a plain model, and how many went and changed."
  (multiple-value-bind (records untold) (csv-text-records text crlf)
    (let ((gone 0) (changed 0))
      (values (with-output-to-string (o)
                (loop for (record line-end) in records
                      for fate = (record-fate record (length record))
                      do (cond ((null fate) (incf gone))
                               (t (when (stringp fate) (incf changed))
                                  (write-string (if (stringp fate) fate record) o)
                                  (write-string line-end o))))
                (when untold (write-string text o :start untold)))
              gone changed untold))))

(defun rewrite-records-now (&optional (start 0) end)
  "Give the records of the current buffer from START below END, its end as standard, what RECORD-FATE says."
  (let ((b (tuatara.command:current-buffer)))
    (tuatara.defaults::rewrite-lines b start (or end (tuatara.buffer:buffer-size b)) "Marking" #'record-fate
                                     (lambda (gone changed) (format nil "~d gone, ~d changed" gone changed))
                                     :ends t)))

(defmacro in-the-background ((piece) &body body)
  "Run BODY with work on lines done by a job, whatever its size, in pieces of PIECE octets.
The size is set for every thread: a job over records cuts its pieces on its own."
  `(let ((tuatara.defaults::*rewrite-threshold* 0) (tuatara.defaults::*rewrite-checkpoint* 8))
     (with-global (tuatara.defaults::*rewrite-piece* ,piece)
       ,@body)))

(define-test (csv-records records-cut-in-tiny-pieces)
  ;; what the tests of records \"in tiny pieces\" stand on: the job's thread cuts them as small as was asked
  (let ((most 0))
    (sb-int:encapsulate 'tuatara.defaults::rewrite-pieces-for 'test
                        (lambda (f &rest arguments)
                          (let ((pieces (apply f arguments)))
                            (setf most (max most (length pieces)))
                            pieces)))
    (unwind-protect
         (in-the-background (10)
           (run-keys-in-turns (list (lambda () (rewrite-records-now 0 (tuatara.buffer:buffer-size
                                                                       (tuatara.command:current-buffer))))
                                    "")
                              :text (format nil "~{~d,abc~%~}" (loop for i below 40 collect i))
                              :mode 'tuatara.defaults::csv-mode))
      (sb-int:unencapsulate 'tuatara.defaults::rewrite-pieces-for 'test))
    (true (> most 10) "~d pieces" most)))

(define-test (csv-records lines-read-as-records-end)
  ;; the records found a line at a time are those CSV-RECORD-END ends, from any piece's start, a line in the block
  ;; read or not
  (let ((pick (picker 11)))
    (dotimes (round 400)
      (let* ((text (random-csv-text pick)) (rope (tuatara.text:string->rope text))
             (size (tuatara.text:rope-octet-length rope)) (found '()))
        (multiple-value-bind (records untold) (csv-text-records text nil)
          (multiple-value-bind (reach left)
              (tuatara.defaults::map-piece-records
               (lambda (slice)
                 (push (subseq text (tuatara.defaults::line-slice-start slice) (tuatara.defaults::line-slice-end slice))
                       found))
               rope 0 (funcall pick (1+ size)) size nil (tuatara.defaults::csv-goes-on 44))
            (is equal (subseq (mapcar #'first records) 0 (min (length found) (length records))) (reverse found)
                "~s" text)
            (when left (is eql untold left "~s" text))
            (is = reach (loop for record in records repeat (length found) sum (reduce #'+ record :key #'length))
                "~s" text)))
        (let ((goes-on (tuatara.defaults::csv-goes-on 44)) (slice (tuatara.defaults::make-line-slice rope)))
          (tuatara.defaults::map-piece-lines
           (lambda (line)
             (setf (tuatara.defaults::line-slice-start slice) (tuatara.defaults::line-slice-start line)
                   (tuatara.defaults::line-slice-end slice) (tuatara.defaults::line-slice-end line))
             (dolist (open '(nil t))
               (is eq (and (funcall goes-on line open) t) (and (funcall goes-on slice open) t) "~s ~a" text open)))
           rope 0 size nil))))))

(define-test (csv-records rewritten-whole)
  ;; REWRITE-LINES by record gives what a plain model gives, at once and by a job in tiny pieces, one step to undo
  (let ((pick (picker 23)) (over-lines 0) (open 0))
    (dotimes (round 150)
      (let ((text (random-csv-text pick)) (crlf (zerop (funcall pick 2))) (piece (1+ (funcall pick 24)))
            (background (plusp (funcall pick 3))) (undone nil))
        (multiple-value-bind (want gone changed untold) (records-rewritten text crlf)
          (when (some (lambda (record) (find #\Newline (first record))) (csv-text-records text crlf)) (incf over-lines))
          (when untold (incf open))
          (flet ((run ()
                   (run-keys-in-turns (list #'rewrite-records-now
                                            (lambda ()
                                              (tuatara.runtime:take-in-jobs)
                                              (let ((b (tuatara.command:current-buffer)))
                                                (setf undone (list (tuatara.buffer:buffer-string b)
                                                                   (progn (unless (equal want text)
                                                                            (tuatara.buffer:buffer-undo b))
                                                                          (tuatara.buffer:buffer-string b))))))
                                            "")
                                      :text text :crlf crlf :mode 'tuatara.defaults::csv-mode)))
            (let ((f (if background (in-the-background (piece) (run)) (run))))
              (is string= want (first undone) "round ~d ~s, pieces of ~d, a job ~a" round text piece background)
              (is string= text (second undone) "round ~d undone" round)
              (true (screen-showing f (format nil "~@[From line ~d on nothing changed, a quoted field is open there. ~]~
                                                   ~d gone, ~d changed"
                                              (and untold
                                                   (1+ (tuatara.text:byte->line
                                                        (tuatara.text:string->rope want)
                                                        (- (length want) (- (length text) untold)))))
                                              gone changed))
                    "round ~d ~s: ~d gone, ~d changed" round text gone changed))))))
    (true (> over-lines 30))
    (true (> open 10))))

(define-test (csv-records rewritten-with-its-other-lines)
  ;; a line of a record stands for all of it; a buffer of no records over lines is done line by line
  (let ((text (format nil "n,v~%a,1~%b,\"2~%c~%d\"~%e,5~%")))
    (dolist (part '("b," "c" "d\""))
      (let ((at (tuatara.text:rope-line-start (tuatara.text:string->rope text) (search part text))))
        (flet ((after ()
                 (session-text (nth-value 1 (run-keys-in-turns
                                             (list (lambda () (rewrite-records-now at (1+ at))) "")
                                             :text text :mode 'tuatara.defaults::csv-mode)))))
          (dolist (now (list (after) (in-the-background (3) (after))))
            (is string= (format nil "n,v~%a,1~%B,\"2~%C~%D\"!~%e,5~%") now "~a" part)))))
    (is string= (format nil "N,V!~%A,1!~%B,\"2!~%C!~%D\"!~%E,5!~%")
        (session-text (nth-value 1 (run-keys-in-turns (list #'rewrite-records-now "") :text text))))))

(define-test (csv-records records-past-the-limit-left-and-said)
  ;; a record too long is left and its line said; one still open past the limit, all from there on
  (let ((limit tuatara.defaults::*rewrite-line-limit*))
    (unwind-protect
         (progn
           ;; set, not bound: the job's threads read it too
           (setf tuatara.defaults::*rewrite-line-limit* 20)
           (loop for (text left said) in
                 '(("n,v~%a,\"1~%2\"~%bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb,3~%c,4~%"
                    "N,V!~%A,\"1~%2\"!~%bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb,3~%C,4!~%"
                    "3 changed; 1 record too long to look at left as it is, it was line 4")
                   ("n,v~%a,1~%b,\"22222222~%33333333~%44444444\"~%c,4~%"
                    "N,V!~%A,1!~%b,\"22222222~%33333333~%44444444\"~%c,4~%"
                    "From line 3 on nothing changed, a quoted field is open there. 0 gone, 2 changed"))
                 do (flet ((run ()
                             (multiple-value-bind (f editor)
                                 (run-keys-in-turns (list #'rewrite-records-now "") :text (format nil text)
                                                                                    :mode 'tuatara.defaults::csv-mode)
                               (is string= (format nil left) (session-text editor))
                               (true (or (screen-showing f said)
                                         ;; a job says how long it took in between
                                         (screen-showing f (subseq said (or (position #\; said) (length said)))))
                                     "~a" said))))
                      (run)
                      (in-the-background (8) (run)))))
      (setf tuatara.defaults::*rewrite-line-limit* limit))))

(define-test (csv-records rewritten-while-edited)
  ;; whatever is typed or deleted meanwhile, each record of the text as edited is left as it is or rewritten whole
  (let ((pick (picker 5)) (rewritten 0))
    (dotimes (round 100)
      (let ((text (random-csv-text pick)) (now nil))
        (let ((left (in-the-background ((+ 4 (funcall pick 30)))
                      (deleted-while-edited
                       text
                       (lambda (b)
                         (dotimes (i (1+ (funcall pick 3)))
                           (let* ((size (tuatara.buffer:buffer-size b)) (at (+ 5 (funcall pick (max 1 (- size 5))))))
                             (cond ((> at size))
                                   ((zerop (funcall pick 2))
                                    (tuatara.buffer:buffer-delete b at (min size (+ at 1 (funcall pick 4)))))
                                   (t (tuatara.buffer:buffer-insert
                                       b at (elt (list "x" "\"" "," (string #\Newline) "\",\"") (funcall pick 5)))))))
                         (setf now (tuatara.buffer:buffer-string b)))
                       #'rewrite-records-now)))
              (at 0))
          (multiple-value-bind (records untold) (csv-text-records now nil)
            (flet ((take (string)
                     (let ((end (+ at (length string))))
                       (when (and (<= end (length left)) (string= string left :start2 at :end2 end)) (setf at end)))))
              (true (and (loop for (record line-end) in records
                               for fate = (record-fate record (length record))
                               always (cond ((and (stringp fate) (take (concatenate 'string fate line-end)))
                                             (incf rewritten))
                                            ((take (concatenate 'string record line-end)))
                                            ((null fate))))
                         (string= (if untold (subseq now untold) "") (subseq left at)))
                    "round ~d: ~s of ~s, first ~s" round left now text))))))
    (true (> rewritten 200) "~d rewritten" rewritten)))

(defun long-record-text (&key (closed t))
  "A CSV of four records, the second of 1.4 million octets in lines, some of them holding zq: longer than a guess at
where records begin reads back. With CLOSED NIL its quoted field is never closed."
  (with-output-to-string (o)
    (format o "n,v~%a,1~%id,\"")
    (dotimes (i 100000) (format o "x,y ~a~%" (if (zerop (mod i 1000)) "zqinside" "inside in")))
    (format o "end~:[~;\"~],tail~%e,5~%f,2~%" closed)))

(define-test (csv-records selected-deep-in-a-long-record)
  ;; a line further into a record than is read back for a guess stands for all of it; where the record is never
  ;; closed nothing is changed, which is said
  (dolist (closed '(t nil))
    (let* ((text (long-record-text :closed closed))
           (from (search "id," text)) (after (if closed (search "e,5" text) (length text)))
           (at (tuatara.text:rope-line-start (tuatara.text:string->rope text) 1300000)))
      (flet ((after ()
               (let ((said nil))
                 (multiple-value-bind (f editor)
                     (run-keys-in-turns
                      (list (lambda ()
                              (tuatara.defaults::rewrite-lines
                               (tuatara.command:current-buffer) at (1+ at) "Marking"
                               (lambda (text length) (concatenate 'string "<" (subseq text 0 length) ">"))
                               (lambda (gone changed) (format nil "~d gone, ~d changed" gone changed)) :ends t))
                            "")
                      :text text :mode 'tuatara.defaults::csv-mode)
                   (setf said (screen-showing f (if closed "0 gone, 1 changed" "From line 3 on nothing changed")))
                   (values (session-text editor) said)))))
        (dolist (run (list #'after (lambda () (in-the-background (200000) (after)))))
          (multiple-value-bind (now said) (funcall run)
            (true (string= now (if closed
                                   (concatenate 'string (subseq text 0 from) "<" (subseq text from (1- after)) ">"
                                                (subseq text (1- after)))
                                   text))
                  "closed ~a" closed)
            (true said "closed ~a" closed)))))))

(defun remove-line (line text)
  "TEXT without the first of its lines that is LINE."
  (let ((at (search line text)))
    (concatenate 'string (subseq text 0 at) (subseq text (+ at (length line) 1)))))

(define-test (csv-records long-record-deleted-whole)
  ;; flush-lines and keep-lines take a record whole however long it is, a line deep in it selected or all; where one is
  ;; never closed they leave all from it on, which is said
  (let* ((text (long-record-text)) (open (long-record-text :closed nil))
         (short (format nil "n,v~%a,1~%e,5~%f,2~%")))
    (flet ((after (text keys &optional at)
             (with-records (f buffer path)
                 ((list (lambda ()
                          (let ((b (tuatara.command:current-buffer)))
                            (setf (tuatara.buffer:buffer-mark b) (or at 0)
                                  (tuatara.buffer:buffer-point b) (if at (+ at 30) (tuatara.buffer:buffer-size b))
                                  (tuatara.buffer:buffer-mark-active-p b) t)))
                        keys #'wait-for-running-jobs :tick :tick)
                  :text text :type "csv")
               (values (tuatara.buffer:buffer-string buffer)
                       (and (screen-showing f " on nothing changed") t)))))
      (dolist (background '(nil t))
        (let ((tuatara.defaults::*rewrite-threshold* (if background 0 tuatara.defaults::*rewrite-threshold*)))
          (is string= short (after text "M-x f l u s h - l i n e s RET RET z q RET"))
          (is string= short (after text "M-x f l u s h - l i n e s RET RET i n s i d RET" 1300000))
          (true (string= text (after text "M-x k e e p - l i n e s RET RET i n s i d RET" 1300000)))
          (multiple-value-bind (now said) (after open "M-x f l u s h - l i n e s RET RET z q | a , RET")
            (true (string= now (remove-line "a,1" open)))
            (true said))
          (multiple-value-bind (now said) (after open "M-x f l u s h - l i n e s RET RET i n s i d RET" 1300000)
            (true (string= now open))
            (true said)))))))

(define-test (csv-records long-record-sorted-whole)
  ;; sort-fields moves a record whole however long it is, and nothing from one never closed on
  (flet ((after (text at)
           (with-records (f buffer path)
               ((list (lambda ()
                        (let ((b (tuatara.command:current-buffer)))
                          (setf (tuatara.buffer:buffer-mark b) at
                                (tuatara.buffer:buffer-point b) (tuatara.buffer:buffer-size b)
                                (tuatara.buffer:buffer-mark-active-p b) t)))
                      "M-x s o r t - f i e l d s RET 1 RET" #'wait-for-running-jobs :tick :tick)
                :text text :type "csv")
             (values (tuatara.buffer:buffer-string buffer)
                     (and (screen-showing f "From line 3 on nothing changed") t)))))
    (let* ((text (long-record-text)) (from (search "id," text)) (after (search "e,5" text)))
      (true (string= (after text 1300000)
                     (concatenate 'string (subseq text 0 from) (subseq text after) (subseq text from after)))))
    (let ((open (long-record-text :closed nil)))
      (multiple-value-bind (now said) (after open 0)
        (true (string= now open))
        (true said)))))

(define-test (csv-records any-lines-stand-for-their-records)
  ;; lines selected anywhere stand for the records they are of, though where a piece begins is guessed wrong
  (let ((pick (picker 41)))
    (sb-int:encapsulate 'tuatara.defaults::record-scan-anchor 'near
                        (lambda (function rope line known)
                          (or known (tuatara.text:rope-line-start rope (max 0 (- line 6)))
                              (funcall function rope line known))))
    (unwind-protect
         (dotimes (round 200)
           (let* ((text (random-csv-text pick)) (rope (tuatara.text:string->rope text)) (size (length text))
                  (from (tuatara.text:rope-line-start rope (funcall pick size)))
                  (to (let ((at (+ from 1 (funcall pick (- size from)))))
                        (min size (1+ (tuatara.text:rope-line-end rope (1- at))))))
                  (piece (1+ (funcall pick 20))) (at 0) (now nil))
             (let ((want (with-output-to-string (o)
                           (multiple-value-bind (records untold) (csv-text-records text nil)
                             (loop for (record line-end) in records
                                   for end = (+ at (length record) (length line-end))
                                   for fate = (and (< at to) (> end from) (record-fate record (length record)))
                                   do (cond ((or (<= to at) (<= end from) (eq fate t))
                                             (write-string text o :start at :end end))
                                            (fate (write-string fate o) (write-string line-end o)))
                                      (setf at end))
                             (when untold (write-string text o :start untold))))))
               (flet ((run ()
                        (run-keys-in-turns (list (lambda () (rewrite-records-now from to))
                                                 (lambda ()
                                                   (tuatara.runtime:take-in-jobs)
                                                   (setf now (tuatara.buffer:buffer-string
                                                              (tuatara.command:current-buffer))))
                                                 "")
                                           :text text :mode 'tuatara.defaults::csv-mode)))
                 (run)
                 (is string= want now "round ~d ~s from ~d to ~d" round text from to)
                 (in-the-background (piece) (run))
                 (is string= want now "round ~d ~s from ~d to ~d, pieces of ~d" round text from to piece)))))
      (sb-int:unencapsulate 'tuatara.defaults::record-scan-anchor 'near))))

(define-test (csv-records edits-past-the-last-record-taken-in)
  ;; the last record of the text read edited, and text typed after it: one stretch, once the text read is at its end
  (let ((said (nth-value
               1 (in-the-background (100)
                   (deleted-while-edited
                    (format nil "kk,c~%a12,\"k\"~%~%\"~%\"\",b~%b,c~%~%,\",\"\",\"~%b1\",\"\"\"bkb,~%")
                    (lambda (b)
                      (tuatara.buffer:buffer-insert b 46 "x")
                      (tuatara.buffer:buffer-delete b 23 42)
                      (tuatara.buffer:buffer-delete b 17 21)
                      (tuatara.buffer:buffer-insert b 17 (format nil "\"a~%b\"~%")))
                    #'rewrite-records-now)))))
    (true (search " gone, " said) "~a" said)))

(define-test (csv-records empty-record-edited-not-counted)
  ;; an empty record given text by the work and edited meanwhile is not among the changed
  (multiple-value-bind (left said)
      (in-the-background (100)
        (deleted-while-edited (format nil "n~%~%a~%b~%") (lambda (b) (tuatara.buffer:buffer-insert b 2 "x"))
                              #'rewrite-records-now))
    (is string= (format nil "N!~%x~%A!~%B!~%") left)
    (true (search "0 gone, 3 changed" said) "~a" said)))

(defun csv-of (count)
  "A CSV of COUNT records, one in four holding kea, one in eight of two lines."
  (with-output-to-string (o)
    (format o "id,bird,note~%")
    (dotimes (i count)
      (format o "~d,~a,\"note~@[~%~a~]\"~%" i (if (zerop (mod i 4)) "kea" "tui") (and (zerop (mod i 8)) "more")))))

(defun octets-read-back (function)
  "Call FUNCTION: how many octets were read meanwhile, on any thread, to find
where records start."
  (let ((read (list 0)))
    (sb-int:encapsulate 'tuatara.defaults::record-starts-between 'counted
                        (lambda (function rope anchor line-start &rest more)
                          (sb-ext:atomic-incf (car read) (- line-start anchor))
                          (apply function rope anchor line-start more)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'tuatara.defaults::record-starts-between 'counted))
    (car read)))

(define-test (csv-records many-records-deleted-in-proportion)
  ;; the octets read back for where records start grow as the file does, and not as its square
  (let* ((count 4000) (text (csv-of count)) (size (length text)))
    (dolist (background '(nil t))
      (let ((octets (octets-read-back
                     (lambda ()
                       (let ((tuatara.defaults::*rewrite-threshold*
                               (if background 0 tuatara.defaults::*rewrite-threshold*)))
                         (with-records (f buffer path) ((list "C-x / k RET k e a RET" #'wait-for-running-jobs
                                                              :tick :tick)
                                                        :text text :type "csv")
                           ;; the header, and those with a kea, half of them of two lines
                           (is = (+ 1 (* 3/8 count))
                               (count #\Newline (tuatara.buffer:buffer-string buffer)))))))))
        (true (<= octets (* 4 size)) "~d octets read back of ~d, a job ~a" octets size background)))))

(define-test (csv-records many-chosen-records-hidden-in-proportion)
  ;; a row of a rectangle in each record: the record of each looked for from the one before it
  (let* ((count 4000) (text (csv-of count)) (size (length text)) (shown nil)
         (octets (octets-read-back
                  (lambda ()
                    (with-records (f buffer path) ((list (line-start-of 1) "C-x r SPC"
                                                         (lambda ()
                                                           (let ((b (tuatara.command:current-buffer)))
                                                             (setf (tuatara.buffer:buffer-point b)
                                                                   (- (tuatara.buffer:buffer-size b) 2))))
                                                         "C-x / H" :tick)
                                                   :text text :type "csv")
                      (setf shown (length (records-shown buffer))))))))
    (is = 1 shown "~d lines shown, not the header alone" shown)
    (true (<= octets (* 4 size)) "~d octets read back of ~d" octets size)))

(define-test (csv-records large-file-read-a-piece-at-a-time)
  ;; reading a large file through is noted for each piece of it, and not for each octet
  (let* ((path (records-file (csv-of 20000))) (noted (list 0)) (tuatara.text:*large-mapping-octets* 1)
         (rope (tuatara.text:open-file-rope path)) (size (tuatara.text:rope-octet-length rope)))
    (sb-int:encapsulate 'tuatara.text:note-read 'counted
                        (lambda (function &rest arguments)
                          (sb-ext:atomic-incf (car noted))
                          (apply function arguments)))
    (unwind-protect
         (tuatara.text:with-read-pass ()
           (is = size (nth-value 0 (tuatara.defaults::record-starts-between rope 0 size))))
      (sb-int:unencapsulate 'tuatara.text:note-read 'counted)
      (delete-file path))
    (true (<= (car noted) (+ 8 (* 2 (ceiling size tuatara.text:+span-size+))))
          "~d reads noted for ~d octets" (car noted) size)))

(define-test (csv-records work-at-once-stopped-with-c-g)
  ;; lines changed at once are worked out first: C-g while that takes long leaves them as they were, and says so
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 12)) (text (csv-of 400)) (after nil))
    ;; keys queued count as pressed while the editor waits
    (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
    (let ((buffer (tuatara.buffer:make-buffer "stopped.csv" :text text)))
      (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::csv-mode)
      (tuatara.frontend.fake:fake-queue-event
       f (lambda ()
           (tuatara.defaults::rewrite-lines buffer 0 (length text) "Clearing"
                                            (lambda (text length) (declare (ignore text length)) (sleep 1/200) nil)
                                            (lambda (gone changed) (format nil "~d gone, ~d" gone changed)) :ends t)
           (setf after (tuatara.buffer:buffer-string buffer))))
      (tuatara.frontend.fake:fake-queue-keys f "C-g")
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :buffer buffer)
      (is string= text after)
      (true (tuatara.frontend.fake:fake-frame-showing f "Stopped: the lines are as they were")))))
