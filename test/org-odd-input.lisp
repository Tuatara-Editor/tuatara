;;;; test/org-odd-input.lisp --- Org's tables and blocks given odd text from a file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun odd-input-formula-outcome (texts &optional (rows (list (list "1" "2" ""))))
  "What the table formulas TEXTS make of ROWS (lists of fields, or :RULE): the
rows worked out, :REFUSED when a formula is refused in words, or :LISP-ERROR
for any other error."
  (handler-case
      (let ((model (tuatara.defaults::make-org-table-model :rows (mapcar (lambda (r) (if (listp r) (copy-list r) r)) rows)
                                                           :indent "" :row 0 :field 0 :offset 0))
            (formulas (tuatara.defaults::org-runnable-formulas texts)))
        (if formulas
            (progn (tuatara.defaults::org-apply-formulas model formulas)
                   (tuatara.defaults::org-table-rows model))
            :refused))
    (tuatara.defaults::org-formula-error () :refused)
    (error () :lisp-error)))

(define-test (org regexp-back-reference-before-digit)
  ;; \1 then the digit 0 is the first group then a 0, never a tenth group
  (let ((translated (tuatara.defaults::org-regexp-to-ppcre "\\(a\\)\\10")))
    (true translated)
    (true (and translated (cl-ppcre:scan translated "aa0")))
    (false (and translated (cl-ppcre:scan translated "aa")))))

(define-test (org formulas-odd-references)
  ;; a row or column number in a larger reference, and a range of no references, are refused in words
  (is eq :refused (odd-input-formula-outcome (list "$3=@#$2")))
  (is eq :refused (odd-input-formula-outcome (list "$3=@1$#")))
  (is eq :refused (odd-input-formula-outcome (list "x..y=1")))
  ;; the row number alone still works
  (is equal (list (list "1" "2" "1")) (odd-input-formula-outcome (list "$3=@#"))))

(define-test (org formulas-past-doubles)
  ;; a number too large for the machine's floats shows #ERROR, with the float traps off as in the window too
  (let ((rows (list (list (format nil "1~a" (make-string 400 :initial-element #\0)) ""))))
    (dolist (formula (list "$2=$1;%e" "$2=$1;%.2f" "$2=sqrt($1*1.5)" "$2=exp(1000)"))
      (is equal (list (list (first (first rows)) "#ERROR"))
          (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
            (odd-input-formula-outcome (list formula) rows))
          "~a" formula))))

(defun odd-input-node-types (text)
  "The types of the nodes the parse of TEXT holds, in order."
  (let ((types '()))
    (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse text)
                                     (lambda (node) (push (tuatara.defaults::org-node-type node) types)))
    (nreverse types)))

(define-test (org property-drawer-never-closed-read-in-time)
  ;; property lines whose values end in a blank, with no :END: after them: each line looked at once
  (flet ((note (closed)
           (format nil "* H~%:PROPERTIES:~%~{~a~%~}~:[~;:END:~%~]text~%"
                   (make-list 22 :initial-element ":a: 1 ") closed)))
    (let ((seconds (least-seconds (lambda () (tuatara.defaults::org-parse (note nil))))))
      (true (< seconds 1/2) "~,2f s for 22 lines" seconds))
    (true (member 'tuatara.defaults::property-drawer (odd-input-node-types (note t))))
    (false (member 'tuatara.defaults::property-drawer (odd-input-node-types (note nil))))))

(define-test (org redaction-marker-of-any-width-measured-bounded)
  ;; a note's own redaction marker with a huge width: the cell is measured without making a string that wide
  (flet ((visible-length (cell)
           (handler-case (tuatara.defaults::org-export-visible-length cell)
             (storage-condition () :exhausted))))
    (is = 5 (visible-length "@@latex:\\texorpdfstring{\\redactedbox{nnnnn}}{[redacted]}@@@@docx:redacted:5@@"))
    (let ((wide (visible-length "@@docx:redacted:999999999@@")))
      (true (and (integerp wide) (<= wide 10000)) "~a" wide))
    (is = 0 (visible-length "@@docx:redacted:3000000000@@"))))

(define-test (org formulas-long-digit-runs-refused-in-time)
  ;; a field's exponent, a reference, a flag and a width of a hundred thousand digits: refused without reading them
  (let ((digits (make-string 100000 :initial-element #\9)))
    (is = -42 (tuatara.text:whole-number " -42" :most-digits 2))
    (false (tuatara.text:whole-number digits :most-digits 9))
    (dolist (case (list (list (list "$3=$1") (list (list (format nil "1e~a" digits) "2" "")))
                        (list (list (format nil "$3=@~a$1" digits)))
                        (list (list (format nil "$3=$1;p~a" digits)))
                        (list (list (format nil "$3=$1;%~ad" digits)))))
      (let* ((outcome nil)
             (seconds (least-seconds (lambda () (setf outcome (apply #'odd-input-formula-outcome case))))))
        (true (< seconds 1/4) "~,2f s for ~a" seconds (first (first case)))
        (isnt eq :lisp-error outcome)))))

(define-test (org long-lines-of-odd-kinds-parsed-in-time)
  ;; lines of twenty thousand characters made to be tried in many ways: each parsed in time growing with its length
  (let* ((n 20000)
         (blanks (make-string n :initial-element #\Space)))
    (dolist (line (list (format nil "#+~a" (make-string n :initial-element #\[))
                        (format nil "#+title: a~ab" blanks)
                        (format nil "* H~%:PROPERTIES:~%:key: a~ab~%:END:" blanks)
                        (format nil "#+BEGIN: clocktable a~ab~%#+END:" blanks)
                        (format nil "x ~{~a~}" (make-list (floor n 5) :initial-element "[fn::"))
                        (format nil "x ~{~a~}" (make-list (floor n 6) :initial-element "src_a{"))
                        (format nil "x ~{~a~}" (make-list (floor n 7) :initial-element "call_a("))
                        (format nil "x ~{~a~}" (make-list (floor n 3) :initial-element "[[a"))
                        (format nil "x ~{~a~}" (make-list (floor (* 2 n) 3) :initial-element "@@a"))
                        (format nil "x ~{~a~}" (make-list (floor (* 2 n) 3) :initial-element "<<a"))))
      (let ((seconds (least-seconds (lambda () (tuatara.defaults::org-parse (format nil "~a~%text~%" line))))))
        (true (< seconds 1/4) "~,2f s for ~s" seconds (subseq line 0 12))))
    ;; what the lines say is read as before
    (let ((keyword (let ((found nil))
                     (tuatara.defaults::org-walk-tree
                      (tuatara.defaults::org-parse (format nil "#+title:  a b  ~%"))
                      (lambda (node) (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::keyword)
                                       (setf found node))))
                     found)))
      (is string= "a b" (tuatara.defaults::org-property keyword :value)))))

(define-test (org formulas-range-read-once-a-field)
  ;; a column formula over a column of a thousand rows reads each field as a number once, not once a row
  (let* ((rows (loop for i from 1 to 1000 collect (list (princ-to-string i) "")))
         (outcome nil)
         (seconds (least-seconds (lambda ()
                                   (setf outcome (odd-input-formula-outcome (list "$2=vsum(@<$1..@>$1)")
                                                                            (mapcar #'copy-list rows)))))))
    (true (< seconds 1/4) "~,2f s" seconds)
    (is equal (list "1" "500500") (first outcome))
    (is equal (list "1000" "500500") (car (last outcome)))))

(define-test (org formulas-odd-calls-said-in-words)
  ;; if() with too few or too many arguments, and a row reference in a table of rules alone, are refused in words
  (is eq :refused (odd-input-formula-outcome (list "$3=if($1)")))
  (is eq :refused (odd-input-formula-outcome (list "$3=if($1,1,2,3)")))
  (is equal (list (list "1" "2" "1")) (odd-input-formula-outcome (list "$3=if($1,1,2)")))
  (is eq :refused (odd-input-formula-outcome (list "@I$1=1") (list :rule))))

(define-test (org printf-flags-applied)
  ;; printf's 0, + and space flags as C's printf has them
  (is string= "00012" (tuatara.defaults::org-printf "%05d" 12))
  (is string= "-0012" (tuatara.defaults::org-printf "%05d" -12))
  (is string= "+12" (tuatara.defaults::org-printf "%+d" 12))
  (is string= " 12" (tuatara.defaults::org-printf "% d" 12))
  (is string= "00003.14" (tuatara.defaults::org-printf "%08.2f" (tuatara.defaults::org-calc-read-number "3.14159")))
  (is string= "12   " (tuatara.defaults::org-printf "%-05d" 12))
  (is string= "   ab" (tuatara.defaults::org-printf "%05s" "ab")))

(defun odd-input-node (text type)
  "The first node of TYPE the parse of TEXT holds, or NIL."
  (let ((found nil))
    (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse text)
                                     (lambda (node) (when (and (null found) (eq (tuatara.defaults::org-node-type node) type))
                                                      (setf found node))))
    found))

(define-test (org many-lines-of-odd-kinds-parsed-in-time)
  ;; a paragraph of many inline source blocks, and lines of many colons or a long name that end in a form feed,
  ;; parsed in time growing with their length
  (flet ((parse-seconds (what make small large)
           (check-grows-linearly what (lambda (n) (tuatara.defaults::org-parse (funcall make n))) small large)))
    (parse-seconds "lines of inline source blocks"
                   (lambda (n) (format nil "~{~a~%~}" (make-list n :initial-element "src_a[b]{c} x"))) 2500 20000)
    (parse-seconds "colons of a keyword line"
                   (lambda (n) (format nil "#+~{~a~}~c~%text~%" (make-list n :initial-element "a:") #\Page)) 2000 16000)
    (parse-seconds "letters of a block's name"
                   (lambda (n) (let ((name (make-string n :initial-element #\a)))
                                 (format nil "#+BEGIN_~a~c~%x~%#+END_~a~%" name #\Page name)))
                   4000 32000)
    (parse-seconds "colons of a property line"
                   (lambda (n) (format nil "* H~%:PROPERTIES:~%:~{~a~}~c~%:END:~%" (make-list n :initial-element "a:") #\Page))
                   2000 16000)))

(define-test (org lines-ending-in-odd-blanks-keep-their-keys)
  ;; a keyword, a source block, a property and a dynamic block whose line ends in a form feed or a lone return
  ;; keep their key, language and name; a property line ending in a tab is one
  (dolist (end (list (string #\Page) (string #\Return)))
    (let ((keyword (odd-input-node (format nil "#+TITLE: Report~a" end) 'tuatara.defaults::keyword))
          (block (odd-input-node (format nil "#+BEGIN_SRC python~a~%x~%#+END_SRC~%" end) 'tuatara.defaults::src-block))
          (property (odd-input-node (format nil "* H~%:PROPERTIES:~%:ID: abc~a~%:END:~%" end)
                                    'tuatara.defaults::node-property))
          (dynamic (odd-input-node (format nil "#+BEGIN: clocktable :scope file~a~%#+END:~%" end)
                                   'tuatara.defaults::dynamic-block)))
      (is equal "TITLE" (and keyword (tuatara.defaults::org-property keyword :key)))
      (is equal (format nil "Report~a" end) (and keyword (tuatara.defaults::org-property keyword :value)))
      (true (and block (uiop:string-prefix-p "python" (tuatara.defaults::org-property block :language))))
      (is equal "ID" (and property (tuatara.defaults::org-property property :key)))
      (is equal "clocktable" (and dynamic (tuatara.defaults::org-property dynamic :block-name)))))
  (true (odd-input-node (format nil "* H~%:PROPERTIES:~%:ID:~c~%:END:~%" #\Tab) 'tuatara.defaults::property-drawer))
  (let ((property (odd-input-node (format nil "* H~%:PROPERTIES:~%:a:b: c~%:END:~%") 'tuatara.defaults::node-property)))
    (is equal "a:b" (tuatara.defaults::org-property property :key))
    (is equal "c" (tuatara.defaults::org-property property :value))))

(define-test (org digit-runs-in-redactions-and-references-not-read)
  ;; a redaction's width and a formula's reference of very many digits cost no more than their length, the width
  ;; held to its most and the reference left as written
  (flet ((digits (n) (make-string n :initial-element #\9)))
    (is = tuatara.defaults::*org-export-most-redacted*
        (tuatara.defaults::org-redaction-width (format nil "redacted:~a" (digits 50000))))
    (is = 12 (tuatara.defaults::org-redaction-width "redacted:12"))
    (is = 1 (tuatara.defaults::org-redaction-width "redacted:x"))
    (check-grows-linearly "digits of a redaction"
                          (lambda (n) (tuatara.defaults::org-redaction-width (format nil "redacted:~a" (digits n))))
                          20000 160000)
    (let ((formula (format nil "$3=$~a+$4" (digits 50000))))
      (is string= (format nil "$3=$~a+$5" (digits 50000))
          (tuatara.defaults::org-formula-fixed formula "$" '() 3 1)))
    (check-grows-linearly "digits of a reference"
                          (lambda (n) (tuatara.defaults::org-formula-fixed (format nil "$3=$~a" (digits n)) "$" '() 3 1))
                          20000 160000)))
