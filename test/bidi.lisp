;;;; test/bidi.lisp --- Right-to-left text: the order lines are shown in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test bidi
  :description "Right-to-left text: levels and order as the Unicode Bidirectional Algorithm gives them, rows in
the order they are read, the cursor and the region on them, the characters that set the direction set apart,
and left-to-right text laid out as before.")

(defun letters (&rest codes)
  "A string of the characters of CODES, numbers or strings of their own."
  (format nil "~{~a~}" (mapcar (lambda (code) (if (integerp code) (code-char code) code)) codes)))

(defun utf-8-octet-count (text)
  "How many octets TEXT takes in UTF-8."
  (length (sb-ext:string-to-octets text :external-format :utf-8)))

(defun bidi-levels (classes &key paragraph-level codes)
  "The embedding level of each character of a paragraph whose bidirectional
classes (CODE-BIDI-CLASS) are CLASSES, a simple vector, as a new vector of
\(UNSIGNED-BYTE 8), and the paragraph's level as the second value
\(RESOLVE-LEVELS): PARAGRAPH-LEVEL 0, 1, or NIL for its first letter's;
CODES, the characters' codes, pairs the brackets."
  (let* ((n (length classes))
         (scratch (tuatara.display::bidi-scratch-room (tuatara.display::make-bidi-scratch) n)))
    (replace (tuatara.display::bidi-scratch-classes scratch) classes)
    (when codes (replace (tuatara.display::bidi-scratch-codes scratch) codes))
    (let ((level (tuatara.display::resolve-levels scratch n paragraph-level :brackets codes)))
      (values (subseq (tuatara.display::bidi-scratch-levels scratch) 0 n) level))))

(defun line-levels (classes levels paragraph-level)
  "The levels the characters of one line, of CLASSES at LEVELS, are shown at
\(TUATARA.DISPLAY::FILL-LINE-LEVELS), as a new vector."
  (let ((n (length classes)))
    (tuatara.display::fill-line-levels classes levels n paragraph-level
                                       (make-array n :element-type '(unsigned-byte 8)))))

(defun visual-order (levels)
  "The order a line of characters at LEVELS, as LINE-LEVELS gives them, is
shown in from left to right (TUATARA.DISPLAY::FILL-VISUAL-ORDER), as a new vector of their
indices."
  (let ((n (length levels)))
    (tuatara.display::fill-visual-order levels n (make-array n :element-type 'fixnum))))

(defun bidi-cache-octets (cache)
  "The octets what CACHE keeps takes, about: its paragraphs and the room they
are worked out in."
  (+ (tuatara.display::bidi-scratch-octets (tuatara.display::bidi-cache-scratch cache))
     (loop for paragraph across (tuatara.display::bidi-cache-paragraphs cache)
           sum (tuatara.display::paragraph-octets paragraph))))

(defun bidi-case (line)
  "The levels and the order shown of LINE, written as a line of the Unicode
conformance file BidiCharacterTest.txt, as Tuatara works them out and as the
line wants them: four values, levels (NIL for a character left out) and
order, worked out then wanted."
  (destructuring-bind (codes direction level levels order) (uiop:split-string line :separator ";")
    (declare (ignore level))
    (flet ((numbers (text radix)
             (mapcar (lambda (word) (if (string= word "x") nil (parse-integer word :radix radix)))
                     (remove "" (uiop:split-string text :separator " ") :test #'string=))))
      (let* ((codes (coerce (numbers codes 16) 'vector))
             (classes (map 'simple-vector #'tuatara.display::code-bidi-class codes))
             (removed (map 'list (lambda (class) (member class '(:lre :rle :lro :rlo :pdf :bn))) classes)))
        (multiple-value-bind (resolved paragraph-level)
            (bidi-levels classes :codes codes
                                                  :paragraph-level (case (parse-integer direction) (0 0) (1 1)))
          (let ((shown (line-levels classes resolved paragraph-level)))
            (values (loop for level across shown for gone in removed collect (if gone nil level))
                    (loop for i across (visual-order shown) unless (nth i removed) collect i)
                    (numbers levels 10)
                    (numbers order 10))))))))

(define-test (bidi levels-as-unicode-gives-them)
  ;; lines of BidiCharacterTest.txt (Unicode 15.0): brackets, marks, numbers, isolates, embeddings, overrides
  (dolist (line '("05D0 0028 05D1 0029 0331;0;0;1 1 1 1 1;4 3 2 1 0"
                  "05D0 0028 0029 2680 0061 0028 0029 2681;1;1;1 1 1 1 2 1 1 1;7 6 5 4 3 2 1 0"
                  "05D0 0028 2680 0061 2681 0028 0029 0029;1;1;1 1 1 2 1 1 1 1;7 6 5 4 3 2 1 0"
                  "05D0 202A 05D1 202C 0020 0031 0020 0032;0;0;1 x 3 x 0 0 0 0;2 0 4 5 6 7"
                  "0061 202B 0062 202C 0020 0031 0020 0032;1;1;2 x 4 x 1 2 1 2;7 6 5 4 0 2"
                  #.(concatenate 'string "202E 0061 202A 0062 202C 2066 0063 2069 202A 0064 202C 0065 202C;2;0;"
                                 "x 1 x 2 x 1 2 1 x 2 x 1 x;11 9 7 6 5 3 1")
                  "202B 0061 0028 0062 202C 202E 0029;2;0;x 2 2 2 x x 1;6 1 2 3"))
    (multiple-value-bind (levels order wanted-levels wanted-order) (bidi-case line)
      (is equal wanted-levels levels "levels of ~a" line)
      (is equal wanted-order order "order of ~a" line))))

(define-test (bidi nothing-to-lay-out)
  ;; no characters: the paragraph's level alone
  (dolist (level '(nil 0 1))
    (is = (or level 0) (tuatara.display::resolve-levels (tuatara.display::make-bidi-scratch) 0 level :brackets t))))

(define-test (bidi paragraph-cut-short-not-found-again)
  ;; a kept paragraph used again and left on the way, by an error or C-g, is not found for the text it held before
  (let* ((cache (tuatara.display::make-bidi-cache))
         (rope (tuatara.text:string->rope (coerce (list #\a (code-char #x5d0) (code-char #x5d1) #\b) 'string)))
         (end (tuatara.text:rope-octet-length rope)))
    (flet ((levels ()
             ;; and where each character begins
             (let ((paragraph (tuatara.display::cached-paragraph cache rope 0 end :auto 0 4096)))
               (loop for i below 4 collect (list (aref (tuatara.display::bidi-paragraph-levels paragraph) i)
                                                 (aref (tuatara.display::bidi-paragraph-bytes paragraph) i))))))
      (let ((right (levels)))
        (is equal '((0 0) (1 1) (1 3) (0 5)) right)
        (sb-int:encapsulate 'tuatara.display::resolve-levels 'failing
                            (lambda (original &rest arguments)
                              (declare (ignore original arguments))
                              (error "Cut short.")))
        (unwind-protect
             (fail (tuatara.display::fill-paragraph cache (aref (tuatara.display::bidi-cache-paragraphs cache) 0)
                                                    (tuatara.text:string->rope "other text") 0 10 :auto nil nil 10))
          (sb-int:unencapsulate 'tuatara.display::resolve-levels 'failing))
        (is equal right (levels))))))

(define-test (bidi right-to-left-characters-all-found)
  ;; every character of a class that can change a line's order is found, and none other
  (let ((wrong (loop for code from 0 below char-code-limit
                     unless (eq (tuatara.display::right-to-left-code-p code)
                                (and (member (tuatara.display::code-bidi-class code)
                                             '(:r :al :an :lre :rle :lro :rlo :pdf :lri :rli :fsi :pdi))
                                     t))
                       collect code)))
    (is equal '() wrong)))

(defun bidi-rows (text width &rest keys)
  "TEXT laid out WIDTH columns wide, with KEYS for LAYOUT, :DIRECTION :AUTO unless given."
  (apply #'tuatara.display:layout (tuatara.text:string->rope text) 0 width 10 (append keys '(:direction :auto))))

(define-test (bidi rows-in-the-order-read)
  (let* ((hebrew (letters "abc " #x5D0 #x5D1 #x5D2 " def"))
         (row (aref (bidi-rows hebrew 20) 0)))
    ;; a run written from right to left turned round within a line written from left to right
    (is string= (letters "abc " #x5D2 #x5D1 #x5D0 " def") (tuatara.display:row-string row))
    (is eq :visual (tuatara.display:row-mixed row))
    ;; the first letter of the run, at offset 4, shown where the run ends
    (is equal '(0 6) (multiple-value-list (tuatara.display:point-row-column (bidi-rows hebrew 20) 4)))
    (is equal '(0 4) (multiple-value-list (tuatara.display:point-row-column (bidi-rows hebrew 20) 8)))
    ;; stored order without a direction
    (is string= hebrew (tuatara.display:row-string (aref (bidi-rows hebrew 20 :direction nil) 0))))
  ;; a line written from right to left: against the right edge, its number read from left to right,
  ;; its end shown left of it
  (let* ((text (letters #x5D0 #x5D1 #x5D2 " 123"))
         (rows (bidi-rows text 12))
         (row (aref rows 0)))
    (is string= (letters "     123 " #x5D2 #x5D1 #x5D0) (tuatara.display:row-string row))
    (is = 4 (tuatara.display:row-end-column row))
    (is equal '(0 4) (multiple-value-list (tuatara.display:point-row-column rows (utf-8-octet-count text))))
    (is equal '(0 11) (multiple-value-list (tuatara.display:point-row-column rows 0)))
    ;; the line point is on lit out to the edge: on that side, the blanks before its text
    (tuatara.display:apply-highlights rows (list (list 0 (1+ (utf-8-octet-count text)) :current-line)))
    (is eq :current-line (aref (tuatara.display:row-faces row) 0))
    (is eq :current-line (aref (tuatara.display:row-faces row) 4)))
  ;; brackets mirrored in text written from right to left
  (is string= (letters "(" #x5D1 ")" #x5D0)
      (string-left-trim " " (tuatara.display:row-string (aref (bidi-rows (letters #x5D0 "(" #x5D1 ")") 10) 0))))
  ;; every line written from right to left when told so, a line of Latin letters too
  (let ((row (aref (bidi-rows "abc" 6 :direction :right-to-left) 0)))
    (is string= "   abc" (tuatara.display:row-string row))
    (is = 2 (tuatara.display:row-end-column row)))
  ;; a mark stays after the letter it is on
  (let ((row (aref (bidi-rows (letters #x5D0 #x5B8 #x5D1) 10) 0)))
    (is string= (letters #x5D1 #x5D0 #x5B8)
        (string-left-trim " " (tuatara.display:row-string row)))))

(define-test (bidi wrapped-lines-ordered-row-by-row)
  ;; a line written from right to left, wrapped: each row in the order read, the first row's letters at the right
  (let* ((words (letters #x5D0 #x5D1 " " #x5D2 #x5D3 " " #x5D4 #x5D5))
         (rows (bidi-rows words 6 :wrap t :word-wrap t)))
    (is = 2 (length rows))
    (is string= (letters " " #x5D3 #x5D2 " " #x5D1 #x5D0) (tuatara.display:row-string (aref rows 0)))
    (is string= (letters "    " #x5D5 #x5D4) (tuatara.display:row-string (aref rows 1))))
  ;; a window beginning inside a line written from right to left: its rows still against the right edge
  (let* ((text (format nil "~c~a" (code-char #x5D0) (make-string 14 :initial-element #\x)))
         (rope (tuatara.text:string->rope text))
         (rows (tuatara.display:layout rope 11 10 3 :wrap t :direction :auto)))
    (is string= "     xxxxx" (tuatara.display:row-string (aref rows 0)))))

(define-test (bidi direction-controls-set-apart)
  ;; an override turns the letters within round, and each control shows as ? in :invisible-character
  (let* ((text (format nil "a~cbc~cd" (code-char #x202E) (code-char #x202C)))
         (row (aref (bidi-rows text 10) 0)))
    (is string= "a?cb?d" (tuatara.display:displayable (tuatara.display:row-string row)))
    (is eq :invisible-character (aref (tuatara.display:row-faces row) 1))
    (is eq :invisible-character (aref (tuatara.display:row-faces row) 4))
    (is eq :right-to-left (aref (tuatara.display:row-faces row) 2)))
  ;; and in stored order too
  (let ((row (aref (bidi-rows (format nil "a~cb" (code-char #x2067)) 10 :direction nil) 0)))
    (is eq :invisible-character (aref (tuatara.display:row-faces row) 1))))

(define-test (bidi left-to-right-rows-as-before)
  ;; text with no right-to-left character laid out alike with a direction and without, at the same cost
  (let* ((text (with-output-to-string (out)
                 (dotimes (i 60)
                   (format out "line ~d ab~cあ~cc~cd ~c 12,5 (x) [y]~%" i #\Tab (code-char #x301) (code-char #x200D)
                           (code-char #xE9)))))
         (rope (tuatara.text:string->rope text)))
    (flet ((rows (direction height) (tuatara.display:layout rope 0 30 height :direction direction :wrap t)))
      (loop for with across (rows :auto 40)
            for without across (rows nil 40)
            do (is string= (tuatara.display:row-string without) (tuatara.display:row-string with))
               (is equalp (tuatara.display:row-bytes without) (tuatara.display:row-bytes with))
               (is eq nil (tuatara.display:row-mixed with))
               (is eq nil (tuatara.display:row-end-column with)))
      (rows :auto 40) (rows nil 40)
      (flet ((per-row (direction)
               (/ (- (nth-value 2 (measuring (rows direction 40))) (nth-value 2 (measuring (rows direction 20)))) 20)))
        (is = (per-row nil) (per-row :auto))))))

(define-test (bidi cursor-and-region-in-a-session)
  (let ((text (letters "abc " #x5D0 #x5D1 #x5D2 " def")))
    ;; C-f goes through the text as stored; the cursor stands where the character is shown
    (let ((f (run-keys "C-f C-f C-f C-f C-f" :text text :width 30 :height 6)))
      (true (tuatara.frontend.fake:fake-frame-showing f (letters "abc " #x5D2 #x5D1 #x5D0 " def")))
      (is equal '(0 . 5) (tuatara.frontend.fake:fake-cursor f)))
    ;; the region over the first two letters of the run lights the two columns they are shown in
    (let* ((f (run-keys "C-f C-f C-f C-f C-SPC C-f C-f" :text text :width 30 :height 6))
           (spans (aref (tuatara.frontend.fake:fake-spans f) 0)))
      (flet ((lit-p (column)
               (some (lambda (span)
                       (destructuring-bind (from below face) span
                         (and (<= from column) (< column below)
                              (if (listp face) (member :region face) (eq face :region)))))
                     spans)))
        (true (lit-p 5))
        (true (lit-p 6))
        (false (lit-p 4))
        (false (lit-p 3))))
    ;; text-direction-mode: the characters in the order stored, and back
    (let ((f (run-keys "M-x t e x t - d i r e c t i o n - m o d e RET" :text text :width 30 :height 6)))
      (true (search text (tuatara.frontend.fake:fake-screen-line f 0))))))

(define-test (bidi lines-cost-no-more-garbage-for-their-length)
  ;; a right-to-left line typed at, a letter at a time, laid out after each: worked out again in the room kept,
  ;; no garbage for each character more of the line (the room grows by half as much again when it must)
  (flet ((garbage (length)
           (let* ((cache (tuatara.display:make-bidi-cache))
                  (line (with-output-to-string (out)
                          (dotimes (i length)
                            (write-char (code-char (+ #x5D0 (mod i 20))) out)
                            (when (zerop (mod i 7)) (write-char #\Space out)))))
                  (rope (tuatara.text:string->rope (format nil "~a~%" line)))
                  (end (utf-8-octet-count line))
                  (typed (loop for i below 5
                               collect (setf rope (tuatara.text:rope-insert rope (+ end (* 2 i)) (letters #x5D3))))))
             ;; what each text works out for itself the first time it is laid out, whatever its direction, first
             (dolist (rope typed) (tuatara.display:layout rope 0 60 10))
             (tuatara.display:layout (first typed) 0 60 10 :direction :auto :bidi cache)
             ;; the threads of the session before, such as the syntax helpers starting, make garbage of their own
             (tuatara.bench::wait-for-others-quiet)
             (nth-value 2 (measuring (dolist (rope (rest typed))
                                       (tuatara.display:layout rope 0 60 10 :direction :auto :bidi cache)))))))
    (garbage 2000) (garbage 4000)
    (let ((each (/ (- (loop repeat 3 minimize (garbage 4000)) (loop repeat 3 minimize (garbage 2000))) 2000 4)))
      (true (< each 1) "~,2f octets for each character more of a line laid out" each))))

(defun laid-out-and-let-go (cache)
  "A weak pointer to a text of right-to-left letters laid out with CACHE and
held by nothing else."
  (let ((rope (tuatara.text:string->rope (letters "abc " #x5D0 #x5D1 #x5D2))))
    (tuatara.display:layout rope 0 20 5 :direction :auto :bidi cache)
    (sb-ext:make-weak-pointer rope)))

(define-test (bidi kept-within-bounds)
  ;; a window scrolled along a line of two million right-to-left letters keeps no more than its bound
  (let* ((rope (tuatara.text:string->rope (make-string 2000000 :initial-element (code-char #x5D0))))
         (cache (tuatara.display:make-bidi-cache)))
    (loop for start from 0 below 4000000 by 100000
          do (tuatara.display:layout rope (tuatara.text:rope-char-start rope start) 80 10 :wrap t :direction :auto
                                     :bidi cache))
    (let ((octets (bidi-cache-octets cache)))
      (true (< octets (* 16 1024 1024)) "~:d octets kept" octets)))
  ;; a text no longer shown is not kept: the paragraphs let go of it, and it can be collected
  (let* ((cache (tuatara.display:make-bidi-cache))
         (gone (laid-out-and-let-go cache)))
    (dotimes (i 3)
      (tuatara.display:layout (tuatara.text:string->rope (format nil "x~d" i)) 0 20 5 :direction :auto :bidi cache))
    (true (every (lambda (paragraph) (null (tuatara.display::bidi-paragraph-rope paragraph)))
                 (tuatara.display::bidi-cache-paragraphs cache)))
    (sb-ext:gc :full t)
    (sb-ext:gc :full t)
    (false (sb-ext:weak-pointer-value gone)))
  ;; a window showing another buffer keeps nothing of the one before
  (with-test-buffer (a "*rtl-a*" :text (letters #x5D0 #x5D1))
    (with-test-buffer (b "*rtl-b*" :text "x")
      (let ((window (tuatara.display:make-window a :width 20 :height 5)))
        (tuatara.display:window-ensure-point-visible window)
        (true (tuatara.display::window-bidi window))
        (tuatara.display:set-window-buffer window b)
        (false (tuatara.display::window-bidi window))))))

(define-test (bidi direction-from-a-letter-past-the-rows-shown)
  ;; a line whose first letter is past the end of the row shown, cut off: written from right to left
  (let ((row (aref (bidi-rows (letters "1 2 3 4 5 6 7 8 9 " #x5D0 #x5D1) 6) 0)))
    (true (tuatara.display:row-truncated-p row))
    (is eq :visual (tuatara.display:row-mixed row))
    (is string= "3 2 1" (string-trim " " (tuatara.display:row-string row))))
  ;; and from left to right when its first letter is: as stored
  (let ((row (aref (bidi-rows (letters "1 2 3 4 5 6 7 8 9 a " #x5D0) 6) 0)))
    (is eq nil (tuatara.display:row-mixed row))))

(define-test (bidi direction-looked-for-near-the-line-start)
  ;; a long line of digits, its first letter far into it: taken as written from left to right, the line not
  ;; read to that letter for each layout
  (let* ((digits (make-string (* 2 tuatara.display::*direction-reach*) :initial-element #\1))
         (row (aref (bidi-rows (concatenate 'string digits (letters #x5D0 #x5D1)) 6) 0)))
    (true (tuatara.display:row-truncated-p row))
    (is eq nil (tuatara.display:row-mixed row))
    (is string= "111111" (tuatara.display:row-string row))))

(define-test (bidi tabs-keep-their-columns)
  ;; lines written from right to left set against the right edge: what follows a tab begins at the same column
  (let* ((rows (bidi-rows (letters #x5D0 #\Tab #x5D1 #\Newline #x5D0 #x5D1 #x5D2 #\Tab #x5D3) 20)))
    (is = (position (code-char #x5D1) (tuatara.display:row-string (aref rows 0)))
        (position (code-char #x5D3) (tuatara.display:row-string (aref rows 1))))))

(define-test (bidi far-stretches-shown-as-stored)
  ;; a stretch far into a long line, after an override on it: in the order stored, its letters marked
  (let* ((line (concatenate 'string (string (code-char #x202E)) (make-string 300000 :initial-element #\x)
                            (letters #x5D0 #x5D1 #x5D2)))
         (rope (tuatara.text:string->rope line))
         (at (- (length (sb-ext:string-to-octets line :external-format :utf-8)) 6))
         (rows (tuatara.display:layout rope (tuatara.text:rope-char-start rope (- at 4)) 20 1 :wrap t :direction :auto))
         (row (aref rows 0)))
    (true (search (letters #x5D0 #x5D1 #x5D2) (tuatara.display:row-string row)))
    (is eq nil (tuatara.display:row-mixed row))
    (true (find-if (lambda (face) (or (eq face :stored-order) (and (listp face) (member :stored-order face))))
                   (tuatara.display:row-faces row)))))

(define-test (bidi arabic-letters-joined)
  ;; كتب كتب in a line: each word's letters in the forms that join them, as a terminal is sent them
  (let* ((rows (bidi-rows (letters #x643 #x62A #x628 " " #x643 #x62A #x628) 20))
         (row (aref rows 0))
         (shown (tuatara.display:joined-arabic (tuatara.display:row-string row) (tuatara.display:row-spans row))))
    (is string= (letters #xFE90 #xFE98 #xFEDB " " #xFE90 #xFE98 #xFEDB) (string-left-trim " " shown))
    ;; the text itself as stored
    (is string= (letters #x628 #x62A #x643 " " #x628 #x62A #x643)
        (string-left-trim " " (tuatara.display:row-string row))))
  ;; a lone letter, and stored order: left as it is
  (is string= (letters "a " #x628) (tuatara.display:joined-arabic (letters "a " #x628) '()))
  ;; a word partly marked, a match on half of it: joined whole all the same
  (let ((word (letters #x627 #x628 #x62D #x631 #x628 #x645)))
    (is string= (letters #xFE8E #xFE92 #xFEA3 #xFEAE #xFE92 #xFEE3)
        (tuatara.display:joined-arabic word '((0 6 (:right-to-left)))))
    (is string= (letters #xFE8E #xFE92 #xFEA3 #xFEAE #xFE92 #xFEE3)
        (tuatara.display:joined-arabic word '((0 2 (:right-to-left)) (2 6 (:right-to-left :match)))))
    (is string= (letters #xFE8E #xFE92 #xFEA3 #xFEAE #xFE92 #xFEE3)
        (tuatara.display:joined-arabic word '((0 2 (:right-to-left)) (2 4 (:right-to-left :match))
                                              (4 6 (:right-to-left))))))
  ;; Persian letters join as Arabic ones do: پیچ, peh, Farsi yeh and tcheh
  (is string= (letters #xFB7B #xFBFF #xFB58)
      (tuatara.display:joined-arabic (letters #x686 #x6CC #x67E) '((0 3 (:right-to-left))))))

(define-test (bidi clicks-and-moves-left-of-a-line)
  ;; left of a line written from right to left set against the right edge: its end, as a click or a move takes it
  (let* ((text (letters #x5D0 #x5D1 #x5D2))
         (row (aref (bidi-rows text 12) 0)))
    (is = 6 (tuatara.display:row-position-at row 0))
    (is = 6 (tuatara.display:row-position-at row 8))
    (is = 4 (tuatara.display:row-position-at row 9))
    (is = 0 (tuatara.display:row-position-at row 11))))

(define-test (bidi stored-order-where-it-must-be)
  ;; a file opened safely shows the order stored unless *text-direction-when-safe*, and so does a terminal
  ;; that turns such text round itself
  (with-test-buffer (b "*safe-rtl*" :text "x")
    (false (tuatara.defaults::text-direction-as-stored-p b))
    (setf (tuatara.io:safe-visit-p b) t)
    (true (tuatara.defaults::text-direction-as-stored-p b))
    (is eq nil (tuatara.defaults::text-direction-p b))
    (let ((tuatara-user:*text-direction-when-safe* t))
      (is eq :auto (tuatara.defaults::text-direction-p b))))
  (with-environment-variable ("KONSOLE_VERSION" "240800")
    (true (tuatara.frontend:frontend-reorders-text-p (tuatara.frontend.tui:make-tui-frontend))))
  (false (tuatara.frontend:frontend-reorders-text-p (tuatara.frontend.fake:make-fake-frontend))))

(define-test (bidi first-strong-isolates-in-one-pass)
  ;; each first-strong isolate takes the direction of the first letter inside it, the isolates within passed over,
  ;; as a look from it to its end gives, for random paragraphs of isolates, letters and paragraph ends
  (let ((*random-state* (sb-ext:seed-random-state 2068))
        (kinds #(:l :r :al :on :fsi :fsi :lri :rli :pdi :pdi :b))
        (wrong '()))
    (dotimes (trial 2000)
      (let* ((n (1+ (random 40)))
             (classes (coerce (loop repeat n collect (svref kinds (random (length kinds)))) 'simple-vector))
             (scratch (tuatara.display::bidi-scratch-room (tuatara.display::make-bidi-scratch) n))
             (types (tuatara.display::bidi-scratch-types scratch))
             (match (tuatara.display::bidi-scratch-match scratch)))
        (replace (tuatara.display::bidi-scratch-classes scratch) classes)
        (replace types classes)
        (tuatara.display::matching-isolates scratch n)
        (tuatara.display::first-strong-isolates scratch n)
        (dotimes (i n)
          (when (eq (svref classes i) :fsi)
            (let ((end (if (minusp (aref match i)) n (aref match i))))
              (unless (eq (if (eql 1 (tuatara.display::first-strong-level classes (1+ i) end)) :rli :lri)
                          (svref types i))
                (push (list i classes) wrong)))))))
    (false wrong "isolates given the wrong direction: ~s" (first wrong)))
  ;; a paragraph of nothing but such isolates, none of them ended, is worked out in time growing with its length
  (let ((start (monotonic-seconds)))
    (bidi-levels (make-array 40000 :initial-element :fsi))
    (let ((seconds (- (monotonic-seconds) start)))
      (true (< seconds 0.3) "~,2f s for 40000 isolates" seconds))))

(defun levels-of-those-removed (classes levels paragraph-level)
  "The levels of a paragraph of CLASSES at LEVELS, those of the characters
removed from the working out worked out anew, plainly: an end of embedding at
the level of the first character after it that takes part, any other at that of
the one before it, the paragraph's level where there is none."
  (let ((levels (copy-seq levels)) (n (length classes)))
    (flet ((removed-p (i) (tuatara.display::removed-class-p (svref classes i))))
      (dotimes (i n levels)
        (when (removed-p i)
          (setf (aref levels i)
                (if (eq (svref classes i) :pdf)
                    (let ((after (loop for j from (1+ i) below n unless (removed-p j) return j)))
                      (if after (aref levels after) paragraph-level))
                    (if (plusp i) (aref levels (1- i)) paragraph-level))))))))

(define-test (bidi ends-of-embeddings-in-one-pass)
  ;; each end of embedding is at the level of the first character after it that takes part, in random paragraphs
  (let ((*random-state* (sb-ext:seed-random-state 2323))
        (kinds #(:l :r :al :en :an :on :ws :nsm :bn :lre :rle :lro :rlo :pdf :pdf :pdf :lri :rli :pdi))
        (wrong '()))
    (dotimes (trial 2000)
      (let ((classes (coerce (loop repeat (1+ (random 40)) collect (svref kinds (random (length kinds))))
                             'simple-vector)))
        (multiple-value-bind (levels paragraph-level) (bidi-levels classes)
          (unless (equalp levels (levels-of-those-removed classes levels paragraph-level)) (push classes wrong)))))
    (false wrong "levels of those removed wrong: ~s" (first wrong)))
  ;; a paragraph of nothing but such ends, as a hostile file may hold, is worked out in time growing with its length
  (let ((start (monotonic-seconds)))
    (bidi-levels (make-array 43690 :initial-element :pdf))
    (let ((seconds (- (monotonic-seconds) start)))
      (true (< seconds 0.3) "~,2f s for 43690 ends of embeddings" seconds))))

(define-test (bidi paragraph-past-the-bound-of-all)
  ;; a paragraph taking more than all those kept may is worked out all the same when none is kept yet
  (let* ((tuatara.display::*bidi-paragraph-octets* 1000)
         (rope (tuatara.text:string->rope (make-string 4000 :initial-element (code-char #x5D0))))
         (paragraph (tuatara.display::cached-paragraph (tuatara.display:make-bidi-cache) rope 0
                                                       (tuatara.text:rope-octet-length rope) :auto 0 100000)))
    (is = 4000 (tuatara.display::bidi-paragraph-count paragraph))
    (is = 1 (tuatara.display::bidi-paragraph-level paragraph))))
