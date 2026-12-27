;;;; test/simple.lisp --- Emacs's simple.el commands, case by case as Emacs does them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test simple
  :description "Basic editing commands, checked case by case against the results expected: RET and C-o
with counts, M-^ joining lines (with C-u, a selection, brackets and Lisp's quote marks), M-\\ and M-SPC
and the spaces about point, M-m, C-x C-o and the blank lines, delete-trailing-whitespace (form feeds
kept, the blank lines at the end, a selection).")

(defparameter *editing-cases*
  '(
    (:lisp-mode "(a b<POINT> c d)" "M-x n e w l i n e RET" "(a b
   <POINT>c d)")
    (:lisp-mode "(a b<POINT> c d)" "C-u 5 M-x n e w l i n e RET" "(a b




   <POINT>c d)")
    (:lisp-mode "(a b <POINT>c d)" "M-x n e w l i n e RET" "(a b
   <POINT>c d)")
    (:text-mode "some text   <POINT>" "M-x n e w l i n e RET" "some text
<POINT>")
    (:lisp-mode "(a b<POINT> c d)" "C-o" "(a b<POINT>
 c d)")
    (:lisp-mode "(a b<POINT> c d)" "C-u 5 C-o" "(a b<POINT>




 c d)")
    (:lisp-mode "(a b <POINT>c d)" "C-o" "(a b <POINT>
c d)")
    (nil " first 
 second 
 third 
 fourth <POINT>" "M-^" " first 
 second 
 third<POINT> fourth ")
    (nil " first 
 second 
 third<POINT> fourth " "M-^" " first 
 second<POINT> third fourth ")
    (nil "<POINT> first 
 second third fourth " "C-u M-^" " first<POINT> second third fourth ")
    (nil "<MARK> first 
 second 
 third <POINT>" "M-^" " first<POINT> second third ")
    (nil "

 third 
 
 
 sixth 

<POINT>" "M-^" "

 third 
 
 
 sixth 
<POINT>")
    (nil "

 third 
 
 
 sixth 
<POINT>" "M-^" "

 third 
 
 
 sixth<POINT>")
    (nil "

 third 
 
 
 sixth<POINT>" "M-^" "

 third 
 
<POINT>sixth")
    (nil "<POINT>

 third 
 
sixth" "C-u M-^" "<POINT>
 third 
 
sixth")
    (nil "<POINT>
 third 
 
sixth" "C-u M-^" "<POINT>third 
 
sixth")
    (nil "<POINT>third 
 
sixth" "C-u M-^" "third<POINT>
sixth")
    (nil "third<POINT>
sixth" "C-u M-^" "third<POINT> sixth")
    (nil " first 
 second 
 third <POINT>" "C-u M-^" " first 
 second 
 third <POINT>")
    (nil " first <POINT>
 second 
 third " "M-^" "<POINT> first 
 second 
 third ")
    (nil " first<MARK> 
<POINT> second 
 third 
 fourth " "M-^" " first<POINT> second 
 third 
 fourth ")
    (:lisp-mode "(foo
   <POINT>bar)" "M-^" "(foo<POINT> bar)")
    (:lisp-mode "(foo
  <POINT>)" "M-^" "(foo<POINT>)")
    (:lisp-mode "'
  <POINT>(a)" "M-^" "'<POINT>(a)")
    (:lisp-mode "(
  <POINT>a)" "M-^" "(<POINT>a)")
    (:emacs-lisp-mode "'
  <POINT>(a)" "M-^" "'<POINT>(a)")
    (:scheme-mode "(a '
  <POINT>(b))" "M-^" "(a '<POINT>(b))")
    (nil "a  <POINT>  b" "M-\\" "a<POINT>b")
    (nil "a  <POINT>  b" "C-u M-\\" "a<POINT>  b")
    (nil "a  <POINT>  b" "M-x j u s t - o n e - s p a c e RET" "a <POINT>b")
    (nil "a  <POINT>  b" "C-u 3 M-x j u s t - o n e - s p a c e RET" "a   <POINT>b")
    (nil "a 
 <POINT> 
 b" "C-u - 1 M-x j u s t - o n e - s p a c e RET" "a <POINT>b")
    (nil "a  <POINT>  b" "M-SPC" "a <POINT>b")
    (nil "a  <POINT>  b" "M-SPC M-SPC" "a<POINT>b")
    (nil "a  <POINT>  b" "M-SPC M-SPC M-SPC" "a  <POINT>  b")
    (nil "   foo<POINT>" "M-m" "   <POINT>foo")
    (nil "  	 <POINT>" "M-m" "  	 <POINT>")
    (nil "a


<POINT>

b" "C-x C-o" "a
<POINT>
b")
    (nil "a
<POINT>
b" "C-x C-o" "a
<POINT>b")
    (nil "a<POINT>


b" "C-x C-o" "a<POINT>
b")
    (nil "a

<POINT>
" "C-x C-o" "a
<POINT>")
    (nil "<POINT>


b" "C-x C-o" "<POINT>
b")
    (nil "a
  
<POINT> 	 
  
b" "C-x C-o" "a
<POINT> 	 
b")
    (nil " <FF> 
 <FF> <FF> 

last
<POINT>" "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" " <FF>
 <FF> <FF>

last
<POINT>")
    (nil "a  
b	


<POINT>" "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" "a
b
<POINT>")
    (nil "a  
<MARK>b  
c  <POINT>
d  

" "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" "a  
b
c<POINT>
d  

")
    )
  "Each case: a major mode or NIL, a text, the keys typed on it and the text expected after them.")

(defparameter *selection-and-count-cases*
  '(;; DEL and <delete> take the selection, C-d a character
    (nil "a<MARK>bcd<POINT>e" "DEL" "a<POINT>e")
    (nil "a<POINT>bcd<MARK>e" "<delete>" "a<POINT>e")
    (nil "a<MARK>bcd<POINT>ef" "C-d" "a<MARK>bcd<POINT>f")
    ;; with a count, characters; with 1, the selection
    (nil "a<MARK>bcd<POINT>e" "C-u 2 DEL" "a<MARK>b<POINT>e")
    (nil "a<MARK>bcd<POINT>e" "C-u 1 DEL" "a<POINT>e")
    ;; nothing selected
    (nil "ab<POINT>cd" "C-SPC DEL C-g" "a<POINT>cd")
    (nil "ab<POINT>cd" "<delete>" "ab<POINT>d")
    ;; the selection and what is typed after it are two steps
    (nil "a<MARK>bcd<POINT>e" "DEL x y C-x u" "a<POINT>e")
    (nil "a<MARK>bcd<POINT>e" "DEL x y C-x u C-x u" "a<POINT>bcde")
    ;; not put in the kill ring
    (nil "a<MARK>bcd<POINT>e" "M-w C-SPC C-a DEL C-y" "bcd<POINT>e")
    ;; the mark
    (nil "ab<POINT>cd" "C-SPC C-f C-g C-x C-x" "ab<POINT>c<MARK>d")
    (nil "ab<POINT>cd" "C-SPC C-f C-g C-u C-x C-x" "ab<POINT>cd")
    (nil "ab<POINT>cd" "C-SPC C-f C-u C-x C-x" "ab<POINT>cd")
    ;; yanking: the newest kill, the second, round the ring, and with C-u alone point before it
    (nil "<POINT>one
two" "C-k C-n C-k C-y" "
two<POINT>")
    (nil "<POINT>one
two" "C-k C-n C-k C-u 2 C-y" "
one<POINT>")
    (nil "<POINT>one
two" "C-k C-n C-k C-u 3 C-y" "
two<POINT>")
    (nil "<POINT>one
two" "C-k C-n C-k C-u C-y" "
<POINT>two")
    (nil "<POINT>one
two" "C-k C-n C-k C-u C-y C-x C-x" "
<MARK>two<POINT>")
    ;; and with a minus alone the kill two back round the ring
    (nil "<POINT>one
two
three" "C-k C-n C-k C-n C-k C-u - C-y" "

two<POINT>")
    ;; C-u C-u sets the mark, a number typed goes to it
    (nil "ab<POINT>cd" "C-SPC C-f C-g C-u 1 6 C-SPC" "ab<POINT>cd")
    ;; tenths of the buffer
    (nil "0<POINT>
2
4
6
8
" "C-u 5 M-<" "0
2
4
<POINT>6
8
")
    (nil "0<POINT>
2
4
6
8
" "C-u 2 M->" "0
2
4
6
8
<POINT>")
    (nil "0<POINT>
2
4
6
8
" "C-u 9 M->" "0
<POINT>2
4
6
8
")
    (nil "0
2<POINT>
4
" "C-u 0 M-< C-u C-SPC" "0
2<POINT>
4
")
    ;; a minus alone is a count of -1: the edge or the line after, the mark set
    (nil "0
2<POINT>
4
" "C-u - M-<" "0
<POINT>2
4
")
    (nil "0
2<POINT>
4
" "C-u - M-> C-u C-SPC" "0
2<POINT>
4
")
    ;; undo with a count; C-u and a minus alone are one
    (nil "<POINT>abcde" "C-d C-f C-d C-f C-d C-u 2 C-x u" "b<POINT>cde")
    (nil "<POINT>abcde" "C-d C-f C-d C-f C-d C-u C-x u" "bd<POINT>e")
    (nil "<POINT>abcde" "C-d C-f C-d C-f C-d C-u - C-x u" "bd<POINT>e")
    (nil "<POINT>abcde" "C-d C-f C-d C-f C-d C-u 3 C-x u C-u C-x U" "<POINT>bcde")
    (nil "<POINT>one
two" "C-k C-n C-k C-u 2 C-x u" "<POINT>one
two")
    (nil "<POINT>one
two" "C-k C-n C-k C-u 9 C-x u" "<POINT>one
two")
    (nil "<POINT>one
two" "C-k C-n C-k C-u 0 C-x u" "
<POINT>"))
  "Keys whose count or selection matters, each case as in *EDITING-CASES*.")

(define-test (simple selections-and-counts)
  (let ((tuatara.defaults::*modal-editing* nil))
    (loop for (mode text keys expected) in *selection-and-count-cases*
          do (multiple-value-bind (plain point mark) (point-and-mark-text text)
               (let ((editor (nth-value 1 (session-in mode plain keys :point point :mark mark :width 100))))
                 (is string= expected (text-with-marks (session-buffer editor)) "~s then ~a" text keys))))))

(define-test (simple redo-with-a-count)
  (flet ((said (keys)
           (multiple-value-bind (f editor)
               (session-in nil (format nil "one~%two") (concatenate 'string "C-k C-n C-k " keys) :width 100)
             (list (session-text editor) (echo-text f)))))
    (is string= (string #\Newline) (first (said "C-u 2 C-x u C-u 2 C-x U")))
    (is equal (list (string #\Newline) "Nothing more to redo") (said "C-u 2 C-x u C-u 3 C-x U"))
    (is equal (list (format nil "one~%two") "Nothing more to undo") (said "C-u 9 C-x u"))))

(define-test (simple minus-alone-scrolls-a-screenful-the-other-way)
  (let ((tuatara.defaults::*modal-editing* nil) (text (format nil "~{~d~%~}" (loop for n below 100 collect n))))
    (flet ((top (keys)
             (let ((start nil))
               (run-keys (list keys (lambda ()
                                      (setf start (tuatara.display:window-start (tuatara.defaults::current-window)))))
                         :text text :height 12)
               start)))
      (is = (top "C-v") (top "C-u - M-v"))
      (is = (top "C-v") (top "C-v C-v C-u - C-v")))))

(define-test (simple no-fill-column-from-a-bare-prefix)
  ;; C-u alone is no column, and the column is asked for
  (flet ((column (keys)
           (tuatara.defaults::buffer-fill-column (session-buffer (nth-value 1 (run-keys keys :text "ab" :width 80))))))
    (is = (column "C-f") (column "C-u C-x f RET"))
    (is = 30 (column "C-u 3 0 C-x f"))))

(define-test (simple count-of-undos-at-every-cursor)
  ;; C-u alone is one
  (is string= (format nil "bc~%bc")
      (with-modal-layer
        (session-text (nth-value 1 (run-keys "t d l d C-u u" :text (format nil "abc~%abc"))))))
  (is string= (format nil "abc~%abc")
      (with-modal-layer
        (session-text (nth-value 1 (run-keys "t d l d C-u 2 u" :text (format nil "abc~%abc")))))))

(define-test (simple letters-with-an-accent-apart)
  ;; a letter and the accent joined to it are one character, and in a word: decomposed e, U+0301
  (let ((tuatara.defaults::*modal-editing* nil) (accent (string (code-char #x301))))
    (flet ((check (text keys expected)
             (let ((text (substitute (char accent 0) #\^ text)) (expected (substitute (char accent 0) #\^ expected)))
               (multiple-value-bind (plain point mark) (point-and-mark-text text)
                 (is string= expected
                     (let ((editor (nth-value 1 (session-in nil plain keys :point point :mark mark))))
                       (text-with-marks (session-buffer editor)))
                     "~s then ~a" text keys)))))
      (check "<POINT>e^lan vital" "M-f" "e^lan<POINT> vital")
      (check "cafe^<POINT> noir" "M-b" "<POINT>cafe^ noir")
      (check "<POINT>...^ e^" "M-f" "...^ e^<POINT>")
      (check "<POINT>e^lan vital" "M-c M-c" "E^lan Vital<POINT>")
      (check "e^<POINT>ab" "C-t" "ae^<POINT>b")
      (check "ab<POINT>e^" "C-t" "ae^b<POINT>")
      (check "abe^<POINT>" "C-t" "ae^b<POINT>")))
  (let ((text (format nil "cafe~c e~:*~clan" (code-char #x301))))
    (is = 5 (tuatara.command::minibuffer-word-end text 0))
    (is = 0 (tuatara.command::minibuffer-word-start text 5))
    (is = 6 (tuatara.command::minibuffer-word-start text (length text)))
    (is = 2 (multiple-value-bind (see totals) (tuatara.defaults::text-counter nil '(() 0))
              (map nil see text)
              (nth-value 1 (funcall totals))))
    (is eq :words (tuatara.defaults::match-case-kind (format nil "E~clan" (code-char #x301))))
    (is string= (format nil "E~clan" (code-char #x301))
        (tuatara.defaults::case-like (format nil "e~clan" (code-char #x301)) :words))))

(defun point-and-mark-text (text)
  "TEXT with <POINT>, <MARK> and <FF> (a form feed) taken out, and the offsets
where <POINT> and <MARK> were, as three values; NIL for one not there."
  (let* ((text (cl-ppcre:regex-replace-all "<FF>" text (string (code-char 12))))
         (point (search "<POINT>" text))
         (text (if point (concatenate 'string (subseq text 0 point) (subseq text (+ point 7))) text))
         (mark (search "<MARK>" text))
         (text (if mark (concatenate 'string (subseq text 0 mark) (subseq text (+ mark 6))) text)))
    (when (and point mark (< mark point)) (decf point 6))
    ;; the buffer counts octets
    (flet ((octets (end) (length (tuatara.text:string-octets (subseq text 0 end)))))
      (values text (if point (octets point) 0) (and mark (octets mark))))))

(defun text-with-marks (buffer)
  "BUFFER's text with <POINT> where point is, and <MARK> where the mark is
while the selection is active; a form feed as <FF>."
  (let* ((text (tuatara.buffer:buffer-string buffer))
         (point (length (tuatara.buffer:buffer-string buffer :end (tuatara.buffer:buffer-point buffer))))
         (mark (and (tuatara.buffer:buffer-mark-active-p buffer)
                    (length (tuatara.buffer:buffer-string buffer :end (tuatara.buffer:buffer-mark buffer)))))
         (places (sort (remove nil (list (cons point "<POINT>") (and mark (cons mark "<MARK>")))) #'> :key #'car)))
    (dolist (place places)
      (setf text (concatenate 'string (subseq text 0 (car place)) (cdr place) (subseq text (car place)))))
    (cl-ppcre:regex-replace-all (string (code-char 12)) text "<FF>")))

(define-test (simple editing-cases)
  (loop for (mode text keys expected) in *editing-cases*
        do (multiple-value-bind (plain point mark) (point-and-mark-text text)
             (multiple-value-bind (f editor) (session-in mode plain keys :point point :mark mark :width 100)
               (declare (ignore f))
               (is string= expected (text-with-marks (session-buffer editor))
                   "~s then ~a~@[ in ~(~a~)~]" text keys mode)))))

(define-test (simple case-change-of-another-length)
  ;; a letter whose other case takes more or fewer octets: point ends after the word changed
  (loop for (text keys expected) in (list (list (format nil "<POINT>~cx yz" (code-char #x2C65)) "M-u"
                                                (format nil "~cX<POINT> yz" (code-char #x23A)))
                                          (list (format nil "<POINT>~cbc then" (code-char #x250)) "M-u"
                                                (format nil "~cBC<POINT> then" (code-char #x2C6F)))
                                          (list (format nil "<POINT>~cbc then" (code-char #x23A)) "M-l"
                                                (format nil "~cbc<POINT> then" (code-char #x2C65)))
                                          (list (format nil "<POINT>~cbc then" (code-char #x2C65)) "M-c M-c"
                                                (format nil "~cbc Then<POINT>" (code-char #x23A))))
        do (multiple-value-bind (plain point mark) (point-and-mark-text text)
             (let ((editor (nth-value 1 (session-in nil plain keys :point point :mark mark :width 100))))
               (is string= expected (text-with-marks (session-buffer editor)) "~s then ~a" text keys)))))

(define-test (simple newline-count-zero-inserts-none)
  ;; newline with a count of 0 inserts no line end and leaves the blanks before point, as open-line does
  (loop for keys in '("C-u 0 M-x n e w l i n e RET" "C-u 0 M-x o p e n - l i n e RET")
        do (let ((editor (nth-value 1 (session-in 'tuatara.defaults::lisp-mode "(a  b)" keys :point 3 :width 100))))
             (is string= "(a <POINT> b)" (text-with-marks (session-buffer editor)) "~a" keys))))

(defparameter *paragraph-cases*
  '(("o<POINT>ne two.~%three~%~%  four five~%six~%~%~%seven~%" "M-}" "one two.~%three~%<POINT>~%  four five~%six~%~%~%seven~%")
    ("o<POINT>ne two.~%three~%~%  four five~%six~%~%~%seven~%" "M-} M-}" "one two.~%three~%~%  four five~%six~%<POINT>~%~%seven~%")
    ("o<POINT>ne two.~%three~%~%  four five~%six~%~%~%seven~%" "M-} M-} M-}" "one two.~%three~%~%  four five~%six~%~%~%seven~%<POINT>")
    ("one two.~%three~%~%  four five~%six~%~%~%sev<POINT>en~%" "M-{" "one two.~%three~%~%  four five~%six~%~%<POINT>~%seven~%")
    ("one two.~%three~%~%  four five~%six~%~%~%sev<POINT>en~%" "M-{ M-{" "one two.~%three~%<POINT>~%  four five~%six~%~%~%seven~%")
    ("one two.~%three~%~%  four five~%six~%~%~%sev<POINT>en~%" "M-{ M-{ M-{" "<POINT>one two.~%three~%~%  four five~%six~%~%~%seven~%")
    ("one two.~%three~%~%  four five~%six~%~%~%sev<POINT>en~%" "C-u - 1 M-}" "one two.~%three~%~%  four five~%six~%~%<POINT>~%seven~%")
    ("One t<POINT>wo. Three four! Five?~%Six seven.~%~%Eight." "M-e" "One two.<POINT> Three four! Five?~%Six seven.~%~%Eight.")
    ("One t<POINT>wo. Three four! Five?~%Six seven.~%~%Eight." "M-e M-e M-e" "One two. Three four! Five?<POINT>~%Six seven.~%~%Eight.")
    ("One t<POINT>wo. Three four! Five?~%Six seven.~%~%Eight." "M-e M-e M-e M-e" "One two. Three four! Five?~%Six seven.<POINT>~%~%Eight.")
    ("One two. Three fo<POINT>ur! Five?" "M-a" "One two. <POINT>Three four! Five?")
    ("One two. Three fo<POINT>ur! Five?" "M-a M-a" "<POINT>One two. Three four! Five?")
    ("One two.~%~%Three f<POINT>our." "M-a M-a" "<POINT>One two.~%~%Three four.")
    ("He said \"Yes.\" Then l<POINT>eft. Done." "M-a M-e M-e" "He said \"Yes.\" Then left. Done.<POINT>")
    ("one tw<POINT>o three four" "M-@" "one tw<POINT>o<MARK> three four")
    ("one tw<POINT>o three four" "M-@ M-@" "one tw<POINT>o three<MARK> four")
    ("one tw<POINT>o three four" "C-u 3 M-@" "one tw<POINT>o three four<MARK>")
    ("a~%b~%~%c<POINT> d~%e~%~%f~%" "M-h" "a~%b~%<POINT>~%c d~%e~%<MARK>~%f~%")
    ("a~%b~%~%c<POINT> d~%e~%~%f~%g~%~%h~%" "M-h M-h" "a~%b~%<POINT>~%c d~%e~%~%f~%g~%<MARK>~%h~%")
    ("c<POINT> d~%e~%~%f~%" "M-h" "<POINT>c d~%e~%<MARK>~%f~%")
    ("One two. Th<POINT>ree four. Five six." "M-x m a r k - e n d - o f - s e n t e n c e RET" "One two. Th<POINT>ree four.<MARK> Five six.")
    ("One two. Th<POINT>ree four. Five six. Seven eight." "C-u 2 M-x m a r k - e n d - o f - s e n t e n c e RET" "One two. Th<POINT>ree four. Five six.<MARK> Seven eight."))
  "Paragraph and sentence motions and the mark commands, each as (TEXT KEYS
EXPECTED), ~% a newline; what Emacs 30 does with sentence-end-double-space NIL.")

(define-test (simple paragraphs-and-sentences)
  (loop for (text keys expected) in *paragraph-cases*
        do (multiple-value-bind (plain point mark) (point-and-mark-text (format nil text))
             (multiple-value-bind (f editor) (session-in :text-mode plain keys :point point :mark mark :width 100)
               (declare (ignore f))
               (is string= (format nil expected) (text-with-marks (session-buffer editor))
                   "~s then ~a" text keys)))))

(define-test (simple beyond-the-cases)
  ;; RET: the trailing spaces go with the new line end as one step, so C-x u takes both back
  (multiple-value-bind (f editor) (session-in :text-mode "some text   " "M-x n e w l i n e RET C-x u" :point 12)
    (declare (ignore f))
    (is string= "some text   " (session-text editor)))
  ;; inside a string the spaces stay
  (multiple-value-bind (f editor) (session-in :lisp-mode "(a \"b   c\")" "M-x n e w l i n e RET" :point 8)
    (declare (ignore f))
    (is string= (format nil "(a \"b   ~%c\")") (session-text editor)))
  ;; a negative count is refused
  (dolist (keys '("C-u - 1 C-o" "C-u - 1 M-x n e w l i n e RET"))
    (multiple-value-bind (f editor) (session-in nil "ab" keys :point 1)
      (is string= "ab" (session-text editor))
      (is string= "Repetition argument has to be non-negative" (echo-text f))))
  ;; what delete-trailing-whitespace did is said
  (flet ((said (text)
           (echo-text (session-in nil text "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" :width 100))))
    (is string= "Deleted trailing whitespace on 2 lines, and 2 blank lines at the end"
        (said (format nil "a  ~%b ~%c~%~%~%")))
    (is string= "Deleted 1 blank line at the end" (said (format nil "a~%~%")))
    (is string= "No trailing whitespace" (said (format nil "a~%b"))))
  ;; the line ends of a Windows file stay whole
  (with-test-directory (dir)
    (let ((path (merge-pathnames "crlf.txt" dir)))
      (put-file path (format nil "a  ~C~%b~C~C~%~C~%" #\Return #\Tab #\Return #\Return))
      (multiple-value-bind (f editor)
          (run-keys "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" :file (namestring path) :width 100)
        (declare (ignore f))
        (is string= (format nil "a~C~%b~C~%" #\Return #\Return) (session-text editor)))))
  ;; a large buffer is done in the background, with the same result
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 40)
        (tuatara.defaults::*rewrite-checkpoint* 16)
        (text (with-output-to-string (o) (dotimes (i 30) (format o "line ~d   ~%" i)))))
    (multiple-value-bind (f editor)
        (run-keys "M-x d e l e t e - t r a i l i n g - w h i t e s p a c e RET" :text text :width 120)
      (true (tuatara.frontend.fake:fake-frame-showing f "in the background"))
      (is string= (cl-ppcre:regex-replace-all " +\\n" text (string #\Newline)) (session-text editor)))))

(defparameter *transpose-cases*
  '(
    (nil "ab<POINT>cd" "C-t" "acb<POINT>d")
    (nil "abc<POINT>" "C-t" "acb<POINT>")
    (nil "abc<POINT>
def" "C-t" "acb<POINT>
def")
    (nil "<POINT>abc" "C-t" "ERROR Beginning of buffer")
    (nil "a<POINT>bcd" "C-u 2 C-t" "bca<POINT>d")
    (nil "abc<POINT>d" "C-u - 1 C-t" "ac<POINT>bd")
    (nil "a<MARK>bcd<POINT>e" "C-u 0 C-t" "a<POINT>ecd<MARK>b")
    (nil "aé<POINT>b" "C-t" "abé<POINT>")
    (nil "one <POINT>two three" "M-t" "two one<POINT> three")
    (nil "one two<POINT> three" "M-t" "one three two<POINT>")
    (nil "one tw<POINT>o three" "M-t" "one three two<POINT>")
    (nil "one two three<POINT>" "M-t" "ERROR Don't have two things to transpose")
    (nil "<POINT>one two three" "M-t" "two one<POINT> three")
    (nil "one <POINT>two three four" "C-u 2 M-t" "two three one<POINT> four")
    (nil "one two three <POINT>four" "C-u - 2 M-t" "three<POINT> one two four")
    (nil "one, <POINT>two. three" "M-t" "two, one<POINT>. three")
    (nil "a
b<POINT>
c" "C-x C-t" "b
a
<POINT>c")
    (nil "a<POINT>
b
c" "C-x C-t" "b
a
<POINT>c")
    (nil "a
b
c<POINT>" "C-x C-t" "a
c
b
<POINT>")
    (nil "a
b<POINT>
c
d" "C-u 2 C-x C-t" "b
c
a
<POINT>d")
    (nil "a
b
c
d<POINT>
e" "C-u - 2 C-x C-t" "c
<POINT>a
b
d
e")
    (nil "<MARK>a
b
c<POINT>
d" "C-u 0 C-x C-t" "<POINT>c
b
a
<MARK>d")
    (:lisp-mode "(s1) (s2) (s3) (s4) <POINT>(s5)" "C-u - 1 C-M-t" "(s1) (s2) (s4)<POINT> (s3) (s5)")
    (:lisp-mode "(s1) (s2) (s3) (s4) <POINT>(s5)" "C-u - 2 C-M-t" "(s1) (s4)<POINT> (s2) (s3) (s5)")
    (:lisp-mode "(foo bar<POINT> baz)" "C-M-t" "(foo baz bar<POINT>)")
    (:lisp-mode "(foo bar <POINT>baz)" "C-M-t" "(foo baz bar<POINT>)")
    (:lisp-mode "(foo (a b)<POINT> \"c d\")" "C-M-t" "(foo \"c d\" (a b)<POINT>)")
    (:lisp-mode "(foo b<POINT>ar baz)" "C-M-t" "(foo baz bar<POINT>)")
    (:lisp-mode "(foo bar baz qux<POINT>)" "C-u 2 C-M-t" "ERROR Not between two complete sexps")
    )
  "C-t, M-t, C-x C-t and C-M-t on each text, with the results expected; \"ERROR ...\" for what
is refused, the text left as it was.")

(define-test (simple transposing-cases)
  (loop for (mode text keys expected) in *transpose-cases*
        do (multiple-value-bind (plain point mark) (point-and-mark-text text)
             (multiple-value-bind (f editor) (session-in mode plain keys :point point :mark mark :width 100)
               (if (uiop:string-prefix-p "ERROR " expected)
                   (progn (is string= (subseq expected 6) (echo-text f) "~s then ~a" text keys)
                          (is string= plain (session-text editor) "~s then ~a" text keys))
                   (is string= expected
                       (text-with-marks (session-buffer editor))
                       "~s then ~a~@[ in ~(~a~)~]" text keys mode))))))

(defparameter *kill-cases*
  '(
    (nil "-2
-1
A<POINT>B
1
2
" "C-u 0 C-S-<backspace>" "-2
-1
<POINT>
1
2
" "AB")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u 1 C-S-<backspace>" "-2
-1
<POINT>1
2
" "AB
")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u 2 C-S-<backspace>" "-2
-1
<POINT>2
" "AB
1
")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u 3 C-S-<backspace>" "-2
-1
<POINT>" "AB
1
2
")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u 9 C-S-<backspace>" "-2
-1
<POINT>" "AB
1
2
")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u - 1 C-S-<backspace>" "-2
-1<POINT>
1
2
" "
AB")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u - 2 C-S-<backspace>" "-2<POINT>
1
2
" "
-1
AB")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u - 3 C-S-<backspace>" "<POINT>
1
2
" "-2
-1
AB")
    (nil "-2
-1
A<POINT>B
1
2
" "C-u - 9 C-S-<backspace>" "<POINT>
1
2
" "-2
-1
AB")
    (nil "<POINT>" "C-u - 1 C-S-<backspace>" "ERROR Beginning of buffer" nil)
    (nil "<POINT>" "C-u 1 C-S-<backspace>" "ERROR End of buffer" nil)
    (nil "-1
<POINT>" "C-u 1 C-S-<backspace>" "ERROR End of buffer" nil)
    (nil "-1
A<POINT>" "C-u 1 C-S-<backspace>" "-1
<POINT>" "A")
    (nil "<POINT>
1" "C-u - 1 C-S-<backspace>" "ERROR Beginning of buffer" nil)
    (nil "<POINT>A
1" "C-u 1 C-S-<backspace>" "<POINT>1" "A
")
    (nil "-1
<POINT>
1
" "C-u 1 C-S-<backspace>" "-1
<POINT>1
" "
")
    (nil "-1
<POINT>
1
" "C-u - 1 C-S-<backspace>" "-1<POINT>
1
" "
")
    (nil "-1
A<POINT>
1
" "C-u 1 C-S-<backspace>" "-1
<POINT>1
" "A
")
    (nil "-1
A<POINT>
1
" "C-u - 1 C-S-<backspace>" "-1<POINT>
1
" "
A")
    (nil "-1
<POINT>A
1
" "C-u 1 C-S-<backspace>" "-1
<POINT>1
" "A
")
    (nil "-1
<POINT>A
1
" "C-u - 1 C-S-<backspace>" "-1<POINT>
1
" "
A")
    (nil "one
two<POINT>
three
" "C-S-<backspace> C-S-<backspace>" "one
<POINT>" "two
three
")
    (nil "A<POINT>X<MARK>B" "C-w C-S-<backspace>" "<POINT>" "AXB")
    (nil "<POINT>a
b
c
d" "C-u 2 C-k" "<POINT>c
d" "a
b
")
    (nil "<POINT>a
b" "C-u 5 C-k" "<POINT>" "a
b")
    (nil "a
b
c<POINT>d" "C-u 0 C-k" "a
b
<POINT>d" "c")
    (nil "a
b
c<POINT>d" "C-u - 1 C-k" "a
<POINT>d" "b
c")
    (nil "ab<POINT>   
cd" "C-k" "ab<POINT>cd" "   
")
    (nil "ab<POINT> x
cd" "C-k" "ab<POINT>
cd" " x")
    (nil "<POINT>abcde" "M-z c" "<POINT>cde" "ab")
    (nil "<POINT>abcde abc123" "C-u 2 M-z c" "<POINT>c123" "abcde ab")
    (nil "<POINT>abcdeCXYZ" "M-z C" "<POINT>CXYZ" "abcde")
    (nil "<POINT>abcdeCXYZ" "M-z c" "<POINT>cdeCXYZ" "ab")
    (nil "abc<POINT>de" "C-u - 1 M-z a" "a<POINT>de" "bc")
    (nil "<POINT>abcde" "M-z z" "ERROR Search failed: \"z\"" nil)
    (nil "<POINT>abcde" "M-z C-b" "ERROR C-b is no character to zap to" nil)
    (nil "<POINT>héllo world" "M-z o" "<POINT>o world" "héll")
    (nil "<POINT>abcde" "M-x z a p - t o - c h a r RET c" "<POINT>de" "abc")
    (nil "<POINT>abcde abc123" "C-u 2 M-x z a p - t o - c h a r RET c" "<POINT>123" "abcde abc")
    (nil "abc<POINT>de" "C-u - 1 M-x z a p - t o - c h a r RET a" "<POINT>de" "abc")
    )
  "C-S-<backspace> (kill-whole-line), M-z (zap-up-to-char) and zap-to-char on each text, with the
results expected and what the kill ring then holds first; \"ERROR ...\" for what is refused.")

(define-test (simple killing-cases)
  (loop for (mode text keys expected kill) in *kill-cases*
        do (multiple-value-bind (plain point mark) (point-and-mark-text text)
             (multiple-value-bind (f editor) (session-in mode plain keys :point point :mark mark :width 100)
               (if (uiop:string-prefix-p "ERROR " expected)
                   (progn (is string= (subseq expected 6) (echo-text f) "~s then ~a" text keys)
                          (is string= plain (session-text editor) "~s then ~a" text keys))
                   (progn (is string= expected (text-with-marks (session-buffer editor)) "~s then ~a" text keys)
                          (is equal kill
                              (first (tuatara.command:editor-kill-ring editor)) "~s then ~a: the kill" text keys)))))))

(define-test (simple counting-words)
  ;; lines, sentences, words and characters, sentences two spaces apart (and one space
  ;; apart, below); blank lines at the end add no sentence
  (loop for (text . counts) in '(("Hello there, world. This is it.
Second line here" 2 2 9 48)
                                 ("One.  Two.  Three." 1 3 3 18)
                                 ("One. Two. Three." 1 1 3 16)
                                 ("A sentence.

A paragraph
of two lines

And a third." 6 3 10 51)
                                 ("\"Quoted.\"  Next one!  Really?  Yes" 1 4 5 34)
                                 ("héllo wörld, ça va? oui.  fin" 1 2 6 29)
                                 ("12.5 is a number.  x_y and don't" 1 2 10 32)
                                 ("no end at all" 1 1 4 13)
                                 ("end with newline.
" 1 1 3 18)
                                 ("Wait… what‽  Go." 1 2 3 16)
                                 ("" 0 0 0 0))
        do (let ((rope (tuatara.text:string->rope text)))
             (is equal counts
                 (multiple-value-list (tuatara.defaults::count-text rope 0
                                                                    (tuatara.text:rope-octet-length rope)
                                                                    :double-space t))
                 "~s" text)))
  ;; one space apart, as sentences are by default, a full stop and a blank end a sentence
  (loop for (text . counts) in '(("One. Two. Three." 1 3 3 16) ("One.  Two." 1 2 2 10) ("Dr. Smith. Yes" 1 2 3 14))
        do (let ((rope (tuatara.text:string->rope text)))
             (is equal counts
                 (multiple-value-list (tuatara.defaults::count-text rope 0 (tuatara.text:rope-octet-length rope)))
                 "~s" text)))
  ;; M-= says them, of the selection or the whole buffer
  (is string= "Buffer has 2 lines, 3 sentences, 9 words, and 48 characters"
      (echo-text (session-in nil (format nil "Hello there, world. This is it.~%Second line here") "M-=" :width 100)))
  (is string= "Region has 1 line, 1 sentence, 2 words, and 12 characters"
      (echo-text (session-in nil
                             (format nil "Hello there, world. This is it.~%Second line here") "M-="
                             :point 0
                             :mark 12
                             :width 100)))
  ;; a count that takes a while goes on in the background, said when it ends; C-x ... stops one
  (let ((tuatara.defaults::*count-wait* 0) (tuatara.defaults::*count-piece* 8)
        (text (with-output-to-string (o) (dotimes (i 200) (format o "Word ~d here.  " i)))))
    (multiple-value-bind (f editor) (with-jobs-held-past-their-wait (tuatara.defaults::count-job)
                                      (session-in nil text "M-=" :width 120))
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Counting the buffer in the background"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Buffer has 1 line, 200 sentences, 600 words, and 3,090 characters")))))

(define-test (simple counting-words-past-bad-octets-and-abbreviations)
  ;; an octet that is no part of a UTF-8 character is one character, as it is shown; an
  ;; abbreviation's full stop ends no sentence, as in the sentence commands and filling
  (loop for (octets . counts) in '((#(99 97 102 #xE9 32 97 117) 1 1 2 7)
                                   (#(#xE9 #xE9 32 #xC3 #xA9) 1 1 1 4)
                                   (#(#xA9 120 #xC3) 1 1 1 3)
                                   (#(120 #xF0 #x9F 32 #xFF) 1 1 1 5))
        do (let ((rope (tuatara.text:octets->rope (coerce octets '(vector (unsigned-byte 8))))))
             (is equal counts
                 (multiple-value-list (tuatara.defaults::count-text rope 0 (tuatara.text:rope-octet-length rope)))
                 "~s" octets)))
  (loop for (text . counts) in '(("Dr.  Smith went home.  He slept." 1 2 6 32)
                                 ("I met Mr.  Rotorua, e.g.  at noon.  Then." 1 2 9 41)
                                 ("End.  Dr.  Ann.  Taranaki." 1 3 4 26))
        do (let ((rope (tuatara.text:string->rope text)))
             (is equal counts
                 (multiple-value-list (tuatara.defaults::count-text rope 0
                                                                    (tuatara.text:rope-octet-length rope)
                                                                    :double-space t))
                 "~s" text))))

(define-test (simple counted-alike-in-any-pieces)
  ;; a character cut between the pieces the text is read in counts as one, however small the pieces
  (let* ((octets (coerce (append (coerce (tuatara.text:string-octets "Kia ora tūī ✓ 😀. Ōtaki!  ") 'list)
                                 '(#xE9 32 #xF0 #x9F 32 #xC3 #xA9 #xFF 10 #xE2 #x82))
                         '(vector (unsigned-byte 8))))
         (rope (tuatara.text:octets->rope octets))
         (whole (multiple-value-list (tuatara.defaults::count-text rope 0 (length octets)))))
    (dotimes (size 9)
      (let ((tuatara.defaults::*count-piece* (1+ size)))
        (is equal whole (multiple-value-list (tuatara.defaults::count-text rope 0 (length octets)))
            "pieces of ~d" (1+ size))))))

(defun large-text (turns text &key mode (width 100))
  "The text after TURNS typed on TEXT, each once the work in the background the
one before began is done, with any selection too large for the editor's
thread (*rewrite-threshold* 0)."
  (with-background ()
    (session-text (nth-value 1 (run-keys-in-turns (append turns '("")) :text text :width width :height 10 :mode mode)))))

(defun small-text (turns text &key mode (width 100))
  "The text after TURNS typed on TEXT, each once the work in the background the one before began is done."
  (session-text (nth-value 1 (run-keys-in-turns (append turns '("")) :text text :width width :height 10 :mode mode))))

(define-modal-test (simple large-selections)
  ;; a selection too large to work on at once is changed in the background, as the small one is at once
  (flet ((both (keys text &optional mode)
           (let ((small (small-text (list keys) text :mode mode))
                 (large (large-text (list keys) text :mode mode)))
             (is string= small large "~a on ~s" keys text)
             large)))
    ;; the case of the region, a word at a time
    (is string= "HELLO WORLD_WIDE" (both "% M-x u p c a s e - r e g i o n RET" "hello world_wide"))
    (is string= "hello world_wide" (both "% M-x d o w n c a s e - r e g i o n RET" "HELLO WORLD_WIDE"))
    (is string= "Hello World_Wide" (both "% M-x c a p i t a l i z e - r e g i o n RET" "hello WORLD_wide"))
    ;; joining lines: one space, or none by brackets
    (is string= (format nil "a b (c)d") (both "V j j j g j" (format nil "a~%  b~%(c~%)d")))
    (is string= (format nil "a b~%c") (both "V j g j" (format nil "a  ~%  b~%c")))
    (is string= "a b c" (both "% M-x j o i n - l i n e RET" (format nil "a~%  b~%c")))
    ;; commenting lines, and uncommenting them, and one undo
    (let ((mode 'tuatara.defaults::lisp-mode))
      (is string= (format nil ";; (foo)~%;;   (bar)~%") (both "V j C" (format nil "(foo)~%  (bar)~%") mode))
      (is string= (format nil "(foo)~%  (bar)~%") (both "V j C" (format nil ";; (foo)~%;;   (bar)~%") mode))
      (is string=
          (format nil "  ;; (foo)~%~%  ;;   (bar)~%")
          (both "V j j C" (format nil "  (foo)~%~%    (bar)~%") mode))
      (is string= (format nil ";; ;; a~%;; (b)~%") (both "V j C" (format nil ";; a~%(b)~%") mode))
      (is string= (format nil "(foo)~%  (bar)~%")
          (large-text '("V j C" "u") (format nil "(foo)~%  (bar)~%") :mode mode))))
  ;; and it goes there, saying so, each piece slowed so that the work is not done before the frame is drawn
  (with-background ()
    (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.1))))
      (flet ((shows (keys text words &optional mode)
               (true (tuatara.frontend.fake:fake-frame-showing
                      (run-keys-in-turns (list keys "") :text text :width 150 :height 10 :mode mode) words)
                     "~a" keys)))
        (shows "% M-x u p c a s e - r e g i o n RET" "hello" "Changing the case of the region in the background")
        (shows "V j g j" (format nil "a~%b") "Joining the lines in the background")
        (shows "V j C" (format nil "(a)~%(b)") "Commenting or uncommenting the lines in the background"
               'tuatara.defaults::lisp-mode))))
  ;; what has no way to the background says so and changes nothing
  (with-background ()
    (flet ((says (keys text what &optional mode)
             (let ((f (run-keys-in-turns (list keys "") :text text :width 120 :height 10 :mode mode)))
               (true (tuatara.frontend.fake:fake-frame-showing f (format nil "~a works on at most 0 B at once" what)) "~a" keys))))
      (says "% >" (format nil "(foo~%bar)") "Indenting" 'tuatara.defaults::lisp-mode)
      (says "% g q" (format nil "some words~%and more") "Filling")
      (says "% M-x e v a l - r e g i o n RET" "(+ 1 2)" "Evaluating" 'tuatara.defaults::lisp-mode)))
  ;; transposed far apart: the texts moved as they are, the same result
  (let ((plain (small-text '("w M-t") "hello world")))
    (is string= "world hello" plain)
    (let ((tuatara.buffer:*large-edit-octets* 0))
      (is string= plain (small-text '("w M-t") "hello world"))))
  ;; a paste repeated past what is kept as a string is made of the kill, not copied: the same text
  (let ((plain (small-text '("v l y C-u 3 p") "abc")))
    (let ((tuatara.defaults::*clipboard-size-limit* 2))
      (is string= plain (small-text '("v l y C-u 3 p") "abc"))))
  ;; pasting at every cursor more than is written at once is refused
  (with-background ()
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys-in-turns '("v l y t t C-u 3 p" "") :text (format nil "abc~%abc~%abc") :width 150 :height 10)
           "more than is written at once")))
  ;; banked lines of any size: copied as one kill, deleted and pasted over as one change
  (let* ((five (format nil "a~%b~%c~%d~%e"))
         (deleted (small-text '("m l j j m l d") five))
         (pasted (small-text '("v l y" "j m l j j m l p") five)))
    (let ((tuatara.defaults::*clipboard-size-limit* 1)
          (tuatara.buffer:*large-edit-octets* 1))
      (multiple-value-bind (f editor) (run-keys "m l j j m l y" :text five)
        (declare (ignore f))
        (is string= (format nil "a~%c~%") (tuatara.text:rope-string (first (tuatara.command:editor-kill-ring editor)))))
      (is string= deleted (small-text '("m l j j m l d") five))
      (is string= five (small-text '("m l j j m l d" "u") five))
      (is string= pasted (small-text '("v l y" "j m l j j m l p") five))))
  ;; f over many stretches goes to the background however many there are
  (let ((tuatara.defaults::*rewrite-threshold* 10))
    (true (tuatara.defaults::split-in-background-p (loop for i below 100 collect (cons (* 2 i) (1+ (* 2 i))))))))

(define-modal-test (simple soft-wrap-mode)
  (let ((tuatara-user:*fill-column* 8)
        (text "aaa bbb ccc ddd eee"))
    (flet ((screen (keys &key (text text) (width 40))
             (let ((f (run-keys keys :text text :width width :height 8)))
               (loop for i below 8 collect (tuatara.frontend.fake:fake-screen-line f i)))))
      ;; M-x soft-wrap-mode wraps at the fill column, at a word's edge, the rows
      ;; that go on marked in the gutter; the mode line says Wrap
      (let ((lines (screen "M-x s o f t - w r a p - m o d e RET")))
        (true (search "aaa bbb" (first lines)))
        (true (search "↪ ccc ddd" (second lines)))
        (true (search "↪ eee" (third lines)))
        (true (some (lambda (line) (search "Wrap" line)) lines)))
      ;; with line numbers the mark stands where a number would
      (let ((lines (screen "M-x s o f t - w r a p - m o d e RET M-x d i s p l a y - l i n e - n u m b e r s - m o d e RET")))
        (true (search "1 aaa bbb" (first lines)))
        (true (search "↪ ccc ddd" (second lines))))
      ;; the lines after a wrapped one keep their numbers
      (let ((lines (screen "SPC t l M-x d i s p l a y - l i n e - n u m b e r s - m o d e RET"
                           :text (format nil "~a~%fff~%" text))))
        (true (search "2 fff" (fourth lines)))
        (true (search "~" (fifth lines))))
      ;; SPC t l does the same; again, and the line is one row as before
      (true (search "↪ ccc ddd" (second (screen "SPC t l"))))
      (false (search "ccc" (second (screen "SPC t l SPC t l"))))
      ;; the row point is on is painted in :soft-wrap-row over the line's :current-line
      (flet ((faces-of (f row)
               (loop for (nil nil face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                     append (if (listp face) face (list face)))))
        (let* ((tuatara-user:*global-current-line-mode* t)
               (f (run-keys "SPC t l l j" :text text :width 40 :height 8)))
          (true (member :soft-wrap-row (faces-of f 1)))
          (false (member :soft-wrap-row (faces-of f 0)))
          (true (member :current-line (faces-of f 0)))))
      ;; j and k go by rows, keeping the column
      (flet ((point-after (keys)
               (session-point (nth-value 1 (run-keys keys :text text :width 40 :height 8)))))
        (is = 9 (point-after "SPC t l l j"))
        (is = 17 (point-after "SPC t l l j j"))
        (is = 1 (point-after "SPC t l l j j k k")))
      ;; the line's start and end keys go by rows, as Emacs's visual-line-mode
      ;; has them; I, A, o and O keep to the whole line
      (flet ((point-after (keys) (session-point (nth-value 1 (run-keys keys :text text :width 40 :height 8))))
             (text-after (keys) (session-text (nth-value 1 (run-keys keys :text text :width 40 :height 8)))))
        (is = 7 (point-after "SPC t l C-e"))
        (is = 7 (point-after "SPC t l g l"))
        (is = 8 (point-after "SPC t l j C-a"))
        (is = 8 (point-after "SPC t l j g h"))
        (is = 15 (point-after "SPC t l j g l"))
        (is = 19 (point-after "SPC t l j j g l"))
        (is = 19 (point-after "C-e"))
        (is string= "aaa bbb ccc ddd eeeX" (text-after "SPC t l l A X C-g"))
        (is string= "Xaaa bbb ccc ddd eee" (text-after "SPC t l j I X C-g"))
        (is string= (format nil "~a~%X" text) (text-after "SPC t l l o X C-g")))
      ;; the page keys and z z go by rows
      (let ((words (format nil "~{w~2,'0d~^ ~}~%end~%" (loop for i from 1 to 40 collect i))))
        (flet ((top (keys) (tuatara.frontend.fake:fake-screen-line (run-keys keys :text words :width 40 :height 8) 0)))
          (true (search "w09 w10" (top "SPC t l C-v")))
          (true (search "w17 w18" (top "SPC t l C-v C-v")))
          (true (search "w01 w02" (top "SPC t l C-v M-v")))
          (true (search "w37 w38" (top "SPC t l g e z z")))))
      ;; the settings: by major mode before the global one
      (let ((tuatara-user:*global-soft-wrap-mode* t))
        (true (search "↪ ccc ddd" (second (screen ""))))
        (let ((tuatara-user:*soft-wrap-modes* '((tuatara.defaults::lisp-interaction-mode . nil)
                                                  (tuatara.defaults::fundamental-mode . nil))))
          (false (search "ccc" (second (screen ""))))))
      ;; at the window's edge rather than the fill column
      (let ((tuatara-user:*soft-wrap-at-fill-column* nil))
        (let ((lines (screen "SPC t l" :width 20)))
          (true (search "aaa bbb ccc ddd" (first lines)))
          (true (search "↪ eee" (second lines))))))))

(define-modal-test (simple soft-wrap-under-an-indented-headline)
  ;; in Org's indented view, j from a headline's first column goes to the text's first character
  ;; under it, never to the indentation shown before it, which stands for no character
  (multiple-value-bind (f editor)
      (run-keys "M-x o r g - m o d e RET M-x s o f t - w r a p - m o d e RET j j j"
                :text (format nil "* Head~%Text under it~%more~%** Sub~%last~%") :width 60 :height 10)
    (declare (ignore f))
    (is = (length (format nil "* Head~%Text under it~%more~%")) (session-point editor))
    (false (search "outside buffer" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))))

(define-modal-test (simple display-fill-column-mode)
  (let ((tuatara-user:*fill-column* 8)
        (text (format nil "aaa bbb ccc~%x~%")))
    (flet ((ruled (f row)
             ;; the screen columns of ROW in :display-fill-column, whatever faces are over it
             (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                   when (member :display-fill-column (if (listp face) face (list face)))
                     append (loop for c from start below end collect c)))
           (face-at (f row column)
             (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                   when (and (<= start column) (< column end)) return face)))
      ;; SPC t v marks the 8th column down the window: over the text, past a
      ;; short line's end and below the buffer's; the text neither changes nor wraps
      (multiple-value-bind (f editor) (run-keys "SPC t v" :text text :width 40 :height 8)
        (is equal '(7) (ruled f 0))
        (is equal '(7) (ruled f 1))
        (is equal '(7) (ruled f 4))
        (true (search "aaa bbb ccc" (tuatara.frontend.fake:fake-screen-line f 0)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Fill column line on"))
        (is string= text (session-text editor)))
      ;; again, and it is gone; M-x display-fill-column-mode the same
      (is equal '() (ruled (run-keys "SPC t v SPC t v" :text text :width 40 :height 8) 1))
      (is equal '(7) (ruled (run-keys "M-x d i s p l a y - f i l l - c o l u m n - m o d e RET" :text text
                                       :width 40 :height 8) 1))
      ;; it goes with the fill column
      (is equal '(3) (ruled (run-keys "SPC t v C-u 4 C-x f" :text text :width 40 :height 8) 1))
      ;; under the line point is on, and over every other face
      (let ((tuatara-user:*global-current-line-mode* t))
        (let ((face (face-at (run-keys "SPC t v" :text text :width 40 :height 8) 0 7)))
          (is eq :current-line (first face))
          (is eq :display-fill-column (second face))))
      ;; over a source block's background, in the block's lines and past their ends
      (let ((tuatara-user:*global-current-line-mode* nil)
            (block (format nil "#+begin_src sh~%echo hello world~%e~%#+end_src~%")))
        (let ((f (run-keys "M-x o r g - m o d e RET SPC t v" :text block :width 40 :height 8)))
          (dolist (row '(1 2))
            (let ((face (face-at f row 7)))
              (true (listp face))
              (is eq :display-fill-column (first face))
              (true (member :org-block face))))))
      ;; with long lines wrapped at the fill column, beside the rows the gutter
      ;; marks, the rows ending by it
      (let ((f (run-keys "SPC t l SPC t v" :text text :width 40 :height 8)))
        (true (search "↪ ccc" (tuatara.frontend.fake:fake-screen-line f 1)))
        (is equal '(9) (ruled f 0))
        (is equal '(9) (ruled f 1)))
      ;; scrolled sideways, it moves with the text, and is not shown once passed
      (let ((long (format nil "~a~%" (make-string 60 :initial-element #\x)))
            (tuatara-user:*fill-column* 30))
        (flet ((scrolled (keys)
                 (multiple-value-bind (f editor) (run-keys keys :text long :width 20 :height 8)
                   (values (ruled f 0) (tuatara.display:window-hscroll (tuatara.command:editor-window editor))))))
          (multiple-value-bind (columns hscroll) (scrolled "SPC t v C-u 2 5 l")
            (true (< 0 hscroll 30))
            (is equal (list (- 29 hscroll)) columns))
          (multiple-value-bind (columns hscroll) (scrolled "SPC t v g l")
            (true (> hscroll 29))
            (is equal '() columns))))
      ;; the settings: by major mode before the global one
      (let ((tuatara-user:*global-display-fill-column-mode* t))
        (is equal '(7) (ruled (run-keys "" :text text :width 40 :height 8) 1))
        (let ((tuatara-user:*display-fill-column-modes* '((tuatara.defaults::lisp-interaction-mode . nil)
                                                          (tuatara.defaults::fundamental-mode . nil))))
          (is equal '() (ruled (run-keys "" :text text :width 40 :height 8) 1))
          ;; a buffer's own choice before both
          (is equal '(7) (ruled (run-keys "SPC t v" :text text :width 40 :height 8) 1)))))))

(defparameter *comment-and-pair-cases*
  `((:lisp-mode "(a<POINT>)
(b)
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" ";; (a)
<POINT>(b)
")
    (:lisp-mode ";; (a<POINT>)
(b)
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" "(a)
<POINT>(b)
")
    (:lisp-mode "(x
  (a<POINT>))
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" "(x
  ;; (a))
<POINT>")
    (:lisp-mode "(a<POINT>)

  (b)
<MARK>(c)
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" ";; (a<POINT>)

;;   (b)
;; (c)
")
    (:lisp-mode ";; (a<POINT>)
(b)<MARK>
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" ";; ;; (a<POINT>)
;; (b)
")
    (:bash-mode "echo a<POINT>
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" "# echo a
<POINT>")
    (:css-mode "a { b: c; }<POINT>
" "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" "/* a { b: c; } */
<POINT>")
    (:bash-mode "<POINT>aaaa
bbbb
cccc
dddd
" "C-u 3 M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" "# aaaa
# bbbb
# cccc
<POINT>dddd
")
    (:bash-mode ,(format nil "<MARK>~cecho a~%<POINT>    echo b~%" #\Tab)
     "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET" ,(format nil "~c# echo a~%<POINT>    # echo b~%" #\Tab))
    (:css-mode ,(format nil "<MARK>~ca { b: c; }~%<POINT>    d { e: f; }~%" #\Tab)
     "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET"
     ,(format nil "~c/* a { b: c; } */~%<POINT>    /* d { e: f; } */~%" #\Tab))
    (:lisp-mode "<POINT>
(b)
" "M-;" ";; <POINT>
(b)
")
    (:lisp-mode "(a)<POINT> ; note
" "M-;" "(a) ; <POINT>note
")
    (:lisp-mode "(a<POINT>)
" "M-;" ,(format nil "(a)~a; <POINT>~%" (make-string 37 :initial-element #\Space)))
    (:lisp-mode "<MARK>(a)
(b)<POINT>
" "M-;" ";; (a)
;; (b)<POINT>
")
    (nil "a<POINT>b" "M-(" "a (<POINT>) b")
    (nil "foo(<POINT>" "M-(" "foo((<POINT>)")
    (nil "(<POINT>)" "M-(" "((<POINT>))")
    (nil "a)<POINT>(b" "M-(" "a) (<POINT>) (b")
    (nil "x <MARK>word<POINT> y" "M-(" "x (<POINT>word) y")
    (nil "x (<MARK>word<POINT>) y" "M-(" "x <POINT>word y"))
  "Commenting (toggle-comment-lines-ret and M-;) and pairs (M-(), each (MODE TEXT KEYS EXPECTED), as Emacs's
comment-line, comment-dwim and insert-parentheses do them (a comment at a line's end in the
buffer's spaces or tabs, its marker followed by a space; M-( on a region a pair already
stands around takes it off).")

(define-test (simple comment-lines-with-text)
  ;; line and block comments are put on the same lines: those with text, each with its indentation
  (let ((buffer (tuatara.buffer:make-buffer "commented lines" :text (format nil "a~%~%  b~%   ~%"))))
    (unwind-protect
         (is equal '((0 . 0) (3 . 2)) (tuatara.defaults::lines-with-text buffer 0 (tuatara.buffer:buffer-size buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (simple comment-lines-in-crlf-text)
  ;; lines ended by a carriage return and a newline are each commented once, and uncommented again
  (let ((buffer (tuatara.buffer:make-buffer "commented crlf lines"
                                            :text (format nil "a=1~c~%b=2~c~%c=3~c~%" #\Return #\Return #\Return))))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local buffer :line-ending) :crlf)
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::bash-mode)
           (is equal '(0 5 10) (tuatara.defaults::line-bounds buffer 0 12))
           (is eq :commented (tuatara.defaults::comment-or-uncomment-lines buffer 0 12))
           (is string= (format nil "# a=1~c~%# b=2~c~%# c=3~c~%" #\Return #\Return #\Return)
               (tuatara.buffer:buffer-string buffer))
           (is eq :uncommented (tuatara.defaults::comment-or-uncomment-lines buffer 0 18))
           (is string= (format nil "a=1~c~%b=2~c~%c=3~c~%" #\Return #\Return #\Return)
               (tuatara.buffer:buffer-string buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (simple buffer-edges-said-beside-a-secret)
  ;; a motion past the text's edge says where it stopped though a decrypted buffer is current
  (let ((buffer (tuatara.buffer:make-buffer "edges" :text "ab"))
        (tuatara.runtime:*secret-at-hand* t))
    (unwind-protect
         (flet ((said (function &rest arguments)
                  (tuatara.runtime:failure-words (nth-value 1 (ignore-errors (apply function arguments))) :said t)))
           (is string= "Beginning of buffer" (said 'tuatara.defaults::char-mover buffer 0 -1))
           (is string= "End of buffer" (said 'tuatara.defaults::char-mover buffer 2 1)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (simple pairs-read-once-per-setting)
  ;; the pairs and the openers typed are read again only when a setting changes, not at each key
  (tuatara.defaults::pair-typing-openers)
  (let ((before (bytes-consed)))
    (dotimes (i 10000) (tuatara.defaults::pair-typing-openers) (tuatara.defaults::pair-closer #\())
    (let ((made (- (bytes-consed) before)))
      (true (< made 262144) "~:d octets made by 10,000 keys" made)))
  (let ((tuatara.defaults::*auto-close-delimiters* '(#\[)))
    (is equal '(#\[) (tuatara.defaults::pair-typing-openers))))

(define-test (simple comment-key-stays-on-the-line)
  ;; C-z C comments the line and stays; the command that moves on has no key, and is one that works at every cursor
  (is string= (format nil ";; a<POINT>~%b~%")
      (text-with-marks (session-buffer (nth-value 1 (session-in :lisp-mode (format nil "a~%b~%") "C-z C"
                                                                :point 1 :width 100)))))
  (false (tuatara.command:where-is 'tuatara.defaults::toggle-comment-lines-ret (list tuatara.defaults::*global-keymap*)))
  (true (assoc 'tuatara.defaults::toggle-comment-lines-ret tuatara.defaults::*cursor-verbs*)))

(define-modal-test (simple comments-and-pairs)
  (loop for (mode text keys expected) in *comment-and-pair-cases*
        do (multiple-value-bind (plain point mark) (point-and-mark-text text)
             (multiple-value-bind (f editor) (session-in mode plain keys :point point :mark mark :width 100)
               (declare (ignore f))
               (is string= expected (text-with-marks (session-buffer editor))
                   "~s then ~a~@[ in ~(~a~)~]" text keys mode))))
  ;; auto-close-mode: an opening delimiter typed closes itself, the closer typed steps over, DEL takes both
  (let ((tuatara.defaults::*auto-close-mode* nil))
    (multiple-value-bind (f editor) (session-in nil "" "M-x a u t o - c l o s e - m o d e RET i ( a )")
      (true (tuatara.frontend.fake:fake-frame-showing f "Auto-close mode on"))
      (is string= "(a)<POINT>" (text-with-marks (session-buffer editor))))
    (multiple-value-bind (f editor) (session-in nil "" "i ( DEL")
      (declare (ignore f))
      (is string= "<POINT>" (text-with-marks (session-buffer editor)))))
  ;; the name it had as DONKEY's still sets it
  (let ((tuatara.defaults::*auto-close-mode* nil))
    (setf tuatara-user:*auto-close-mode* t)
    (true tuatara.defaults::*auto-close-mode*)))

(define-modal-test (simple current-column-mode)
  (let ((text (format nil "aaa bbb ccc~%x~%~%dddd eeee~%")))
    (flet ((marked (f row)
             ;; the screen columns of ROW in :current-column, whatever faces are over it
             (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                   when (member :current-column (if (listp face) face (list face)))
                     append (loop for c from start below end collect c)))
           (face-at (f row column)
             (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                   when (and (<= start column) (< column end)) return face)))
      ;; SPC t | marks the column point is in down the window: over the text, past a short
      ;; line's end and an empty line, below the buffer's end; the text unchanged
      (multiple-value-bind (f editor) (run-keys "SPC t | C-u 5 C-f" :text text :width 40 :height 9)
        (is equal '(5) (marked f 0))
        (is equal '(5) (marked f 1))
        (is equal '(5) (marked f 2))
        (is equal '(5) (marked f 3))
        (is equal '(5) (marked f 6))
        (true (tuatara.frontend.fake:fake-frame-showing f "Current column on"))
        (is string= text (session-text editor)))
      ;; it follows point to another line and column
      (is equal '(2) (marked (run-keys "SPC t | C-n C-n C-n C-f C-f" :text text :width 40 :height 9) 0))
      ;; again, and it is gone
      (is equal '() (marked (run-keys "SPC t | SPC t |" :text text :width 40 :height 9) 1))
      ;; under the line point is on, in the same colour by standard, and over every other face
      (let ((tuatara-user:*global-current-line-mode* t))
        (let ((face (face-at (run-keys "SPC t | C-f C-f" :text text :width 40 :height 9) 0 2)))
          (true (listp face))
          (is eq :current-line (first face))
          (is eq :current-column (second face))))
      (let ((tuatara-user:*global-current-line-mode* nil))
        (let ((face (face-at (run-keys "C-SPC C-n C-n SPC t |" :text text :width 40 :height 9) 1 0)))
          (true (listp face))
          (is eq :current-column (first face))))
      (is eq :current-line (tuatara.display:face-inherit (tuatara.display:find-face :current-column)))
      ;; with the line at the fill column too, both, each in its face
      (let ((tuatara-user:*fill-column* 8))
        (let ((f (run-keys "SPC t | SPC t v C-f C-f" :text text :width 40 :height 9)))
          (is equal '(2) (marked f 1))
          (true (member :display-fill-column (let ((face (face-at f 1 7))) (if (listp face) face (list face)))))))
      ;; only in the selected window: another showing the buffer has none
      (let ((tuatara-user:*global-current-column-mode* t))
        (let ((f (run-keys "C-x 2 C-f C-f" :text text :width 40 :height 16)))
          (is equal '(2) (marked f 1))
          (is equal '() (marked f 9))))
      ;; scrolled sideways, it is where the cursor is on the screen
      (let ((long (format nil "~a~%" (make-string 60 :initial-element #\x)))
            (tuatara-user:*global-current-column-mode* t))
        (multiple-value-bind (f editor) (run-keys "C-u 3 5 C-f" :text long :width 20 :height 6)
          (let ((hscroll (tuatara.display:window-hscroll (tuatara.command:editor-window editor))))
            (true (plusp hscroll))
            (is equal (list (- 35 hscroll)) (marked f 0)))))
      ;; never in the hex view
      (let ((tuatara-user:*global-current-column-mode* t))
        (is equal '() (marked (run-keys "M-x h e x - m o d e RET" :text text :width 80 :height 9) 1)))
      ;; the settings: by major mode before the global one, the buffer's own choice before both
      (let ((tuatara-user:*global-current-column-mode* t))
        (is equal '(0) (marked (run-keys "" :text text :width 40 :height 9) 1))
        (let ((tuatara-user:*current-column-modes* '((tuatara.defaults::lisp-interaction-mode . nil)
                                                    (tuatara.defaults::fundamental-mode . nil))))
          (is equal '() (marked (run-keys "" :text text :width 40 :height 9) 1))
          (is equal '(0) (marked (run-keys "SPC t |" :text text :width 40 :height 9) 1)))))))

(define-modal-test (simple huge-counts)
  ;; a count of billions stops at once where the text ends, the editor never held up
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (f editor) (run-keys "C-u 9 9 9 9 9 9 9 9 9 9 C-f" :text (format nil "abc~%def"))
      (declare (ignore f))
      (is = 7 (session-point editor)))
    (multiple-value-bind (f editor) (run-keys "C-u 9 9 9 9 9 9 9 9 9 9 M-f" :text "one two three")
      (declare (ignore f))
      (is = 13 (session-point editor)))
    (multiple-value-bind (f editor) (run-keys "C-u 9 9 9 9 9 9 9 9 9 9 M-}" :text (format nil "a~%~%b~%"))
      (declare (ignore f))
      (is = 5 (session-point editor)))
    (multiple-value-bind (f editor) (run-keys "g e C-u 9 9 9 9 9 9 9 9 9 9 M-b" :text "one two three")
      (declare (ignore f))
      (is = 0 (session-point editor)))
    ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))
  ;; a count too large to insert: said, nothing inserted
  (multiple-value-bind (f editor) (run-keys "i C-u 9 9 9 9 9 9 9 9 9 9 a" :text "x")
    (true (message-says f "more than can be inserted at once"))
    (is string= "x" (session-text editor)))
  ;; spaces too, either way round
  (dolist (keys '("C-u 2 0 0 0 0 0 0 0 M-x j u s t - o n e - s p a c e RET"
                  "C-u - 2 0 0 0 0 0 0 0 M-x c y c l e - s p a c i n g RET"))
    (multiple-value-bind (f editor) (run-keys keys :text "a  b")
      (true (message-says f "more than can be inserted at once") "~a" keys)
      (is string= "a  b" (session-text editor)))))

(define-modal-test (simple negative-counts)
  ;; a negative count goes the other way, as in Emacs
  (multiple-value-bind (f editor) (run-keys "g e C-u - 2 M-f" :text "one two three")
    (declare (ignore f))
    (is = 4 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-u - 1 M-b" :text "one two three")
    (declare (ignore f))
    (is = 3 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "g e C-u - 2 C-d" :text "abcdef")
    (declare (ignore f))
    (is string= "abcd" (session-text editor))))

(define-test (simple screen-columns)
  ;; C-n keeps the column on the screen: after a tab (4 columns in *scratch*) and x, column 5 below, not character 2
  (multiple-value-bind (f editor) (run-keys "C-f C-f C-n" :text (format nil "~cx~%abcdefghijk" #\Tab))
    (declare (ignore f))
    (is = 8 (session-point editor)))
  ;; over a wide character, two columns
  (multiple-value-bind (f editor) (run-keys "C-e C-n" :text (format nil "日本~%abcdef"))
    (declare (ignore f))
    (is = (+ 7 4) (session-point editor))))

(define-test (simple many-lines-joined-in-one-edit)
  ;; joining a selection of many lines changes the text once, one step to undo, with M-^ and with
  ;; g j alike (g j keeps the line end of the last line it touches); a count to g j joins that many
  ;; lines below
  (let* ((lines (make-list 20000 :initial-element "ab"))
         (text (format nil "~{~a~%~}" lines))
         (joined (format nil "~{~a~^ ~}" lines))
         (edits 0))
    (sb-int:encapsulate 'tuatara.buffer::buffer-edit 'edits
                        (lambda (fn buffer &rest arguments)
                          (when (string= "*scratch*" (tuatara.buffer:buffer-name buffer)) (incf edits))
                          (apply fn buffer arguments)))
    (unwind-protect
         (loop for (keys result) in `(("C-x h M-^" ,joined)
                                      ("C-x h M-x j o i n - s e l e c t e d - l i n e s RET"
                                       ,(format nil "~a~%" joined)))
               do (setf edits 0)
                  (multiple-value-bind (f editor) (run-keys keys :text text)
                    (declare (ignore f))
                    (is string= result (session-text editor))
                    (is = 1 edits "~a: ~:d edits" keys edits)))
      (sb-int:unencapsulate 'tuatara.buffer::buffer-edit 'edits))
    (is string= text (session-text (nth-value 1 (run-keys "C-x h M-^ C-x u" :text text)))))
  (is string= (format nil "a b c~%d")
      (session-text (nth-value 1 (run-keys "C-u 2 M-x j o i n - s e l e c t e d - l i n e s RET"
                                           :text (format nil "a~%  b~%c~%d"))))))

(define-test (simple kill-whole-line-follows-the-mode)
  ;; C-S-<backspace> is a kill as C-w is: the Org statistics cookie above the item killed is counted again
  (let ((text (format nil "* Tasks [1/2]~%- [X] a~%- [ ] b~%")))
    (multiple-value-bind (f editor) (run-keys "C-n M-x k i l l - w h o l e - l i n e RET"
                                              :file (records-file text :type "org") :width 60)
      (declare (ignore f))
      (is string= (format nil "* Tasks [0/1]~%- [ ] b~%") (session-text editor)))))

(define-test (simple zap-to-char-follows-the-mode)
  ;; M-z up to the words of an Org checkbox item leaves point where the kill was once the cookie above
  ;; is counted again, one character narrower
  (let ((text (format nil "* T [1/10]~%- [X] a~%- [ ] b~%~{- [ ] ~a~%~}" (loop for i from 1 to 8 collect i))))
    (multiple-value-bind (f editor) (run-keys "C-n C-n M-z b" :file (records-file text :type "org") :width 60)
      (declare (ignore f))
      (is string= (format nil "* T [1/9]~%- [X] a~%b~%~{- [ ] ~a~%~}" (loop for i from 1 to 8 collect i))
          (session-text editor))
      (is = 18 (session-point editor)))))

(define-test (simple kill-within-the-part-shown)
  ;; a character outside the part of a narrowed buffer shown is not found, and nothing from there is killed
  (dolist (keys '("M-z h" "C-u - 1 M-z a" "M-x z a p - t o - c h a r RET h"))
    (multiple-value-bind (f editor)
        (run-keys (list (lambda ()
                          (tuatara.buffer:narrow-buffer (tuatara.command:current-buffer) 4 7)
                          (setf (tuatara.buffer:buffer-point (tuatara.command:current-buffer)) 5
                                (tuatara.command:editor-kill-ring tuatara.command:*editor*) '()))
                        keys)
                  :text "abc def ghi" :width 60)
      (true (search "Search failed" (echo-text f)) "~a: ~a" keys (echo-text f))
      (is equal '() (tuatara.command:editor-kill-ring editor) "~a" keys)))
  (multiple-value-bind (f editor) (run-keys "" :text "abc def ghi")
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor) (b (session-buffer editor)))
      (setf (tuatara.command:editor-kill-ring editor) '())
      (tuatara.buffer:narrow-buffer b 4 7)
      (let ((tuatara.buffer:*narrowing-in-force* b))
        (fail (tuatara.defaults::kill-span b 5 10)))
      (is equal '() (tuatara.command:editor-kill-ring editor)))))

(define-test (simple newline-keeps-a-line-break)
  ;; two spaces after a Markdown line's words break it; a patch's blanks are the file's
  (flet ((broken (mode text)
           (session-text (nth-value 1 (session-in mode text "M-x n e w l i n e RET" :point (length text))))))
    (is string= (format nil "some text  ~%") (broken :markdown-mode "some text  "))
    (is string= (format nil "some text   ~%") (broken :markdown-mode "some text   "))
    (is string= (format nil "some text~%") (broken :markdown-mode "some text "))
    (is string= (format nil "~%") (broken :markdown-mode "   "))
    (is string= (format nil "some text~%") (broken :text-mode "some text  "))
    (is string= (format nil "@@ -1 +1 @@~% ~%") (broken :diff-mode (format nil "@@ -1 +1 @@~% ")))))

(define-test (simple numbers-below-zero-typed)
  ;; the counter of recorded keys and a number's register take what is typed as they take a prefix argument
  (let ((tuatara.defaults::*keys-counter* 1) (tuatara.defaults::*keys-counter-set* nil))
    (run-keys "M-x s e t - k e y s - c o u n t e r RET - 5 RET" :width 80)
    (is = -5 tuatara.defaults::*keys-counter*))
  (let ((f (run-keys "M-x r e g i s t e r - n u m b e r RET a - 7 RET" :width 80)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Register a keeps -7"))))

(define-test (simple tabs-by-count)
  (is string= (format nil "~c~c~cab" #\Tab #\Tab #\Tab)
      (session-text (nth-value 1 (run-keys "C-u 3 M-x i n s e r t - t a b RET" :text "ab" :width 80)))))

(define-test (simple one-line-has-nothing-to-change-places-with)
  (dolist (text (list "only" (format nil "only~%") ""))
    (multiple-value-bind (f editor) (run-keys "C-x C-t" :text text :width 80)
      (is string= text (session-text editor))
      (is string= "Don't have two things to transpose" (echo-text f) "~s" text))))

(define-test (simple many-characters-stepped-as-one-by-one)
  ;; a large count, stepped over runs of ASCII at once, goes where that many small ones do
  (let* ((combining (string (code-char #x301)))
         (text (with-output-to-string (o)
                 (dotimes (i 40)
                   (format o "~a~a" (make-string (* 5 i) :initial-element #\a) combining)
                   (format o "plain words~c~%ā é ~a #~c~c 5" #\Return (code-char #x1f44d) (code-char #xfe0f)
                           (code-char #x20e3))))))
    (dolist (ending '(nil :crlf))
      (let ((b (tuatara.buffer:make-buffer "*steps*" :text text)))
        (unwind-protect
             (let ((size (tuatara.buffer:buffer-size b)))
               (when ending (setf (tuatara.buffer:buffer-local b :line-ending) ending))
               (flet ((one-by-one (from count)
                        (loop repeat (abs count)
                              do (setf from (tuatara.defaults::cluster-forward b from (signum count))))
                        from))
                 (dolist (count '(65 100 777 2000 100000))
                   (is = (one-by-one 0 count) (tuatara.defaults::cluster-forward b 0 count) "~a ~d" ending count)
                   (is = (one-by-one size (- count)) (tuatara.defaults::cluster-forward b size (- count))
                       "~a ~d" ending (- count)))))
          (tuatara.buffer:kill-buffer b))))))

(define-test (simple comment-begun-on-a-line-of-any-length)
  ;; M-; goes into the comment there or begins one, and refuses a line too long to look through
  (flet ((after (text limit)
           (let ((tuatara.defaults::*text-scan-limit* limit))
             (multiple-value-bind (f editor) (session-in :lisp-mode text "M-;" :width 100)
               (list (session-text editor) (session-point editor) (echo-text f))))))
    (is equal '("(é) ;; b" 8 "") (after "(é) ;; b" 1000))
    (let ((long "(aaaaaaaaaaaaaaaaaaaa)"))
      (is string= long (first (after long 10)))
      (true (search "longer than" (third (after long 10)))))))

(define-test (simple yank-refused-leaves-the-mark)
  ;; a yank the read-only buffer refuses leaves the mark and the mark ring as they were
  (multiple-value-bind (f editor) (run-keys "C-SPC C-f C-f M-w C-e C-x C-q C-y" :text "abcdef" :width 60)
    (let ((b (session-buffer editor)))
      (true (tuatara.frontend.fake:fake-frame-showing f "read-only"))
      (is = 0 (tuatara.buffer:buffer-mark b))
      (is = 0 (length (tuatara.defaults::mark-ring b))))))

(define-test (simple blanks-at-the-edge-of-a-narrowing)
  ;; the spaces in sight at the start of the part shown go; those before it are not asked for
  (multiple-value-bind (f editor)
      (run-keys "C-f C-f C-f C-f C-SPC C-e C-x x n M-< M-x d e l e t e - h o r i z o n t a l - s p a c e RET"
                :text "ab    cd" :width 70)
    (declare (ignore f))
    (tuatara.buffer:widen-buffer (session-buffer editor))
    (is string= "ab  cd" (session-text editor))))

(define-test (simple delete-spans-places-for-every-span)
  ;; one place for each span given back, small or large, with or without text put in
  (with-test-buffer (b "*spans*" :text "aaaa bbbb cccc")
    (is equalp #(1 3) (tuatara.defaults::delete-spans b '((0 . 4) (5 . 9)) :replacements '("x" "y"))))
  (with-test-buffer (b "*spans*" :text "aaaa bbbb cccc")
    (is equalp #(0 1) (tuatara.defaults::delete-spans b '((0 . 4) (5 . 9)))))
  (with-test-buffer (b "*spans*" :text "aaaa bbbb cccc")
    (let ((tuatara.buffer:*large-edit-octets* 2))
      (is equalp #(0 1) (tuatara.defaults::delete-spans b '((0 . 4) (5 . 9))))
      (is string= "  cccc" (tuatara.buffer:buffer-string b))))
  (with-test-buffer (b "*spans*" :text "aaaa bbbb cccc")
    (let ((tuatara.buffer:*large-edit-octets* 2))
      (is equalp #(2 3) (tuatara.defaults::delete-spans b '((0 . 4) (5 . 9)) :replacements '("xy")))
      (is string= "xy  cccc" (tuatara.buffer:buffer-string b)))))

(define-test (simple capitalised-across-apostrophes)
  ;; an apostrophe between letters is part of the word, in text of any kind and in ASCII lines alike
  (is string= "Don't It’s O'clock 'Quoted'" (tuatara.defaults::capitalised "don't it’s o'clock 'quoted'"))
  (let ((octets (tuatara.text:string-octets "don't o'clock 'quoted'")))
    (is string= "Don't O'clock 'Quoted'"
        (tuatara.text:octets-string (tuatara.defaults::ascii-case octets 0 (length octets) :capital)))))

(define-test (simple kill-whole-line-sends-once)
  ;; a line killed whole from the middle reaches the clipboard once, the whole line, not its half before point
  ;; first
  (let ((sent '()))
    (sb-int:encapsulate 'tuatara.defaults::send-to-clipboard 'count
                        (lambda (function kill) (push kill sent) (funcall function kill)))
    (unwind-protect
         (multiple-value-bind (f editor) (run-keys "C-f C-f M-x k i l l - w h o l e - l i n e RET"
                                                   :text (format nil "abcd~%efgh~%") :width 60)
           (declare (ignore f))
           (is string= (format nil "efgh~%") (session-text editor))
           (is equal (list (format nil "abcd~%")) (mapcar (lambda (kill) (if (stringp kill) kill "rope")) sent))
           (is string= (format nil "abcd~%") (first (tuatara.command:editor-kill-ring editor))))
      (sb-int:unencapsulate 'tuatara.defaults::send-to-clipboard 'count))))

(define-test (simple rope-made-aside-spliced-in)
  ;; a rope made on a job's thread (MAKE-ROPE) and put in by DELETE-SPANS goes in as it is, copied
  ;; neither into an edit nor for undo, from a megabyte on; undo brings back the text before
  (let* ((text (make-string (* 2 1024 1024) :initial-element #\x))
         (rope (tuatara:make-rope text))
         (b (tuatara.buffer:make-buffer "*rope aside*" :text "ab"))
         (spliced 0))
    (sb-int:encapsulate 'tuatara.buffer:buffer-splice-spans 'counted
                        (lambda (function &rest arguments) (incf spliced) (apply function arguments)))
    (unwind-protect
         (progn
           (tuatara.defaults::delete-spans b (list (cons 1 1)) :replacements (list rope))
           (is = 1 spliced)
           (is = (+ 2 (length text)) (tuatara.buffer:buffer-size b))
           (is string= "ax" (tuatara.buffer:buffer-string b :start 0 :end 2))
           (tuatara.buffer:buffer-undo b)
           (is string= "ab" (tuatara.buffer:buffer-string b)))
      (sb-int:unencapsulate 'tuatara.buffer:buffer-splice-spans 'counted)
      (tuatara.buffer:kill-buffer b))))

(define-test (simple fill-separators-found-without-garbage)
  ;; telling a line that ends a paragraph makes no string of the characters it may be made of
  (let ((b (tuatara.buffer:make-buffer "fill separators" :text "# ----")))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode b 'tuatara.defaults::bash-mode)
           (true (tuatara.defaults::fill-separator-p b "# ----" t))
           (false (tuatara.defaults::fill-separator-p b "# some words" t))
           (true (tuatara.defaults::prefix-only-p b "--- > --"))
           (true (< (least-bytes (lambda () (tuatara.defaults::fill-separator-p b "# ----" t)) 10000) 16)))
      (tuatara.buffer:kill-buffer b))))

(define-test (simple typed-text-made-only-when-inserted)
  ;; a key a hook takes before it is inserted makes no text to insert
  (let ((counted 0))
    (sb-int:encapsulate 'tuatara.defaults::insert-count 'counted
                        (lambda (function &rest arguments) (incf counted) (apply function arguments)))
    (unwind-protect
         (let ((tuatara.defaults::*before-self-insert-functions* (list (lambda (buffer char)
                                                                         (declare (ignore buffer char))
                                                                         t))))
           (is string= "" (session-text (nth-value 1 (run-keys "i a" :text ""))))
           (is = 0 counted))
      (sb-int:unencapsulate 'tuatara.defaults::insert-count 'counted))))

(define-test (simple comment-refused-leaves-point)
  ;; lines too large to comment at once are left, and point where it was
  (let ((tuatara.defaults::*rewrite-threshold* 4) (tuatara.defaults::*modal-editing* nil))
    (let ((editor (nth-value 1 (session-in :html-mode (format nil "<p>one</p>~%<p>two</p>~%")
                                           "M-x t o g g l e - c o m m e n t - l i n e s - r e t RET"
                                           :point 3))))
      (is = 3 (session-point editor))
      (is string= (format nil "<p>one</p>~%<p>two</p>~%") (session-text editor)))))

(define-test (simple zap-says-how-far-it-looked)
  (let ((tuatara.defaults::*text-scan-limit* 100))
    (true (search "not found within 100 bytes"
                  (echo-text (session-in nil (format nil "~a z" (make-string 400 :initial-element #\a)) "M-z z"
                                         :width 100))))))

;;; The commands that choose between the selection and the words

(defun command-keys (name &optional before)
  "The keys that run the command NAME, a string, by M-x, the keys BEFORE typed first."
  (format nil "~@[~a ~]M-x ~a RET" before (key-string name)))

(defun check-cases (cases)
  "For each of CASES, (MODE TEXT KEYS EXPECTED) as *EDITING-CASES* has them,
the text, the selection and point after KEYS are typed on TEXT in MODE, with
the modal layer off. A case that fails is told by its number and keys."
  (let ((tuatara.defaults::*modal-editing* nil))
    (loop for (mode text keys expected) in cases
          for i from 0
          do (multiple-value-bind (plain point mark) (point-and-mark-text text)
               (let ((editor (nth-value 1 (session-in mode plain keys :point point :mark mark :width 100))))
                 (is string= expected (text-with-marks (session-buffer editor)) "case ~d: ~s then ~a" i text keys))))))

(define-test (simple case-of-the-selection-or-the-words)
  (let ((up (command-keys "upcase-dwim"))
        (down (command-keys "downcase-dwim"))
        (capital (command-keys "capitalize-dwim"))
        (crlf (format nil "ab~c~%cd~c~%" #\Return #\Return)))
    (check-cases
     (list
      ;; nothing selected: the next word, point going over it
      (list nil "" up "<POINT>")
      (list nil "<POINT>a" up "A<POINT>")
      (list nil "ab<POINT>" up "ab<POINT>")
      (list nil (format nil "<POINT>~cone two" #\Tab) up (format nil "~cONE<POINT> two" #\Tab))
      (list nil "<POINT>héllo 中文" up "HÉLLO<POINT> 中文")
      (list nil (format nil "<POINT>cafe~c noir" (code-char #x301)) up
            (format nil "CAFE~c<POINT> noir" (code-char #x301)))
      (list nil "<POINT>ONE Two" down "one<POINT> Two")
      (list nil "<POINT>hELLO wORLD" capital "Hello<POINT> wORLD")
      (list nil (concatenate 'string "<POINT>" crlf) (command-keys "upcase-dwim" "C-u 2")
            (format nil "AB~c~%CD<POINT>~c~%" #\Return #\Return))
      ;; a negative count: the word before point, point staying
      (list nil "one two<POINT>" (command-keys "upcase-dwim" "C-u - 1") "one TWO<POINT>")
      ;; a selection, made forward or backwards, and nothing outside it
      (list nil "a<MARK>bc de<POINT>f" up "a<MARK>BC DE<POINT>f")
      (list nil "a<POINT>bc de<MARK>f" up "a<POINT>BC DE<MARK>f")
      (list nil "A<MARK>BC DE<POINT>F" down "A<MARK>bc de<POINT>F")
      (list nil "<MARK>hELLO wORLD<POINT> aGAIN" capital "<MARK>Hello World<POINT> aGAIN")
      (list nil (format nil "<MARK>~a<POINT>" crlf) up
            (format nil "<MARK>AB~c~%CD~c~%<POINT>" #\Return #\Return))
      ;; a read-only buffer is left as it is
      (list nil "<POINT>one two" (command-keys "upcase-dwim" "C-x C-q") "<POINT>one two")
      (list nil "<MARK>one<POINT> two" (command-keys "capitalize-dwim" "C-x C-q") "<MARK>one<POINT> two")
      ;; a narrowed buffer: no word past its end
      (list nil "aa <MARK>bb<POINT> cc"
            (format nil "C-x x n M-< ~a C-x x w" (command-keys "upcase-dwim" "C-u 9"))
            "aa BB<POINT> cc")))))

;;; The expression before point killed or marked, lists moved back over, symbols selected

(define-test (simple expressions-and-symbols-backward)
  (let ((kill (command-keys "backward-kill-sexp"))
        (mark "C-M-SPC"))
    (check-cases
     (list
      (list :lisp-mode "" "C-M-DEL" "<POINT>")
      (list :lisp-mode "<POINT>a b" "C-M-DEL" "<POINT>a b")
      (list :lisp-mode "a<POINT>" "C-M-DEL" "<POINT>")
      (list :lisp-mode "(a (b c)<POINT> d)" "C-M-DEL" "(a <POINT> d)")
      (list :lisp-mode (format nil "one~c(two)<POINT>" #\Tab) kill (format nil "one~c<POINT>" #\Tab))
      (list :lisp-mode "x \"中文 b\"<POINT>" "C-M-DEL" "x <POINT>")
      (list :lisp-mode "a b c<POINT>" "C-u 2 C-M-DEL" "a <POINT>")
      ;; what is killed comes back, two kills in a row as one
      (list :lisp-mode "a (b) c<POINT>" "C-M-DEL C-M-DEL C-a C-y" "(b) c<POINT>a ")
      ;; at a list's start, and unbalanced, nothing is killed
      (list :lisp-mode "(<POINT>a b)" "C-M-DEL" "(<POINT>a b)")
      (list :lisp-mode "a)<POINT>" "C-M-DEL" "a)<POINT>")
      (list :lisp-mode "(a b)<POINT>" (command-keys "backward-kill-sexp" "C-x C-q") "(a b)<POINT>")
      ;; marking: the mark after the next expression, point staying, more with each time
      (list :lisp-mode "" mark "<MARK><POINT>")
      (list :lisp-mode "<POINT>(a b) c d" mark "<POINT>(a b)<MARK> c d")
      (list :lisp-mode "<POINT>(a b) c d" "C-M-SPC C-M-SPC" "<POINT>(a b) c<MARK> d")
      (list :lisp-mode "<POINT>a b c" "C-u 2 C-M-SPC" "<POINT>a b<MARK> c")
      (list :lisp-mode "a b c<POINT>" "C-u - 1 C-M-SPC" "a b <MARK>c<POINT>")
      (list :lisp-mode "a b c<POINT>" "C-u - 1 C-M-SPC C-M-SPC" "a <MARK>b c<POINT>")
      (list :lisp-mode "(a b<POINT>)" mark "(a b<POINT>)")
      (list :lisp-mode "<POINT>(a b" mark "<POINT>(a b")
      ;; marking changes no text, so a read-only buffer allows it
      (list :lisp-mode "<POINT>ab cd" "C-x C-q C-M-SPC" "<POINT>ab<MARK> cd")
      ;; back over the group before point
      (list :lisp-mode "" "C-M-p" "<POINT>")
      (list :lisp-mode "a (b) c (d) e<POINT>" "C-M-p" "a (b) c <POINT>(d) e")
      (list :lisp-mode "a (b) c (d) e<POINT>" "C-u 2 C-M-p" "a <POINT>(b) c (d) e")
      (list :lisp-mode "(<POINT>a)" "C-M-p" "(<POINT>a)")
      (list :lisp-mode "a)) b<POINT>" "C-M-p" "a)) b<POINT>")))))

(define-test (simple symbols-selected-backward)
  (with-modal-layer
    (flet ((selected (text keys &optional mode)
             (multiple-value-bind (plain point mark) (point-and-mark-text text)
               (let ((editor (nth-value 1 (session-in mode plain keys :point point :mark mark :width 100))))
                 (text-with-marks (session-buffer editor))))))
      (is string= "<POINT>" (selected "" "m B"))
      ;; on a symbol, the whole of it, point at its start
      (is string= "one <POINT>two-three<MARK>, four" (selected "one two-th<POINT>ree, four" "m B"))
      ;; from the gap between two, the one behind
      (is string= "<POINT>one<MARK>  two" (selected "one <POINT> two" "m B"))
      ;; again, it grows backward
      (is string= "a <POINT>b-b c-c<MARK> d" (selected "a b-b c-<POINT>c d" "m B m B"))
      (is string= "<POINT>中文<MARK> x" (selected "中文<POINT> x" "m B"))
      (is string= (format nil "x~c<POINT>y_z<MARK>" #\Tab) (selected (format nil "x~cy_z<POINT>" #\Tab) "m B")))))

(define-test (simple case-change-keeps-a-mark-after-point)
  ;; a region selected from its end back keeps its other end, as one selected from its start does
  (check-cases (list (list nil "a<POINT>bc de<MARK>f" (command-keys "upcase-region") "a<POINT>BC DE<MARK>f")
                     (list nil "a<POINT>BC<MARK> d" (command-keys "downcase-region") "a<POINT>bc<MARK> d")
                     ;; a letter whose other case takes more octets
                     (list nil (format nil "<POINT>~cb<MARK> c" (code-char #x23A)) (command-keys "downcase-region")
                           (format nil "<POINT>~cb<MARK> c" (code-char #x2C65))))))
