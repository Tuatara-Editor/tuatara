;;;; lisp/modes/lisp-macroexpand.lisp --- What a macro call expands to: C-c C-m, C-c M-m.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; With SLIME's keys for Common Lisp:
;;;; C-c C-m expands the macro call at point once (MACROEXPAND-1), C-c M-m all
;;;; the way down (every macro inside too), and the expansion is shown
;;;; pretty-printed in *Macro expansion*, beside; with C-u it goes in
;;;; after point instead. The call is the expression beginning at point when
;;;; an opening bracket is there, else the one before point. The expanding runs
;;;; as an evaluation does, on a thread of its own that C-g stops.

(in-package #:tuatara.defaults)

(defun expression-at-or-before (buffer position)
  "The start and end, as two values, of the Lisp expression at POSITION of
BUFFER: the one beginning there when an opening bracket is at POSITION, else
the one that ends last before it (EXPRESSION-BEFORE); NIL when there is none."
  (multiple-value-bind (start end) (bracket-form-bounds (tuatara.buffer:buffer-text buffer) position)
    (if start
        (values start end)
        (expression-before buffer position))))

(defun expansion-text (expansion package width &optional names)
  "EXPANSION pretty-printed as Lisp text read in PACKAGE writes it, in lower
case, lines at most WIDTH columns where it can; a structure met again inside
itself written #1= ... #1#, so that printing it ends; one too deep to print
says so. NAMES, the names READ-EXPANSION-CALL left out of every package, are
written as they were typed, without #:."
  (let ((*package* package) (*print-case* :downcase) (*print-pretty* t) (*print-circle* t)
        (*print-right-margin* (max 40 width)) (*print-length* nil) (*print-level* nil) (*print-readably* nil)
        (*print-pprint-dispatch* (copy-pprint-dispatch)))
    (when names
      (set-pprint-dispatch `(member ,@names)
                           (lambda (stream name)
                             (write-string (let ((*print-gensym* nil) (*print-circle* nil) (*print-pretty* nil))
                                             (prin1-to-string name))
                                           stream))))
    (handling-errors-reported ("printing a macro's expansion")
        (with-output-to-string (out)
          (pprint expansion out)
          (terpri out))
      (storage-condition () (format nil "~%;; the expansion is too deep to print~%"))
      (error (e) (format nil "~%;; the expansion cannot be printed: ~a~%" (tuatara.runtime:failure-words e :said t))))))

(defun show-expansion (text origin)
  "Show TEXT, the expansion of a macro call in the buffer ORIGIN, in *Macro
expansion*, in Lisp mode, beside the window in use."
  (let ((b (find-or-make-buffer "*Macro expansion*" :mode 'lisp-mode)))
    (tuatara.io:keep-text-as b origin)
    (setf (buffer-kind b) :macroexpansion)
    (tuatara.buffer:widen-buffer b)
    (tuatara.buffer:buffer-replace b 0 (tuatara.buffer:buffer-size b) (string-left-trim '(#\Newline) text))
    (tuatara.buffer:forget-history b)
    (setf (tuatara.buffer:buffer-point b) 0)
    (tuatara.buffer:buffer-mark-saved b)
    (display-buffer b :other t :at :start)))

(define-condition expansion-refused (error)
  ((words :initarg :words :reader expansion-refused-words))
  (:report (lambda (condition stream) (write-string (expansion-refused-words condition) stream)))
  (:documentation "Signalled while a macro call is read to be expanded, when the
text holds what must not be read: EXPANSION-REFUSED-WORDS says why."))

(defparameter *expansion-longest-vector* 1024
  "The largest count a macro call may give #( or #* to be expanded: the
reader makes a vector that long however little text follows.")

(defparameter *expansion-readtable*
  (let ((table (copy-readtable nil)))
    (loop for (character words) in '((#\( "#( in it would make a vector too long")
                                     (#\* "#* in it would make a vector too long"))
          do (let ((words words) (standard (get-dispatch-macro-character #\# character table)))
               (set-dispatch-macro-character #\# character
                                             (lambda (stream character argument)
                                               (if (and argument (> argument *expansion-longest-vector*))
                                                   (error 'expansion-refused :words words)
                                                   (funcall standard stream character argument)))
                                             table)))
    (loop for (character words) in '((#\. "#. in it would run code as it is read")
                                     (#\S "#S in it would make a structure as it is read")
                                     (#\A "#A in it would make an array as it is read")
                                     (#\P "#P in it would make a pathname as it is read"))
          do (let ((words words))
               (set-dispatch-macro-character #\# character
                                             (lambda (stream character argument)
                                               (declare (ignore stream character argument))
                                               (error 'expansion-refused :words words))
                                             table)))
    table)
  "The readtable a macro call is read with to be expanded: the standard one,
but #., #S, #A and #P, which would run code or make objects as they are read,
and #( or #* with a count above *EXPANSION-LONGEST-VECTOR*, which would make a
huge vector, refuse the text instead. The other counts the reader takes (#n=,
#n# and the radix of #nR) make nothing as large as their number.")

(defun refused-name-words (symbol)
  "Why a macro call that names SYMBOL anywhere in it is not expanded, or NIL
when it may be: expanding a MACROLET runs its macros' own code, and the
expander runs the value forms of operators of its own (those of SB-WALKER and
SB-CLTL2) and may run those of the compiler's other special operators."
  (cond ((eq symbol 'macrolet) "it holds a macrolet, whose macros would run as it expands")
        ((not (symbolp symbol)) nil)
        ((and (symbol-package symbol)
              (member (symbol-package symbol) (list (find-package '#:sb-walker) (find-package '#:sb-cltl2))))
         (format nil "it names ~a, which the expander itself runs" (string-downcase (symbol-name symbol))))
        ((and (special-operator-p symbol) (not (eq (symbol-package symbol) (find-package '#:common-lisp))))
         (format nil "it names ~a, a special operator of SBCL's own" (string-downcase (symbol-name symbol))))))

(defun absent-name-words (text)
  "Why TEXT, Lisp text, is not read to be expanded because reading it would
make a name, or NIL: a name written with its package (package::name), whose
package is there but has no such name yet, would be made in that package as
it is read. Keywords are made as any reading makes them. Package names are
found as *PACKAGE* finds them."
  (map-lisp-tokens (lambda (start end)
                     (when (find #\: text :start start :end end)
                       (multiple-value-bind (package-name symbol-name) (lisp-name-parts (subseq text start end))
                         (let ((package (and (stringp package-name) (find-package package-name))))
                           (when (and package
                                      (not (eq package (find-package :keyword)))
                                      (not (nth-value 1 (find-symbol symbol-name package))))
                             (return-from absent-name-words
                               (format nil "it names ~a, which ~a does not have"
                                       (subseq text start end) (string-downcase (package-name package)))))))))
                   text)
  nil)

(defparameter *expansion-longest* 65536
  "The most octets of text a macro call may have to be expanded.")

(defparameter *expansion-deepest* 200
  "The most levels a macro call may nest to be expanded: each bracket open, and
each quote, backquote or comma before the expression it marks.")

(defun too-large-words (text)
  "Why the macro call TEXT is not read to be expanded because of its size, or
NIL: it is longer than *EXPANSION-LONGEST* or nests deeper than
*EXPANSION-DEEPEST*, brackets and the quotes, backquotes and commas before an
expression counted alike, which the reader and the walk over it would pay for
on the editor's thread. Complexity: O(length of TEXT)."
  (cond ((> (length text) *expansion-longest*) "it is too long to read")
        ((let ((depth 0) (marks 0) (held '()))
           ;; MARKS: the quotes, backquotes and commas before the expression to come, each a level of its own
           (loop for char across text
                 do (case char
                      (#\( (push marks held) (incf depth (1+ marks)) (setf marks 0))
                      (#\) (decf depth (1+ (or (pop held) 0))) (setf marks 0))
                      ((#\' #\` #\,) (incf marks))
                      ;; ,@ #' #( : the character after says
                      ((#\@ #\# #\Space #\Tab #\Newline #\Return))
                      (t (setf marks 0)))
                    (when (> (+ depth marks) *expansion-deepest*) (return t))))
         "it is nested too deeply to read")))

(defun read-expansion-call (text package)
  "The macro call TEXT read in PACKAGE, and as a second value why it is not
expanded, or NIL when it may be: expanding only looks, so nothing in the text
may run. The call is read once, here, with *EXPANSION-READTABLE*; the text must
be that one expression and nothing after it; no name in it, inside a
backquote's commas too, may be one REFUSED-NAME-WORDS refuses; and it may hold
only lists, names, numbers, characters, strings, vectors and commas. A name
written without a package is PACKAGE's when PACKAGE has it, else it is made in
no package at all, and one written with its package must be there already
\(ABSENT-NAME-WORDS), so reading leaves every package but KEYWORD as it was; the
names made in no package are the third value. A text too large (TOO-LARGE-WORDS)
is not read."
  (let ((throw-away (make-package (string (gensym "TUATARA-EXPANSION-")) :use '())))
    (unwind-protect
         (handling-errors-reported ("reading a macro call to expand")
             (with-standard-io-syntax
               (let ((*package* throw-away) (*readtable* *expansion-readtable*) (*read-eval* nil))
                 (let ((absent (or (too-large-words text) (absent-name-words text))))
                   (if absent
                       (values nil absent)
                       (multiple-value-bind (form end)
                           ;; a number too large for its float is refused: by the trap, or as an infinity below
                           (tuatara.runtime:with-lisp-float-traps (read-from-string text))
                         (let ((seen (make-hash-table :test 'eq)) (names '()) (refusal nil))
                           (labels ((note-refusal (words)
                                      (or refusal (setf refusal words)))
                                    (take (x)
                                      ;; X with each name in it taken to PACKAGE's and looked at: a list or a
                                      ;; vector changed in place, a comma made again around its expression
                                      (cond ((symbolp x)
                                             (when (eq (symbol-package x) throw-away)
                                               (multiple-value-bind (found status) (find-symbol (symbol-name x) package)
                                                 (if status
                                                     (setf x found)
                                                     (pushnew x names))))
                                             (note-refusal (refused-name-words x))
                                             x)
                                            ((and (floatp x) (or (sb-ext:float-infinity-p x) (sb-ext:float-nan-p x)))
                                             (note-refusal
                                              "it cannot be read: a number in it is too large for its float")
                                             x)
                                            ((or (numberp x) (characterp x) (stringp x) (bit-vector-p x)) x)
                                            ((gethash x seen) x)
                                            ((consp x)
                                             ;; along the list's tail by a loop, its cars by recursion
                                             (loop for tail = x then (cdr tail)
                                                   do (setf (gethash tail seen) t
                                                            (car tail) (take (car tail)))
                                                   while (and (consp (cdr tail)) (not (gethash (cdr tail) seen)))
                                                   finally (unless (consp (cdr tail))
                                                             (setf (cdr tail) (take (cdr tail)))))
                                             x)
                                            ((simple-vector-p x)
                                             (setf (gethash x seen) t)
                                             (dotimes (i (length x) x)
                                               (setf (svref x i) (take (svref x i)))))
                                            ((sb-int:comma-p x)
                                             (setf (gethash x seen) t)
                                             (sb-int:unquote (take (sb-int:comma-expr x)) (sb-int:comma-kind x)))
                                            (t (note-refusal (format nil "it holds ~(~a~), which is not looked into"
                                                                    (type-of x)))
                                               x))))
                             (setf form (take form)))
                           (cond ((find-if-not #'blank-char-p text :start end)
                                  (values nil "the text holds more than the one expression"))
                                 (refusal (values nil refusal))
                                 (t (values form nil names)))))))))
           (expansion-refused (e) (values nil (expansion-refused-words e)))
           (storage-condition () (values nil "it is too large to read"))
           (error (e) (values nil (format nil "it cannot be read: ~a" (tuatara.runtime:failure-words e :said t)))))
      ;; the names PACKAGE lacks stay, in no package
      (delete-package throw-away))))

(defun macroexpand-at-point (all)
  "Expand the macro call at point (EXPRESSION-AT-OR-BEFORE) once, or with ALL
every macro in it too, and show the expansion (SHOW-EXPANSION), or with a
prefix argument put it in after the call."
  (let* ((b (current-buffer))
         (insert (prefix-argument)))
    (multiple-value-bind (start end) (expression-at-or-before b (point))
      (if (null start)
          (say-no-expression end "No expression at point to expand")
          (multiple-value-bind (form refusal names)
              (read-expansion-call (tuatara.buffer:buffer-string b :start start :end end) (lisp-package b))
            (let* ((result (and (not refusal)
                                (run-evaluation (list (list (if all 'sb-cltl2:macroexpand-all 'macroexpand-1)
                                                            (list 'quote form)))
                                                b :typed t))))
              (unwind-protect
                   (cond (refusal (message "Not expanded: ~a" refusal))
                         ((eq (evaluation-kind result) :stopped) (message "Expanding stopped"))
                         ((eq (evaluation-kind result) :error)
                          (message "Error: ~a" (evaluation-error-words result))
                          (show-evaluation-backtrace result))
                         (t (let ((expansion (expansion-text (first (evaluation-values result))
                                                             (evaluation-package result)
                                                             (tuatara.display:window-width (current-window))
                                                             names)))
                              (if insert
                                  (goto (tuatara.buffer:buffer-insert
                                         b end (format nil "~%~a" (string-trim '(#\Newline) expansion))))
                                  (show-expansion expansion b)))))
                ;; the settings put back said, whatever became of the expansion
                (when result
                  (say-settings-put-back result)))))))))

(define-command lisp-macroexpand (:cursors :once)
  "Show what the macro call at point expands to, once (MACROEXPAND-1),
pretty-printed in *Macro expansion*: the call beginning at point when an
opening bracket is there, else the one before point. With a prefix argument
\(\\[universal-argument]), put the expansion in after the call instead.
\\<lisp-mode>\\[lisp-macroexpand] in Lisp buffers."
  (macroexpand-at-point nil))

(define-command lisp-macroexpand-all (:cursors :once)
  "Show what the macro call at point expands to, every macro in it expanded
too (SB-CLTL2:MACROEXPAND-ALL), pretty-printed in *Macro expansion*;
with a prefix argument (\\[universal-argument]), put it in after the call
instead. \\<lisp-mode>\\[lisp-macroexpand-all] in Lisp buffers."
  (macroexpand-at-point t))

(defun install-macroexpand ()
  "Bind \\`C-c C-m' and \\`C-c M-m' in Lisp buffers."
  (let ((map (mode-keymap 'lisp-mode)))
    (define-key map "C-c C-m" 'lisp-macroexpand)
    (define-key map "C-c RET" 'lisp-macroexpand)
    (define-key map "C-c M-m" 'lisp-macroexpand-all)))
