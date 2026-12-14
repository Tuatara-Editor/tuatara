;;;; test/macroexpansion.lisp --- What a macro call expands to: C-c C-m, C-c M-m.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test macroexpansion
  :description "C-c C-m shows what the macro call at point expands to once, C-c M-m all the way down,
in *Macro expansion*; with C-u the expansion goes in after the call.")

(defun expansion-shown ()
  "The text of *Macro expansion*, or NIL when there is none."
  (let ((b (tuatara.buffer:find-buffer "*Macro expansion*")))
    (and b (tuatara.buffer:buffer-string b))))

(defun squeezed (text)
  "TEXT with each run of blanks and newlines made one space."
  (cl-ppcre:regex-replace-all "\\s+" (string-trim '(#\Space #\Newline) text) " "))

(define-test (macroexpansion which-expression)
  (let ((b (tuatara.buffer:make-buffer "*macroexpand-test*" :text "(when a b) (unless c d)")))
    (unwind-protect
         (flet ((at (position) (multiple-value-list (tuatara.defaults::expression-at-or-before b position))))
           ;; on an opening bracket: the expression beginning there
           (is equal '(0 10) (at 0))
           (is equal '(11 23) (at 11))
           ;; elsewhere: the one before point
           (is equal '(11 23) (at 23))
           (is equal '(0 10) (at 10)))
      (tuatara.buffer:kill-buffer b))))

(define-modal-test (macroexpansion from-the-keys)
  (flet ((expanded (keys)
           (let ((old (tuatara.buffer:find-buffer "*Macro expansion*")))
             (when old (tuatara.buffer:kill-buffer old)))
           (nth-value 1 (fresh-start keys :width 120 :height 20))))
    ;; once, the call before point
    (expanded (format nil "o ~a C-g C-c C-m" (key-string "(when a b)")))
    (is string= "(if a b)" (squeezed (expansion-shown)))
    ;; from a terminal, where C-m is RET
    (expanded (format nil "o ~a C-g C-c RET" (key-string "(when a b)")))
    (is string= "(if a b)" (squeezed (expansion-shown)))
    ;; all the way down
    (expanded (format nil "o ~a C-g C-c M-m" (key-string "(when a (unless b c))")))
    (is string= "(if a (if b nil c))" (squeezed (expansion-shown)))
    ;; the cursor on the opening bracket: the call beginning there
    (expanded (format nil "o ~a C-g C-a C-c C-m" (key-string "(when a b)")))
    (is string= "(if a b)" (squeezed (expansion-shown)))
    ;; with C-u, put in after the call
    (let ((editor (expanded (format nil "o ~a C-g C-u C-c C-m" (key-string "(when a b)")))))
      (true (search "(when a b) (if a b)" (squeezed (session-text editor)))))
    ;; not a macro call: shown as it is
    (expanded (format nil "o ~a C-g C-c C-m" (key-string "(+ 1 2)")))
    (is string= "(+ 1 2)" (squeezed (expansion-shown)))
    ;; a macro that fails says so
    (true (showing (fresh-start (format nil "o ~a C-g C-c C-m" (key-string "(defstruct)")) :width 120) "Error:"))
    ;; nothing in the text runs: #. is not read, a macrolet's macros are not expanded
    (let ((marker (format nil "~amacroexpand-~d" (namestring *test-state-directory*) (random 1000000))))
      (true (showing (fresh-start (format nil "o ~a C-g C-c C-m"
                                          (key-string (format nil "(when x #.(with-open-file (s ~s :direction :output) 1))" marker)))
                                  :width 160)
                     "Not expanded: #. in it would run code as it is read"))
      (true (showing (fresh-start (format nil "o ~a C-g C-c M-m"
                                          (key-string (format nil "(macrolet ((m () (with-open-file (s ~s :direction :output) 1) nil)) (m))" marker)))
                                  :width 160)
                     "Not expanded: it holds a macrolet"))
      (false (probe-file marker)))))

(define-modal-test (macroexpansion circular)
  ;; an expansion that holds itself is written with labels, the printing ends
  (unwind-protect
       (progn
         (fresh-start (format nil "o ~a C-M-x o ~a C-g C-c C-m"
                              (key-string "(defmacro macroexpand-test-circular () (let ((l (list 1 2))) (setf (cddr l) l) (list 'quote l)))")
                              (key-string "(macroexpand-test-circular)"))
                      :width 120 :height 20)
         (true (search "#1=" (expansion-shown))))
    (let ((symbol (find-symbol "MACROEXPAND-TEST-CIRCULAR" :tuatara-user)))
      (when symbol (fmakunbound symbol) (unintern symbol :tuatara-user)))))

(define-modal-test (macroexpansion expansion-settings-put-back-said)
  ;; a macro that gives a setting a value it does not take as it expands: put back, and said, even
  ;; when showing the expansion fails
  (let ((width tuatara-user:*fill-column*))
    (sb-int:encapsulate 'tuatara.defaults::show-expansion 'failing
                        (lambda (f text) (declare (ignore f text)) (error "expansion not shown")))
    (unwind-protect
         (progn
           (with-messages-said (said)
             (fresh-start (format nil "o ~a C-M-x o ~a C-g C-c C-m"
                                  (key-string (concatenate 'string "(defmacro macroexpand-test-setting ()"
                                                           " (setf *fill-column* \"wide\") 1)"))
                                  (key-string "(macroexpand-test-setting)"))
                          :width 200 :height 20)
             (is eql width tuatara-user:*fill-column*)
             (true (search "*fill-column* is \"wide\", but it takes" (said)) "~a" (said))))
      (sb-int:unencapsulate 'tuatara.defaults::show-expansion 'failing)
      (setf tuatara-user:*fill-column* width)
      (let ((symbol (find-symbol "MACROEXPAND-TEST-SETTING" :tuatara-user)))
        (when symbol (fmakunbound symbol) (unintern symbol :tuatara-user))))))

(define-test (macroexpansion size-and-depth-bounded)
  ;; a very deep or long call, or #( or #* asking for a huge vector, is refused without reading it
  (let ((package (find-package :tuatara-user)))
    (flet ((refusal (text)
             (nth-value 1 (tuatara.defaults::read-expansion-call text package))))
      (is string= "it is nested too deeply to read"
          (refusal (concatenate 'string (make-string 20000 :initial-element #\() "a")))
      (is string= "it is too long to read"
          (refusal (format nil "(list ~a)" (make-string 70000 :initial-element #\1))))
      (is string= "#* in it would make a vector too long" (refusal "(list #10000000000000*1)"))
      (false (refusal "(list #3*101)"))
      (is string= "#( in it would make a vector too long" (refusal "(list #100000(x))"))
      (false (refusal "(list #3(x))")))))

(define-test (macroexpansion quote-chains-bounded)
  ;; quotes, backquotes and commas nest as brackets do: a long chain of them is refused without reading it
  (let ((package (find-package :tuatara-user)))
    (flet ((refusal (text)
             (nth-value 1 (tuatara.defaults::read-expansion-call text package))))
      (dolist (mark '("'" "`" "#'" "`,"))
        (is string= "it is nested too deeply to read"
            (refusal (format nil "(list ~ax)" (apply #'concatenate 'string (make-list 7000 :initial-element mark))))
            "~a" mark))
      ;; many quoted names side by side nest no deeper than one
      (false (refusal (format nil "(list ~{'~a ~})" (loop for i below 400 collect i))))
      (false (refusal "(list '''x `(a ,b ,@c) #'car)")))))

(define-test (macroexpansion huge-exponent-refused-in-words)
  ;; a number too large for its float is refused whatever the float traps of the thread reading it, in words
  ;; that do not print the reader's stream
  (let ((package (find-package :tuatara-user)))
    (multiple-value-bind (form refusal)
        (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
          (tuatara.defaults::read-expansion-call "(when 1d999999999 x)" package))
      (false form)
      (true (search "cannot be read" refusal) "~s" refusal)
      (false (search "#<" refusal) "~s" refusal))))

(define-test (macroexpansion too-deep-to-print-said)
  ;; an expansion the printer runs out of stack on is said to be too deep, not let out as an error
  (let ((deep (let ((x 'x)) (dotimes (i 2000000 x) (setf x (list x))))))
    (true (search "too deep to print"
                  (tuatara.defaults::expansion-text deep (find-package :tuatara-user) 80)))))

(define-modal-test (macroexpansion only-the-call-is-read)
  ;; the call is read once, #. refused, and anything after it is refused rather than evaluated
  (let ((marker (format nil "~amacroexpand-~d" (namestring *test-state-directory*) (random 1000000)))
        (package (find-package :tuatara-user)))
    (flet ((refusal (text) (nth-value 1 (tuatara.defaults::read-expansion-call text package))))
      (is equal (list 'when (intern "A" package) (intern "B" package))
          (tuatara.defaults::read-expansion-call "(when a b)" package))
      (false (refusal (format nil "  (when a b)  ~%")))
      ;; a bracket too many: the text after it would be a second form
      (is string= "the text holds more than the one expression"
          (refusal (format nil "(when a b)) (with-open-file (s ~s :direction :output) 1)" marker)))
      (is string= "the text holds more than the one expression"
          (refusal (format nil "(when a b) (with-open-file (s ~s :direction :output) 1)" marker)))
      (is string= "#. in it would run code as it is read"
          (refusal (format nil "(when a #.(with-open-file (s ~s :direction :output) 1))" marker)))
      (true (search "cannot be read" (refusal "(when a |b)"))))
    ;; from the keys, the cursor on a call with a form after it: that call alone expanded, the form not run
    (fresh-start (format nil "o ~a C-g C-a C-c C-m"
                         (key-string (format nil "(when a b) (with-open-file (s ~s :direction :output) 1)" marker)))
                 :width 200)
    (is string= "(if a b)" (squeezed (expansion-shown)))
    (false (probe-file marker))))

(define-test (macroexpansion unreadable-call-reported)
  ;; a call that cannot be read is refused as before, and debug mode keeps why in its log
  (let ((package (find-package :tuatara-user)))
    (drain-debug-reports)
    (unwind-protect
         (progn
           (tuatara.runtime:set-debug t)
           (true (search "cannot be read" (nth-value 1 (tuatara.defaults::read-expansion-call "(when a |b)" package))))
           (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                              while report collect (princ-to-string (fourth report)))))
             (true (find-if (lambda (text) (search "reading a macro call to expand failed" text)) texts) "~s" texts)))
      (drain-debug-reports))))

(define-test (macroexpansion form-at-a-bracket)
  ;; the form opening at a bracket, for C-M-x's top-level form and the call C-c C-m expands alike
  (let* ((text (format nil "(defun f ()~%  (list 1 2))~%(g)~%(open"))
         (b (tuatara.buffer:make-buffer "*bracket-form*" :text text))
         (rope (tuatara.buffer:buffer-text b))
         (first-end (1+ (search "2))" text :from-end nil))))
    (unwind-protect
         (progn
           (is equal (list 0 (+ 2 first-end)) (multiple-value-list (tuatara.defaults::bracket-form-bounds rope 0)))
           (is equal (list 0 (+ 2 first-end)) (multiple-value-list (tuatara.defaults::top-level-form-bounds b 5)))
           (is equal (list 0 (+ 2 first-end)) (multiple-value-list (tuatara.defaults::expression-at-or-before b 0)))
           (let ((list (search "(list" text)))
             (is equal (list list (+ list 10))
                 (multiple-value-list (tuatara.defaults::expression-at-or-before b list))))
           ;; no bracket there, or one not closed
           (is eq nil (tuatara.defaults::bracket-form-bounds rope 1))
           (is eq nil (tuatara.defaults::bracket-form-bounds rope (search "(open" text))))
      (tuatara.buffer:kill-buffer b))))

(define-test (macroexpansion form-at-a-bracket-read-alone)
  ;; the bounds of a short form at the head of a long text are found reading the form, not copying and listing
  ;; every expression of the megabytes after it
  (with-test-buffer (b "*bracket-form*" :text (format nil "(a)~%~{~a~}" (make-list 200000 :initial-element
                                                                                   (format nil "(b c)~%"))))
    (let ((rope (tuatara.buffer:buffer-text b)))
      (tuatara.defaults::bracket-form-bounds rope 0)
      (multiple-value-bind (bounds seconds bytes)
          (tuatara.bench::measuring (multiple-value-list (tuatara.defaults::bracket-form-bounds rope 0)))
        (declare (ignore seconds))
        (is equal '(0 3) bounds)
        (true (< bytes 200000) "~:d bytes made" bytes)))))

(define-test (macroexpansion refused-where-opened-safely)
  ;; expanding runs the editor's macros on the text, so a file opened safely is never expanded
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "hostile.lisp" dir) (format nil "(when a b)~%")))))
      (dolist (keys '("C-c C-m" "C-c M-m"))
        (let ((old (tuatara.buffer:find-buffer "*Macro expansion*")))
          (when old (tuatara.buffer:kill-buffer old)))
        (let ((f (run-keys (list (format nil "C-u C-x C-f C-a C-k ~a RET M-x l i s p - m o d e RET" (key-string file))
                                 (format nil "M-< ~a" keys))
                           :width 160 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "is opened safely: nothing was evaluated"))
          (false (expansion-shown)))
        (kill-buffers-visiting dir)))))

(define-modal-test (macroexpansion nothing-in-the-text-runs)
  ;; the expander runs compiler-let's value forms as it walks, alone or nested; the reader makes structures,
  ;; arrays and pathnames: all refused, and reading makes no name in the buffer's package
  (let ((marker (format nil "~amacroexpand-~d" (namestring *test-state-directory*) (random 1000000)))
        (package (find-package :tuatara-user)))
    (flet ((refusal (text) (nth-value 1 (tuatara.defaults::read-expansion-call text package)))
           (writing () (format nil "(with-open-file (s ~s :direction :output) 1)" marker)))
      (is string= "it names compiler-let, which the expander itself runs"
          (refusal (format nil "(sb-cltl2:compiler-let ((x ~a)) x)" (writing))))
      (is string= "it names compiler-let, which the expander itself runs"
          (refusal (format nil "(let () (sb-cltl2:compiler-let ((x ~a)) 1))" (writing))))
      (is string= "it names walk-form, which the expander itself runs" (refusal "(when a (sb-walker:walk-form b))"))
      (is string= "it names truly-the, a special operator of SBCL's own" (refusal "(when a (sb-ext:truly-the fixnum b))"))
      (is string= "#S in it would make a structure as it is read" (refusal "(when a #S(sb-impl::fd-stream))"))
      (is string= "#S in it would make a structure as it is read" (refusal "(when a #s(sb-impl::fd-stream))"))
      (is string= "#A in it would make an array as it is read" (refusal "(when a #2A((1) (2)))"))
      (is string= "#P in it would make a pathname as it is read" (refusal "(when a #P\"/etc/passwd\")"))
      (false (refusal "(when a '(nil t :key #:own #(1 x)))"))
      (is eq nil (third (multiple-value-list (tuatara.defaults::read-expansion-call "(when nil t)" package))))
      (false (refusal "(when macroexpand-test-new-name b)"))
      (false (find-symbol "MACROEXPAND-TEST-NEW-NAME" package))
      (dolist (text (list (format nil "(sb-cltl2:compiler-let ((x ~a)) x)" (writing))
                          (format nil "(let () (sb-cltl2:compiler-let ((x ~a)) 1))" (writing))))
        (true (showing (fresh-start (format nil "o ~a C-g C-c M-m" (key-string text)) :width 200)
                       "Not expanded: it names compiler-let"))))
    (false (probe-file marker))
    ;; a name the package lacks is written as it was typed, not as #:name
    (fresh-start (format nil "o ~a C-g C-c M-m" (key-string "(when macroexpand-test-other-name b)")) :width 120)
    (is string= "(if macroexpand-test-other-name b)" (squeezed (expansion-shown)))
    (false (find-symbol "MACROEXPAND-TEST-OTHER-NAME" package))))

(define-modal-test (macroexpansion nothing-behind-a-comma-runs)
  ;; a backquote's commas hold expressions the expander walks: the names in them are looked at as any other,
  ;; however deep, in a list, a vector or a nested backquote
  (let ((marker (format nil "~amacroexpand-comma-~d" (namestring *test-state-directory*) (random 1000000)))
        (package (find-package :tuatara-user)))
    (flet ((refusal (text) (nth-value 1 (tuatara.defaults::read-expansion-call text package)))
           (writing () (format nil "(cl:with-open-file (s ~s :direction :output) 1)" marker)))
      (let ((macrolet "it holds a macrolet, whose macros would run as it expands")
            (compiler-let "it names compiler-let, which the expander itself runs")
            (texts (list (format nil "(progn `(a ,(cl:macrolet ((m () ~a)) (m))))" (writing))
                         (format nil "`,(sb-cltl2:compiler-let ((x ~a)) x)" (writing))
                         (format nil "`#(a ,(sb-cltl2:compiler-let ((x ~a)) 1))" (writing))
                         (format nil "`(a ,@(cl:macrolet ((m () ~a nil)) (m)))" (writing))
                         (format nil "`(a `(b ,,(cl:macrolet ((m () ~a)) (m))))" (writing))
                         (format nil "`(a . ,(sb-cltl2:compiler-let ((x ~a)) x))" (writing)))))
        (loop for text in texts
              for words in (list macrolet compiler-let compiler-let macrolet macrolet compiler-let)
              do (is string= words (refusal text)))
        (dolist (text texts)
          (true (showing (fresh-start (format nil "o ~a C-g C-c M-m" (key-string text)) :width 200)
                         "Not expanded: it"))))
      (false (probe-file marker))
      ;; a backquote with plain names in its commas is expanded, the names written as typed
      (false (refusal "(when x `(foo ,bar ,@(baz 1) #(,qux)))"))
      (fresh-start (format nil "o ~a C-g C-c C-m" (key-string "(when x `(foo ,bar ,@(baz 1)))")) :width 120)
      (is string= "(if x `(foo ,bar ,@(baz 1)))" (squeezed (expansion-shown))))))

(define-test (macroexpansion reading-makes-no-name)
  ;; a name written with its package is made there as it is read, so one the package lacks refuses the text;
  ;; what lies in strings, comments and characters is not a name
  (let ((package (find-package :tuatara-user)))
    (flet ((refusal (text) (nth-value 1 (tuatara.defaults::read-expansion-call text package))))
      (is string= "it names tuatara-user::macroexpand-test-qualified, which tuatara-user does not have"
          (refusal "(when tuatara-user::macroexpand-test-qualified b)"))
      (false (find-symbol "MACROEXPAND-TEST-QUALIFIED" package))
      (is string= "it names tuatara.defaults::|MacroExpand-Test|, which tuatara.defaults does not have"
          (refusal "(when a `(b ,tuatara.defaults::|MacroExpand-Test|))"))
      (false (find-symbol "MacroExpand-Test" :tuatara.defaults))
      (false (find-symbol "MACROEXPAND-TEST" :tuatara.defaults))
      (true (search "does not have" (refusal "(when a tuatara-user::macroexpand\\-test\\:x)")))
      (false (find-symbol "MACROEXPAND-TEST:X" package))
      (false (refusal "(when cl:car (cl-user::car b) :any-keyword)"))
      (false (refusal (format nil "(when a \"tuatara-user::no-1\" #\\: #:no-2 #| tuatara-user::no-3 #| |# |# ~
                                   ; tuatara-user::no-4~%  b)")))
      (dolist (name '("NO-1" "NO-2" "NO-3" "NO-4"))
        (false (find-symbol name package))))))
