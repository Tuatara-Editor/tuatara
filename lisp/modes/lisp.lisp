;;;; lisp/modes/lisp.lisp --- Common Lisp: the mode, and evaluating in the running editor.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The editor is itself Lisp, so evaluating an expression here runs it in the
;;;; editor: this is how the editor is configured and extended while it runs.
;;;; Expressions are read in the TUATARA-USER package, as the init file is, or
;;;; the one IN-PACKAGE chose in that buffer. An evaluation runs on a thread of
;;;; its own that C-g stops; what it prints goes to *Messages*, never to the
;;;; terminal, and its errors, running out of stack included, are reported
;;;; rather than taking the editor down. C-x C-e, C-M-x, M-x eval-region and
;;;; eval-buffer here, and M-: anywhere.

(in-package #:tuatara.defaults)

(define-major-mode lisp-mode lisp-family-mode
  "Common Lisp source. \\<lisp-mode>\\[eval-last-expression] evaluates the
expression before point in the running editor and shows the value; with
\\[universal-argument] it inserts the value instead. \\[eval-top-level-form]
evaluates the top-level form around point."
  :lighter "Lisp" :comment (";" ";;") :extensions ("lisp" "lsp" "cl" "asd" "ros") :file-names (".sbclrc")
  :interpreters ("sbcl"))

(define-major-mode lisp-interaction-mode lisp-mode
  "Lisp for *lisp-scratch*: Lisp mode, and
\\<lisp-interaction-mode>\\[eval-print-last-expression] evaluates the expression
before point and puts what it printed and its value on the lines after it."
  :lighter "Lisp Interaction")

;;; Lisp text: where expressions begin and end

(declaim (inline lisp-symbol-octet-p))
(defun lisp-symbol-octet-p (octet)
  "True when OCTET may be part of a symbol or number: not blank, a bracket, a
quote mark, a comma, a semicolon or a double quote."
  (case octet
    ((32 9 10 12 13 34 39 40 41 44 59 96) nil)
    (t t)))

(defun lisp-name-part-p (char)
  "True when CHAR can be part of a Lisp name as it is written
\(LISP-SYMBOL-OCTET-P), and is not a bar: the name of |a b| is a b."
  (let ((code (char-code char)))
    (or (> code 255) (and (lisp-symbol-octet-p code) (/= code 124)))))

(defparameter *lisp-indent-reach* (* 1024 1024)
  "The most octets before a place that are read to find the Lisp form around
it. Indenting a line reads a top-level form that starts further back (a large
quoted list of data) from the first line within reach, as if it started
there; evaluating or expanding the expression before point finds none.")

(defun lisp-text-start (rope position reach &optional block)
  "Where to start reading ROPE to find the expressions around POSITION: the
start of the nearest line at or before it that begins with an open bracket,
taken to be where a top-level form begins (LINE-OPENER-BEFORE, reading into
BLOCK when given), looked for no further than REACH octets back. The text's
start when there is no such line and the text starts within reach; NIL when
there is none within reach."
  (multiple-value-bind (opener far)
      (line-opener-before rope (1+ (min position (1- (tuatara.text:rope-octet-length rope))))
                          :openers '(40) :reach reach :block block)
    (or opener (and (not far) 0))))

(defun expression-before (buffer position)
  "Two values: the start and end of the Lisp expression that ends last at or
before POSITION in BUFFER, a quote before it included; NIL when there is none.
Strings, comments and #( are told apart. Read from the top-level form around
POSITION, no more than *LISP-INDENT-REACH* octets back: when that form starts
further back, NIL and :FAR."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (lisp-text-start rope position *lisp-indent-reach*))
         (best nil))
    (if (null start)
        (values nil :far)
        (progn
          (dolist (e (lisp-elements (tuatara.text:rope-octets rope :start start :end position)))
            (when (or (null best) (> (second e) (second best))) (setf best e)))
          (when best (values (+ start (first best)) (+ start (second best))))))))

(defun bracket-form-bounds (rope start)
  "Two values: START and the end of the Lisp form of ROPE opening with the
bracket at START, looked for in the 4 MB after it; NIL when no open bracket is
at START, or the form is not closed there."
  (when (and (< start (tuatara.text:rope-octet-length rope)) (= (tuatara.text:rope-octet rope start) 40))
    (let ((end (min (tuatara.text:rope-octet-length rope) (+ start (* 4 1024 1024)))))
      ;; read where the text is kept, leaving at the form's end: the first expression at depth 0 is the form
      (block found
        (advance-scan (make-lisp-scan rope start :elements-kept nil :size end
                                                 :on-element (lambda (from to depth)
                                                               (when (zerop depth)
                                                                 (return-from found (values from to)))))
                      end)
        nil))))

(defun top-level-form-bounds (buffer position)
  "Two values: the start and end of the top-level form around POSITION in
BUFFER, the form that begins with an open bracket at the start of a line; NIL
when there is none, or it is not closed. Looked for no more than
*LISP-INDENT-REACH* octets back: when it starts further back, NIL and :FAR."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (lisp-text-start rope position *lisp-indent-reach*)))
    (if start
        (bracket-form-bounds rope start)
        (values nil :far))))

;;; Symbols: what a name in Lisp text stands for

(defun lisp-name-parts (name)
  "The parts of NAME, a Lisp symbol as text writes one (name, package:name,
package::name or :keyword, with \\ and |...| escapes), as the standard reader
takes them: the package's name, :KEYWORD for a keyword or NIL when none is
written, then the symbol's name; letters not escaped in upper case."
  (let ((package nil) (part (make-string-output-stream)) (escaped nil) (marked nil) (i 0) (n (length name)))
    (loop while (< i n)
          do (let ((c (char name i)))
               (cond ((char= c #\\) (when (< (incf i) n) (write-char (char name i) part)))
                     ((char= c #\|) (setf escaped (not escaped)))
                     (escaped (write-char c part))
                     ((char= c #\:) (unless marked
                                      (setf marked t
                                            package (get-output-stream-string part))
                                      (when (string= package "") (setf package :keyword))))
                     (t (write-char (char-upcase c) part))))
             (incf i))
    (values package (get-output-stream-string part))))

(defun map-lisp-tokens (function text)
  "Call FUNCTION with the start and end of each token of TEXT, Lisp text as
the standard reader reads it: the names and numbers, in order, but not what
lies in strings, comments, characters (#\\x), names of no package (#:name) or
bit vectors (#*101). Linear in TEXT's length."
  (let ((i 0) (n (length text)))
    (labels ((ends-token-p (c)
               (or (blank-char-p c) (find c "\"'(),;`")))
             (token-end (from)
               ;; past the token going on at FROM, its escapes taken whole
               (let ((j from) (escaped nil))
                 (loop while (< j n)
                       do (let ((c (char text j)))
                            (cond ((char= c #\\) (incf j 2))
                                  ((char= c #\|) (setf escaped (not escaped)) (incf j))
                                  ((and (not escaped) (ends-token-p c)) (return))
                                  (t (incf j)))))
                 (min j n)))
             (code (j)
               (if (< j n) (char-code (char text j)) 0)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((or (blank-char-p c) (find c "'()`")) (incf i))
                       ((char= c #\,) (incf i) (when (and (< i n) (find (char text i) "@.")) (incf i)))
                       ((char= c #\;) (setf i (or (position #\Newline text :start i) n)))
                       ((char= c #\")
                        (incf i)
                        (loop while (and (< i n) (char/= (char text i) #\"))
                              do (incf i (if (char= (char text i) #\\) 2 1)))
                        (setf i (min n (1+ i))))
                       ((char= c #\#)
                        (let ((j (or (position-if-not #'digit-char-p text :start (1+ i)) n)))
                          (setf i (cond ((>= j n) n)
                                        ((char= (char text j) #\|) (nested-comment-end
                                                                       ;; a number may stand in the mark, #1|
                                                                       (lambda (k) (if (= k (1- j)) 35 (code k)))
                                                                       (1- j) n))
                                        ((char= (char text j) #\\) (token-end (min n (+ j 2))))
                                        ((find (char text j) ":*") (token-end (1+ j)))
                                        (t (1+ j))))))
                       (t (let ((end (token-end i)))
                            (funcall function i end)
                            (setf i end)))))))))

(defun lisp-symbol-named (name package)
  "The symbol NAME, written as Lisp text writes one (name, package:name,
package::name or :keyword), stands for read in PACKAGE, or NIL when there is
none: nothing is made, as reading would."
  (multiple-value-bind (package-name symbol-name) (lisp-name-parts name)
    (let ((in (if package-name (find-package package-name) package)))
      (and in (values (find-symbol symbol-name in))))))

(defun lisp-signature (symbol)
  "SYMBOL's name and parameters as Lisp text, (name parameter ...) in lower
case, or NIL when it names no function, macro or special operator whose
parameters are known."
  (when (and symbol (fboundp symbol))
    (multiple-value-bind (parameters known) (ignoring-errors-reported ("finding the parameters of ~s" symbol)
                                              (values (sb-introspect:function-lambda-list symbol) t))
      (when known
        (labels ((show (x)
                   ;; a parameter by its name, whatever package it was written in
                   (cond ((keywordp x) (format nil ":~(~a~)" (symbol-name x)))
                         ((symbolp x) (string-downcase (symbol-name x)))
                         ((consp x)
                          (let ((parts '()) (tail x))
                            (loop while (consp tail) do (push (show (pop tail)) parts))
                            (format nil "(~{~a~^ ~}~@[ . ~a~])" (nreverse parts) (and tail (show tail)))))
                         (t (let ((*print-pretty* nil)) (prin1-to-string x))))))
          (show (cons symbol parameters)))))))

(defun symbol-at-point (buffer)
  "The name, as written, of the Lisp symbol point is in or just after in BUFFER,
package prefix and all; NIL when there is none."
  (multiple-value-bind (start end) (word-bounds-at buffer (tuatara.buffer:buffer-point buffer) #'lisp-name-part-p)
    (when (< start end)
      (tuatara.buffer:buffer-string buffer :start start :end end))))

(defvar *lisp-operator-reach* (* 64 1024)
  "Octets back from point that the start of the form around it is looked for
when the parameters of the call point is in are shown.")

(defvar *operator-octets* (make-array 0 :element-type '(unsigned-byte 8))
  "The octets OPERATOR-AT last read, kept to read the next form into.")

(defvar *operator-block* (make-array 65537 :element-type '(unsigned-byte 8))
  "The octets OPERATOR-AT looks back through for the start of the form, kept
to read into each time.")

(defun operator-at (buffer position)
  "The name of the operator of the innermost list around POSITION in BUFFER,
Lisp text, as written there; NIL when POSITION is in no list, or the list is
quoted, or starts with no name, or the form around it starts more than
*LISP-OPERATOR-REACH* octets back. Only that form is read, into the octets
read last time (*OPERATOR-OCTETS*, *OPERATOR-BLOCK*), so that only the name
given is made. On the editor's thread only."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (lisp-text-start rope position *lisp-operator-reach* *operator-block*)))
    (when start
      (let ((n (- position start)) (octets *operator-octets*))
        (when (< (length octets) n)
          (setf octets (make-array (max n 4096) :element-type '(unsigned-byte 8))
                *operator-octets* octets))
        (tuatara.text:rope-copy-into rope start position octets)
        (let ((open (first (nth-value 1 (lisp-elements octets :elements nil :end n)))))
          (when (and open (= (aref octets open) 40))
            (let* ((from (position-if-not #'tuatara.text:separating-octet-p octets :start (1+ open) :end n))
                   (to (and from (position-if-not #'lisp-symbol-octet-p octets :start from :end n))))
              (when (and from (not (member (aref octets from) '(40 41 34 59 39 96 35 44))))
                (tuatara.text:octets-string octets :start from :end (or to n))))))))))

(defun lisp-signature-at (buffer)
  "The parameters of the function or macro whose call point is in, in BUFFER,
or NIL. The call is read again only once the text or point changed, and the
parameters only when it is another call, or the text changed."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (point (tuatara.buffer:buffer-point buffer))
         (package (lisp-package buffer))
         (seen (tuatara.buffer:buffer-local buffer 'lisp-eldoc-seen)))
    (destructuring-bind (&optional seen-version seen-point seen-name seen-package seen-signature) seen
      (if (and seen (eq seen-version version) (eql seen-point point))
          seen-signature
          (let* ((name (ignoring-errors-reported ("finding the call around point in ~a"
                                                  (tuatara.buffer:buffer-name buffer))
                         (operator-at buffer point)))
                 (signature (if (and name (equal name seen-name) (eq seen-version version) (eq seen-package package))
                                seen-signature
                                (and name (lisp-signature (lisp-symbol-named name package))))))
            (setf (tuatara.buffer:buffer-local buffer 'lisp-eldoc-seen) (list version point name package signature))
            signature)))))

(defun lisp-eldoc (editor)
  "Post-command function: in a Lisp buffer, when the echo area has nothing else
to say, show the parameters of the function or macro whose call point is in."
  (let ((buffer (tuatara.display:window-buffer (editor-window editor))))
    (when (and (null (editor-message editor))
               (typep (buffer-major-mode buffer) 'lisp-mode)
               (tuatara.buffer:buffer-indexed-p buffer))
      (let ((signature (lisp-signature-at buffer)))
        (when signature
          (setf (editor-message editor) signature))))))

;;; Evaluating in the running editor

(defvar *evaluation-grace* 1/10
  "Seconds an evaluation runs before the echo area says so and \\`C-g' can stop it.")

(defun lisp-package (buffer)
  "The package BUFFER's Lisp is read and evaluated in: the one IN-PACKAGE last
chose there, else TUATARA-USER, the init file's."
  (or (let ((name (tuatara.buffer:buffer-local buffer :lisp-package))) (and name (find-package name)))
      (find-package :tuatara-user)))

(defparameter *definition-heads*
  '((:variable . "defvar") (:constant . "defconstant") (:function . "defun") (:macro . "defmacro")
    (:generic-function . "defgeneric") (:method . "defmethod") (:class . "defclass") (:structure . "defstruct")
    (:condition . "define-condition") (:type . "deftype") (:compiler-macro . "define-compiler-macro")
    (:setf-expander . "defsetf")
    (:symbol-macro . "define-symbol-macro")
    (:method-combination . "define-method-combination"))
  "The kinds of definition sb-introspect knows, and what the list of definitions calls each.")

(defparameter *definition-head-names*
  (cons "DEFPARAMETER" (loop for (nil . head) in *definition-heads*
                             unless (uiop:string-prefix-p "define-" head)
                               collect (string-upcase head)))
  "The names of the forms that define a name, besides those beginning DEFINE-.")

(defun definition-head-p (head)
  "True when HEAD, a symbol's name, is that of a form that defines a name:
DEFUN, DEFVAR, DEFINE-COMMAND and the like (*DEFINITION-HEAD-NAMES*)."
  (or (member head *definition-head-names* :test #'string=)
      (and (> (length head) 7) (uiop:string-prefix-p "DEFINE-" head))))

(defvar *evaluation-stoppable* nil
  "True on an evaluation's thread while \\`C-g' may stop it there (RUN-EVALUATION):
inside the forms evaluated, never as the thread ends.")

(defvar *evaluated-definitions* (make-hash-table :test 'eq :synchronized t)
  "For each name a definition of was evaluated from a buffer
\(\\<lisp-mode>\\[eval-top-level-form], \\[eval-last-expression], eval-buffer), the
buffers it was evaluated from.")

(defvar *evaluating-buffer* nil
  "While an evaluation runs, the buffer its text comes from, or NIL for text
typed at \\[eval-expression].")

(defun definition-form-name (form)
  "The name FORM defines when it is a definition, (def... name ...) or
\(define-... name ...): the symbol, (setf name)'s too, or a quoted one
\(define-recorded-keys 'name ...); else NIL."
  (when (and (consp form) (symbolp (first form)) (consp (rest form)))
    (let ((head (symbol-name (first form)))
          (name (second form)))
      (when (definition-head-p head)
        (cond ((and name (symbolp name) (not (keywordp name))) name)
              ((and (consp name) (member (first name) '(setf quote)) (symbolp (second name))) (second name)))))))

(defvar *init-file-definitions* (make-hash-table :test 'eq :synchronized t)
  "For each name a function, command or recorded keys were defined for in the
init file, (FILE LINE HEAD FUNCTION): where, the name of the defining form
\(define-command), and the function it was given then.")

(defun note-init-file-definition (form file line)
  "Remember that FORM, read from the init file FILE at LINE, defined the
function its name now has, when it is a definition of one."
  (let ((name (and (consp form) (consp (rest form))
                   (not (and (consp (second form)) (eq (first (second form)) 'setf)))
                   (definition-form-name form))))
    (when (and name (fboundp name))
      (setf (gethash name *init-file-definitions*) (list file line (first form) (fdefinition name))))))

(defun init-file-definition (symbol)
  "Where the init file defined SYMBOL's function, as (FILE LINE HEAD), HEAD
the defining form's name, while it is still the one the init file gave it; NIL
otherwise."
  (destructuring-bind (&optional file line head function) (gethash symbol *init-file-definitions*)
    (and file (fboundp symbol) (eq function (fdefinition symbol)) (list file line head))))

(defun note-evaluated-definition (form)
  "Remember that FORM, when it is a definition, was evaluated from *EVALUATING-BUFFER*."
  (let ((name (and *evaluating-buffer* (definition-form-name form))))
    (when name
      (pushnew *evaluating-buffer* (gethash name *evaluated-definitions*)))))

(defun evaluate-forms (text package box)
  "Read and evaluate the forms of TEXT one after another, as a file's are:
each read in the package the one before left, starting in PACKAGE, so that
IN-PACKAGE carries on to the next. TEXT may instead be a list of forms already
read, which are evaluated as they are, nothing more read. The car of BOX
follows the package in force. Returns the values of the last form and how many
forms there were."
  (let ((*package* package) (*read-eval* t) (values '()) (count 0) (eof '#:eof))
    ;; a macro, not a function: the backtrace of an error ends at this function's own frame
    (macrolet ((evaluate (form)
                 `(let ((form ,form))
                    (setf values (multiple-value-list (eval form)))
                    (note-evaluated-definition form)
                    (incf count)
                    (setf (car box) *package*))))
      (if (listp text)
          (dolist (form text) (evaluate form))
          (with-input-from-string (in text)
            (loop for form = (handler-case (read in nil eof)
                               (end-of-file ()
                                 (refuse "The text ends inside a form: a bracket or a string is not closed")))
                  until (eq form eof)
                  do (evaluate form)))))
    (values values count)))

(define-record (evaluation (:copier nil))
  "How Lisp evaluated for a buffer went (RUN-EVALUATION): KIND is :VALUES,
:ERROR or :STOPPED; VALUES and COUNT the values of the last form and how many
forms there were, CONDITION the error met; OUTPUT what was printed, WARNINGS
how many warnings there were, PACKAGE the package in force at the end,
BACKTRACE the calls under way at an error, when *BACKTRACE-ON-ERROR* is on, and
PUT-BACK the settings it gave a value they do not take, put back."
  (kind :stopped :documentation "How the evaluation ended: :VALUES, :ERROR or :STOPPED.")
  (values nil :documentation "The values of the last form evaluated, a list.")
  (count 0 :documentation "How many forms were evaluated.")
  (condition nil :documentation "The error that ended the evaluation, or NIL.")
  (output "" :documentation "What the evaluation printed.")
  (warnings 0 :documentation "How many warnings the evaluation met.")
  (package nil :documentation "The package in force when the evaluation ended.")
  (backtrace nil :documentation "The calls under way at the error, when they were kept, else NIL.")
  (put-back '() :documentation "The settings given a value they do not take and put back, in words each
\(PUT-BACK-MISFIT-SETTINGS)."))

(defun evaluation-error-words (evaluation)
  "Why EVALUATION, which met an error, failed, in words."
  (tuatara.runtime:failure-words (evaluation-condition evaluation) :said t))

(defun show-evaluation-backtrace (evaluation)
  "Show the calls under way at EVALUATION's error in *Backtrace*, when they
were kept."
  (when (evaluation-backtrace evaluation)
    (show-backtrace (evaluation-condition evaluation) (evaluation-backtrace evaluation))))

(defun evaluation-thread-ended (state editor)
  "As the thread of an evaluation of EDITOR ends: mark the car of STATE :DONE,
or when it is :ABANDONED, the evaluation given up on before its thread ended,
put back the settings given since a value they do not take, from the
snapshot the second of STATE holds, taken when it was given up on
\(PUT-BACK-MISFIT-SETTINGS), and say so, on the editor's thread."
  (unless (eq (sb-ext:compare-and-swap (car state) :running :done) :running)
    (let ((*editor* editor) (settings (second state)))
      (defer-action (lambda ()
                      (dolist (words (put-back-misfit-settings settings))
                        (message "~a" words)))
                    :without-screen t))))

(defun stop-evaluation-thread (thread state)
  "Ask THREAD, an evaluation's (RUN-EVALUATION), to stop where it is: while it
evaluates, it gives up the forms and ends as stopped; asked before it began
them, it notes so in the third of STATE and gives them up as it begins; once
they are done, as it ends, or when it has ended, nothing is done."
  (setf (third state) t)
  (handler-case
      (sb-thread:interrupt-thread thread (lambda ()
                                           (when *evaluation-stoppable*
                                             (throw 'stop-evaluation :stopped))))
    (sb-thread:interrupt-thread-error () nil)))

(defun evaluation-outcome (text box state input io)
  "Evaluate the forms of TEXT (EVALUATE-FORMS) in the package in BOX's car, as
RUN-EVALUATION does on the thread it makes, with STATE its state: a stop asked
before the forms began stops them, and \\`C-g' may stop them meanwhile. Three
values: the outcome, (:VALUES values count), (:ERROR condition) or :STOPPED;
how many warnings were signalled; and the calls under way at an error when
*BACKTRACE-ON-ERROR* or debugging is on (CAPTURE-BACKTRACE). Every serious
condition and a call to the debugger give :ERROR, an end of file on INPUT or
IO, the input its reading finds, said as such."
  (let ((warnings 0) (trace nil))
    (flet ((note-trace ()
             ;; the calls under way, before they are unwound
             (when (or *backtrace-on-error* tuatara.runtime:*debug-on*)
               (setf trace (capture-backtrace :stop 'evaluate-forms))))
           (give-up (condition hook)
             (declare (ignore hook))
             (throw 'stop-evaluation (list :error condition))))
      (values
       (catch 'stop-evaluation
         (let ((*evaluation-stoppable* t)
               (sb-ext:*invoke-debugger-hook* (lambda (condition hook) (note-trace) (give-up condition hook)))
               (*debugger-hook* (lambda (condition hook) (note-trace) (give-up condition hook))))
           ;; a stop asked before the forms began
           (when (third state)
             (throw 'stop-evaluation :stopped))
           (handler-case
               (handler-bind ((warning (lambda (w) (declare (ignore w)) (incf warnings)))
                              (error (lambda (e) (declare (ignore e)) (note-trace))))
                 (multiple-value-bind (values count) (evaluate-forms text (car box) box)
                   (list :values values count)))
             ;; the empty input run dry: say what that means here
             (end-of-file (e)
               (list :error (if (member (stream-error-stream e) (list input io))
                                (make-condition 'simple-error
                                                :format-control
                                                "end of file: code evaluated in the editor has no input to read")
                                e)))
             (serious-condition (e) (list :error e)))))
       warnings
       trace))))

(defun run-evaluation (text buffer &key typed current)
  "Evaluate the forms of TEXT (EVALUATE-FORMS), or the list of forms already
read that TEXT may be instead, for BUFFER on a thread of its
own, while the editor waits: \\`C-g' stops it, and keys typed meanwhile wait their
turn (WAIT-INTERRUPTIBLY). What it prints and warns is kept, and its reading
finds an empty input: the terminal is never written to or read from. Every
serious condition is caught, running out of stack included, as is a call to
the debugger. Returns an EVALUATION, its backtrace the calls under way at an
error when *BACKTRACE-ON-ERROR* is on (CAPTURE-BACKTRACE). A setting it gives a
value the setting does not take is put back as it was, and said in the
EVALUATION (PUT-BACK-MISFIT-SETTINGS); when it was stopped and its thread
had not ended, they are looked at again, and said, once it has. Unless TYPED
\(at \\[eval-expression]), TEXT is BUFFER's, and the definitions in it are
remembered as BUFFER's, for \\[xref-find-definitions]. The Lisp evaluated
finds CURRENT the current buffer, when given, as the Lisp REPL's working
buffer; else the one shown in the selected window. A secret at hand where it
is called (TUATARA.RUNTIME:*SECRET-AT-HAND*) is at hand on the thread too."
  (let* ((editor *editor*)
         (secret tuatara.runtime:*secret-at-hand*)
         (box (list (lisp-package buffer)))
         (result nil)
         (settings (settings-snapshot))
         ;; :running, then :done once the thread ends, or :abandoned when it was given up on first;
         ;; then the settings as they were when it was given up on; then true once asked to stop
         (state (list :running nil nil))
         (thread
           (tuatara.runtime:make-guarded-thread
            (lambda ()
              (with-scratch-store
                (unwind-protect
                    (let* ((*editor* editor)
                           (tuatara.runtime:*secret-at-hand* secret)
                           (*current-buffer* current)
                           (*evaluating-buffer* (unless typed buffer))
                           (output (make-string-output-stream))
                           (input (make-string-input-stream ""))
                           (io (make-two-way-stream input output))
                           (*standard-output* output) (*error-output* output) (*trace-output* output)
                           (*standard-input* input) (*terminal-io* io) (*query-io* io) (*debug-io* io))
                      (multiple-value-bind (outcome warnings trace) (evaluation-outcome text box state input io)
                        ;; OUTCOME: (:values values count), (:error condition) or :stopped
                        (destructuring-bind (kind &optional got count) (if (consp outcome) outcome (list outcome))
                          (when (eq kind :error)
                            (tuatara.runtime:debug-report :error "evaluating Lisp: ~a~{~%    ~a~}"
                                                          (tuatara.runtime:failure-words got)
                                                          (tuatara.runtime:safe-to-report trace)))
                          (setf result (make-evaluation :kind kind
                                                        :values (and (eq kind :values) got)
                                                        :count (or count 0)
                                                        :condition (and (eq kind :error) got)
                                                        :output (get-output-stream-string output)
                                                        :warnings warnings :package (car box)
                                                        :backtrace (and (eq kind :error) trace))))))
                  (evaluation-thread-ended state editor))))
            :name "tuatara evaluation" :niceness 0)))
    (unless (wait-interruptibly thread :message "Evaluating..." :grace *evaluation-grace*
                                       :stop (lambda (thread) (stop-evaluation-thread thread state)))
      (unless result
        (setf result (make-evaluation :package (car box)))))
    ;; a thread still running is left to look again when it ends, against the settings as they are
    ;; now, each it holds a value it does not take for counted as it was before; one that ended
    ;; meanwhile is looked at again here, against those of before it
    (let ((now (settings-snapshot settings))
          (put-back (put-back-misfit-settings settings)))
      (setf (second state) now)
      (unless (eq (sb-ext:compare-and-swap (car state) :running :abandoned) :running)
        (setf put-back (append put-back (put-back-misfit-settings settings))))
      (setf (evaluation-put-back result) put-back))
    result))

(defun printed-value (value &key most told)
  "VALUE printed readably, or #<a value that cannot be printed: WHY> when
printing it fails. With MOST, at most MOST characters of it, the printing
stopped there (PRINTED-WITHIN), so that a huge value costs no more than that;
with TOLD, what is to be said, not kept, without what a variable marked secret
holds (TUATARA.RUNTIME:TOLD-START)."
  (handling-errors-reported ("printing a value")
      (flet ((printed (most) (values (printed-within value most))))
        (cond ((null most) (prin1-to-string value))
              (told (tuatara.runtime:told-start most #'printed))
              (t (printed most))))
    (error (e) (format nil "#<a value that cannot be printed: ~a>" (tuatara.runtime:failure-words e :said t)))))

(defun write-output-and-values (out output values)
  "Write to OUT what an evaluation printed, OUTPUT, the blanks at its end
dropped and a newline after it when it has none, then each of VALUES
readably on a line of its own (PRINTED-VALUE), long lists and deep nesting
cut short."
  (let ((printed (string-right-trim '(#\Space #\Tab) output))
        (*print-circle* t) (*print-length* 200) (*print-level* 20))
    (when (plusp (length printed))
      (write-string printed out)
      (unless (char= (char printed (1- (length printed))) #\Newline) (terpri out)))
    (dolist (value values)
      (write-line (printed-value value) out))))

(defun format-values (values &key told)
  "The printed VALUES, readably, separated by a semicolon, cut to fit one echo
row; ; No values for none. With TOLD, for a message, without what a variable
marked secret holds; else as they are, to be put in a text."
  (if (null values)
      "; No values"
      (let ((*print-length* 40) (*print-level* 6) (*print-circle* t))
        (let ((text (format nil "~{~a~^ ; ~}"
                            (mapcar (lambda (value) (printed-value value :most 201 :told told)) values))))
          (if told
              (tuatara.display:shorten-told text 200)
              (tuatara.display:shorten-string text 200 :one-line t))))))

(defun expression-summary (text)
  "TEXT, the expressions evaluated, on one line for saying what gave a value:
its blanks and line ends made single spaces, cut to 60 columns with …, without
what a variable marked secret holds."
  (tuatara.display:shorten-told (cl-ppcre:regex-replace-all "\\s+" (tuatara.runtime:secrets-hidden text) " ") 60))

(defun integer-annotation (value)
  "For an integer VALUE, what the echo area shows after it when it is the one
value of one expression: its octal and hex, and the character it is the code of
up to 127, written as Lisp reads them, as in \" (#o101, #x41, #\\A)\"; NIL for
anything else."
  (when (integerp value)
    (format nil " (#o~o, #x~(~x~)~@[, ~s~])" value value (and (<= 0 value 127) (code-char value)))))

(defun evaluate-and-report (buffer text &key insert-at (space t) print-at typed)
  "Evaluate the forms of TEXT for BUFFER (RUN-EVALUATION) and say how it went:
the values in the echo area, or with INSERT-AT inserted there (after a space
when SPACE); an error or a stop instead. What was printed goes to *Messages*,
line by line, and the echo area says so and how many warnings there were. With
PRINT-AT, what was printed and the values go on the lines after that place
instead (WRITE-OUTPUT-AND-VALUES). The package in force at the end becomes BUFFER's.
TYPED says TEXT was typed at \\[eval-expression], not taken from BUFFER. The
value is said after what was evaluated, on one line: (setf x 1) => 1. A
setting given a value it does not take is said last, kept as it was."
  (let* ((result (run-evaluation text buffer :typed typed))
         (printing (and print-at (eq (evaluation-kind result) :values)))
         ;; hidden whole: no line has a secret of several lines in it
         (lines (tuatara.text:split-words (tuatara.runtime:secrets-hidden (evaluation-output result)) '(#\Newline)))
         (warnings (evaluation-warnings result))
         (note (let ((parts (remove nil (list (and (plusp warnings) (format nil "~d warning~:p" warnings))
                                              (and lines (not printing)
                                                   (format nil "printed ~d line~:p" (length lines)))))))
                 ;; an argument to MESSAGE, which writes in the keys of its control string only
                 (and parts (format-with-keys nil "  (~{~a~^, ~}: \\[view-echo-area-messages])" parts)))))
    (unless printing
      (dolist (line lines) (log-message line)))
    (setf (tuatara.buffer:buffer-local buffer :lisp-package) (package-name (evaluation-package result)))
    (ecase (evaluation-kind result)
      (:stopped (message "Evaluation stopped~@[~a~]" note))
      (:error (message "Error: ~a~@[~a~]" (evaluation-error-words result) note)
       (show-evaluation-backtrace result))
      (:values
       (let ((values (evaluation-values result)) (count (evaluation-count result)))
         (let ((*package* (evaluation-package result)))
           (cond (printing
                  (goto (tuatara.buffer:buffer-insert
                         buffer print-at (with-output-to-string (out)
                                           (terpri out)
                                           (write-output-and-values out (evaluation-output result) values))))
                  (when note (message "~a" (string-left-trim " " note))))
                 (insert-at
                  (goto (tuatara.buffer:buffer-insert buffer insert-at
                                                      (format nil "~:[~; ~]~a" space (format-values values)))))
                 (t (message "~@[~a ~]=> ~a~@[~a~]~@[  (~:d forms)~]~@[~a~]"
                             ;; what was evaluated, unless it reads as its value (65, "x")
                             (let ((summary (expression-summary text)))
                               (and (string/= summary (format-values values :told t)) summary))
                             (format-values values :told t)
                             ;; one expression's one value, an integer: its octal, hex and character
                             (and (= (length values) 1) (<= count 1) (integer-annotation (first values)))
                             (and (> count 1) count) note)))))))
    (say-settings-put-back result)))

(defun say-settings-put-back (evaluation)
  "Say each setting EVALUATION gave a value it does not take, put back."
  (dolist (words (evaluation-put-back evaluation))
    (message "~a" words)))

(defun say-no-expression (far words)
  "Say WORDS, that there is no expression to work on; when FAR, say instead
that the form around point starts further back than is read
\(*LISP-INDENT-REACH*)."
  (message "~a" (if far "No expression within reach" words)))

(define-command eval-print-last-expression (:cursors :once)
  "Evaluate the expression before point in the running editor and put what it
printed and its value on the lines after it. \\`C-g' stops an evaluation that
runs on."
  (let ((b (current-buffer)) (end (point)))
    (multiple-value-bind (start stop) (expression-before b end)
      (if (null start)
          (say-no-expression stop "No expression before point")
          (evaluate-and-report b (tuatara.buffer:buffer-string b :start start :end stop) :print-at end)))))

(define-command eval-last-expression (:cursors :once)
  "Evaluate the expression before point in the running editor and show its
value in the echo area; with a prefix argument (\\[universal-argument]), insert
the value after point. \\`C-g' stops an evaluation that runs on; what it prints
goes to *Messages*."
  (let ((b (current-buffer)) (end (point)))
    (multiple-value-bind (start stop) (expression-before b end)
      (if (null start)
          (say-no-expression stop "No expression before point")
          (evaluate-and-report b (tuatara.buffer:buffer-string b :start start :end stop)
                               :insert-at (and (prefix-argument) end))))))

(defparameter *form-shape-readtable*
  (let ((table (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\. (lambda (stream character argument)
                                             (declare (ignore character argument))
                                             (read stream t nil t)
                                             nil)
                                  table)
    table)
  "The readtable a form is read with to see what kind of form it is, nothing of
it run: the standard one, but #. reads the form after it and gives NIL.")

(defun defvar-again (buffer text)
  "TEXT, a form of BUFFER, as \\[eval-top-level-form] evaluates it: a DEFVAR
with a value written as a DEFPARAMETER, so that the variable takes the value
again when it has one already; else TEXT itself. The form is read only to see
what it is (*FORM-SHAPE-READTABLE*), so a value written with #. is evaluated
once, with the rest, as TEXT is."
  (let ((form (ignoring-errors-reported ("reading a form of ~a" (tuatara.buffer:buffer-name buffer))
                (let ((*package* (lisp-package buffer)) (*readtable* *form-shape-readtable*) (*read-eval* nil))
                  (read-from-string text)))))
    (if (and (consp form) (eq (first form) 'defvar) (consp (cdr form)) (consp (cddr form)))
        (cl-ppcre:regex-replace "(?i)^(\\s*\\(\\s*)(?:cl:|common-lisp:)?defvar" text "\\1cl:defparameter")
        text)))

(define-command eval-top-level-form (:cursors :once)
  "Evaluate the top-level form around point (the one starting with an open
bracket at the start of a line) in the running editor and show its value. A
DEFVAR there sets its variable to its value even when it has one already, so
that a changed value is taken; \\[eval-last-expression] after it evaluates it as
it is."
  (multiple-value-bind (start end) (top-level-form-bounds (current-buffer) (point))
    (if start
        (evaluate-and-report (current-buffer)
                             (defvar-again (current-buffer)
                                 (tuatara.buffer:buffer-string (current-buffer) :start start :end end)))
        (say-no-expression end "No top-level form around point"))))

(define-command eval-region (:cursors :once)
  "Evaluate the Lisp forms in the selection one after another, as a file's are
\(IN-PACKAGE carries on to the next), and show the last one's value. Without a
selection nothing is evaluated, nor with one larger than the editor rewrites at
once (*REWRITE-THRESHOLD*)."
  (let ((b (current-buffer)))
    (multiple-value-bind (start end) (selected-region-or-say b 'eval-region)
      (cond ((null start))
            ((too-large-here-p start end "Evaluating"))
            (t (evaluate-and-report b (tuatara.buffer:buffer-string b :start start :end end)))))))

(defun init-file-buffer-p (buffer)
  "True when BUFFER visits the init file (CONFIG-FILE)."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (and file (equal (tuatara.io:real-path-or-parent file)
                     (tuatara.io:real-path-or-parent (tuatara.io:native (config-file)))))))

(define-command eval-buffer (:cursors :once)
  "Evaluate every Lisp form in the current buffer one after another, as a
file's are, and show the last one's value; not a buffer larger than the editor
rewrites at once (*REWRITE-THRESHOLD*). In the init file, the packages it loads are loaded as at the start, each
before the forms after it are evaluated (CALL-WITH-START-PACKAGES)."
  (let ((b (current-buffer)))
    (unless (too-large-here-p 0 (tuatara.buffer:buffer-size b) "Evaluating")
      (flet ((evaluate () (evaluate-and-report b (tuatara.buffer:buffer-string b))))
        (if (init-file-buffer-p b)
            (tuatara.packages:call-with-start-packages #'evaluate)
            (evaluate))))))

(define-command eval-expression (:cursors :once)
  "Read a Lisp expression in the minibuffer and evaluate it in the running
editor, in the current buffer's package; show its value, or with a prefix
argument (\\[universal-argument]) insert it at point.
\\<minibuffer>\\[minibuffer-complete] or \\`C-M-i' completes the name at the cursor
from a list over the prompt."
  (let* ((b (current-buffer))
         (insert-at (and (prefix-argument) (point)))
         (package (lisp-package b))
         (text (read-string "Eval: " :complete (lambda () (lisp-complete-in-minibuffer package)))))
    (if (zerop (length (string-trim '(#\Space #\Tab) text)))
        (message "Nothing to evaluate")
        (evaluate-and-report b text :insert-at insert-at :space nil :typed t))))

(defparameter *buffer-evaluating-commands*
  '(eval-print-last-expression eval-last-expression eval-top-level-form eval-region eval-buffer
    lisp-macroexpand lisp-macroexpand-all)
  "The commands that evaluate a buffer's own text in the running editor, or
expand its macro calls there: they run in Lisp buffers only, and never in one
opened safely.")

(apply #'commands-for-mode 'lisp-mode "Lisp buffers" *buffer-evaluating-commands*)

(defun safe-evaluation-refusal (command buffer)
  "What to say instead of running COMMAND, one of *BUFFER-EVALUATING-COMMANDS*,
in BUFFER opened safely: its text is never run; NIL otherwise."
  (and (member command *buffer-evaluating-commands*)
       (tuatara.io:safe-visit-p buffer)
       (format nil "~(~a~) runs the text it evaluates, and ~a is opened safely: nothing was evaluated"
               command (tuatara.buffer:buffer-name buffer))))

(defun install-lisp-mode (editor)
  "Bind the evaluation keys in Lisp buffers, and \\`C-j' in
*lisp-scratch*'s mode; have EDITOR show the parameters of the call point is in
after every other command's work (LISP-ELDOC); refuse evaluating the text of
a buffer opened safely (SAFE-EVALUATION-REFUSAL)."
  (pushnew 'safe-evaluation-refusal *command-refusal-functions*)
  (unless (member 'lisp-eldoc (editor-post-command-functions editor))
    (setf (editor-post-command-functions editor)
          (append (editor-post-command-functions editor) (list 'lisp-eldoc))))
  (let ((map (mode-keymap 'lisp-mode)))
    (define-key map "C-x C-e" 'eval-last-expression)
    (define-key map "C-M-x" 'eval-top-level-form))
  (define-key (mode-keymap 'lisp-interaction-mode) "C-j" 'eval-print-last-expression))

(defmethod mode-fills-strings-p ((mode lisp-mode))
  "True: filling in a Lisp string fills its text, as a docstring's."
  t)
