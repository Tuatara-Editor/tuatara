;;;; lisp/modes/lisp-repl.lisp --- Lisp REPL: typing Lisp to the running editor, a line at a time.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x lisp-repl shows *Lisp REPL*, where Lisp typed after the prompt
;;;; is evaluated in the running editor when RET ends a whole expression, what
;;;; it printed and its values put after it, then a new prompt. The prompt
;;;; names the package the input is read in, which IN-PACKAGE changes. RET on
;;;; an earlier input evaluates it again, and only on an input: never on text
;;;; an evaluation printed, whatever it looks like; C-j evaluates the input as
;;;; it is; M-p and M-n bring back earlier inputs; C-c C-u takes the input
;;;; away; C-c C-b chooses the working buffer, the one the Lisp typed sees as
;;;; current. *, ** and *** hold the last three values, as a Lisp REPL has them.
;;;; Modal editing leaves the buffer alone.

(in-package #:tuatara.defaults)

(define-major-mode lisp-repl-mode lisp-mode
  "Lisp typed to the running editor and evaluated there.
\\<lisp-repl-mode>\\[lisp-repl-return] after a whole expression evaluates it and puts what
it printed and its values after it, then a new prompt. \\[lisp-repl-return] on an
earlier input evaluates it again. \\[lisp-repl-send-input] evaluates the input as it
is. \\[lisp-repl-previous-input] and \\[lisp-repl-next-input] bring back earlier inputs.
\\[lisp-repl-kill-input] takes the input away. \\[lisp-repl-change-working-buffer] chooses
the working buffer, the one the Lisp typed sees as current. \\[lisp-repl-tab] and
\\[completion-at-point] complete names."
  :lighter "REPL" :modal-class :excluded :interactive nil)

(defvar *lisp-repl-keymap* (mode-keymap 'lisp-repl-mode)
  "Keys of *Lisp REPL* (lisp-repl-mode's keymap).")

(defparameter *lisp-repl-banner*
  (concatenate 'string "Lisp REPL: \\<lisp-repl-mode>\\[lisp-repl-return] evaluates, "
               "\\[lisp-repl-previous-input] and \\[lisp-repl-next-input] bring back earlier input, "
               "\\[lisp-repl-change-working-buffer] chooses the working buffer." (string #\Newline))
  "What *Lisp REPL* begins with, the keys it names written in when it is put there
\(SUBSTITUTE-COMMAND-KEYS).")

(defun lisp-repl-prompt (buffer)
  "The prompt of *Lisp REPL* BUFFER: the name of the package input is read in, then \"> \"."
  (format nil "~a> " (package-name (lisp-package buffer))))

(defun lisp-repl-inputs (buffer)
  "The inputs of *Lisp REPL* BUFFER in order, each a vector of three anchors:
where its prompt starts, where the input after it starts, and where the input
ended when it was evaluated (NIL for the input after the last prompt, not yet
evaluated). Only these are inputs: \\<lisp-repl-mode>\\[lisp-repl-return]
evaluates no other text."
  (or (tuatara.buffer:buffer-local buffer 'lisp-repl-inputs)
      (setf (tuatara.buffer:buffer-local buffer 'lisp-repl-inputs) (make-array 16 :adjustable t :fill-pointer 0))))

(defun lisp-repl-insert-prompt (buffer)
  "Put a new prompt at the end of BUFFER, the input starting after it, point there."
  (let* ((start (tuatara.buffer:buffer-size buffer))
         (end (tuatara.buffer:buffer-insert buffer start (lisp-repl-prompt buffer)))
         (version (tuatara.buffer:buffer-version buffer)))
    (vector-push-extend (vector (tuatara.text:make-anchor version start) (tuatara.text:make-anchor version end) nil)
                        (lisp-repl-inputs buffer))
    (setf (tuatara.buffer:buffer-point buffer) end)))

(defun lisp-repl-input-place (buffer input which)
  "Where the anchor WHICH (0 the prompt's start, 1 the input's start, 2 its
end) of INPUT, one of BUFFER's LISP-REPL-INPUTS, stands now; 0 when it no
longer can."
  (or (anchor-in buffer (svref input which)) 0))

(defun lisp-repl-input-start (buffer)
  "Where the input after BUFFER's last prompt starts."
  (let ((inputs (lisp-repl-inputs buffer)))
    (if (plusp (length inputs))
        (lisp-repl-input-place buffer (aref inputs (1- (length inputs))) 1)
        (tuatara.buffer:buffer-size buffer))))

(defun lisp-repl-input-after (buffer position)
  "The index among BUFFER's LISP-REPL-INPUTS of the first whose prompt starts
after POSITION, found by halves; their number when none does."
  (let ((inputs (lisp-repl-inputs buffer)))
    (tuatara.runtime:bisect (i 0 (length inputs)) (<= (lisp-repl-input-place buffer (aref inputs i) 0) position))))

(defun lisp-repl-status-line-p (buffer line)
  "True when the line starting at LINE of BUFFER is one of *Lisp REPL*'s own, the
banner (*LISP-REPL-BANNER*) or a \"*** ...\" line, which are no Lisp."
  (let ((rope (tuatara.buffer:buffer-text buffer)))
    (flet ((at-p (prefix)
             (let ((end (+ line (length prefix))))
               (and (<= end (tuatara.text:rope-octet-length rope))
                    (loop for i from line
                          for char across prefix
                          always (eql (tuatara.text:rope-octet rope i) (char-code char)))))))
      (or (at-p "*** ") (at-p "Lisp REPL: ")))))

(defun lisp-repl-input (buffer)
  "The input typed after BUFFER's last prompt."
  (tuatara.buffer:buffer-string buffer :start (lisp-repl-input-start buffer)))

(define-command lisp-repl (:cursors :once)
  "Show *Lisp REPL*, where Lisp typed after the prompt is evaluated in the running
editor: made with a prompt the first time, as it was after."
  (let* ((working (current-buffer))
         (b (find-or-make-buffer "*Lisp REPL*" :mode 'lisp-repl-mode
                                          :made (lambda (b)
                                                  (let ((banner (unmark-keys (substitute-command-keys
                                                                              *lisp-repl-banner* :marks t))))
                                                    (tuatara.buffer:buffer-insert b 0 banner)
                                                    (show-keys-written-in b 0 banner))
                                                  (lisp-repl-insert-prompt b)
                                                  (tuatara.buffer:forget-history b)
                                                  (tuatara.buffer:buffer-mark-saved b)))))
    (unless (or (eq working b) (live-buffer-p (tuatara.buffer:buffer-local b 'lisp-repl-working-buffer)))
      (setf (tuatara.buffer:buffer-local b 'lisp-repl-working-buffer) working))
    (show-buffer b)))

(defun lisp-repl-complete-p (text package)
  "True when TEXT, read in PACKAGE, holds whole expressions only, none left
open: what \\<lisp-repl-mode>\\[lisp-repl-return] evaluates. Nothing is evaluated reading it."
  (let ((*package* package) (*read-eval* nil) (eof '#:eof))
    (handling-errors-reported ("reading the input to evaluate")
        (handler-case (with-input-from-string (in text)
                        (loop until (eq (read in nil eof) eof))
                        t)
          (end-of-file () nil)
          ;; a reader error is shown by the evaluation
          (reader-error () t))
      (error () t))))

(defun lisp-repl-results (result)
  "What *Lisp REPL* puts after an input from RESULT, an evaluation's (RUN-EVALUATION):
what was printed, then each value readably on a line of its own, or the error."
  (let ((values (evaluation-values result))
        (*package* (or (evaluation-package result) *package*)))
    (with-output-to-string (out)
      (write-output-and-values out (evaluation-output result) values)
      (case (evaluation-kind result)
        (:stopped (format out "*** Evaluation stopped~%"))
        (:error (format out "*** Eval error ***  ~a~%" (evaluation-error-words result)))
        (t (unless values (format out "; No values~%")))))))

(defun lisp-repl-evaluate (buffer)
  "Evaluate the input after BUFFER's last prompt: what it printed and its
values go after it, then a new prompt; the input is remembered for
\\<lisp-repl-mode>\\[lisp-repl-previous-input]."
  (let* ((input (lisp-repl-input buffer))
         (text (string-right-trim '(#\Space #\Tab #\Newline) input))
         (inputs (lisp-repl-inputs buffer)))
    (when (plusp (length inputs))
      (setf (svref (aref inputs (1- (length inputs))) 2)
            (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) (tuatara.buffer:buffer-size buffer))))
    (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) (string #\Newline))
    (if (zerop (length (string-trim '(#\Space #\Tab #\Newline) text)))
        (lisp-repl-insert-prompt buffer)
        (let* ((working (tuatara.buffer:buffer-local buffer 'lisp-repl-working-buffer))
               (result (run-evaluation text buffer
                                       :current (and (live-buffer-p working) working))))
          (let ((history (tuatara.buffer:buffer-local buffer 'lisp-repl-history '())))
            (unless (equal text (first history))
              (setf (tuatara.buffer:buffer-local buffer 'lisp-repl-history) (pushed-and-kept text history))))
          (setf (tuatara.buffer:buffer-local buffer 'lisp-repl-history-index) nil
                (tuatara.buffer:buffer-local buffer :lisp-package) (package-name (evaluation-package result)))
          ;; the first value of each of the last three inputs in *, ** and ***,
          ;; all their values in /, // and ///
          (when (eq (evaluation-kind result) :values)
            (let ((values (evaluation-values result)))
              (setf *** ** ** * * (first values)
                    /// // // / / values)))
          (unwind-protect
               (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) (lisp-repl-results result))
            ;; the settings put back said, and a new prompt, whatever became of the results
            (say-settings-put-back result)
            (lisp-repl-insert-prompt buffer))
          (show-evaluation-backtrace result)))
    ;; point in *Lisp REPL* itself: the Lisp typed, or *Backtrace*, may have selected another window
    (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer))))

(defun lisp-repl-old-input (buffer position)
  "The earlier input around POSITION of BUFFER, as it was evaluated: the one
whose prompt or text holds POSITION, blanks after it left out; NIL when
POSITION is in none, or the input is blank."
  (let* ((inputs (lisp-repl-inputs buffer))
         (index (1- (lisp-repl-input-after buffer position)))
         (input (and (<= 0 index) (aref inputs index))))
    (when (and input (svref input 2) (<= position (lisp-repl-input-place buffer input 2)))
      (let* ((start (lisp-repl-input-place buffer input 1))
             (end (max start (lisp-repl-input-place buffer input 2)))
             (text (string-right-trim '(#\Space #\Tab #\Newline)
                                      (tuatara.buffer:buffer-string buffer :start start :end end))))
        (and (plusp (length (string-trim '(#\Space #\Tab #\Newline) text))) text)))))

(defun lisp-repl-replace-input (buffer text)
  "Put TEXT in place of the input after BUFFER's last prompt, point at its end."
  (let ((start (lisp-repl-input-start buffer)))
    (goto (tuatara.buffer:buffer-replace buffer start (tuatara.buffer:buffer-size buffer) text))))

(define-command lisp-repl-return ()
  "\\<lisp-repl-mode>\\[lisp-repl-return] in *Lisp REPL*: after the last prompt, evaluate the
input when it is whole expressions, else begin a new line of it; on an earlier
input, evaluate that again."
  (let ((b (current-buffer)))
    (if (< (point) (lisp-repl-input-start b))
        (let ((old (lisp-repl-old-input b (point))))
          (if (null old)
              (message "Not at command line")
              (progn (lisp-repl-replace-input b old) (lisp-repl-evaluate b))))
        (if (lisp-repl-complete-p (lisp-repl-input b) (lisp-package b))
            (lisp-repl-evaluate b)
            (newline)))))

(define-command lisp-repl-send-input ()
  "Evaluate the input after *Lisp REPL*'s last prompt as it is, whole or not."
  (lisp-repl-evaluate (current-buffer)))

(defun lisp-repl-history-step (direction)
  "Put the input DIRECTION steps back in *Lisp REPL*'s history (1 back, -1 on) in
place of the input typed."
  (let* ((b (current-buffer))
         (history (tuatara.buffer:buffer-local b 'lisp-repl-history '()))
         (index (tuatara.buffer:buffer-local b 'lisp-repl-history-index))
         (next (if index (+ index direction) (if (plusp direction) 0 -1))))
    (cond ((null history) (message "No history"))
          ((>= next (length history)) (message "Beginning of history; no preceding item"))
          ((< next 0)
           (setf (tuatara.buffer:buffer-local b 'lisp-repl-history-index) nil)
           (if index (lisp-repl-replace-input b "") (message "End of history; no next item")))
          (t (setf (tuatara.buffer:buffer-local b 'lisp-repl-history-index) next)
             (lisp-repl-replace-input b (nth next history))))))

(define-command lisp-repl-previous-input ()
  "Put the input before the one shown in *Lisp REPL*'s history in place of the input."
  (lisp-repl-history-step 1))

(define-command lisp-repl-next-input ()
  "Put the input after the one shown in *Lisp REPL*'s history in place of the input."
  (lisp-repl-history-step -1))

(define-command lisp-repl-tab ()
  "\\<lisp-repl-mode>\\[lisp-repl-tab] in *Lisp REPL*: where only blanks come before point on
its line of the input, indent the line as Lisp (never the prompt's line); else
complete the name at point from a list beside it, as \\[completion-at-point]
does."
  (let* ((b (current-buffer))
         (p (point))
         (line (tuatara.buffer:buffer-line-start b p))
         (input (lisp-repl-input-start b))
         (before (tuatara.buffer:buffer-string b :start (max line input) :end (max p (max line input)))))
    (cond ((not (blank-text-p before)) (completion-at-point))
          ((< line input) nil)
          (t (unless (eq (indent-lines b line line :blank-lines t) :none)
               ;; point in the blanks goes to where the text begins
               (let ((start (tuatara.buffer:buffer-line-start b (point))))
                 (goto (max (point) (+ start (line-indentation b start))))))))))

(define-command lisp-repl-kill-input ()
  "Take away the input after *Lisp REPL*'s last prompt."
  (lisp-repl-replace-input (current-buffer) ""))

(define-command lisp-repl-change-working-buffer ()
  "Choose the working buffer of *Lisp REPL*: the one the Lisp typed there sees as
current, (insert \"x\") putting text in it."
  (let* ((b (current-buffer))
         (name (read-buffer "Set working buffer to: " :require-match t))
         (working (tuatara.buffer:find-buffer name)))
    (when working
      (setf (tuatara.buffer:buffer-local b 'lisp-repl-working-buffer) working)
      (message "Working buffer is now: ~a" name))))

(commands-for-mode 'lisp-repl-mode "*Lisp REPL* (\\[lisp-repl])" 'lisp-repl-return 'lisp-repl-send-input
                   'lisp-repl-previous-input 'lisp-repl-next-input 'lisp-repl-kill-input
                   'lisp-repl-change-working-buffer 'lisp-repl-tab)

(defmethod mode-syntax-highlights ((mode lisp-repl-mode) buffer rows)
  "Colour the Lisp typed in BUFFER as Lisp, not its banner and *** lines,
which are no Lisp, and colour its prompts (LISP-REPL-INPUTS) over them."
  (let ((plain (loop for row across rows
                     for start = (tuatara.display:row-start row)
                     when (and (not (tuatara.display:row-continuation-p row)) (lisp-repl-status-line-p buffer start))
                       collect (cons start (tuatara.display:row-end row)))))
    (flet ((lisp-only (ranges)
             (remove-if (lambda (span)
                          (find-if (lambda (line) (and (<= (car line) (first span)) (< (first span) (cdr line))))
                                   plain))
                        ranges)))
      (append (if plain (mapcar #'lisp-only (call-next-method)) (call-next-method))
              (and (plusp (length rows))
                   (let ((inputs (lisp-repl-inputs buffer))
                         (end (tuatara.display:row-end (aref rows (1- (length rows))))))
                     (list (loop for i from (max 0 (1- (lisp-repl-input-after buffer (tuatara.display:row-start
                                                                                  (aref rows 0)))))
                                   below (length inputs)
                                 for input = (aref inputs i)
                                 for start = (lisp-repl-input-place buffer input 0)
                                 while (< start end)
                                 collect (list start (lisp-repl-input-place buffer input 1) :minibuffer-prompt)))))))))

(defun forget-killed-working-buffer (buffer)
  "When BUFFER, killed, is *Lisp REPL*'s working buffer, forget it: the next
\\[lisp-repl] takes the buffer it is typed in."
  (let ((lisp-repl (tuatara.buffer:find-buffer "*Lisp REPL*")))
    (when (and lisp-repl (eq (tuatara.buffer:buffer-local lisp-repl 'lisp-repl-working-buffer) buffer))
      (setf (tuatara.buffer:buffer-local lisp-repl 'lisp-repl-working-buffer) nil))))

(defun install-lisp-repl ()
  "Bind *Lisp REPL*'s keys, and forget its working buffer when that is killed."
  (pushnew 'forget-killed-working-buffer tuatara.buffer:*kill-buffer-functions*)
  (define-keys *lisp-repl-keymap* '(("RET" lisp-repl-return) ("C-j" lisp-repl-send-input)
                                    ("M-p" lisp-repl-previous-input) ("M-n" lisp-repl-next-input)
                                    ("C-c C-u" lisp-repl-kill-input) ("C-c C-b" lisp-repl-change-working-buffer)
                                    ("TAB" lisp-repl-tab))))
