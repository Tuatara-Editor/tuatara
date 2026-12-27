;;;; lisp/lsp/format.lisp --- Code laid out as its language's own formatter lays it out.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x format-buffer gives the buffer's text to its language's formatter
;;;; (rustfmt, ruff, clang-format, shfmt..., see *LANGUAGE-FORMATTERS*, else the
;;;; usual one for the language) on its standard input, in the background, shut
;;;; in the sandbox: it sees the project's directory and its own, read only, and
;;;; no network. What comes back is put in as one change that undo takes back
;;;; whole, only the lines that differ replaced, so that point and the marks
;;;; stay on their text; when the buffer was changed meanwhile, nothing is put
;;;; in. With no formatter installed, its language server lays the code out
;;;; where one does; else it is indented as Tuatara indents it. *FORMAT-ON-SAVE*
;;;; has the languages it names formatted before each save.

(in-package #:tuatara.lsp)

(defun format-on-save-entry-p (entry)
  "True when ENTRY can be an entry of *FORMAT-ON-SAVE*, a language's name."
  (typep entry '(or symbol string character)))

(define-setting *format-on-save* '()
  "The languages whose buffers are formatted (\\[format-buffer]) before each
save, the save going on once the text is laid out.
- a list of language names, (rust python): those languages.
- t: every language with a formatter installed.
- nil: none, as standard."
  :values (or (member t) (list-of (such "a language's name" format-on-save-entry-p))))

(define-setting *format-in-sandbox* t
  "Whether formatters run shut in the sandbox. A formatter reads the project's
settings, and some run code of the project's.
- t: the project's directory and the formatter's own are seen, read only,
  nothing is written, no network.
- nil: they run as any program, for one that cannot work shut in (it needs
  its plugins from elsewhere), and only for a project trusted."
  :values boolean)

(define-setting *format-seconds* 30
  "How long a formatter may take before it is stopped and nothing is changed; a
language server laying out code that has not answered by then is no longer
waited for. Raise it for a formatter that is slow on a large file; lower it
to give up sooner on one that hangs.
- a time: seconds, or words such as \"90s\" or \"2m\"; 30 as standard."
  :values (seconds 0 *))

(define-record (format-job (:include tuatara.runtime:job)
                          (:constructor make-format-job (buffer version program then))
                          (:copier nil))
  "BUFFER's text at VERSION being laid out by PROGRAM, a job: EDITS, what
makes the text the one it gave back, and SAID, what it said when it failed;
THEN, a function of the buffer and whether its text was laid out, called once
it is over."
  (version nil :documentation "The version of the buffer's text that FORMAT-JOB lays out.")
  (program nil :documentation "The program that lays out the text for FORMAT-JOB.")
  (then nil
        :documentation "The function FORMAT-JOB calls once it is over, given the buffer and whether its text was laid
out.")
  (edits nil
         :documentation "The edits that make the text FORMAT-JOB was given the text its program gave back
\(LINE-EDITS), worked out on the job's thread; NIL when the program failed.")
  (said nil :documentation "What the program of FORMAT-JOB said when it failed."))

(tuatara.runtime:define-job-words format-job
    :doing "Formatting"
    :description (format nil "Formatting ~a with ~a" (tuatara.buffer:buffer-name (tuatara.runtime:job-buffer job))
                         (tuatara.io:native-file-name (format-job-program job)))
    :verb "format"
    :left-words "the text is as it was")

(defun formatting-p (buffer)
  "True while a formatter lays out BUFFER's text, or has and the text is not yet put in."
  (and (find-if #'format-job-p (tuatara.runtime:jobs-of buffer)) t))

(defun format-project-directory (buffer language)
  "The directory BUFFER's formatter works from: the top of its project, the
nearest directory up from its file holding one of LANGUAGE's root files
\(Cargo.toml, pyproject.toml, *.sln) or a project's marker (.git), else its
file's own. The answer is kept with the buffer while it stands in the same
directory, and looked for again on a thread of its own once a few seconds old
\(TUATARA.RUNTIME:KEPT-ANSWER): a root file given as a pattern has every
directory up from the file listed, and the editor waits on that only the first
time."
  (let ((kept (or (tuatara.buffer:buffer-local buffer 'lsp-project-seen)
                  (setf (tuatara.buffer:buffer-local buffer 'lsp-project-seen) (tuatara.runtime:make-kept-answer)))))
    (tuatara.runtime:kept-answer kept (cons (buffer-directory buffer) language) 5
                                 (lambda (key)
                                   (destructuring-bind (here . language) key
                                     (or (let ((roots (language-roots language)))
                                           (and roots (marked-directory here roots :below-home t)))
                                         (project-root here)
                                         here))))))

(defun outside-program-refusal (buffer)
  "Why BUFFER's text is kept from other programs (a formatter, a language
server), in words, or NIL: a file opened safely, or untrusted
\(UNTRUSTED-PATH-P), the text of an encrypted file, and a file on another
machine."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (cond ((tuatara.io:safe-visit-p buffer) "it is opened safely")
          ((tuatara.buffer:buffer-local buffer :remote-file) "it is a file on another machine")
          ((and file (untrusted-reason (tuatara.io:native file))))
          ((tuatara.io:buffer-plaintext-p buffer) "its text is kept from other programs (an encrypted file)"))))

(defun formatter-refusal (buffer language)
  "Why BUFFER's text is not given to its formatter of LANGUAGE, in words, or
NIL: kept from other programs (OUTSIDE-PROGRAM-REFUSAL), or, with
*FORMAT-IN-SANDBOX* nil, its project not trusted (PROJECT-TRUSTED-P), as a
formatter run outside the sandbox runs the project's settings and plugins."
  (or (outside-program-refusal buffer)
      (and (not *format-in-sandbox*)
           (not (project-trusted-p (format-project-directory buffer language)))
           "its project is not trusted, and *format-in-sandbox* is nil")))

(defun formatter-output (program arguments input directory cancel)
  "What the formatter PROGRAM (its full name) prints when given ARGUMENTS, and
INPUT (octets) to read, from DIRECTORY, as two values: the octets, or NIL when
it failed, and what it said then. Shut in the sandbox when
*FORMAT-IN-SANDBOX*. It is ended when the job it runs in is stopped, or CANCEL
\(a cons) has its car turned true."
  (if *format-in-sandbox*
      (let ((directories (remove-duplicates
                          (remove-if-not #'tuatara.io:shown-place-p
                                         (list directory (tuatara.io:parent-path program)
                                               (tuatara.io:parent-path
                                                (or (tuatara.io:resolve-links program) program))))
                          :test #'equal)))
        (tuatara.io:call-with-memory-file
         "tuatara-format" input
         (lambda (fd)
           (multiple-value-bind (output outcome said)
               (tuatara.io:sandbox-run program arguments
                                       :input fd :seconds *format-seconds* :cancel cancel
                                       :output-limit (+ (* 4 (length input)) (* 1024 1024))
                                       :directories directories
                                       :directory (if (tuatara.io:shown-place-p directory) directory "/tmp"))
             (case outcome
               (:done (values output nil))
               (:unavailable (values nil (format nil "~a; *format-in-sandbox* nil runs formatters without it"
                                                 (sandbox-outcome-words outcome said :label "it"))))
               (:failed (values nil (format nil "~a~@[; ~a~]" (if (plusp (length said)) said "it failed")
                                            (tuatara.io:place-unshown-words directory "the formatter"))))
               (t (values nil (sandbox-outcome-words outcome said :label "it" :seconds-setting '*format-seconds*))))))))
      (multiple-value-bind (output said code)
          (tuatara.io:filter-through-program (cons program arguments)
                                             (lambda (fd)
                                               ;; a formatter that ends before reading all of it failed
                                               (handler-case (tuatara.io:write-octets fd input :path program)
                                                 (tuatara.io:file-system-error () nil)))
                                             :job tuatara.runtime:*job* :seconds *format-seconds*
                                             :directory directory)
        (if (and output (eql code 0))
            (values output nil)
            (values nil (if (plusp (length said)) said "it failed"))))))

(defun formatter-output-refusal (input output)
  "Why OUTPUT, the octets a formatter gave back for the octets INPUT, is not
put in their place: nothing for a text that is not empty, or what is not
text (well-formed UTF-8) for one that is; NIL when it may be."
  (flet ((raw-p (octets)
           (plusp (tuatara.text:rope-invalid (tuatara.text:octets->rope (coerce octets 'tuatara.text:octets))))))
    (cond ((null output) nil)
          ((and (zerop (length output)) (plusp (length input))) "it gave nothing back")
          ((and (raw-p output) (not (raw-p input))) "what it gave back is not text (UTF-8)"))))

(defun indent-whole-buffer (buffer)
  "Indent every line of BUFFER as its mode indents it, or while it is narrowed
every line of the part shown; returns what INDENT-LINES does."
  (multiple-value-call #'indent-lines buffer (tuatara.buffer:buffer-bounds buffer)))

(defun start-formatting (buffer &key then)
  "Lay out BUFFER's text: by its language's formatter in the background, or,
with none installed, by Tuatara's own indentation at once; THEN, a function
of the buffer and whether its text was laid out, called once it is over.
Says what it did. While BUFFER is narrowed only the part shown is laid out:
by its language server where it lays out a part, else by indentation; a
formatter of the whole file is not run then, and that is said."
  (let* ((language (buffer-language buffer))
         (command (and language (language-formatter-command language)))
         (program (installed-program command))
         (refusal (and program (formatter-refusal buffer language)))
         (narrowed (tuatara.buffer:buffer-narrowed-p buffer)))
    (cond
      ((or (tuatara.io:safe-visit-p buffer) (buffer-read-only-p buffer))
       (message "~a is ~:[read only~;opened safely~]: not formatted"
                (tuatara.buffer:buffer-name buffer)
                (tuatara.io:safe-visit-p buffer))
       (when then (funcall then buffer nil)))
      ;; narrowed: the part shown, by a language server that lays out a part
      ((and narrowed (buffer-servers buffer)
            (multiple-value-bind (start end) (tuatara.buffer:buffer-bounds buffer)
              (lsp-format buffer :start start :end end :then then))))
      ;; a formatter lays out the whole file, never only the part shown
      ((and narrowed program (not refusal))
       (message "~a" (tuatara.buffer:outside-narrowing-words buffer))
       (when then (funcall then buffer nil)))
      ;; no formatter of its own here: its language server, when one lays out code
      ((and (not narrowed) (null program) (buffer-servers buffer) (lsp-format buffer :then then)))
      ((or (null program) refusal)
       (let ((changed (indent-whole-buffer buffer))
             (why (if refusal
                      (format nil "~a: not given to a formatter" refusal)
                      (format nil "~:[no formatter is known for it~;~:*~a is not installed~], and ~a"
                              (and command (first command)) (servers-not-formatting-words buffer narrowed)))))
         (case changed
           (:none (message "~a has no indentation rules: nothing done (~a)" (tuatara.buffer:buffer-name buffer) why))
           (:too-large (message "~a is too large to indent here (~a)" (tuatara.buffer:buffer-name buffer) why))
           (t (message "~a indented by Tuatara (~a)" (tuatara.buffer:buffer-name buffer) why)))
         (when then (funcall then buffer (not (member changed '(:none :too-large)))))))
      ((formatting-p buffer)
       (message "~a is being formatted already" (tuatara.buffer:buffer-name buffer)))
      ((> (tuatara.buffer:buffer-size buffer) *lsp-largest-document*)
       (message "~a is larger than a formatter is given (~a, *lsp-largest-document*): not formatted"
                (tuatara.buffer:buffer-name buffer) (tuatara.text:octets-words *lsp-largest-document* :binary t))
       (when then (funcall then buffer nil)))
      (t
       (let ((version (tuatara.buffer:buffer-version buffer))
             (directory (format-project-directory buffer language)))
         (tuatara.runtime:start-job-thread
          (make-format-job buffer version program then)
          (let ((in-sandbox *format-in-sandbox*) (seconds *format-seconds*))
            (lambda (job)
              (let* ((*format-in-sandbox* in-sandbox) (*format-seconds* seconds)
                     (rope (tuatara.text:version-rope version))
                     (input (tuatara.text:rope-octets rope)))
                (multiple-value-bind (output said)
                    (formatter-output program (formatter-arguments command directory) input directory
                                      (tuatara.runtime:job-cancel job))
                  (let ((refused (formatter-output-refusal input output)))
                    (setf (format-job-edits job)
                          (and output (not refused)
                               (line-edits rope (tuatara.text:octets->rope (coerce output 'tuatara.text:octets))))
                          (format-job-said job) (or refused said)))))))
          :name "tuatara format"))))))

(defun note-formatted (buffer)
  "Note that BUFFER's text is as a formatter leaves it, or that none is to be
tried again on it: no save of this text formats it first (FORMAT-WANTED-P)."
  (setf (tuatara.buffer:buffer-local buffer 'formatted-at) (tuatara.buffer:buffer-content-number buffer)))

(defun finish-formatting (buffer name version failure put-in &key whole then)
  "Put in what NAME, a formatter or a language server, laid out of BUFFER's
text at VERSION, by PUT-IN, a function of no arguments that returns how many
places it changed, when it did not fail (FAILURE, words, NIL when it did not)
and the buffer is as it was given and may still be changed; say what was
done, or why not. WHOLE says it was all of the text, not a part. However it
ends, THEN, a function of the buffer and whether the text was put in, is
called, and the saves that waited for it are made (MAKE-WAITING-SAVES)."
  (let ((shown (tuatara.buffer:buffer-name buffer)) (formatted nil))
    (unwind-protect
         (handling-errors-reported ("putting in what ~a laid out" name)
             (cond (failure (message "~a could not format ~a: ~a" name shown failure))
                   ((not (eq (tuatara.buffer:buffer-version buffer) version))
                    (message "~a changed while ~a laid it out: nothing put in; format it again" shown name))
                   ((result-refused-p buffer (format nil "what ~a laid out" name)))
                   (t (message "~a formatted by ~a~[: it was laid out already~:;, ~:*~d place~:p changed~]"
                               shown name (funcall put-in))
                      (when whole (note-formatted buffer))
                      (setf formatted t)))
           (error (e) (message "What ~a laid out was not put in ~a: ~a" name shown (failure-words e :said t))))
      (unwind-protect (when then (funcall then buffer formatted))
        (make-waiting-saves buffer)))))

(defmethod tuatara.runtime:job-take-in ((job format-job))
  "Put the laid-out text in when the buffer is as it was given, say why not
otherwise, and go on with what was waiting for it."
  (let ((buffer (tuatara.runtime:job-buffer job))
        (edits (format-job-edits job)))
    (when (live-buffer-p buffer)
      (finish-formatting buffer
                         (tuatara.io:native-file-name (format-job-program job))
                         (format-job-version job)
                         (case (tuatara.runtime:job-status job)
                           (:stopped (format nil "it was stopped; ~a" (tuatara.runtime:job-left-words job)))
                           (:failed (short-failure-words (or (tuatara.runtime:job-error job)
                                                             "it ended unexpectedly")))
                           (t (and (null edits) (short-failure-words (format-job-said job)))))
                         (lambda ()
                           (put-text-by-lines buffer (tuatara.text:version-rope (format-job-version job)) nil
                                              :edits edits))
                         :whole t :then (format-job-then job)))))

(define-command format-buffer (:cursors :once)
  "Lay out the code of the current buffer as its language's formatter does
\(*LANGUAGE-FORMATTERS*, else the language's usual one: rustfmt, ruff,
clang-format, shfmt...), in the background, shut in the sandbox; the
change is one that \\[undo] takes back whole. With no formatter
installed, its language server lays it out where one does, else each line
is indented as the mode indents it, and the echo area says why: the
formatter not installed, and no server, or one that does not format code
or is still starting. A formatter or server that fails changes nothing,
its name and its reason are said (rust-analyzer could not format main.rs:
Failed to spawn rustfmt), as when a server gives no answer within
*format-seconds*; one that finds nothing to change says it was laid out
already. A file opened safely, in *untrusted-directories*, or the text of an
encrypted file is only indented, never given to another program. In a
narrowed buffer only the part shown: indented, or laid out by a language
server that lays out a part; a formatter of the whole file is not run,
and that is said."
  (start-formatting (current-buffer)))

;;; Before saving

(defun format-wanted-p (buffer)
  "True when BUFFER is to be formatted before it is saved (*FORMAT-ON-SAVE*)
and has changed since it last was."
  (let ((language (buffer-language buffer)))
    (and language
         (or (eq *format-on-save* t)
             (and (listp *format-on-save*)
                  (member (symbol-name (language-name language)) *format-on-save* :key #'string :test #'string-equal)))
         (or (installed-program (language-formatter-command language))
             (lsp-server-offers buffer "documentFormattingProvider" "format"))
         (null (formatter-refusal buffer language))
         (not (eql (tuatara.buffer:buffer-local buffer 'formatted-at) (tuatara.buffer:buffer-content-number buffer))))))

(defun format-awaited-p (buffer)
  "True while a formatter or a language server lays out BUFFER's text or a part of it."
  (or (formatting-p buffer) (plusp (tuatara.buffer:buffer-local buffer 'formats-asked 0))))

(defun put-off-save (buffer)
  "Have the save of BUFFER being made wait until its text is laid out
\(MAKE-WAITING-SAVES), after those that wait already: the file it writes and
what is to follow it are kept. One that asks for no more than the last that
waits is that one."
  (let* ((waiting (tuatara.buffer:buffer-local buffer 'waiting-saves))
         (last (first (last waiting))))
    (unless (and last (null *save-then*) (equal *save-path* (car last)))
      (setf (tuatara.buffer:buffer-local buffer 'waiting-saves)
            (append waiting (list (cons *save-path* *save-then*)))))))

(defun make-waiting-saves (buffer)
  "Make the saves of BUFFER that waited for its text to be laid out
\(PUT-OFF-SAVE), one after another in the order they were asked for, each once
the one before has ended, however it did. One that cannot be made says why, and
the others are made still. What was to follow a save done follows once all are
made, as it may kill the buffer."
  (let ((saves (shiftf (tuatara.buffer:buffer-local buffer 'waiting-saves) nil))
        (made nil) (followed '()))
    (labels ((follow (then)
               ;; as the next command, as after any save in the background
               (defer-action (lambda () (funcall then buffer))))
             (after (then)
               (and then (lambda (b)
                           (if made (funcall then b) (push then followed)))))
             (next ()
               (let ((running (find-if #'tuatara.io:save-job-p (tuatara.runtime:jobs-of buffer))))
                 (cond (running (tuatara.runtime:when-job-taken-in running #'next))
                       ((and saves (live-buffer-p buffer))
                        (destructuring-bind (path . then) (pop saves)
                          (handling-errors-reported ("saving ~a once formatted" (tuatara.buffer:buffer-name buffer))
                              (save-buffer-with-care buffer :path path :then (after then))
                            (error (e) (message "~a is not saved: ~a" (tuatara.buffer:buffer-name buffer)
                                                (failure-words e :said t)))))
                        (next))
                       (t (setf made t)
                          (mapc #'follow (reverse followed)))))))
      (when saves (next)))))

(defun format-before-save (buffer)
  "Before BUFFER is saved, when it is to be formatted first (FORMAT-WANTED-P):
start formatting it and return :LATER, the save made once that is over, laid
out or, when the formatter failed, as it is (PUT-OFF-SAVE). NIL, for the save
to go on at once, when nothing is laid out in the background. A save asked for
while a formatter or a language server is at work, for a save or for
\\[format-buffer], returns :LATER too, saying so, and is made after that."
  (cond ((and (format-awaited-p buffer)
              (or (tuatara.buffer:buffer-local buffer 'waiting-saves) (format-wanted-p buffer)))
         (put-off-save buffer)
         (message "~a is being formatted: it is saved once that is over" (tuatara.buffer:buffer-name buffer))
         :later)
        ((format-wanted-p buffer)
         (let ((over nil))
           (start-formatting buffer :then (lambda (b formatted)
                                            (declare (ignore formatted))
                                            ;; formatted or not, not tried again for this save
                                            (note-formatted b)
                                            (setf over t)))
           (unless over
             (put-off-save buffer)
             :later)))))

(defun install-format ()
  "Have buffers of the languages in *FORMAT-ON-SAVE* formatted before they are saved."
  (pushnew 'format-before-save *before-save-functions*))
