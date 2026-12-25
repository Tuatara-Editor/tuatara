;;;; lisp/ending.lisp --- The editor ended where no one can be asked: at logout, by a signal, its terminal gone.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An editor in a terminal or a window, and a daemon, are asked to end by the
;;;; system with a signal. The handler marks the editor and wakes it; it then
;;;; writes the changes not saved to their auto-saved copies, waits for the
;;;; saves running and ends. When its thread is not heard, another writes the
;;;; copies, and ends the process in the time it is given.

(in-package #:tuatara.defaults)

(defvar *daemon* nil
  "The daemon this editor runs as, in the background (DAEMON), or NIL.")

(defparameter *leaving-seconds* 60
  "The seconds an editor told to stop has to end, in all. Everything it does as
it stops takes less; one still at work then is ended, so that nothing of it is
in the way of the next (GUARD-LEAVING). It is less than the system gives a
program it asks to end.")

(defparameter *unheard-seconds* 5
  "The seconds the editor's thread has to begin what it does as it is asked to
end. After them its changes not saved are copied from another thread
\(SAVE-CHANGES-APART).")

(defparameter *no-one-to-ask-save-seconds* 30
  "The seconds an editor stopping with no one to ask (tuatara --stop, a signal at
logout) has for its auto-saved copies and the saves running, before it ends all
the same: well within *LEAVING-SECONDS*.")

(defvar *end-stuck-editor* (lambda () (sb-ext:exit :code 1 :abort t))
  "Called, with nothing, to end the process of an editor that did not stop in
time (GUARD-LEAVING).")

(define-record (editor-end (:constructor make-editor-end (&key screen)) (:copier nil))
  "How far the ending of the editor of this process is, where no one can be
asked."
  (asked nil :documentation "True once EDITOR-END's editor was asked to end by the system.")
  (begun nil :documentation "True once EDITOR-END's editor writes its changes not saved as it ends.")
  (left nil :documentation "The semaphore signalled once EDITOR-END's editor has ended, NIL before it is
given a time to.")
  (lock (sb-thread:make-mutex :name "the editor's ending") :documentation "Held while EDITOR-END's LEFT is made.")
  (screen nil :documentation "A function of none giving the terminal of EDITOR-END's editor back, called
before its process is ended by force; NIL for none.")
  (words '() :documentation "What was said of the ending, for the terminal once EDITOR-END's editor has
given it back (SAY-ENDING), the latest first."))

(defvar *editor-end* nil
  "The EDITOR-END of the editor of this process; NIL where it is not ended by the
system, as in a test.")

(defun ending-words-name ()
  "What the editor is called in what it says of its ending: a daemon or not."
  (if *daemon* "The daemon" "Tuatara"))

(defun say-ending (control &rest arguments)
  "Say what CONTROL and ARGUMENTS make, as FORMAT makes it, in *Messages* and
on the standard error, which is a log while the editor runs (a daemon's,
~/.cache/tuatara/daemon-NAME.log, or stderr.log), and in its terminal once that
is given back: for what an editor does where no one sees it."
  (let ((words (apply #'format nil control arguments)))
    (message "~a" words)
    (when *editor-end* (push words (editor-end-words *editor-end*)))
    (tuatara.runtime:ignoring-errors-reported ("writing the log")
      (format *error-output* "~a~%" (tuatara.runtime:stamped words))
      (finish-output *error-output*))))

(defun say-ending-in-terminal (end)
  "Write what was said of the ending END (SAY-ENDING) on the standard error, the
terminal's again once the editor has given it back: a daemon has none."
  (unless *daemon*
    (tuatara.runtime:ignoring-errors-reported ("writing on the terminal")
      (format *error-output* "~{~a~%~}" (mapcar #'tuatara.display:escape-controls
                                                         (reverse (editor-end-words end))))
      (finish-output *error-output*))))

;;; Changes no copy keeps

(defun unsaved-not-kept (kept)
  "The buffers with changes leaving the editor would lose (LEAVING-LOSES-P)
that no auto-saved copy keeps, KEPT being those whose copy does, as
AUTO-SAVE-EVERY-CHANGE told once the copies were written: a new buffer with no
file, an encrypted file's text, a file opened safely, every one when auto-saving
is off, and one whose copy could not be written."
  (remove-if (lambda (buffer) (or (member buffer kept) (not (leaving-loses-p buffer)))) tuatara.buffer:*buffers*))

(defun lost-changes-count-words (lost)
  "What LOST, buffers whose changes no auto-saved copy would keep, are, in
words: how many, how many of them encrypted, and the names of the others
alone, an encrypted file's name being kept to its client."
  (let ((encrypted (count-if #'encrypted-buffer-p lost))
        (named (mapcar #'tuatara.buffer:buffer-name (remove-if #'encrypted-buffer-p lost))))
    (format nil "~d buffer~:*~p ~:*~[~;has~:;have~] changes no auto-saved copy would keep~
                 ~[~:;, ~:*~d of them encrypted~]~@[: ~{~a~^, ~}~]"
            (length lost) encrypted named)))

(defun say-changes-lost (kept)
  "Say of the changes no auto-saved copy keeps that they are lost, KEPT being
the buffers whose copy keeps them (UNSAVED-NOT-KEPT); nothing when none are."
  (let ((lost (unsaved-not-kept kept)))
    (when lost
      (say-ending "~a stopped with no one to ask, though ~a: they are lost"
                  (ending-words-name) (lost-changes-count-words lost)))))

(defun changes-at-exit (editor)
  "Exit function (*EXIT-FUNCTIONS*) of EDITOR: write the changes not saved as
auto-saved copies (AUTO-SAVE-AT-EXIT) however it stopped, and say those that
are lost when no one answered for them, as when the terminal is gone."
  (when *editor-end* (setf (editor-end-begun *editor-end*) t))
  (let ((kept (ignoring-errors-reported ("auto-saving the changes") (auto-save-at-exit editor))))
    (when (and *editor-end* (not *changes-answered-for*))
      (say-changes-lost kept))))

;;; An editor whose thread is not heard

(defun save-changes-apart (end)
  "Write the changes not saved as auto-saved copies from this thread, that of the
editor not being heard as its ending END was asked for: each buffer's text as it
last was whole (COPY-CHANGES-APART), for *NO-ONE-TO-ASK-SAVE-SECONDS* at most, and
say how many are kept and which are lost. Nothing is said when the editor's
thread went on meanwhile, as it then does all this itself."
  (let* ((changed (remove-if-not (lambda (buffer)
                                   (and (tuatara.buffer:buffer-modified-p buffer) (auto-save-wanted-p buffer)))
                                 (copy-list tuatara.buffer:*buffers*)))
         (kept '())
         (writing (tuatara.runtime:make-guarded-thread
                   (lambda ()
                     (dolist (buffer changed)
                       (ignoring-errors-reported ("auto-saving ~a" (tuatara.buffer:buffer-name buffer))
                         (when (nth-value 1 (copy-changes-apart buffer)) (push buffer kept)))))
                   :name "tuatara auto-saves as it ends")))
    (tuatara.runtime:thread-result writing *no-one-to-ask-save-seconds*)
    (unless (editor-end-begun end)
      (let ((kept (copy-list kept)))
        (say-ending "~a was asked to end while it was busy and could not be heard: ~d buffer~:p with changes auto-saved"
                    (ending-words-name) (length kept))
        (say-changes-lost kept)))))

(defun stuck-editor-words (thread)
  "What an editor that did not stop in time writes in its log: the threads
running, then the calls under way on THREAD, its own, innermost first,
each by its function alone, never what it was given. THREAD gets two seconds
to answer; one that cannot be asked is said so, as when it is NIL, the editor
not yet running."
  (let ((calls '()) (answered (sb-thread:make-semaphore :name "the calls of a stuck editor")))
    (when thread
      (tuatara.runtime:ignoring-errors-reported ("asking the editor's thread for its calls")
        (sb-thread:interrupt-thread thread (lambda ()
                                             (setf calls (let ((tuatara.runtime:*secret-at-hand* t))
                                                           (tuatara.runtime:backtrace-lines)))
                                             (sb-thread:signal-semaphore answered))))
      (sb-thread:wait-on-semaphore answered :timeout 2))
    (format nil "~a did not stop in time and is ended. Its threads: ~{~a~^, ~}~%~
                 ~:[Its editor's thread did not say what it waits for~;Its editor's thread waits in:~:*~{~%  ~a~}~]"
            (ending-words-name) (mapcar #'sb-thread:thread-name (sb-thread:list-all-threads)) calls)))

(defun guard-leaving (end seconds &optional (thread sb-thread:*current-thread*))
  "From now on the editor of END, running on THREAD, has SECONDS to end: when it
has not (EDITOR-LEFT), what held it is written in its log
\(STUCK-EDITOR-WORDS), its terminal is given back, and the process ends, by
*END-STUCK-EDITOR*. The first call, on any thread, counts; those after it
change nothing."
  (let ((left (sb-thread:make-semaphore :name "the editor has ended")))
    (when (sb-thread:with-mutex ((editor-end-lock end))
            (unless (editor-end-left end) (setf (editor-end-left end) left)))
      (tuatara.runtime:make-guarded-thread
       (lambda ()
         (unless (sb-thread:wait-on-semaphore left :timeout seconds)
           (unwind-protect
                (progn (format *error-output* "~a~%" (stuck-editor-words thread))
                       (finish-output *error-output*)
                       (when (editor-end-screen end)
                         (tuatara.runtime:thread-result
                          (tuatara.runtime:make-guarded-thread (editor-end-screen end)
                                                                :name "tuatara terminal given back")
                          3)
                         (say-ending-in-terminal end)))
             (funcall *end-stuck-editor*))))
       :name "tuatara leaving"))))

(defun editor-left (end)
  "Note that the editor of END has ended, so that its process is not ended by
force (GUARD-LEAVING)."
  (when (editor-end-left end) (sb-thread:signal-semaphore (editor-end-left end))))

;;; Asked to end by the system

(defun give-up-clients-terminals ()
  "Give up the terminals of a daemon's clients lent to a program, which the editor
waits for (TUATARA.FRONTEND:GIVE-UP-REMOTE-TERMINAL)."
  (let ((editor (running-editor)))
    (dolist (frame (and editor (editor-frames editor)))
      (let ((frontend (frame-frontend frame)))
        (when (typep frontend 'tuatara.frontend:remote-frontend)
          (ignoring-errors-reported ("giving up a client's terminal")
            (tuatara.frontend:give-up-remote-terminal frontend)))))))

(defun ask-editor-to-end (end)
  "Have the editor of END end as soon as it can, with no one asked
\(END-WHEN-ASKED), what a command waits for meanwhile given up
\(HOST-ENDING-ASKED-P). Fit for a signal's handler: it only marks END, and a
thread of its own does the rest. That one wakes the editor. When the editor's
thread has not begun to write its changes within *UNHEARD-SECONDS*, it writes
them itself (SAVE-CHANGES-APART). The process ends in *LEAVING-SECONDS*, whatever
holds it (GUARD-LEAVING). Asked again, nothing more is done."
  (unless (shiftf (editor-end-asked end) t)
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       (give-up-clients-terminals)
       (guard-leaving end *leaving-seconds* (cdr (tuatara.command:away-from-editor-p)))
       (let ((deadline (tuatara.runtime:deadline-in *unheard-seconds*)))
         ;; woken again and again: an editor just starting takes no wake
         (loop until (or (editor-end-begun end) (not (plusp (tuatara.runtime:seconds-left deadline))))
               do (let ((editor (running-editor))) (when editor (wake-editor editor)))
                  (loop repeat 20 until (editor-end-begun end) do (sleep (/ *unheard-seconds* 100)))))
       (unless (editor-end-begun end) (save-changes-apart end)))
     :name "tuatara asked to end")))

(defun end-on-signals (end signals)
  "Have each of SIGNALS, numbers, end the editor of END, in this process, as
ASK-EDITOR-TO-END says, rather than end the process at once. A C-c typed for a
program its terminal is lent to (SIGINT) is not the editor's. Any of them gives
the lending up, so that the editor does not wait for that program."
  (let ((handler (lambda (signal info context)
                   (declare (ignore info context))
                   (let ((lent tuatara.frontend:*terminal-lent*))
                     (when lent (setf (car lent) t))
                     (unless (and lent (= signal sb-unix:sigint))
                       (setf tuatara.frontend:*ending-asked* t)
                       (ask-editor-to-end end))))))
    (setf tuatara.frontend:*ending-handler* handler
          tuatara.frontend:*ending-asked* nil)
    (dolist (signal signals)
      (sb-sys:enable-interrupt signal handler))))

(defmethod host-ending-asked-p ((host defaults-host) editor)
  "True when EDITOR was asked to end by the system (ASK-EDITOR-TO-END), or is a
daemon's, asked by a client not yet answered (tuatara --stop)."
  (or (and *editor-end* (editor-end-asked *editor-end*))
      (and *daemon* (daemon-stop-waits-p *daemon* editor))))

(defun stop-with-no-one-to-ask (editor words &key keep-changes here)
  "Stop EDITOR where no one can be asked. First the changes not
saved are written as auto-saved copies (AUTO-SAVE-EVERY-CHANGE), as the auto-saving
settings allow and never of an encrypted file's text or a file opened safely,
so that they are kept even if the process is killed while it waits. Then the
saves running are waited for in what the copies left of
*NO-ONE-TO-ASK-SAVE-SECONDS*, half of them at least (those still running then
said in the log). Then every client of a daemon but HERE is told WORDS and exits
1, HERE exiting 0 (STOP-DAEMON). Changes no copy would keep (UNSAVED-NOT-KEPT)
are lost, and this is said in the log (SAY-ENDING). With KEEP-CHANGES
nothing is stopped while there are such changes, and why is returned in words
\(LOST-CHANGES-WORDS). NIL once stopped.
Once it is stopping, the process ends within *LEAVING-SECONDS* (GUARD-LEAVING). A
copy not written in time counts as one that could not be, and so do all of them
when writing them fails altogether. Asked to end again meanwhile, it goes on
with this."
  (flet ((guard () (when *editor-end* (guard-leaving *editor-end* *leaving-seconds*))))
    ;; one that may go on is not ended by force while its copies are written
    (unless keep-changes
      (when *editor-end* (setf (editor-end-begun *editor-end*) t))
      (guard))
    (let* ((*ending-under-way* t)
           (deadline (tuatara.runtime:deadline-in *no-one-to-ask-save-seconds*))
           (saved (handling-errors-reported ("auto-saving the changes")
                      (multiple-value-list (auto-save-every-change :seconds *no-one-to-ask-save-seconds*))
                    (error (e) (say-ending "The changes were not auto-saved: ~a" (tuatara.runtime:failure-words e)))))
           (written (or (first saved) 0)) (kept (second saved))
           (lost (and keep-changes (unsaved-not-kept kept))))
      (if lost
          (lost-changes-words lost)
          (progn (when keep-changes
                   (when *editor-end* (setf (editor-end-begun *editor-end*) t))
                   (guard))
                 (say-ending "~a stopped with no one to ask: ~d buffer~:p with changes auto-saved"
                             (ending-words-name) written)
                 (unless (wait-for-saving (running-jobs)
                                          :seconds (max (/ *no-one-to-ask-save-seconds* 2)
                                                        (tuatara.runtime:seconds-left deadline)))
                   (say-ending "~a stopped with no one to ask while saves still ran, cut short: ~{~a~^, ~}"
                               (ending-words-name)
                               (loop for job in (running-jobs)
                                     when (eq :wait (tuatara.runtime:job-at-exit job))
                                       collect (tuatara.runtime:job-buffer-name job))))
                 (say-changes-lost kept)
                 (setf *changes-answered-for* t)
                 (if *daemon*
                     (stop-daemon editor :words words :here here)
                     (progn (setf (editor-running editor) nil)
                            ;; it may be about to wait for a key
                            (wake-editor editor)))
                 nil)))))

(defun end-when-asked (editor)
  "Tick function (*TICK-FUNCTIONS*). Once EDITOR was asked to end by the system
\(ASK-EDITOR-TO-END), it is stopped as tuatara --stop with no terminal stops a
daemon (STOP-WITH-NO-ONE-TO-ASK). Whatever changes would be lost, it is not
asked whether it may: every change an auto-saved copy may keep is kept so, those
that cannot be kept are said in the log, and what is kept between sessions is
written. It is also taken in inside a question, which is given up."
  (when (and *editor-end* (editor-end-asked *editor-end*) (editor-running editor))
    (stop-with-no-one-to-ask editor "The daemon was asked to end (SIGTERM, as at logout)" :here nil))
  nil)

(defun call-ending-on-signals (function signals &key screen)
  "Call FUNCTION, which runs an editor of its own until it ends, each of SIGNALS
ending it meanwhile as ASK-EDITOR-TO-END says, and give what it gives. SCREEN, a
function of none, gives its terminal back when it must be ended by force. What
the editor said of an ending no one was asked about is said again after, in the
terminal it has then given back."
  (let ((end (make-editor-end :screen screen)))
    (setf *editor-end* end
          *changes-answered-for* nil)
    (pushnew 'end-when-asked *tick-functions*)
    (end-on-signals end signals)
    (unwind-protect (multiple-value-prog1 (funcall function) (say-ending-in-terminal end))
      (editor-left end))))
