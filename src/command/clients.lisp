;;;; src/command/clients.lisp --- Those who work with the editor, each on screens of their own, and their buffers.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A client (editor.lisp) is someone working with the editor: in an editor
;;;; of its own, the one who started it; in an editor running in the
;;;; background, each program that attached to show it in a terminal. Each
;;;; frame is a client's. A buffer made in a client's work or shown in its
;;;; frame is that client's, and the questions that offer buffers (switching,
;;;; the next one, saving them all) offer each client its own and those of no one's
;;;; (*Messages*); a buffer may be several clients'. A client that ends
;;;; leaves its buffers, which another may take up.

(in-package #:tuatara.command)

(defun current-client (&optional (editor *editor*))
  "The client who works in EDITOR's current frame, or NIL without an editor."
  (and editor (frame-client (editor-frame editor))))

(defparameter *buffers-for-every-client* '("*Messages*" "*Debug*" "*Jobs*" "*Notifications*")
  "The buffers every client is offered, whoever shows them: what the editor
says and what it does in the background, the same for all.")

(defparameter *client-variables* '("TERM" "COLORTERM" "NO_COLOR" "LANG" "LC_*" "DISPLAY" "WAYLAND_DISPLAY"
                                    "SSH_AUTH_SOCK" "PATH" "GIT_AUTHOR_NAME" "GIT_AUTHOR_EMAIL"
                                    "GIT_COMMITTER_NAME" "GIT_COMMITTER_EMAIL")
  "The environment variables of a client the editor keeps for it, a * at the
end standing for any ending: they say where its terminal and desktop are,
its language, how its keys reach other machines, where its programs are, and
whose name its commits bear. A program started from its frames has them in
place of the editor's own, and none of these the client has not. No variable
that names where git works, runs a program or writes is kept; GPG_TTY is the
client's terminal, as the editor checked it.")

(defparameter *machine-variables* '("DISPLAY" "WAYLAND_DISPLAY" "SSH_AUTH_SOCK" "PATH")
  "Those of *CLIENT-VARIABLES* that name what is on the client's machine:
its desktop, its ssh agent, its directories of programs. A client on another
machine has them in its own, where they mean nothing here; the editor's own
stay for the programs started from its frames.")

(defun client-variable-p (name &optional far)
  "True when the environment variable NAME is one the editor keeps for a
client (*CLIENT-VARIABLES*); with FAR, for a client on another machine, but
for those naming what is on that machine (*MACHINE-VARIABLES*)."
  (and (tuatara.io:variable-listed-p name *client-variables*)
       (not (and far (member name *machine-variables* :test #'string=)))))

(defparameter *key-directory-variable* "GNUPGHOME"
  "The environment variable naming where gpg's keys are kept. A client passes it
on beside its *CLIENT-VARIABLES*, only so that the directory is shown to no
program shut in (HOST-KEY-DIRECTORIES): gpg runs with the editor's own.")

(defmethod tuatara.io:host-key-directories ((host editor-host))
  "The key directories of the clients the editor running has had (EDITOR-KEY-DIRECTORIES)."
  (let ((editor (or *editor* (running-editor))))
    (and editor (editor-key-directories editor))))

(defun temporary-places ()
  "The directories whose contents go by themselves: /tmp, /var/tmp and those TMPDIR
and XDG_RUNTIME_DIR name, each as named and where it really is, no / at the end. One
that is not there is left out, as a drive not mounted takes what is in it along, and
so is one of the variables' that is or holds your home directory."
  (flet ((holds-home-p (real)
           (some (lambda (home) (tuatara.io:path-within-p (tuatara.io:real-path-so-far home) real))
                 (tuatara.io:home-directory-names))))
    (loop for (place . named) in `(("/tmp") ("/var/tmp") (,(tuatara.runtime:own-variable "TMPDIR") . t)
                                   (,(tuatara.runtime:own-variable "XDG_RUNTIME_DIR") . t))
          for real = (and place (uiop:string-prefix-p "/" place) (tuatara.io:real-path place))
          when (and real (not (and named (holds-home-p real))))
            append (list (tuatara.io:clean-path place) real))))

(defun nothing-there-p (path)
  "True when nothing is at PATH; NIL too when that cannot be told."
  (handler-case (null (tuatara.io:path-stamp path))
    (tuatara.io:file-system-error () nil)))

(defun forget-gone-key-directories (editor)
  "Drop those of EDITOR's KEY-DIRECTORIES that are gone and lay in a temporary
directory (TEMPORARY-PLACES), as a script makes one for its keys and deletes it. Any
other is kept, there or not: one on a drive not mounted looks gone too, and one held
\(EDITOR-KEY-DIRECTORIES-HELD) may be made yet. Only names in a temporary directory are
asked about, so that no other drive is waited for."
  (when (editor-key-directories editor)
    (let ((places (temporary-places)))
      (labels ((temporary-p (directory)
                 (some (lambda (place) (tuatara.io:path-within-p directory place)) places))
               (gone-p (directory)
                 (and (temporary-p directory)
                      (nothing-there-p directory)
                      ;; through a link in it to a drive not mounted, it lies there
                      (temporary-p (tuatara.io:real-path-so-far directory)))))
        (let* ((gone (remove-if-not #'gone-p (editor-key-directories editor)))
               (held (remove-if (lambda (entry)
                                  (and (null (car entry)) (not (member (cdr entry) gone :test #'string=))))
                                (editor-key-directories-held editor))))
          (setf (editor-key-directories-held editor) held
                (editor-key-directories editor)
                (remove-if (lambda (directory)
                             (and (member directory gone :test #'string=)
                                  (not (member directory held :key #'cdr :test #'string=))))
                           (editor-key-directories editor))))))))

(defun note-key-directory (editor client directory)
  "Keep DIRECTORY, a full path where CLIENT of EDITOR has gpg's keys, from programs shut
in from now on (EDITOR-KEY-DIRECTORIES), both by this name and by where it leads now, as
either may go or lead elsewhere without the other. Both are held while CLIENT is there.
Those gone are dropped (FORGET-GONE-KEY-DIRECTORIES)."
  (dolist (name (list (tuatara.io:clean-path directory)
                      (tuatara.io:clean-path (tuatara.io:real-path-so-far directory))))
    (setf (editor-key-directories editor) (adjoin name (editor-key-directories editor) :test #'string=)
          (editor-key-directories-held editor) (adjoin (cons client name) (editor-key-directories-held editor)
                                                       :test #'equal)))
  (forget-gone-key-directories editor))

(defun let-go-of-key-directories (editor client)
  "Hold the directories of keys CLIENT of EDITOR, now ending, named no longer, but for
those not there: what was started where it was may make them yet, and they are held
until they are seen there (EDITOR-KEY-DIRECTORIES-HELD)."
  (when (find client (editor-key-directories-held editor) :key #'car)
    (setf (editor-key-directories-held editor)
          (remove-duplicates (mapcar (lambda (entry) (if (eq client (car entry)) (cons nil (cdr entry)) entry))
                                     (editor-key-directories-held editor))
                             :test #'equal))
    (forget-gone-key-directories editor)))

(defun client-far-p (client)
  "True when CLIENT shows the editor from another machine, its connection
carried by ssh (TUATARA.FRONTEND:REQUEST-FAR)."
  (let ((frontend (client-frontend client)))
    (and (typep frontend 'tuatara.frontend:remote-frontend)
         (tuatara.frontend:request-far (tuatara.frontend:remote-request frontend)))))

(defun buffer-clients (buffer)
  "The clients BUFFER is offered to (CLIENT-SEES-BUFFER-P), or NIL when it is
everyone's."
  (tuatara.buffer:buffer-local buffer :clients))

(defun keep-for-every-client (buffers)
  "Make each of BUFFERS no client has every client's for good: shown in a
client, it stays in the buffer list's group of every client's and is not
taken into the client's own (BUFFER-FOR-EVERY-CLIENT-P). An editor running in
the background does this to the buffers it has before its first client comes."
  (dolist (buffer buffers)
    (unless (buffer-clients buffer)
      (setf (tuatara.buffer:buffer-local buffer :every-client) t))))

(defun buffer-for-every-client-p (buffer)
  "True when BUFFER is every client's whoever shows it: one of
*BUFFERS-FOR-EVERY-CLIENT*, or one kept so (KEEP-FOR-EVERY-CLIENT)."
  (or (tuatara.buffer:buffer-local buffer :every-client)
      (and (member (tuatara.buffer:buffer-name buffer) *buffers-for-every-client* :test #'string=) t)))

(defun join-client (buffer client)
  "Make BUFFER, shown in a frame of CLIENT, one of CLIENT's buffers too. The
one who started an editor of its own has every buffer already, as do the
buffers every client is offered (BUFFER-FOR-EVERY-CLIENT-P): they stay every
client's. Nothing is made for a buffer that is CLIENT's already."
  (when (and client (client-remote client) (not (client-ended client)))
    (cond ((not (member client (buffer-clients buffer)))
           (unless (buffer-for-every-client-p buffer)
             (setf (tuatara.buffer:buffer-local buffer :clients) (cons client (buffer-clients buffer)))))
          ((eq client (tuatara.buffer:buffer-local buffer :not-shown-to))
           (setf (tuatara.buffer:buffer-local buffer :not-shown-to) nil)))))

(defun join-buffers-shown (editor)
  "Make each buffer a window of the frame EDITOR paints shows the buffer of the
client whose frame it is too (JOIN-CLIENT), however it came to be shown there:
every frame painted passes here (REDISPLAY), so that nothing showing a buffer
has to see to it. A buffer shown only for a moment, as a list's cursor or a
choice passes over it (TUATARA.DISPLAY:WINDOW-PREVIEWING), stays whose it was:
going down a list gathers nothing. Working in the window makes it the
client's (NOTE-SELECTED-BUFFER)."
  (let ((client (current-client editor)))
    (when (and client (client-remote client))
      (dolist (window (editor-windows editor))
        (unless (tuatara.display:window-previewing window)
          (join-client (tuatara.display:window-buffer window) client))))))

(defun client-shown-buffer-p (client buffer)
  "True when BUFFER is CLIENT's and has been shown to it, not only made in its
work (CLAIM-BUFFER-MADE): only such a buffer keeps a client running."
  (and (member client (buffer-clients buffer))
       (not (eq client (tuatara.buffer:buffer-local buffer :not-shown-to)))))

(defun client-now (client)
  "CLIENT, or the one that took up its group once it ended, or the group of
that one in turn (CLIENT-HEIR)."
  (loop while (client-heir client) do (setf client (client-heir client)))
  client)

(defun hand-buffer-over (buffer from to)
  "Make BUFFER, FROM's, TO's in its place, both clients."
  (setf (tuatara.buffer:buffer-local buffer :clients) (adjoin to (remove from (buffer-clients buffer))))
  (when (eq from (tuatara.buffer:buffer-local buffer :not-shown-to))
    (setf (tuatara.buffer:buffer-local buffer :not-shown-to) to)))

(defun client-worked-for ()
  "The client what is done now is for, the one whose frame it is done in
\(TUATARA.RUNTIME:HOST-WORK-HERE), on a thread the frame it was begun in; the one
that took up its group once it ended (CLIENT-NOW). NIL for what no client began
\(*WORK-OF-NO-ONE*), on a thread kept for all work and without an editor."
  (destructuring-bind (&optional frame . of-no-one) (tuatara.runtime:host-work-here tuatara.runtime:*host*)
    (let ((client (and frame (not of-no-one) (frame-client frame))))
      (and client (client-now client)))))

(defun claim-buffer-made (buffer)
  "Function of a new buffer (TUATARA.BUFFER:*MAKE-BUFFER-FUNCTIONS*): make
BUFFER the client's in whose work it is made (CLIENT-WORKED-FOR), shown or not,
one that has ended among them, whose group then holds it. One made in the work
of no client is every client's until one shows it, as are always those every
client is offered (BUFFER-FOR-EVERY-CLIENT-P). One whose name begins with a
space, which no list shows, is no one's."
  (let ((client (client-worked-for)))
    (when (and client (client-remote client) (not (uiop:string-prefix-p " " (tuatara.buffer:buffer-name buffer)))
               (not (buffer-for-every-client-p buffer)))
      (setf (tuatara.buffer:buffer-local buffer :clients) (list client)
            (tuatara.buffer:buffer-local buffer :not-shown-to) client))))

(pushnew 'claim-buffer-made tuatara.buffer:*make-buffer-functions*)

(defun client-sees-all-p (client)
  "True when CLIENT is the one who started an editor of its own, who has every
buffer, or when there is no client."
  (or (null client) (not (client-remote client))))

(defun client-own-buffer-p (client buffer)
  "True when BUFFER is CLIENT's own: CLIENT is one of those who have it
\(BUFFER-CLIENTS), or the one who sees all (CLIENT-SEES-ALL-P). A buffer
every client is offered is no client's own."
  (or (client-sees-all-p client) (and (member client (buffer-clients buffer)) t)))

(defun client-sees-buffer-p (client buffer)
  "True when BUFFER is offered to CLIENT where buffers are chosen from (the
buffers to switch to, the one used before, the files to save): it is
CLIENT's, or no one's, or CLIENT sees all (CLIENT-SEES-ALL-P)."
  (or (null (buffer-clients buffer)) (client-own-buffer-p client buffer)))

(defun client-buffers (&optional (buffers tuatara.buffer:*buffers*) (client (current-client)))
  "Those of BUFFERS offered to CLIENT (CLIENT-SEES-BUFFER-P), in their order."
  (if (client-sees-all-p client)
      buffers
      (remove-if-not (lambda (buffer) (client-sees-buffer-p client buffer)) buffers)))

(defun client-frames (editor client)
  "The frames of EDITOR CLIENT works in, in the order they were opened."
  (remove-if-not (lambda (frame) (eq (frame-client frame) client)) (editor-frames editor)))

(defun add-client (editor frontend &key directory environment key-directory (buffer (constantly nil)) start)
  "Make a client of EDITOR on FRONTEND, a remote frontend, started in
DIRECTORY with ENVIRONMENT (CLIENT), numbered from 1 after the others.
KEY-DIRECTORY, where it keeps gpg's keys, or NIL, is kept from programs shut in
from now on (NOTE-KEY-DIRECTORY). It has a frame on FRONTEND showing what
BUFFER, a function of the client, gives (by default the buffer used last). The
frame EDITOR keeps with no screen gives way to it (KEEP-IDLE-FRAME), and what
waited to be done there is done in it.
START, a function of none, is done in that frame as soon as the editor is
free. Returns the client."
  (let* ((client (make-client :frontend frontend :directory directory :environment environment
                              :number (1+ (reduce #'max (editor-clients editor)
                                                  :key (lambda (other)
                                                         (if (client-remote other) (client-number other) 0))
                                                  :initial-value 0))))
         (shown (progn (when key-directory (note-key-directory editor client key-directory))
                       (setf (editor-clients editor) (append (editor-clients editor) (list client)))
                       (funcall buffer client)))
         (frame (if shown (add-frame editor frontend shown) (add-frame editor frontend)))
         (idle (find-if (lambda (frame) (idle-frame-p editor frame)) (editor-frames editor))))
    (setf (frame-client frame) client)
    (when idle (remove-frame editor idle))
    (when start
      (setf (frame-deferred frame) (append (frame-deferred frame) (list start))))
    client))

(defvar *client-end-functions* '()
  "Functions of a client called as it ends, after its own (CLIENT-ENDINGS):
what goes with it, as its encrypted buffers do.")

(defvar *ended-client-work-functions* '()
  "Functions of a client that ended, called after each piece of its work done
since (CALL-FOR-FRAME): for what goes with a client and came only then, as a
file decrypted late.")

(defun keep-idle-frame (editor)
  "Give EDITOR, an editor running in the background (EDITOR-IDLE-FRONTEND), a
frame on its frontend with no screen, as it has while no client shows it, its
client the editor's first; returns it."
  (let ((frame (add-frame editor (editor-idle-frontend editor) (other-buffer nil t))))
    (setf (frame-client frame) (first (editor-clients editor)))
    frame))

(defun idle-frame-p (editor frame)
  "True when FRAME is the frame EDITOR keeps while no client shows it, on its
frontend with no screen (KEEP-IDLE-FRAME)."
  (let ((idle (editor-idle-frontend editor)))
    (and idle (eq (frame-frontend frame) idle))))

(defun end-client (editor client)
  "End CLIENT of EDITOR, once: its own endings are called (CLIENT-ENDINGS,
oldest first), then *CLIENT-END-FUNCTIONS*; a client on a frontend of its own
is told the code it ends with and what it says, and its frames are closed, the
idle frame kept in their place when they were EDITOR's last (KEEP-IDLE-FRAME).
Its buffers stay, still its, for another client to take up; of the client
itself only what names its directory is kept, its frontend, environment and
files let go."
  (unless (client-ended client)
    (setf (client-ended client) (get-universal-time))
    (dolist (ending (reverse (client-endings client)))
      (call-guarded ending ending client))
    (tuatara.runtime:run-hook *client-end-functions* client)
    (let-go-of-key-directories editor client)
    (let ((frontend (client-frontend client))
          (frames (client-frames editor client)))
      ;; each of its screens told, its windows each a connection of their own
      (dolist (screen (adjoin frontend (mapcar #'frame-frontend frames)))
        (when (typep screen 'tuatara.frontend:remote-frontend)
          (setf (tuatara.frontend:remote-exit-code screen) (client-exit-code client)
                (tuatara.frontend:remote-exit-words screen) (client-exit-words client))))
      (when frontend
        (when (and frames (= (length frames) (length (editor-frames editor))) (editor-idle-frontend editor))
          (keep-idle-frame editor))
        (dolist (frame frames)
          (if (rest (editor-frames editor))
              (remove-frame editor frame)
              (tuatara.runtime:ignoring-errors-reported ("closing a client's screen")
                (tuatara.frontend:frontend-stop (frame-frontend frame))))))
      (when (client-remote client)
        (setf (client-frontend client) nil (client-environment client) '()
              (client-startup-buffers client) '() (client-endings client) '())))))

(defun frame-in-place-of (editor frame)
  "The open frame of EDITOR where work begun in FRAME goes on: FRAME while it is
open; else another of its client's, or of the client that took up its group
\(CLIENT-NOW), the one worked in first. In an editor of its own, or with no
FRAME, the frame worked in. NIL when the client has ended and none took up its
group."
  (let ((here (editor-frame editor)))
    (cond ((null frame) here)
          ((not (frame-deleted frame)) frame)
          ((client-sees-all-p (frame-client frame)) here)
          (t (let ((frames (client-frames editor (client-now (frame-client frame)))))
               (if (member here frames) here (first frames)))))))

(defun call-for-frame (editor frame function &key of-no-one)
  "Call FUNCTION, work begun in FRAME, with the frame of EDITOR where it goes on
the one worked in (FRAME-IN-PLACE-OF), and return what it returns. With
OF-NO-ONE, the work is no client's (*WORK-OF-NO-ONE*) and goes on in the frame
worked in once FRAME has gone. The work of a client that ended, its group taken
up by none, is done in a frame with no screen that is closed after: what it
makes stays in the client's group and shows in no other client's windows, what
it says is said in the frame worked in, and what is to go with the client goes
\(*ENDED-CLIENT-WORK-FUNCTIONS*). A question asked with no screen is given up, and
told (CALL-UNSEEN).
A question of this work is not answered by keys typed before it is shown
\(*TYPED-AHEAD-ANSWERS*)."
  (let ((open (or (frame-in-place-of editor frame) (and of-no-one (editor-frame editor))))
        (idle (editor-idle-frontend editor))
        (*work-of-no-one* of-no-one)
        ;; taken in by a command that waited for it, or by itself
        (*typed-ahead-answers* (and *typed-ahead-answers* :waited)))
    (cond ((and open (idle-frame-p editor open)) (call-unseen editor open nil function))
          ((or open (null idle)) (call-in-frame editor (or open (editor-frame editor)) function))
          (t (let* ((client (client-now (frame-client frame)))
                    (own (buffer-used-last (lambda (b) (member client (buffer-clients b))) :shown-too t))
                    (away (add-frame editor idle (or own (selected-window-buffer editor)))))
               (setf (frame-client away) client)
               (unwind-protect (call-unseen editor away client function)
                 (tuatara.runtime:run-hook *ended-client-work-functions* client)))))))

(defun call-unseen (editor frame client function)
  "Call FUNCTION in FRAME, one of EDITOR's with no screen, and return what it
returns. A question it asks there is given up at once, as \\`C-g' gives one up
\(GIVE-UP-UNANSWERABLE), and that is told (TELL-GIVEN-UP). What the work said is
told too, the text of a variable marked secret left out
\(TUATARA.RUNTIME:SECRETS-HIDDEN), unless it may hold a secret otherwise
\(MAY-HOLD-SECRET-P, QUIT-SECRET-P). CLIENT is the one that ended whose work it is,
FRAME then closed after and what was said there said in the frame worked in; NIL
for work of no client's."
  (let ((quit nil) (before (frame-message frame)))
    (unwind-protect (handler-case (call-in-frame editor frame function)
                      (quit (condition) (setf quit condition) nil))
      (when client (remove-frame editor frame))
      (let ((said (or (and quit (quit-words quit))
                      (and (not (eq before (frame-message frame))) (frame-message frame))))
            (questions (shiftf (frame-given-up frame) '())))
        (when said
          (setf said (unless (or (may-hold-secret-p said) (and quit (tuatara.runtime:quit-secret-p quit)))
                       (tuatara.runtime:secrets-hidden said))))
        (cond ((or quit questions) (tell-given-up editor client (remove nil questions) said))
              ((and client said) (say-unseen editor said)))))))

(defun say-unseen (editor text)
  "Show TEXT, said by work done with no screen (CALL-UNSEEN), in the frame EDITOR
works in, unless a question of one key is shown there."
  (unless (frame-key-question-p (editor-frame editor))
    (setf (editor-message editor) text)))

(defun client-log (client)
  "The log in CLIENT's group of what its work left undone once it had ended, made
when there is none (LOG-BUFFER)."
  (let ((name (format nil "*Not done for client ~d*" (client-number client))))
    (or (tuatara.buffer:find-buffer name)
        (let ((new (log-buffer name)))
          (setf (tuatara.buffer:buffer-local new :clients) (list client)
                (tuatara.buffer:buffer-local new :not-shown-to) client)
          new))))

(defun tell-given-up (editor client questions said)
  "Tell that work of CLIENT, which has ended, was given up at QUESTIONS, their
words as they may be told, the first last, or at one with none: in the frame
EDITOR works in, in *Messages*, and in a log of CLIENT's group, for whoever takes
that up; with CLIENT NIL, for work of no client's, in the first two. SAID, what
the work said of it, or NIL, is told with it."
  (let* ((text (format nil "Given up, as ~:[no client is here~;client ~:*~d has closed~]~@[: ~{~a~^, ~}~]"
                       (and client (client-number client)) (reverse questions)))
         ;; nothing that may hold a secret comes here
         (tuatara.runtime:*secret-at-hand* nil))
    (when client
      (add-to-log (client-log client) *messages-kept*
                  (lambda (buffer)
                    (tuatara.buffer:buffer-insert
                     buffer (tuatara.buffer:buffer-size buffer)
                     (format nil "~a~%" (tuatara.runtime:stamped
                                         (format nil "~a~@[. ~a~]" text said)
                                         (tuatara.runtime:clock-milliseconds)))))))
    (log-message text)
    (say-unseen editor (format nil "~@[~a. ~]~a" said text))))

(defun work-unseen-p ()
  "True while work of a client that ended is done with no screen (CALL-UNSEEN):
nobody sees what it shows, and no question of its is answered."
  (let ((client (current-client)))
    (and client (client-remote client) (client-ended client) t)))

(defun carrying-work (function)
  "FUNCTION as one to be called later, with any arguments, on the editor's
thread, as part of the work it is handed on in: in the frame that is begun in,
or where that goes on (CALL-FOR-FRAME), what it makes the same client's. While a
question waits in that frame for what is done in another, the work waits for it
too. All that puts work off, to a tick function or to a later command, hands it
on so."
  (let* ((work (tuatara.runtime:host-work-here tuatara.runtime:*host*))
         ;; what a thread kept for all work hands on is no client's
         (of-no-one (or (null work) (cdr work)))
         (frame (and (not of-no-one) (car work))))
    (lambda (&rest arguments)
      (labels ((work () (apply function arguments))
               (go-on ()
                 (let ((there (frame-in-place-of *editor* frame)))
                   (if (and there (frame-held there))
                       (defer-event *editor* #'go-on there)
                       (call-for-frame *editor* frame #'work :of-no-one of-no-one)))))
        (if *editor* (go-on) (work))))))

(defun client-group-words (client)
  "What the lists of buffers call CLIENT's: its number, when it began and
where it was started (\"client 3 since 14:02, ~/notes\"); one that ended,
when it ended first (\"Ended 15:47 — client 2 since 14:02, ~/cases/x\")."
  (format nil "~@[Ended ~a — ~]client ~d since ~a~@[, ~a~]"
          (and (client-ended client) (tuatara.dates:format-time "%H:%M" (client-ended client)))
          (client-number client)
          (tuatara.dates:format-time "%H:%M" (client-began client))
          (and (client-directory client) (abbreviated-path (client-directory client)))))

(defmethod tuatara.io:host-program-environment ((host editor-host))
  "The editor's variables, those it keeps for a client (*CLIENT-VARIABLES*)
taken from the client the work is for (CLIENT-ENVIRONMENT) where it is one
on a screen of its own, and GPG_TTY naming its terminal. The client is the
one of the frame the work of this thread was begun in, else of the frame worked
in. For a client on another machine, the editor's own variables naming what
is on a machine (*MACHINE-VARIABLES*) stay, except those the client gives
\(its ssh agent brought here): no name is given twice."
  (let* ((editor (or *editor* (running-editor)))
         (frame (or (thread-frame) (and editor (editor-frame editor))))
         (client (and frame (frame-client frame)))
         (environment (sb-ext:posix-environ)))
    (if (not (and client (client-remote client) (client-frontend client)))
        environment
        (let ((terminal (tuatara.frontend:frontend-terminal-device (client-frontend client)))
              (far (client-far-p client)))
          (append (and terminal (list (format nil "GPG_TTY=~a" terminal)))
                  (loop for (name . value) in (client-environment client) collect (format nil "~a=~a" name value))
                  (remove-if (lambda (setting)
                               (let ((equals (position #\= setting)))
                                 (and equals (let ((name (subseq setting 0 equals)))
                                               (or (client-variable-p name far) (string= name "GPG_TTY")
                                                   (assoc name (client-environment client) :test #'string=))))))
                             environment))))))
