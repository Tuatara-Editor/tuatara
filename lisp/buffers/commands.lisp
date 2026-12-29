;;;; lisp/buffers/commands.lisp --- Buffers chosen, switched to, killed and saved.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-x b switches to a buffer chosen with completion, C-x k kills one after
;;;; the questions its features ask (*KILL-BUFFER-QUERY-FUNCTIONS*), C-x s
;;;; saves the buffers changed after one question, and C-x C-c asks before
;;;; leaving changes unsaved. READ-BUFFER and READ-SEVERAL are the questions
;;;; every command choosing buffers asks.

(in-package #:tuatara.defaults)

(defun buffer-listed-file (buffer)
  "The file the lists of buffers name for BUFFER: the file it visits
\(/ssh:HOST:/path for one on another machine), or the picture, PDF or document
it shows; NIL for none."
  (or (buffer-visited-name buffer) (tuatara.buffer:buffer-local buffer :viewed-file)))

(defun buffer-candidates ()
  "Completion candidates for the live buffers other than the current one, of
those offered to the client working in the frame (CLIENT-BUFFERS), each with
its size, its major mode and its file (BUFFER-LISTED-FILE) beside it, the
modes in a column as wide as the longest, and a + when it has changes not
saved."
  (let* ((buffers (remove (current-buffer) (client-buffers)))
         (mode-width (loop for b in buffers
                           maximize (length (or (buffer-mode-name b) "")) into widest
                           finally (return (max 12 widest)))))
    (mapcar (lambda (b)
              (let ((file (buffer-listed-file b)))
                (make-candidate (tuatara.buffer:buffer-name b)
                                :annotation (list (list (if (tuatara.buffer:buffer-modified-p b) "+" "")
                                                        :completion-modified 1)
                                                  (list (octets-words (tuatara.buffer:buffer-size b)) :list-size -8)
                                                  (list (or (buffer-mode-name b) "") :completion-major-mode mode-width)
                                                  (list (if file (abbreviated-path file) "")
                                                        :completion-annotation 2/5 :middle)))))
            buffers)))

(defun recent-buffer-names ()
  "The names of the buffers used before the current one, the latest first:
the history that puts them first among the candidates, so that
\\<minibuffer>\\[minibuffer-finish] alone goes back to the buffer used last."
  (loop with client = (current-client)
        for b in *buffer-order*
        unless (or (eq b (current-buffer)) (not (live-buffer-p b)) (not (client-sees-buffer-p client b)))
          collect (tuatara.buffer:buffer-name b)))

(defun split-choices (text)
  "The choices in TEXT, separated by commas, spaces around them dropped."
  (remove "" (mapcar (lambda (k) (string-trim " " k)) (uiop:split-string text :separator ","))
          :test #'string=))

(defun read-several (prompt offered &key (initial "") source (none "none") (more "no more") require-match details)
  "Ask with PROMPT for several of the choices OFFERED gives, separated by
commas, completing each in turn: OFFERED, a function of no arguments, gives
them as they are now, each a string or (STRING . ANNOTATION), none chosen
twice. \\<minibuffer>\\[minibuffer-finish] adds the selected one and asks for
the next, \\[minibuffer-complete] puts it in, \\[minibuffer-submit-input] adds
what is typed. A choice typed whole, or the start of one, selects the choice
offered; anything else typed selects the line typed, so that
\\[minibuffer-finish] adds a new choice as it is typed, though it matches one
offered inside it (\\[minibuffer-next-candidate] selects that one). With
REQUIRE-MATCH, \\[minibuffer-finish] adds only the choices offered, the best
match selected as you type. While no choice is begun, an empty line comes
first, selected, saying NONE (nothing chosen yet) or MORE:
\\[minibuffer-finish] there ends the question. INITIAL is the text it begins
with; SOURCE, for choices found in the background meanwhile, as
COMPLETING-READ takes it. DETAILS are shown beside the question while it is
asked, every choice of it (CALL-WITH-QUESTION-DETAILS). Returns the strings
chosen, in order, each once."
  (call-with-question-details
   details
   (lambda ()
     (let ((text initial))
       (loop
         (let ((got (read-several-once prompt offered text source none more require-match)))
           ;; the empty line taken, or nothing added: the question ends
           (when (equal (split-choices got) (split-choices text))
             (return (split-choices got)))
           (setf text (format nil "~{~a, ~}" (remove-duplicates (split-choices got) :test #'string= :from-end t)))))))))

(defun several-choices-selection (candidates input)
  "The selection of READ-SEVERAL as INPUT changes: the empty line while no
choice is begun after the last comma, else the first of CANDIDATES that the
choice typed is the whole or the start of, else the line typed."
  (let ((typed (string-trim " " (subseq input (let ((comma (position #\, input :from-end t)))
                                                (if comma (1+ comma) 0))))))
    (cond ((zerop (length typed)) 0)
          ((position-if (lambda (candidate)
                          (let ((string (candidate-string candidate)))
                            (and (<= (length typed) (length string))
                                 (string-equal typed string :end2 (length typed)))))
                        candidates))
          (t :input))))

(defun read-several-once (prompt offered initial source none more require-match)
  "One round of READ-SEVERAL: the line as it is when one choice is taken or the
question ends."
  (completing-read prompt
                    (lambda (input)
                      (let* ((comma (position #\, input :from-end t))
                             (before (if comma (subseq input 0 (1+ comma)) ""))
                             (taken (split-choices before)))
                        (append
                         (when (zerop (length (string-trim " " (subseq input (length before)))))
                           (list (make-candidate "" :value before :annotation (if taken more none))))
                         (loop for choice in (funcall offered)
                               for string = (if (consp choice) (car choice) choice)
                               unless (member string taken :test #'string=)
                                 collect (make-candidate string :value (concatenate 'string before string)
                                                                :annotation (and (consp choice) (cdr choice)))))))
                    :separator #\, :initial initial :source source :require-match require-match
                    :select (and (not require-match) #'several-choices-selection) :reselect (not require-match)))

(defun read-buffer (prompt &key require-match)
  "Ask PROMPT for a buffer, completing on the live buffers other than the
current one (BUFFER-CANDIDATES), the ones used lately first, so that
\\<minibuffer>\\[minibuffer-finish] alone takes the one used last. With
*PREVIEW-BUFFERS*, the buffer selected is shown meanwhile in the window you
are in, what it showed coming back when the question ends. With
REQUIRE-MATCH, one of them must be chosen; else a new name is taken as typed.
The current buffer's name typed whole is taken, though it is not offered.
Returns the name."
  (call-with-window-preview
   (lambda (candidate made)
     (declare (ignore made))
     (let ((buffer (tuatara.buffer:find-buffer (candidate-string candidate))))
       (and buffer (live-buffer-p buffer) buffer)))
   (lambda (show)
     (completing-read prompt (buffer-candidates) :history (recent-buffer-names) :require-match require-match
                                                 :taken (and (not require-match)
                                                             (list (tuatara.buffer:buffer-name (current-buffer))))
                                                 :preview (and *preview-buffers* show)))))

(defun switch-to-buffer-reading (prompt show)
  "Ask with PROMPT for a buffer (READ-BUFFER) and show it with SHOW, a function
of the buffer; a new name makes one, and nothing typed does nothing."
  (let ((name (read-buffer prompt)))
    (unless (zerop (length name))
      (funcall show (find-or-make-buffer name)))))

(define-command switch-to-buffer (:cursors :once)
  "Show another buffer, completing on the live buffers, the ones used lately
first (\\<minibuffer>\\[minibuffer-finish] alone goes back to the one used
last); a new name creates one. With *preview-buffers*, the buffer selected is
shown meanwhile."
  (switch-to-buffer-reading "Switch to buffer: " #'show-buffer))

(define-command switch-other-buffer (:cursors :once)
  "Switch to the buffer used before this one (one no other window shows,
when there is one), so that doing it again comes back."
  (show-buffer (other-buffer (current-buffer))))

;;; The buffer wheel

(defvar *buffer-wheels* '()
  "The buffer wheels, as (KEY . BUFFERS): the buffers put on a wheel
\(\\[buffer-wheel-add]) in the order they were added. KEY is the client of an
editor running in the background that has the wheel, or :LOCAL for the wheel of
the one who started an editor of its own. Every change makes a new list, so a
list taken earlier can be told from the alist as it is now by EQ.")

(defun wheel-key (client)
  "What names the wheel of CLIENT in *BUFFER-WHEELS*: CLIENT itself when it is
one of an editor running in the background (a remote one), else :LOCAL."
  (if (and client (client-remote client)) client :local))

(defun buffer-wheel (&optional (client (current-client)))
  "The buffers on the wheel of CLIENT, by default the client working in the
current frame, in the order they were added. A client that is not one of an
editor running in the background, or none, has the one wheel of the editor."
  (cdr (assoc (wheel-key client) *buffer-wheels*)))

(defun (setf buffer-wheel) (buffers &optional (client (current-client)))
  "Make BUFFERS, a list, the wheel of CLIENT (BUFFER-WHEEL), as a new list of wheels."
  (let ((key (wheel-key client)))
    (setf *buffer-wheels* (if buffers
                              (acons key buffers (remove key *buffer-wheels* :key #'car))
                              (remove key *buffer-wheels* :key #'car)))
    buffers))

(defun buffer-wheel-take-off (buffer &optional (client (current-client)))
  "Take BUFFER off the wheel of CLIENT when it is on it."
  (when (member buffer (buffer-wheel client))
    (setf (buffer-wheel client) (remove buffer (buffer-wheel client)))))

(defun buffer-wheels-forget (buffer)
  "Take BUFFER off every wheel; called as a buffer is killed."
  (when (find-if (lambda (wheel) (member buffer (cdr wheel))) *buffer-wheels*)
    (setf *buffer-wheels*
          (loop for (key . buffers) in *buffer-wheels*
                for rest = (remove buffer buffers)
                when rest collect (cons key rest)))))

(define-command buffer-wheel-next (:cursors :once)
  "Show the next buffer on your wheel after this one, in the order they were
put on it, going round to the first after the last. From a buffer that is not
on the wheel, show the first. Right after it, \\`B' alone goes on to the next.
\\[buffer-wheel-toggle] puts the buffer on the wheel, or takes it off when it is
on it; in the buffer list, it does so for the marked buffers or the one on the
line, as \\<buffers-mode>\\[buffer-wheel-toggle] does there."
  (let* ((wheel (buffer-wheel))
         (here (position (current-buffer) wheel)))
    (if (null wheel)
        (message "The buffer wheel is empty")
        (show-buffer (nth (if here (mod (1+ here) (length wheel)) 0) wheel)))))

(defgeneric mode-wheel-buffers (mode buffer)
  (:documentation "The buffers \\[buffer-wheel-add] and \\[buffer-wheel-remove]
act on in BUFFER, of major mode MODE: BUFFER itself, or in a list of buffers
those it points at.")
  (:method (mode buffer) (declare (ignore mode)) (list buffer)))

(defun wheel-targets ()
  "The buffers the wheel commands act on here (MODE-WHEEL-BUFFERS), or NIL
after saying there is none."
  (or (mode-wheel-buffers (buffer-major-mode (current-buffer)) (current-buffer))
      (progn (message "No buffer on this line") nil)))

(defun wheel-put-on (targets)
  "Put TARGETS, buffers, on the wheel after those on it, leaving those on it
already where they are, and say so."
  (let ((new (remove-if (lambda (b) (member b (buffer-wheel))) targets)))
    (cond ((null new)
           (message "~:[~*~a is~;~d buffers are~] on the buffer wheel already"
                    (rest targets) (length targets) (tuatara.buffer:buffer-name (first targets))))
          (t (setf (buffer-wheel) (append (buffer-wheel) new))
             (if (rest new)
                 (message "~d buffers put on the buffer wheel" (length new))
                 (message "~a put on the buffer wheel, place ~d" (tuatara.buffer:buffer-name (first new))
                          (length (buffer-wheel))))))))

(defun wheel-take-off (targets)
  "Take those of TARGETS, buffers, that are on the wheel off it, and say so."
  (let ((on (remove-if-not (lambda (b) (member b (buffer-wheel))) targets)))
    (cond ((null on)
           (message "~:[~*~a is~;~d buffers are~] not on the buffer wheel"
                    (rest targets) (length targets) (tuatara.buffer:buffer-name (first targets))))
          (t (dolist (b on) (buffer-wheel-take-off b))
             (if (rest on)
                 (message "~d buffers taken off the buffer wheel" (length on))
                 (message "~a taken off the buffer wheel" (tuatara.buffer:buffer-name (first on))))))))

(define-command buffer-wheel-add (:cursors :once)
  "Put this buffer on the wheel, after the ones already on it, so that
\\[buffer-wheel-next] reaches it; in the buffer list, the marked buffers, or
with none marked the buffer on the current line. Each client of an editor
running in the background has a wheel of its own. A buffer that a session can
keep (*KEEP-SESSION*) is on the wheel again when the session is opened again."
  (let ((targets (wheel-targets)))
    (when targets (wheel-put-on targets))))

(define-command buffer-wheel-remove (:cursors :once)
  "Take this buffer off the wheel; in the buffer list, the marked buffers, or
with none marked the buffer on the current line."
  (let ((targets (wheel-targets)))
    (when targets (wheel-take-off targets))))

(defvar *kill-buffer-query-functions* '()
  "Functions of a buffer asked before it is killed; each returns true to go
ahead. A replacement running in the background asks here whether to stop.")

(defvar *quit-query-functions* '()
  "Functions of no arguments asked before the editor exits; each returns NIL
to stay, true to go ahead, or a function of no arguments to call once the
exit is certain (stopping its work), so that staying after all changes
nothing.")

(defun query-answer (function going &rest arguments)
  "What FUNCTION, one of a hook's questions before GOING (\"kill\",
\"exit\"), answers when called with ARGUMENTS. When it fails, you are asked
whether to go ahead all the same, with its failure said, so that a broken
question neither lets work go unasked nor keeps you from going: T then, or
NIL to stay."
  (multiple-value-bind (answer failure)
      (let ((tuatara.runtime:*hook-failures-said* nil)) (apply #'call-hook-function function arguments))
    (if (typep failure 'error)
        (yes-or-no-p* (format nil "~@(~a~) anyway?" going)
                      :details (list (format nil "~a failed (~a)." (hook-function-name function)
                                             (tuatara.runtime:failure-words failure :said t))))
        answer)))

(defun ask-quit-queries (going)
  "Ask each of *QUIT-QUERY-FUNCTIONS* before GOING (\"exit\") as QUERY-ANSWER
does: their answers, in order, or :STAY as soon as one says to stay, the
rest then not asked. SETTLE-QUIT acts on the answers once going is certain."
  (loop for query in *quit-query-functions*
        for answer = (query-answer query going)
        unless answer return :stay
        collect answer))

(defun settle-quit (answers)
  "Now that going is certain, call each of ANSWERS (ASK-QUIT-QUERIES) that is a
function, which stops the work its question was about."
  (dolist (answer answers) (when (functionp answer) (call-hook-function answer))))

(defun kill-buffer-allowed-p (buffer)
  "True when every one of *KILL-BUFFER-QUERY-FUNCTIONS* lets BUFFER be killed
\(QUERY-ANSWER)."
  (every (lambda (function) (query-answer function "kill" buffer)) *kill-buffer-query-functions*))

(defun kill-buffer-asking (buffer &key before (ask t) (client (current-client)) every-client)
  "Kill BUFFER, asking first when it has changes not saved unless ASK is NIL,
once every one of *KILL-BUFFER-QUERY-FUNCTIONS* lets it; BEFORE, a function
of none, is called just before it goes. In a daemon, a buffer CLIENT shares
with another running client is left by CLIENT alone (LEAVE-SHARED-BUFFER),
nothing asked, and killed only by the last to have it; with EVERY-CLIENT it
is killed whoever has it. True when it was killed or left."
  (cond ((and (not every-client) (shares-buffer-p client buffer))
         (when before (funcall before))
         (leave-shared-buffer buffer client))
        ((and (kill-buffer-allowed-p buffer)
              (or (not ask)
                  (not (tuatara.buffer:buffer-modified-p buffer))
                  (yes-or-no-p* (format nil "Kill modified buffer ~a?" (tuatara.buffer:buffer-name buffer)))))
         (when before (funcall before))
         (tuatara.buffer:kill-buffer buffer)
         t)))

(define-command kill-buffer (:cursors :once)
  "Kill the current buffer, asking first when it has changes not saved. Each
window showing it shows the buffer it showed before, or another; a window made
or kept for it closes. In a client of an editor running in the background, a
buffer another client has too is left to that client and only taken from this
one, which shows another of its own in its place."
  (kill-buffer-asking (current-buffer)))

(define-command new-empty-buffer (:cursors :once)
  "Show a new empty buffer, untitled (untitled<2> beside one already there),
for text that has no file yet: \\[save-buffer] asks where to save it. Leaving
the editor asks first while it holds text not saved, as for a file."
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "untitled"))))
    (setf (tuatara.buffer:buffer-local buffer 'unsaved-asked) t)
    (show-buffer buffer)
    buffer))

(defun leaving-loses-p (buffer)
  "True when BUFFER has changes that leaving the editor would lose and asks
about: one visiting a file, or one made by \\[new-empty-buffer], modified."
  (and (or (tuatara.buffer:buffer-file buffer) (tuatara.buffer:buffer-local buffer 'unsaved-asked))
       (tuatara.buffer:buffer-modified-p buffer)))

(defvar *saves-to-come* '()
  "Functions called with a buffer not saved yet: one gives what is waited for before the
buffer is saved by itself, or NIL when no such save is to come. That is the job in the
background whose end has it saved, or, for what is no job, as a server's answer, a function
of the seconds to wait at most, true while the wait is not over (WAIT-WHILE-INTERRUPTIBLY).")

(defun save-to-come (buffer)
  "What is waited for before BUFFER is saved by itself (*SAVES-TO-COME*), NIL for nothing."
  (some (lambda (function) (funcall function buffer)) *saves-to-come*))

(defvar *waiting-save-functions* '()
  "Functions called with a buffer as the editor is ended with no one to ask: each begins the
saves of it asked for that still wait for something (*SAVES-TO-COME*), its text as it stands.")

(defvar *saves-given-up* nil
  "While what leaves the editor waits for saves, a list whose rest is the buffers of which a
save was not made after all (SAVE-GIVEN-UP); NIL else.")

(defun saves-left-words (given-up)
  "Why the editor is not left, in words: a save of each of the buffers GIVEN-UP was not made,
or, with none, saves still run. Every client may read it (BUFFERS-NAMED-TO-ALL)."
  (if given-up
      (format nil "~a not saved as asked; *Messages* says why" (buffers-told-to-all given-up))
      "saves are still running"))

(defvar *saving-in-turn* nil
  "While one command saves several buffers in turn, a list whose rest says what was
answered to a question about more than one of them, so that it is asked once; NIL else.")

(defun save-buffers-saying (buffers words)
  "Save each of BUFFERS as \\[save-buffer] does (SAVE-BUFFER-WITH-CARE) and, once
those saved are all on disk, say WORDS, a format string given how many: at
once when none is, else when the last save in the background is done. Returns
how many are saved or being saved."
  (let ((started 0) (done 0) (all nil) (*saving-in-turn* (list :answers)))
    (flet ((say () (when (and all words (= done started)) (message words started))))
      (dolist (buffer buffers)
        (when (save-buffer-with-care buffer :then (lambda (buffer) (declare (ignore buffer)) (incf done) (say)))
          (incf started)))
      (setf all t)
      (say)
      started)))

(defun changed-file-buffers (buffers)
  "Those of BUFFERS that visit a file and have changes not saved, in order."
  (remove-if-not (lambda (buffer) (and (tuatara.buffer:buffer-file buffer) (tuatara.buffer:buffer-modified-p buffer)))
                 buffers))

(defun save-buffers-where (test words)
  "Save each buffer visiting a file with changes not saved that TEST, a
function of the buffer, is true of, and say WORDS of them as
SAVE-BUFFERS-SAYING does; how many are saved or being saved."
  (save-buffers-saying (remove-if-not test (changed-file-buffers tuatara.buffer:*buffers*)) words))

(define-command save-some-buffers (:cursors :once)
  "Save every buffer visiting a file with changes not saved, after asking once,
the files named beside the question: after a rename across a project, the
files it changed. In a client of an editor running in the background, the
client's own buffers."
  (let ((changed (changed-file-buffers (client-buffers))))
    (cond ((null changed) (message "(No files need saving)"))
          ((let ((*buffers-asked-about* changed)
                 (path-of (lambda (b) (abbreviated-path (buffer-visited-name b)))))
             (ask-list-question (y-or-n-p*)
               (list-question "Save" "changed file" changed
                              :name-of #'tuatara.buffer:buffer-name
                              :details (and (rest changed) (names-shown changed :name-of path-of)))))
           (save-buffers-saying changed "Saved ~d file~:p"))
          (t (message "Nothing saved")))))

(defun saves-ended-p (buffers)
  "Wait for the saves under way, and for those of BUFFERS that begin once something else
is seen to be on disk (*SAVES-TO-COME*); true when they all ended, NIL when \\[keyboard-quit]
stopped the waiting. Those not made are noted in *SAVES-GIVEN-UP*."
  (loop
    (unless (wait-for-saving (running-jobs)) (return nil))
    (let ((awaited (some #'save-to-come buffers)) (words "Waiting for what is to be saved after"))
      (cond ((null awaited) (return t))
            ((functionp awaited) (unless (wait-while-interruptibly awaited :message words) (return nil)))
            ((wait-interruptibly (tuatara.runtime:job-thread awaited) :message words)
             (tuatara.runtime:take-in-jobs (lambda (other) (eq other awaited))))
            (t (return nil))))))

(defun buffer-names-words (buffers)
  "The names of BUFFERS run together as words (NAMES-SHOWN); NIL for none."
  (names-shown buffers :name-of #'tuatara.buffer:buffer-name :separator :words))

(defun leaving-answers (changed)
  "What each answer to the question whether to save CHANGED, buffers with changes
leaving would lose, does, as details of a question (CALL-WITH-QUESTION-DETAILS):
y saves all but those opened safely (NEVER-SAVED-P) and those with no file, and
stays for them; n leaves the changes an auto-saved copy may keep
\(AUTO-SAVE-WANTED-P) for \\[recover-file], and loses the others."
  (let* ((safe (remove-if-not #'never-saved-p changed))
         (new (remove-if #'tuatara.buffer:buffer-file changed))
         (lost (remove-if #'auto-save-wanted-p changed))
         (unsaved (+ (length safe) (length new))))
    (flet ((key (command) (cons (substitute-command-keys command) :help-key-binding))
           (all-p (count) (= count (length changed))))
      (list
       (if (zerop unsaved)
           (list :answer "y" "saves them")
           `(:answer "y" ,(format nil "saves ~:[the others~;nothing~], and stays" (all-p unsaved))
                     ,@(and safe (list (format nil "~a: opened safely, never saved" (buffer-names-words safe))))
                     ,@(and new (list (format nil "~a: no file yet" (buffer-names-words new))))
                     (,(key "\\[write-file]") " there first saves one as another file")))
       (cond ((null lost)
              (list :answer "n" (list "leaves them; " (key "\\[recover-file]") " takes the changes back")))
             ((all-p (length lost))
              (list :answer "n" "loses the changes: no copy keeps them"))
             (t (list :answer "n"
                      (format nil "loses the changes of ~a, which no copy keeps;" (buffer-names-words lost))
                      (list (key "\\[recover-file]") " takes back those of the others"))))
       (list :answer "C-g" "stays")))))

(defun save-before-going (buffers going)
  "Ask once, before GOING (\"exiting\"), whether to save the changes of those of
BUFFERS that leaving would lose (LEAVING-LOSES-P): y saves those visiting files
and waits for the saves; n leaves them, every change first written to its
auto-saved copy (AUTO-SAVE-EVERY-CHANGE), so that \\[recover-file] takes it back
on the next visit, a second question naming those whose copy could not be
written; \\`C-g' stays, as it ends any question. What y and n do is said beside
the question (LEAVING-ANSWERS): which buffers y cannot save, and the changes of
which n loses, as no copy keeps them (a new buffer with no file, an encrypted
file's text, a file opened safely, all of them with auto-saving off). True to go
on: nothing to ask, the answer n, or every change saved. Else NIL and the
reason, for the caller to refuse with: a save still running, one asked for before
that was not made, changes that could
not be copied and are not to be lost, or y given and a buffer still not saved
\(its save refused or failed, or no file to save to), every change then written
to its auto-saved copy."
  (let* ((*saves-given-up* (list :buffers))
         ;; one with no changes may still wait to be saved as another file
         (ended (saves-ended-p (remove-if #'leaving-loses-p buffers)))
         (changed (remove-if-not #'leaving-loses-p buffers)))
    (if (or (not ended) (rest *saves-given-up*) (null changed))
        (or (and ended (null (rest *saves-given-up*)))
            (values nil (saves-left-words (rest *saves-given-up*))))
        (let ((*buffers-asked-about* changed))
          (if (ask-list-question (yes-or-no-p*)
                (list-question "Save" "changed buffer" changed
                               :name-of #'tuatara.buffer:buffer-name
                               :details (cons (format nil "Before ~a: ~a" going (buffer-names-words changed))
                                              (leaving-answers changed))))
              (progn (save-buffers-saying (remove-if-not #'tuatara.buffer:buffer-file changed) nil)
                     ;; the saves end before the editor does, never cut short by its exit
                     (if (not (saves-ended-p changed))
                         (values nil (saves-left-words '()))
                         (let ((left (remove-if-not #'leaving-loses-p changed)))
                           (cond (left (auto-save-every-change :asking t)
                                       (values nil (format nil "~a not saved" (buffers-told-to-all left))))
                                 ;; saved itself, but not as the other file it was to be saved as too
                                 ((rest *saves-given-up*) (values nil (saves-left-words (rest *saves-given-up*))))
                                 (t t)))))
              (let* ((kept (nth-value 1 (auto-save-every-change :asking t)))
                     (unkept (remove-if (lambda (buffer) (member buffer kept))
                                        (remove-if-not #'auto-save-wanted-p changed))))
                (or (null unkept)
                    (ask-list-question (yes-or-no-p*)
                      (list-question "Lose the changes of" "buffer" unkept
                                     :name-of #'tuatara.buffer:buffer-name :the nil
                                     :details (format nil "~a: ~a" (copies-lost-words)
                                                      (names-shown unkept :name-of #'tuatara.buffer:buffer-name
                                                                          :separator :words))))
                    (values nil "changes could not be auto-saved"))))))))

(defvar *changes-answered-for* nil
  "True once what becomes of the changes not saved as the editor ends was
answered by a person, or written and said.")

(define-command save-buffers-kill-editor (:cursors :once)
  "Exit the editor, asking first, once, whether to save the changes of the
buffers visiting files, and of those made by \\[new-empty-buffer]
\(SAVE-BEFORE-GOING): y saves them, and stays when a save is refused or fails;
n leaves them in auto-saved copies, which \\[recover-file] takes back, but loses
the changes no copy keeps, as those of a file opened safely, which y never saves
either; which they are is said beside the question. \\`C-g' stays. Other buffers
without a file, such as the scratch buffers, are not asked about. In a client of
an editor running in the background, close that client alone, asking nothing but
about its encrypted buffers, which close with it (CLOSE-CLIENT); its other
buffers stay in the editor, for another client to take up, and the editor goes
on."
  (when (client-remote (current-client))
    (return-from save-buffers-kill-editor (close-client)))
  (let ((answers (ask-quit-queries "exit")))
    (unless (eq answers :stay)
      (multiple-value-bind (go why) (save-before-going tuatara.buffer:*buffers* "exiting")
        (unless go
          (refuse "Not exited: ~a" why)))
      (settle-quit answers)
      (setf *changes-answered-for* t
            (editor-running *editor*) nil))))

(pushnew 'save-buffers-kill-editor *ending-commands*)
