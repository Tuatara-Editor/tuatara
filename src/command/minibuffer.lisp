;;;; src/command/minibuffer.lisp --- The minibuffer: reading a string, a key or an answer, with completion.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.command)

(defgeneric host-call-with-details (host details function)
  (:documentation "Call FUNCTION, which asks a question, with DETAILS shown
beside it while it is asked (CALL-WITH-QUESTION-DETAILS). The core's own host
shows nothing and calls FUNCTION.")
  (:method ((host tuatara.runtime:host) details function)
    (declare (ignore details))
    (funcall function)))

(defvar *question-details-refresh* nil
  "While details given as a function are shown beside a question
\(CALL-WITH-QUESTION-DETAILS): a function of the text typed that shows them
again when they have changed; NIL otherwise.")

(defun refresh-question-details (typed)
  "Show the details beside the question asked now again when, given as a
function, they give others for TYPED, the text typed so far. Called before
each drawing of a typed question. Complexity: O(1) and nothing made while
they stay the same."
  (when *question-details-refresh*
    (funcall *question-details-refresh* typed)))

(defun call-with-question-details (details function)
  "Call FUNCTION, which asks a question at a short prompt, with DETAILS, the
words a prompt has no room for: what its answers do, warnings, anything longer.
DETAILS is a list of lines, each shown on one line whatever it holds:
- a string;
- a piece, (TEXT . FACE), or a list of pieces and strings run together; a key is
  a piece, (KEY . :help-key-binding);
- (TEXT . :warning) alone on its line, a warning that is always in view, before
  the question itself where the frame has no room for a window beside it;
- (:answer KEY LINE ...), what the answer KEY, a string, does.
A name from a file, a key or a server so shows every character it has: a line
end or another control character in it is written out (ESCAPE-CONTROLS), and it
can neither add a line nor pass for an answer, as the answers begin their lines
with the key, coloured as one, and the other lines are then set in. DETAILS may
also be a string, for words of the caller's own, taken as it is with its line
ends: a name in it goes through ESCAPE-CONTROLS first. DETAILS may also be a
function of the text typed so far giving those: they are shown again whenever
it gives others (not EQ to the last), so that what is said can change as the
answer is typed, a reason for a refusal gone once something is typed. It is
called before each drawing and should be quick, giving the same object while
nothing changes. They are shown in a window at the bottom of the frame, as tall
as they need up to half of it, while the question is asked: where a warning or
what an answer does would be out of view, the other lines are shortened in their
middle, then left out and counted. They go when the question ends, however it
ends: answered, given up with \\`C-g', an error, the frame closed. With no
DETAILS, or no editor running, FUNCTION alone. Every question function takes them
as :DETAILS and calls this. FUNCTION's values."
  (if (and details *editor*)
      (host-call-with-details tuatara.runtime:*host* details function)
      ;; the details of a question this one is asked inside are not this one's
      (let ((*question-details-refresh* nil))
        (funcall function))))

(defun details-lines (&rest parts)
  "PARTS, each details as CALL-WITH-QUESTION-DETAILS takes them (a string or
a list of lines) or NIL, one after another, each part from a new line: one
string when every part is a string, else one list of lines; NIL when every
part is NIL. Complexity: O(size of the parts)."
  (let ((given (remove nil parts)))
    (if (every #'stringp given)
        (and given (format nil "~{~a~^~%~}" given))
        (loop for part in given
              append (if (stringp part) (uiop:split-string part :separator '(#\Newline)) part)))))

(defun details-with-answers (details answers)
  "DETAILS as CALL-WITH-QUESTION-DETAILS takes them, or NIL, with ANSWERS, lines
of the kind (:ANSWER KEY LINE ...), after them. For a function of the text
typed, a function giving the same object while DETAILS gives the same."
  (if (functionp details)
      (let ((given nil) (joined nil))
        (lambda (typed)
          (let ((now (funcall details typed)))
            (unless (and joined (eq now given))
              (setf given now joined (details-with-answers now answers)))
            joined)))
      (details-lines details answers)))

(defun answer-line-p (line)
  "True when LINE, one of a question's details, says what an answer does:
\(:ANSWER KEY LINE ...)."
  (and (consp line) (eq (first line) :answer)))

(defun details-line-pieces (line)
  "LINE, one of a question's details but no answer, as pieces for PIECES-TEXT,
their texts written so that they stay on one line and tell nothing that a
variable marked secret holds (PROMPT-TOLD)."
  (mapcar (lambda (piece)
            (if (consp piece)
                (cons (prompt-told (car piece)) (cdr piece))
                (prompt-told piece)))
          (if (or (stringp line) (and (stringp (car line)) (cdr line) (atom (cdr line))))
              (list line)
              line)))

(defun warning-line-p (line)
  "True when LINE, one of a question's details, is a warning: (TEXT . :WARNING)."
  (and (consp line) (stringp (first line)) (eq (rest line) :warning)))

(defun details-kept-p (details)
  "True when DETAILS, as CALL-WITH-QUESTION-DETAILS takes them, have lines that are
always in view: what an answer does (ANSWER-LINE-P), or a warning."
  (and (listp details) (some (lambda (line) (or (answer-line-p line) (warning-line-p line))) details)))

(defun details-shortened (details columns lines)
  "DETAILS, a list of lines, for a window too low for them all: at most COLUMNS
columns of each line, cut in its middle, the first line of each answer and the
warnings whole; and only the first LINES of the others, then how many more there
are; with LINES NIL the answers and the warnings alone. So a long name gives way,
and never an answer or a warning."
  (let ((left (or lines 0)) (more 0) (short '()))
    (labels ((cut (line)
               (let ((pieces (details-line-pieces line)))
                 (list (cons (values (tuatara.display:fit-columns
                                      (format nil "~{~a~}" (mapcar (lambda (p) (if (consp p) (car p) p)) pieces))
                                      '() columns :middle t))
                             ;; a line all in one face keeps it
                             (and (null (rest pieces)) (consp (first pieces)) (cdr (first pieces)))))))
             (say-more ()
               (when (and lines (plusp more)) (push (format nil "and ~:d more" more) short))
               (setf more 0)))
      (dolist (line details)
        (cond ((answer-line-p line)
               (say-more)
               (push (list* :answer (second line) (third line) (mapcar #'cut (nthcdr 3 line))) short))
              ((warning-line-p line) (say-more) (push line short))
              ((plusp left) (decf left) (push (cut line) short))
              ((not (equal line "")) (incf more))))
      (say-more))
    (nreverse short)))

(defun details-pieces (details)
  "DETAILS, a string or a list of lines as CALL-WITH-QUESTION-DETAILS takes
them, as pieces for PIECES-TEXT. The keys of its answers begin their lines, in
their face and past a blank line; beside answers every other line is set in, so
that none looks like one. What a variable marked secret holds is left out
\(TUATARA.RUNTIME:SECRETS-HIDDEN). Complexity: O(size of DETAILS)."
  (if (stringp details)
      (list (tuatara.runtime:secrets-hidden details))
      (let ((width (loop for line in details when (answer-line-p line) maximize (+ 2 (length (second line))) into most
                         finally (return (and most (plusp most) most))))
            (pieces '()) (answered nil))
        (flet ((add (start line)
                 (when pieces (push (string #\Newline) pieces))
                 (when start (push start pieces))
                 (setf pieces (revappend (details-line-pieces line) pieces))))
          (dolist (line details)
            (if (answer-line-p line)
                (destructuring-bind (key first &rest more) (rest line)
                  (when (and pieces (not answered)) (add nil ""))
                  (add (cons key :help-key-binding)
                       (list* (make-string (- width (length key)) :initial-element #\Space)
                              (details-line-pieces first)))
                  (dolist (further more) (add (make-string width :initial-element #\Space) further)))
                (add (and width (not (equal line "")) "  ") line))
            (setf answered (answer-line-p line))))
        (nreverse pieces))))

(defmacro asking-with-details ((details) &body body)
  "Run BODY, which asks a question, with DETAILS shown beside it
\(CALL-WITH-QUESTION-DETAILS)."
  `(call-with-question-details ,details (lambda () ,@body)))

(defvar *question-rows-over* 0
  "How many rows the prompt of the question being asked takes over its last: the
panel covers as many of the window its details are shown in, at the bottom of
the frame.")

(defun name-cut (prompt columns)
  "PROMPT, a question, cut to take at most COLUMNS columns of the panel: its
longest word, a name as a rule, in its middle, so that what is asked stays; the
whole in its middle where that word is not what makes it long."
  (let* ((word (reduce (lambda (a b) (if (> (length b) (length a)) b a))
                       (uiop:split-string prompt :separator '(#\Space))))
         (at (search word prompt))
         (left (- columns (- (panel-columns prompt) (panel-columns word)))))
    (flet ((fitted (text columns) (values (fit-panel-columns text '() columns :middle t))))
      (cond ((<= (panel-columns prompt) columns) prompt)
            ((>= left 12) (concatenate 'string (subseq prompt 0 at) (fitted word left)
                                       (subseq prompt (+ at (length word)))))
            (t (fitted prompt columns))))))

(defun question-row-count (question room)
  "How many rows of the panel QUESTION, a prompt, takes, ROOM columns left after
it for an answer typed (PROMPT-BROKEN)."
  (let ((width (max 10 (1- (editor-width *editor*)))))
    (1+ (length (prompt-broken question width (- width room))))))

(defun question-cut (before prompt end rows room)
  "BEFORE, PROMPT and END, a question, as one text, PROMPT cut (NAME-CUT) by no more
than it must be for the text to take at most ROWS rows (QUESTION-ROW-COUNT), and
never to less than 45 columns, for what is asked to stay."
  (flet ((question (columns) (concatenate 'string before (name-cut prompt columns) end)))
    ;; from the most that could fit, as rows broken between words hold less
    (loop for columns from (min (panel-columns prompt)
                                (- (* rows (max 10 (1- (editor-width *editor*)))) room
                                   (panel-columns before) (panel-columns end)))
            downto 45
          for question = (question columns)
          when (<= (question-row-count question room) rows) return question
          finally (return (question 45)))))

(defun question-room (details)
  "How many rows the prompt of a question with DETAILS may take, and as a second
value whether there is room for a window with DETAILS too. With one, the prompt
leaves it the rows of what must be in view (DETAILS-KEPT-P); without one, it may
take all of the frame but three rows. As a third DETAILS, or what they give
before anything is typed when they are a function."
  (let* ((height (editor-height *editor*))
         (most (max 1 (- height 3)))
         (below (- height 1 (tuatara.display:area-least (tuatara.display:area-root (editor-window *editor*)) :stacked
                                                        tuatara.display:*window-min-height*
                                                        tuatara.display:*window-min-width*)))
         (details (if (functionp details) (funcall details "") details)))
    (cond ((null details) (values most nil nil))
          ((< below tuatara.display:*window-min-height*) (values most nil details))
          (t (let* ((width (max 10 (1- (editor-width *editor*))))
                    (kept (and (details-kept-p details)
                               (format nil "~{~a~}"
                                       (mapcar (lambda (piece) (if (consp piece) (car piece) piece))
                                               (details-pieces (details-shortened details width nil))))))
                    (rows (reduce #'+ (tuatara.text:text-lines (or kept "."))
                                  :key (lambda (line) (max 1 (ceiling (panel-columns line) width))))))
               ;; the window's mode line is one of BELOW, and the prompt's last row none
               (values (max 2 (min most (- below rows))) t details))))))

(defun ask-until-answered (prompt keys details function &key typed)
  "Ask PROMPT, ended by KEYS, the characters or key descriptions that answer it,
with DETAILS beside it (CALL-WITH-QUESTION-DETAILS), until FUNCTION, called with
what to show, which reads one answer, returns true: that. Asked again, it says
first which answers it takes. With TYPED, for an answer ended with \\`RET', the
prompt says so. In a small frame a long name in PROMPT is cut (NAME-CUT) where it
does not fit beside KEYS and what must be in view of DETAILS; the warnings among
these come before PROMPT where there is no room for a window."
  (let* ((keys (answer-keys-words keys))
         ;; before a long name in it is cut
         (prompt (tuatara.runtime:secrets-hidden prompt))
         (end (format nil " (~a~@[, then ~a~]) " keys
                      (and typed (substitute-command-keys "\\<minibuffer>\\[minibuffer-finish]"))))
         (again (format nil "Answer ~a. " keys))
         ;; as much of the row as PROMPT-PIECES leaves for what is typed
         (room (if (and typed *editor*) (floor (editor-width *editor*) 3) 0)))
    (multiple-value-bind (rows window-p given) (if *editor* (question-room details) (values 1 t))
      (let* ((warnings (if (and (not window-p) (listp given))
                           (format nil "~{~a ~}" (mapcar (lambda (line) (prompt-told (first line)))
                                                         (remove-if-not #'warning-line-p given)))
                           ""))
             (questions (mapcar (lambda (before)
                                  (if *editor*
                                      (question-cut before prompt end rows room)
                                      (concatenate 'string before prompt end)))
                                (list warnings (concatenate 'string again warnings))))
             (*question-rows-over* (if *editor* (1- (question-row-count (second questions) room)) 0)))
        (asking-with-details (details)
          (loop for asked = (first questions) then (second questions)
                  thereis (funcall function asked)))))))

(defvar *answer-replay* nil
  "While one command runs at many places in turn, a cons: the answers to give
before asking for any, and those given so far, newest first. Each answer is
a list of its kind, :KEY for READ-KEY or :TEXT for READ-STRING, the prompt it
answered, and what was answered. So what the command asks for is asked once
and given at every place; a question asked differently there is asked
anew.")

(defun password-prompt (prompt)
  "PROMPT, a question for a secret ending in \": \", as it is asked, in the
frame of a client on another machine (CLIENT-FAR-P), saying that what is
typed goes to the machine the editor runs on."
  (let ((client (current-client)))
    (if (and client (client-far-p client))
        (format nil "~a (sent to ~a): " (string-right-trim ": " prompt) (machine-instance))
        prompt)))

(defun read-password (prompt &key confirm fresh update details)
  "Read a secret, a passphrase, with PROMPT in the minibuffer
\(PASSWORD-PROMPT), what is typed shown as stars and kept nowhere else (no
history, no debug log); with CONFIRM asked twice, an error when the two
differ. With FRESH, for a question that comes unasked, only keys pressed once
it is shown count (CALL-ASKED-UNASKED): keys typed before never become part
of it. UPDATE is called as READ-STRING calls it while the question is open,
so that one asked for a program can close when the program has gone on
without it. Returns the string, which the caller should wipe (WIPE-STRING)
once it has handed it on. Every copy not returned is wiped, the question given up
\(\\[keyboard-quit]) too. DETAILS are shown beside it while it is asked
\(CALL-WITH-QUESTION-DETAILS). One command run at many places asks at each
\(*ANSWER-REPLAY*), the secret given at none of the others."
  (asking-with-details (details)
    (let* ((*minibuffer-hidden* t)
           (*answer-replay* nil)
           (tuatara.runtime:*secret-at-hand* t)
           (prompt (password-prompt prompt))
           (first (read-string prompt :fresh fresh :update update))
           (returned nil))
      (if (not confirm)
          first
          (unwind-protect
               ;; its keys follow the first's at once
               (let ((second (let ((*typed-ahead-answers* t))
                               (read-string (password-prompt "Again: ") :update update))))
                 (unwind-protect
                      (if (string= first second)
                          (setf returned first)
                          (refuse "The two passphrases differ: nothing done"))
                   (wipe-string second)))
            (unless returned (wipe-string first)))))))

(defun wipe-string (string)
  "Overwrite STRING, a secret no longer needed, so that it lies in memory no longer than it must."
  (when (stringp string) (fill string #\Nul))
  nil)

(defun replace-minibuffer-text (start end string &optional (editor *editor*))
  "Put STRING in place of the minibuffer text of EDITOR from START below END,
the minibuffer cursor just after it. The new text is made in one piece, and
while a secret is read (*MINIBUFFER-HIDDEN*) the text it replaces is wiped
\(WIPE-STRING), so that no part of a passphrase is left behind in memory as
it is typed and corrected."
  (let* ((text (editor-minibuffer-text editor))
         (new (make-string (+ (length text) (length string) (- start end)))))
    (replace new text :end2 start)
    (replace new string :start1 start)
    (replace new text :start1 (+ start (length string)) :start2 end)
    (when *minibuffer-hidden* (wipe-string text))
    (setf (editor-minibuffer-text editor) new
          (editor-minibuffer-point editor) (+ start (length string)))))

(defvar *minibuffer-finish* nil
  "While the minibuffer reads, a function of one argument that ends the
question, READ-STRING returning that argument (FINISH-MINIBUFFER); NIL
otherwise.")

(defvar *minibuffer-history* nil
  "While the minibuffer reads a question with earlier answers (READ-STRING's
HISTORY), a list (ANSWERS PLACE TYPED): the answers, newest first, the index
of the one shown, -1 for none, and what was typed before going back through
them; NIL otherwise.")

(defun finish-minibuffer (&optional (answer (editor-minibuffer-text *editor*)))
  "End the question the minibuffer asks: READ-STRING returns ANSWER, the text
typed unless given. For the commands of a question's own keys (READ-STRING's
KEYMAP) that end it."
  (if *minibuffer-finish*
      (funcall *minibuffer-finish* answer)
      (refuse "The minibuffer is not reading")))

(defun choose-minibuffer-answer (editor)
  "End the question EDITOR's minibuffer asks with what \\<minibuffer>\\[minibuffer-finish]
takes, among the candidates as they are now (more may have come since they
were drawn): the selected candidate, the default while nothing is typed, or
the line typed where it can be taken. While more candidates come and none was
chosen by hand, the choice is made once all have come. Where a match is
required and there is none, it says so and the question stays open."
  (update-candidates editor)
  (let ((completion (editor-completion editor))
        (text (editor-minibuffer-text editor)))
    (cond ((null completion) (finish-minibuffer text))
          ;; a name taken though not offered, typed whole
          ((and (not (completion-moved completion))
                (member text (completion-taken completion) :test #'string=))
           (finish-minibuffer text))
          ;; nothing typed: the default, at once
          ((and (completion-default completion) (zerop (length text)) (not (completion-moved completion)))
           (let ((selected (selected-candidate completion)))
             (finish-minibuffer (if (and selected (default-candidate-p completion selected))
                                    (candidate-result selected)
                                    (completion-default completion)))))
          ;; more coming and nothing chosen by hand: the best match once all has come
          ((and (completion-working completion) (not (completion-moved completion)))
           (setf (completion-done-pending completion) t))
          ((selected-candidate completion)
           (finish-minibuffer (candidate-result (selected-candidate completion))))
          ;; the line typed selected: taken as it is
          ((and (= (completion-index completion) -1) (input-selectable-p completion))
           (finish-minibuffer text))
          ((completion-require-match completion) (message "No match"))
          (t (finish-minibuffer text)))))

(defun drop-offered-text ()
  "Clear the text a question offered while it is selected
\(*MINIBUFFER-INITIAL-SELECTED*), so that what is typed or pasted takes its
place. True when there was such text."
  (when *minibuffer-initial-selected*
    (setf *minibuffer-initial-selected* nil)
    (minibuffer-clear)
    t))

(defun mark-minibuffer-deletion (start)
  "Paint the minibuffer text from START to its end as what the next deletion
deletes (*MINIBUFFER-DELETION-MARK*, DELETE-MARKED-MINIBUFFER-TEXT). Typing
adds to the text as ever, and the mark goes with any key but the one that set
it. Nothing is marked when START is at the end."
  (let ((length (length (editor-minibuffer-text *editor*))))
    (setf *minibuffer-deletion-mark* (and (< -1 start length) start))))

(defun delete-marked-minibuffer-text ()
  "Delete the minibuffer text marked by MARK-MINIBUFFER-DELETION, from its
start to the end. True when there was such text."
  (let ((start *minibuffer-deletion-mark*)
        (length (length (editor-minibuffer-text *editor*))))
    (when start
      (setf *minibuffer-deletion-mark* nil)
      (replace-minibuffer-text (min start length) length "")
      t)))

(defvar *question-last-command* nil
  "While a question is asked: the command its last key ran
\(HANDLE-MINIBUFFER-KEY); NIL before any, and after a key typed into the
answer or bound to nothing.")

(defun handle-minibuffer-key (editor key)
  "Act on KEY, typed while EDITOR's minibuffer reads. A key that begins a
sequence is kept for the next; the command a sequence is bound to (the
question's own keys first) runs, KEY its EDITOR-THIS-KEY meanwhile, and is
kept as *QUESTION-LAST-COMMAND*; a character bound to nothing is typed into
the answer. The text offered stops being selected after any key but those
that end the question. A mark of what a deletion deletes goes with any key
but the command that set it (MARK-MINIBUFFER-DELETION). An error in the
command is said where the question shows its messages and the question goes
on; \\`C-g' still ends it."
  (let* ((specs (append (editor-pending editor) (list (tuatara.frontend:key-spec key))))
         (binding (resolve-keys editor specs)))
    (cond ((keymap-p binding) (setf (editor-pending editor) specs))
          (binding
           (setf (editor-pending editor) '())
           (let ((command (find-command binding))
                 (marked *minibuffer-deletion-mark*))
             (if command
                 ;; the command finds the key that ran it, as a command outside a question does
                 (let ((outer (editor-this-key editor)))
                   (setf (editor-this-key editor) key)
                   (unwind-protect (call-in-question binding command)
                     (setf (editor-this-key editor) outer
                           *question-last-command* binding)))
                 (progn (setf *question-last-command* nil)
                        (message "No command ~a" binding)))
             (unless (member binding '(minibuffer-finish minibuffer-submit-input minibuffer-cancel))
               (setf *minibuffer-initial-selected* nil))
             ;; a mark the command set stays for the next key
             (when (eql *minibuffer-deletion-mark* marked)
               (setf *minibuffer-deletion-mark* nil))))
          ((and (null (editor-pending editor))
                (characterp (tuatara.frontend:key-base key))
                (not (tuatara.frontend:key-ctrl key)) (not (tuatara.frontend:key-meta key)))
           (drop-offered-text)
           (setf *minibuffer-deletion-mark* nil
                 *question-last-command* nil)
           (let ((typed (string (tuatara.frontend:key-base key))))
             (minibuffer-insert typed)
             (when *minibuffer-hidden* (wipe-string typed))))
          (t (setf (editor-pending editor) '()
                   *question-last-command* nil)))))

(defun call-in-question (what function &rest arguments)
  "Call FUNCTION with ARGUMENTS for WHAT, a name for messages, while a
question is asked: an error is said and the question goes on, and \\`C-g'
ends the question as ever. NIL after an error, else what FUNCTION returns."
  (flet ((call () (apply function arguments)))
    (declare (dynamic-extent #'call))
    (call-with-guard #'call what 'call-in-question :quit :pass)))

(defun after-minibuffer-change (editor before rewrite changed)
  "Call READ-STRING's REWRITE and CHANGED for the text EDITOR's minibuffer
holds now, BEFORE being the text before the last key or paste: REWRITE when
the text grew with the cursor at its end, CHANGED when it differs. An error
in CHANGED is said and the question goes on (CALL-IN-QUESTION)."
  (let ((text (editor-minibuffer-text editor)))
    (when (and rewrite (> (length text) (length before)) (= (editor-minibuffer-point editor) (length text)))
      (let ((rewritten (funcall rewrite text)))
        (unless (string= rewritten text)
          (setf (editor-minibuffer-text editor) rewritten
                (editor-minibuffer-point editor) (length rewritten))))))
  (when (and changed (string/= before (editor-minibuffer-text editor)))
    (call-in-question 'changed changed (editor-minibuffer-text editor))))

(defun answer-event (editor event take-in)
  "Act on EVENT, read while EDITOR's minibuffer asks a question: C-g, the
window closed, its screen gone, files dropped or a click in a window's text
end it, the click then acting as it does with no question open; words from the
frontend are said once it is done; a tick has TAKE-IN, a function of no
arguments, take in the candidates come meanwhile; text pasted is typed into the
answer; a key is handled (HANDLE-MINIBUFFER-KEY). True when EVENT is a key to
be handled after the choice waiting for all the candidates is made."
  (let ((completion (editor-completion editor)))
    (case (tuatara.frontend:event-kind event)
      (:quit (keyboard-quit-signal))
      (:tick (when completion (funcall take-in)) nil)
      (:said (defer-event editor event) nil)
      ((:close :drop :detached)
       ;; the window closed, its screen gone or files dropped: the question ends as C-g ends it
       (defer-event editor event)
       (keyboard-quit-signal))
      (:key
       (let ((key (tuatara.frontend:event-key event)))
         (cond ((and (member (tuatara.frontend:key-base key) '(:down-mouse-1 :mouse-2))
                     (mouse-key-window editor key))
                ;; a click in a window's text leaves the question, as C-g does, and then acts there
                (defer-event editor event)
                (keyboard-quit-signal))
               ((and completion (completion-done-pending completion) (not (quit-key-p key)))
                t)
               (t (handle-minibuffer-key editor key) nil))))
      ;; text pasted: typed into the answer, none of it taken for keys
      (:paste
       (minibuffer-take-pasted (tuatara.frontend:event-text event))
       ;; a secret pasted is left in the answer alone
       (when *minibuffer-hidden* (wipe-string (tuatara.frontend:event-text event)))
       nil))))

(defun replayed-answer (kind prompt)
  "Two values: the next answer that *ANSWER-REPLAY* holds to give, when it is
of KIND and answered PROMPT, and true; or NIL and NIL, the question then to
be asked, the answer kept for the question it answered."
  (let* ((replay *answer-replay*) (next (and replay (first (car replay)))))
    (if (and next (eq (first next) kind) (equal (second next) prompt))
        (values (third (pop (car replay))) t)
        (values nil nil))))

(defun note-answer (kind prompt answer)
  "Keep ANSWER, of KIND (:KEY or :TEXT), to PROMPT, to be given at the next
places while one command runs at many (*ANSWER-REPLAY*). Returns ANSWER."
  (let ((replay *answer-replay*))
    (when replay (push (list kind prompt answer) (cdr replay)))
    answer))

(defun read-string (prompt &rest arguments
                    &key (initial "") complete select-initial changed rewrite update keymap history completion fresh
                      trim details)
  "Read a line of text with PROMPT in the echo area, its control and direction
characters written out (ESCAPE-CONTROLS). Returns the string. Signals QUIT
when it is given up with \\<minibuffer>\\[minibuffer-cancel]. Runs a nested
command loop with the minibuffer keymap. A message a key says while it reads
is shown after the text typed, in brackets, until the next key. One said
before is not shown.
COMPLETE, when given, is a function of no arguments that
\\[minibuffer-complete] and \\`C-M-i' call to complete the word at the
minibuffer's cursor (COMPLETE-IN-TEXT). With SELECT-INITIAL, the text INITIAL
offers is selected, to be taken with \\[minibuffer-finish] or typed over.
While a choice waits for candidates still coming in the background, the keys
typed meanwhile are kept to be handled once it is made, as typed. \\`C-g'
stops the question at once.
A question that acts as it is typed (a search, a list narrowed) gives
CHANGED, a function of one argument, the text typed. It is called on the
editor's thread each time that text changes, by a key, a paste, an earlier
answer brought back, before the screen is drawn again. It must be quick, a few
hundredths of a second at most. What takes longer it starts in the background
\(START-JOB-THREAD) and takes in with UPDATE.
REWRITE, a function of the text typed, gives the text to hold in its place,
the cursor at its end. It is called before CHANGED each time a key or a paste
makes the text longer with the cursor at its end.
UPDATE, a function of no arguments, is called on the editor's thread before
the question is drawn each time and whenever the editor is woken (as a job
ending wakes it). It takes in what the work in the background has done, and
returns three values. The first is true while such work goes on, the question
woken for it, or a number of seconds after which to call UPDATE again (work
put off while typing goes on). The second is the prompt to show now (how far
the work has got), or NIL to keep the prompt shown. The third is what the
question counts, shown before the prompt where a completing read shows its
count (3/12, \"\" keeping that place empty, NIL for none).
\\`C-g' ends the question by signalling QUIT, as ever: the caller undoes there
what its CHANGED did (with HANDLER-CASE or UNWIND-PROTECT).
KEYMAP holds the question's own keys, consulted before the minibuffer's. A
command of it may end the question with FINISH-MINIBUFFER.
HISTORY, a list of earlier answers, newest first, or a function of no
arguments giving that list, called at each step so that it may follow the
question, is gone back through with \\[minibuffer-previous-history] and
forward with \\[minibuffer-next-history].
COMPLETION, a COMPLETION, makes it a completing read (COMPLETING-READ).
With FRESH, for a question that comes unasked, only keys pressed once it is
shown count (CALL-ASKED-UNASKED): keys typed before never become part of it.
With FRESH :TYPED those are thrown away alike, but keys being played answer it
and what is typed is recorded. Without FRESH the work asking decides
\(QUESTION-FRESH): so it is for every question asked once work in the background
is done.
With TRIM, the spaces and tabs at either end of the answer are left out.
DETAILS, what the answer does, warnings and anything longer than the prompt
should hold, are shown beside it while it is asked (CALL-WITH-QUESTION-DETAILS).
While one command runs at many places, as at every cursor, the question is
asked at the first and its answer given at the rest (*ANSWER-REPLAY*),
CHANGED called once with it there."
  (declare (ignore initial complete select-initial changed rewrite update keymap history completion))
  (labels ((ask () (apply #'ask-in-minibuffer prompt :allow-other-keys t arguments))
           ;; a question that comes unasked is never answered for it
           (ask-fresh () (if (eq (question-fresh fresh) t)
                             (let ((*answer-replay* nil)) (call-asked-unasked prompt #'ask))
                             (ask)))
           (ask-trimmed () (if trim (string-trim '(#\Space #\Tab) (ask-fresh)) (ask-fresh))))
    (if details
        (call-with-question-details details #'ask-trimmed)
        (ask-trimmed))))

(defun ask-in-minibuffer (prompt &key (initial "") complete select-initial changed rewrite update keymap history
                                   completion fresh)
  "Ask the question PROMPT in the minibuffer and return the text answered, or
give the answer kept for it while one command runs at many places
\(REPLAYED-ANSWER), CHANGED called with it. The keys are READ-STRING's."
  (multiple-value-bind (replayed found) (replayed-answer :text prompt)
    (when found
      (when changed (funcall changed replayed))
      (return-from ask-in-minibuffer replayed)))
  (let ((editor *editor*)
        (held '())
        (answered nil)
        (working nil)
        (discard (eq :typed (question-fresh fresh)))
        (*minibuffer-initial-selected* (and select-initial (plusp (length initial))))
        (*minibuffer-deletion-mark* nil)
        (*question-last-command* nil)
        (*minibuffer-question-keymap* keymap)
        (*minibuffer-history* (and history (list history -1 nil))))
    (open-minibuffer editor prompt initial complete completion)
    (flet ((take-in () (setf held (take-in-candidates editor held))))
      (unwind-protect
           (prog1 (block reading
                    (let ((*minibuffer-finish* (lambda (answer)
                                                 (return-from reading (note-answer :text prompt answer)))))
                      (take-in-source editor)
                      (loop
                        (when update
                          (multiple-value-bind (going prompt count) (funcall update)
                            (setf working going
                                  (editor-minibuffer-count editor) count)
                            (when prompt
                              (setf (editor-minibuffer-prompt editor) (prompt-told prompt)))))
                        ;; what the last key changed of its words is shown with it, not at the next one
                        (refresh-prompt editor)
                        (refresh-question-details (editor-minibuffer-text editor))
                        (redisplay-or-say editor)
                        (when (shiftf discard nil) (discard-unless-playing editor))
                        (let ((event (minibuffer-event editor #'take-in (and update t) working))
                              (before (editor-minibuffer-text editor)))
                          ;; what a key said is shown until the next one is typed
                          (when (member (tuatara.frontend:event-kind event) '(:key :paste))
                            (setf (editor-message editor) nil)
                            (note-key-answered))
                          ;; a choice waits for all to come: what is typed meanwhile is for after it
                          (when (answer-event editor event #'take-in)
                            (setf held (append held (list event))))
                          (after-minibuffer-change editor before rewrite changed)))))
             (setf answered t))
        (close-minibuffer editor answered)))))

(defun open-minibuffer (editor prompt initial complete completion)
  "Begin the question PROMPT in EDITOR's minibuffer, INITIAL typed in it,
COMPLETE and COMPLETION as READ-STRING takes them; refused while another is
asked there."
  (when (editor-minibuffer-active editor) (refuse "The minibuffer is already in use"))
  ;; a list of completions in a buffer closes when the minibuffer asks something
  (close-popup editor)
  (setf (editor-minibuffer-prompt editor) (prompt-told prompt)
        (editor-minibuffer-text editor) (copy-seq initial)
        (editor-minibuffer-point editor) (length initial)
        (editor-minibuffer-count editor) nil
        (editor-minibuffer-active editor) :reading
        (editor-minibuffer-completer editor) complete
        (editor-completion editor) completion
        ;; what was said before the question is not shown in it
        (editor-message editor) nil))

(defun close-minibuffer (editor answered)
  "End the question in EDITOR's minibuffer, ANSWERED or given up."
  (let ((popup (editor-popup editor)))
    (when (and popup (eq (popup-target popup) :minibuffer))
      (close-popup editor)))
  ;; a secret given up: wiped here, as the one taking it wipes it once it is handed on
  (when (and *minibuffer-hidden* (not answered))
    (wipe-string (editor-minibuffer-text editor)))
  (setf (editor-minibuffer-active editor) nil
        (editor-minibuffer-prompt editor) nil
        (editor-minibuffer-text editor) nil
        (editor-minibuffer-count editor) nil
        (editor-minibuffer-completer editor) nil
        (editor-completion editor) nil
        ;; a key sequence begun in the question ends with it
        (editor-pending editor) '())
  ;; the rows the candidates took go back to the windows before the command goes on
  (fit-windows editor))

(defun take-in-candidates (editor held)
  "Take in the candidates that came in the background for the question in
EDITOR's minibuffer. A choice that waited for them is made once all have come,
the events HELD meanwhile put back to be handled after it, as typed. Returns
those still held."
  (take-in-source editor)
  (let ((completion (editor-completion editor)))
    (cond ((and completion (completion-done-pending completion) (not (completion-working completion)))
           (setf (completion-done-pending completion) nil)
           (put-back-events editor held)
           (choose-minibuffer-answer editor)
           '())
          (t held))))

(defun minibuffer-event (editor take-in ticks working)
  "The next event for the question in EDITOR's minibuffer. While its
candidates come from the background, TAKE-IN, a function of no arguments, takes
in those there first, and the editor looks for more shortly. For any other
question a :TICK comes back when the editor is woken with TICKS, and after
WORKING seconds when that is a number (READ-STRING's UPDATE)."
  (let* ((completion (editor-completion editor))
         (source (and completion (completion-source completion))))
    (cond (source
           ;; what was asked for while the candidates were worked out may have started work: whether more is
           ;; coming, asked again before waiting; all come, shown so first
           (let ((was (completion-working completion)))
             (funcall take-in)
             (when (and was (not (completion-working completion)))
               (redisplay-or-say editor)))
           (let ((*background-work* (or *background-work* (completion-working completion))))
             (read-event editor :ticks t :pastes t :timeout (and (completion-working completion) 1/20))))
          ;; UPDATE looks at each wake, its work done or not: what it shows may have changed, as a text
          ;; searched does
          (t (read-event editor :ticks ticks :pastes t :timeout (and (realp working) working))))))

(defun quit-key-p (key)
  "True when KEY is \\`C-g', the key that stops what the editor is doing, or
Escape while *ESCAPE-QUITS* says it does the same."
  (let ((spec (tuatara.frontend:key-spec key)))
    (or (equal spec '(:ctrl #\g))
        (and tuatara-user:*escape-quits* (equal spec '(:escape))))))

(defun wait-interruptibly (thread &key (message "Working...") (grace *wait-grace*) stop seconds)
  "Wait for THREAD, work done for a command, to end, while the editor keeps
reading keys, as WAIT-WHILE-INTERRUPTIBLY waits: MESSAGE shown once it has run
GRACE seconds; \\`C-g' stops the waiting, and with STOP, a function of THREAD
that should make it end soon, the work too; with SECONDS, the waiting stops
after that long, at once when none is left. True when THREAD ended by itself;
else NIL and, as a second value, :RUNNING when it had not ended: never ended
outright (which could cut it short inside a library, holding what others need),
but left to end on its own."
  (let ((deadline (and seconds (tuatara.runtime:deadline-in seconds))))
    (multiple-value-bind (ended running)
        (wait-while-interruptibly (lambda (wait)
                                     (let ((wait (if deadline
                                                     (max 0 (min wait (tuatara.runtime:seconds-left deadline)))
                                                     wait)))
                                       ;; a wait of no time is refused for a thread still running
                                       (and (or (not (plusp wait))
                                                (eq :running (sb-thread:join-thread thread :timeout wait
                                                                                           :default :running)))
                                            (sb-thread:thread-alive-p thread)
                                            (or (null deadline) (< (get-internal-real-time) deadline)))))
                                  :message message :grace grace :stop (and stop
                                                                           (lambda ()
                                                                             (funcall stop thread))) :thread thread)
      (cond ((not ended) (if running (values nil running) nil))
            ((sb-thread:thread-alive-p thread) (values nil :running))
            (t t)))))

(defvar *ending-commands* '()
  "The commands, symbols, that end the editor or close its client, once their
question is answered: one typed while the editor waits for work ends the
waiting, and runs then (ENDING-ASKED-P).")

(defgeneric host-ending-asked-p (host editor)
  (:documentation "True when something other than what is typed in EDITOR asked it to end, and it
has not yet begun to: the system, as at logout, or a client of a daemon.")
  (:method ((host tuatara.runtime:host) editor)
    (declare (ignore editor))
    nil))

(defvar *commands-reading-keys* '()
  "The commands, symbols, known to read a key as what they work on: each that has
done so in this session (READ-KEY), and those that say so where they are
defined. Keys typed after one are not a command of their own (ENDING-TYPED-P).")

(defun ending-typed-p (editor)
  "True when the keys kept while EDITOR waits, typed in the frame worked in or
another of its client, run one of *ENDING-COMMANDS*: read one command after
another as they will be, the keys after one of *COMMANDS-READING-KEYS* being
what it works on.
Complexity: a few lookups for each key kept."
  (let ((keymaps nil) (here (editor-frame editor)))
    (flet ((ends-p (events)
             (loop with keys = (loop for event in events
                                     when (eq (tuatara.frontend:event-kind event) :key)
                                       collect (tuatara.frontend:key-spec (tuatara.frontend:event-key event)))
                   with argument = nil
                   while keys
                   do (let* ((binding nil)
                             (count (loop for count from 1 to (length keys)
                                          do (setf binding (keymaps-lookup
                                                            (or keymaps (setf keymaps (active-keymaps editor)))
                                                            (subseq keys 0 count)))
                                          while (keymap-p binding)
                                          finally (return count))))
                        (when (and (not argument) (member binding *ending-commands*))
                          (return t))
                        (setf argument (and (not argument) (member binding *commands-reading-keys*))
                              keys (nthcdr count keys))))))
      (dolist (frame (editor-frames editor) nil)
        (when (and (frame-unread frame) (eq (frame-client frame) (frame-client here)) (ends-p (frame-unread frame)))
          (return t))))))

(defun ending-asked-p (editor)
  "True when EDITOR was asked to end while it waits, so that the waiting ends as
\\`C-g' ends it, and what was asked is done: a key of *ENDING-COMMANDS* typed,
the window worked in closed or its terminal gone (FRAME-CLOSING-P), or a daemon
told to stop (HOST-ENDING-ASKED-P). NIL once EDITOR is being ended."
  (and (not (ending-p editor))
       (or (frame-closing-p editor) (ending-typed-p editor) (host-ending-asked-p tuatara.runtime:*host* editor))
       t))

(defun ending-p (&optional (editor *editor*))
  "True while EDITOR is being ended (*ENDING-UNDER-WAY*, or it runs no more and
does what is left): nothing is then waited for long."
  (or *ending-under-way* (and editor (not (editor-running editor)))))

(defun give-up-waiting (&optional words)
  "Signal QUIT for a command whose waiting \\`C-g' ended, saying WORDS, when
given, in place of Quit; or that EDITOR was asked to end meanwhile
\(ENDING-ASKED-P), which is then said instead."
  (keyboard-quit-signal (if (and *editor* (ending-asked-p *editor*))
                            "Given up, not done: Tuatara was asked to end while this was waited for"
                            words)))

(defun run-and-wait-interruptibly (work &key (message "Working...") (name "tuatara work"))
  "What WORK gives: a function of no arguments run on a thread of its own
called NAME, or a thread made by MAKE-GUARDED-THREAD already doing it. The
editor reads keys meanwhile and shows MESSAGE once it takes a while
\(WAIT-INTERRUPTIBLY); \\`C-g' gives up the waiting and the command with it,
the work left to end on its own. NIL when the work went wrong."
  (let ((thread (if (functionp work) (tuatara.runtime:make-guarded-thread work :name name) work)))
    (if (wait-interruptibly thread :message message)
        (values (tuatara.runtime:thread-result thread 0))
        (give-up-waiting))))

(defun wait-until-interruptibly (ready-p &key (message "Working...") (grace *wait-grace*) wake)
  "Wait until READY-P, a function of no arguments, is true, as
WAIT-WHILE-INTERRUPTIBLY waits: the editor reading keys, MESSAGE shown after
GRACE seconds, \\`C-g' stopping the waiting, the work going on. With WAKE, a
semaphore the work signals when READY-P may have become true, it is asked
then and not otherwise; without, it is asked fifty times a second. True once
ready; else NIL, and :RUNNING as a second value."
  (wait-while-interruptibly (lambda (seconds)
                              (let ((deadline (tuatara.runtime:deadline-in seconds)))
                                (loop (when (funcall ready-p) (return nil))
                                      (let ((left (tuatara.runtime:seconds-left deadline)))
                                        (unless (plusp left) (return t))
                                        (if wake
                                            ;; not signalled in the time: still running, asked again next time
                                            (unless (sb-thread:wait-on-semaphore wake :timeout left) (return t))
                                            (sleep (min left 1/50)))))))
                            :message message :grace grace))

(defun wait-while-interruptibly (running-p &key (message "Working...") (grace *wait-grace*) stop thread)
  "Wait while RUNNING-P, a function of the seconds to wait at most, answers
true, the work waited for going on, the editor reading keys all the while.
Once the wait has gone GRACE seconds the echo area shows MESSAGE, a string or
a function of no arguments giving one (asked again every fifth of a second,
so that it can show how far the work has got), and after it what \\`C-g'
does. The editor asked to end meanwhile (ENDING-ASKED-P) does what \\`C-g' does.
With STOP, a function of no arguments that should make the work end
soon, \\`C-g' calls it and gives the work two seconds more to end, the echo
area saying \"(\\`C-g' stops it)\"; without, \\`C-g' stops only the waiting,
the work going on, the echo area saying \"(\\`C-g' stops waiting)\". Any
other key is kept to be handled after the command (EDITOR-UNREAD), as typed;
a window resized is redrawn, and one closed or files dropped on it are dealt
with after the command. True when the work ended; else NIL and, as a second
value, :RUNNING when it had not. Work told to stop that does not end within
TUATARA.RUNTIME:*STOP-WAIT* seconds is left to end on its own, the echo area
saying so, and THREAD, when given, the debug log. With no editor showing, it
simply waits. No key typed meanwhile answers what the command asks next
\(*TYPED-AHEAD-ANSWERS*)."
  (let* ((editor *editor*)
         (frontend (and editor (frame-frontend (editor-frame editor))))
         (shown nil)
         (next 0))
    (unless frontend
      (loop while (funcall running-p 1/20))
      (return-from wait-while-interruptibly t))
    (flet ((running-p (seconds) (funcall running-p seconds))
           (show ()
             (let ((text (format-with-keys nil (if stop "~a (\\`C-g' stops it)" "~a (\\`C-g' stops waiting)")
                                           (if (functionp message) (funcall message) message))))
               (setf next (tuatara.runtime:deadline-in 1/5))
               (unless (equal text shown)
                 (setf shown text)
                 (echo "~a" text)
                 (redisplay-or-say editor)))))
      (when (running-p grace)
        (show)
        (loop
          ;; asked first: no key was read while GRACE went by
          (when (or (pending-quit-p editor) (ending-asked-p editor))
            (cond ((null stop) (return-from wait-while-interruptibly (values nil :running)))
                  ((progn (funcall stop) (running-p tuatara.runtime:*stop-wait*))
                   (when thread (tuatara.runtime:left-running thread "Work stopped with C-g"))
                   (message "Stopped; what was under way did not end at once and ends on its own")
                   (return-from wait-while-interruptibly (values nil :running)))
                  (t (return-from wait-while-interruptibly nil))))
          (unless (running-p 1/20) (return))
          (when (and (functionp message) (>= (get-internal-real-time) next)) (show)))))
    t))

(defun discard-typed-ahead (editor)
  "Throw away the keys typed to EDITOR and not read yet, so that a question
asked now is answered only by a key pressed once it is shown: those waiting
in its frontend, wake-ups among them or not, and those a command left
unread; those of another frame wait there for their turn. What is not a key
is kept to be dealt with: a wake-up (a tick), a window resized or closed,
files dropped, text pasted."
  (let ((frontend (editor-frontend editor)) (kept '()))
    (loop while (tuatara.frontend:frontend-input-pending-p frontend)
          do (let ((event (tuatara.frontend:frontend-read-event-timeout frontend 0)))
               (case (and event (take-to-its-frame editor event nil) (tuatara.frontend:event-kind event))
                 ((nil) (unless event (return)))
                 (:key)
                 (t (push event kept)))))
    (setf (editor-unread editor)
          (append (remove :key (editor-unread editor) :key #'tuatara.frontend:event-kind)
                  (nreverse kept)))))

(defun discard-unless-playing (editor)
  "Throw away the keys typed to EDITOR and not read yet (DISCARD-TYPED-AHEAD),
unless recorded keys play: those answer the question."
  (unless (editor-keys-playing editor)
    (discard-typed-ahead editor)))

(defun read-key (prompt &key fresh)
  "Show PROMPT in the echo area, redisplay, and return the next key pressed,
the cursor standing after PROMPT meanwhile (*KEY-QUESTION*). With FRESH, the
keys typed until PROMPT is shown are thrown away (DISCARD-TYPED-AHEAD), and
the question is out of any recording of keys: keys being played do not
answer it, the key pressed is not recorded, and \\`C-g' there leaves the
recording going; it is for a question no key typed ahead may answer, asked by
Tuatara of itself. With FRESH :TYPED, for a question of a command you gave that
no key typed ahead may answer, those keys are thrown away alike, but keys being
played answer it and the key pressed is recorded. Without FRESH the work asking
decides (QUESTION-FRESH): keys typed ahead answer what a key asks for at once,
not what comes once work in the background is done. Signals QUIT when the
frontend has nothing more to deliver. PROMPT leaves the echo area once the key
is pressed, unless the key said something in its place."
  (multiple-value-bind (replayed found) (if (eq fresh t) (values nil nil) (replayed-answer :key prompt))
    (if found
        replayed
        (let* ((editor *editor*) (*key-question* t) (shown nil)
               (how (question-fresh fresh)) (typed (eq how :typed)) (fresh (eq how t)))
          (when (editor-this-command editor)
            (pushnew (editor-this-command editor) *commands-reading-keys*))
          (flet ((answer ()
                   (setf shown (editor-message editor))
                   (let* ((event (read-event editor))
                          (key (case (tuatara.frontend:event-kind event)
                                 (:quit (quit-asking fresh))
                                 (t (tuatara.frontend:event-key event)))))
                     (unless fresh (note-answer :key prompt key))
                     key)))
            (prog1 (if fresh
                       (call-asked-unasked prompt #'answer)
                       (progn (echo "~a" prompt)
                              (redisplay-or-say editor)
                              (when typed (discard-unless-playing editor))
                              (answer)))
              (note-key-answered)
              ;; the question goes once it is answered, unless the answer said something else
              (when (eq (editor-message editor) shown)
                (setf (editor-message editor) nil))))))))

(defun call-asked-unasked (prompt function)
  "Call FUNCTION, which reads the answer to a question that comes unasked,
asked by Tuatara of itself rather than by a command you gave, once PROMPT is
shown in the echo area. The keys typed until it shows are thrown away
\(DISCARD-TYPED-AHEAD), so that only keys pressed after it answer it. The
question is out of any recording of keys: keys being played do not answer it,
the keys pressed are not recorded, and \\`C-g' there leaves the recording
going. Returns what FUNCTION returns."
  (let* ((editor *editor*)
         (frame (editor-frame editor))
         (playing (frame-keys-playing frame))
         (recording (frame-keys-recording frame)))
    (echo "~a" prompt)
    (setf (frame-keys-playing frame) nil (frame-keys-recording frame) nil)
    (unwind-protect
         (progn (redisplay-or-say editor)
                (discard-typed-ahead editor)
                (funcall function))
      (setf (frame-keys-playing frame) playing (frame-keys-recording frame) recording))))

(defun answer-keys-words (answers)
  "The keys ANSWERS, characters or key descriptions, in words: y, n or v."
  (format nil "~{~a~#[~; or ~:;, ~]~}" answers))

(defun read-key-choice (prompt choices &key fresh fold-case aliases details)
  "Ask PROMPT in the echo area, answered by one key of CHOICES. Each choice
is a pair of a KEY, as KEY-DESCRIPTION writes it (\"j\", \"M\", \"C-x\"), and the
WORDS saying what that key does, as in (\"j\" . \"one\"), or NIL. The prompt
ends with the keys (j, m, M or n), and beside it are shown DETAILS, then each
key that has words with its words (CALL-WITH-QUESTION-DETAILS). The case of a
key counts; with FOLD-CASE a letter typed answers in lower case, Y as y.
ALIASES, pairs (ALIAS . KEY) such as (\"SPC\" . \"y\"), are keys that answer as
KEY does. Returns the KEY of the choice made, as given; any other key says
which keys answer and asks again; \\`C-g' signals QUIT. With FRESH, for a
question Tuatara asks of itself rather than one a command you gave asks, the
key is one pressed once the question is shown (READ-KEY with FRESH): keys
typed before are thrown away, keys being recorded or played have no part in
it, and \\`C-g' leaves a recording of keys going on. With FRESH :TYPED only the
keys typed before are thrown away. Without FRESH the work asking decides
(QUESTION-FRESH)."
  (let* ((keys (mapcar (lambda (choice) (string (car choice))) choices))
         (answers (loop for (key . words) in choices
                        when words collect (list :answer (string key) words))))
    (ask-until-answered
     prompt keys (if answers (details-with-answers details answers) details)
     (lambda (asked)
       (let ((key (read-key asked :fresh fresh)))
         (when (quit-key-p key) (quit-asking (eq (question-fresh fresh) t)))
         (let* ((described (tuatara.frontend:key-description (tuatara.frontend:key-spec key)))
                (typed (if (and fold-case (= 1 (length described))) (string-downcase described) described))
                (typed (or (cdr (assoc typed aliases :test #'string=)) typed)))
           (car (find typed choices :key (lambda (choice) (string (car choice))) :test #'string=))))))))

(defun y-or-n-p* (prompt &key fresh details)
  "Ask PROMPT, a question whose answer is easily undone, answered by one
key, y or n, no RET (READ-KEY-CHOICE): true for y, false for n, in either
case; any other key says which keys answer and asks again; \\`C-g' signals
QUIT. With FRESH, for a question that comes without a command of yours asking
it (a language server's, one while you type), only a key pressed once it is
shown answers it (READ-KEY-CHOICE's FRESH, and its :TYPED); so it is by itself
for a question asked once work in the background is done. A question whose
yes destroys or writes over what cannot be had back asks for a typed answer
instead (YES-OR-NO-P*). DETAILS are shown beside it while it is asked
\(CALL-WITH-QUESTION-DETAILS)."
  (equal "y" (read-key-choice prompt '(("y") ("n")) :fresh fresh :fold-case t :details details)))

(defun completing-read (prompt table &key annotate require-match history (initial "") (separator #\/) (filter t)
                                         select reselect preview source default keep-order none taken keymap rewrite
                                         (paint-input t) details)
  "Read with completion. PROMPT is shown (a string, or a function of no
arguments giving it, for a question whose words change while it is open).
TABLE is a list of candidates (CANDIDATE objects or strings) or a function of
the input returning one. The panel shows the matches sorted best first with
the current one marked.
\\<minibuffer>\\[minibuffer-finish] returns the current candidate's value (or
the input when nothing matches and REQUIRE-MATCH is false).
\\[minibuffer-submit-input] returns the input as typed.
\\[minibuffer-complete] puts the current candidate into the input.
\\[minibuffer-next-candidate], \\[minibuffer-previous-candidate] and the arrows
move. \\[minibuffer-cancel] aborts.
HISTORY, earlier answers newest first, orders them first among the
candidates, and \\[minibuffer-previous-history] and
\\[minibuffer-next-history] go back and forward through them. With a
function TABLE, the input is matched and completed after its last
SEPARATOR (a slash by default, for file names), and with FILTER false its
candidates are shown as it gives them.
SELECT, a function of the candidates first shown (a vector), returns the
index of the one selected at first, and with RESELECT the one selected after
each change of the input too. PREVIEW is called with the selected candidate
\(NIL when there is none) each time the selection changes, to show what
choosing it would do.
SOURCE, for candidates found in the background while the question is open, is
called on the editor's thread each time the editor is woken, and returns three
values. They are true when TABLE's candidates may have changed, true while
more may come, and how many there are so far (see COMPLETION). The prompt says
\(listing, 12 so far) meanwhile, and NONE, when given, once all have come and
there are none. \\[minibuffer-finish] before anything can be chosen, more
coming, chooses once it has come.
DEFAULT, when given, is what \\[minibuffer-finish] takes while nothing is
typed. Its candidate comes first then, selected, and the prompt names it,
Describe function (default car): . With KEEP-ORDER, the candidates that match
stay in the order TABLE gives them, not sorted best first. With KEEP-ORDER
:UNTIL-TYPED, they stay so only while nothing is typed to match them.
TAKEN, a list of names not among the candidates, are taken when typed whole
and \\[minibuffer-finish] is pressed with no candidate chosen by hand.
KEYMAP holds the question's own keys, and REWRITE what is typed, as
READ-STRING takes them. With PAINT-INPUT NIL, the line typed is not painted
while it is selected, for a question where typing adds to it. DETAILS are
shown beside it while it is asked (CALL-WITH-QUESTION-DETAILS).
Signals QUIT on abort."
  (let* ((normalise (lambda (items)
                      (if (every #'candidate-p items)
                          items
                          (mapcar (lambda (c) (if (stringp c) (make-candidate c) c)) items))))
         (table (if (functionp table)
                    ;; the same list given again, nothing added at its end, gives the same candidates, so
                    ;; that what is typed next narrows those that matched (NARROWED-CANDIDATES)
                    (let ((seen nil) (seen-end nil) (made nil))
                      (lambda (input)
                        (let ((items (funcall table input)))
                          (unless (and (eq items seen) (consp seen-end) (null (cdr seen-end)))
                            (setf seen items seen-end (last items) made (funcall normalise items)))
                          made)))
                    (funcall normalise table)))
         (completion (make-completion table :annotate annotate :require-match require-match :history history
                                            :separator separator :filter filter :select select :reselect reselect
                                            :preview preview :source source :default default :keep-order keep-order
                                            :none none :taken taken :prompt prompt :paint-input paint-input)))
    (unless source
      (setf (completion-listed completion) (and (listp table) (length table))))
    (read-string (shown-prompt completion) :initial initial :keymap keymap :rewrite rewrite :completion completion
                                         :history history :details details)))

(defun completing-read-value (prompt candidates &rest keys)
  "Read with completion as COMPLETING-READ does, KEYS given to it, and return
the value of the candidate chosen among CANDIDATES, a list of CANDIDATE
objects: also when its name is typed and taken as typed; else what was typed."
  (let ((chosen (apply #'completing-read prompt candidates keys)))
    (if (stringp chosen)
        (let ((candidate (find chosen candidates :key #'candidate-string :test #'string=)))
          (if candidate (candidate-result candidate) chosen))
        chosen)))

(define-command minibuffer-toggle-tall (:interactive nil)
  "Show as many candidates as the frame has room for, the windows above giving
up their rows while the question is open; again, as many as usual
\(*PANEL-MAX-ROWS*)."
  (let ((c (editor-completion *editor*)))
    (when c
      (setf (completion-tall c) (not (completion-tall c))
            (completion-tallest c) 0))))

(define-command minibuffer-next-candidate (:interactive nil)
  "Select the next completion candidate."
  (select-candidate-beside 1))

(define-command minibuffer-previous-candidate (:interactive nil)
  "Select the previous completion candidate; above the first, the line typed,
where what is typed can be taken."
  (select-candidate-beside -1))

(defun select-candidate-beside (step)
  "Select the candidate STEP (1 or -1) from the selected one in the completing
read of the minibuffer, when it has any (STEP-SELECTION)."
  (let ((c (editor-completion *editor*)))
    (when (and c (plusp (length (completion-candidates c))))
      (setf (completion-index c) (step-selection c step)
            (completion-moved c) t))))

(defun step-selection (completion step)
  "The index STEP (1 or -1) from COMPLETION's selected one, going round: the
line typed (-1) one step above the first candidate, where it can be taken."
  (let* ((count (length (completion-candidates completion)))
         (low (if (input-selectable-p completion) -1 0)))
    (+ low (mod (+ (- (completion-index completion) low) step) (- count low)))))

(define-command minibuffer-complete (:interactive nil)
  "Put the selected candidate into the minibuffer input: for a file name, in
place of the name being typed after the last slash (a directory candidate
descends into it); for a list of words, in place of the word after the last
comma. Where the minibuffer reads no choice from a list but can complete the
word at its cursor (\\[eval-expression] completes Lisp's names), list the
completions of that word beside it."
  (let ((c (editor-completion *editor*)))
    (when (and (null c) (editor-minibuffer-completer *editor*))
      (funcall (editor-minibuffer-completer *editor*)))
    (when (and c (selected-candidate c))
      (let* ((candidate (selected-candidate c))
             (input (editor-minibuffer-text *editor*))
             (at (position (completion-separator c) input :from-end t))
             (text (if (and at (functionp (completion-table c)))
                       (concatenate 'string (subseq input 0 (1+ at)) (candidate-string candidate))
                       (candidate-string candidate))))
        (setf (editor-minibuffer-text *editor*) text
              (editor-minibuffer-point *editor*) (length text))))))

(define-command minibuffer-submit-input (:interactive nil)
  "Return the minibuffer input as typed, ignoring the candidates."
  (finish-minibuffer))

(defun minibuffer-insert (string)
  "Insert STRING at the minibuffer cursor."
  (let ((p (editor-minibuffer-point *editor*)))
    (replace-minibuffer-text p p string)))

(define-command minibuffer-finish (:interactive nil)
  "Finish minibuffer input: the selected candidate, or the text typed where
none is chosen, goes to the command that asked."
  (choose-minibuffer-answer *editor*))

(define-command minibuffer-cancel (:interactive nil)
  "Abandon the minibuffer input."
  (keyboard-quit-signal))

(define-command minibuffer-backward-delete-char (:interactive nil)
  "Delete the character before the minibuffer cursor, or the text a question
offered while it is selected."
  (unless (drop-offered-text)
    (let ((p (editor-minibuffer-point *editor*)))
      (when (plusp p)
        (replace-minibuffer-text (1- p) p "")))))

(define-command minibuffer-delete-char (:interactive nil)
  "Delete the character at the minibuffer cursor, a letter with its accents or
an emoji with its skin tone whole, or the text a question offered while it is
selected."
  (unless (drop-offered-text)
    (let ((p (editor-minibuffer-point *editor*)))
      (when (< p (length (editor-minibuffer-text *editor*)))
        (replace-minibuffer-text p (tuatara.text:string-cluster-end (editor-minibuffer-text *editor*) p) "")))))

(define-command minibuffer-backward-char (:interactive nil)
  "Move the minibuffer cursor left a character, a letter with its accents or
an emoji with its skin tone one."
  (setf (editor-minibuffer-point *editor*)
        (tuatara.text:string-cluster-start (editor-minibuffer-text *editor*) (editor-minibuffer-point *editor*))))

(define-command minibuffer-forward-char (:interactive nil)
  "Move the minibuffer cursor right a character, a letter with its accents or
an emoji with its skin tone one."
  (setf (editor-minibuffer-point *editor*)
        (tuatara.text:string-cluster-end (editor-minibuffer-text *editor*) (editor-minibuffer-point *editor*))))

(define-command minibuffer-beginning (:interactive nil)
  "Move the minibuffer cursor to the start."
  (setf (editor-minibuffer-point *editor*) 0))

(define-command minibuffer-end (:interactive nil)
  "Move the minibuffer cursor to the end."
  (setf (editor-minibuffer-point *editor*) (length (editor-minibuffer-text *editor*))))

(define-command minibuffer-kill-line (:interactive nil)
  "Delete the minibuffer text after the cursor, or the text a question offered
while it is selected."
  (unless (drop-offered-text)
    (let ((p (editor-minibuffer-point *editor*)))
      (replace-minibuffer-text p (length (editor-minibuffer-text *editor*)) ""))))

(define-command minibuffer-clear (:interactive nil)
  "Clear the minibuffer: the text typed goes, the prompt stays, as \\`C-u' clears a shell's line."
  (replace-minibuffer-text 0 (length (editor-minibuffer-text *editor*)) ""))

(defun minibuffer-history-step (step)
  "Show in the minibuffer the answer STEP (1 back, -1 forward) from the one
shown among the question's earlier answers (*MINIBUFFER-HISTORY*), forward
of the newest what was typed before; say so when there is none that way."
  (let ((history *minibuffer-history*) (editor *editor*))
    (destructuring-bind (answers place typed) (or history (list '() -1 nil))
      (let ((next (+ place step))
            (answers (if (functionp answers) (funcall answers) answers)))
        (cond ((null history) (message "This question keeps no earlier answers"))
              ((>= next (length answers)) (message "No earlier answer"))
              ((< next -1) (message "No later answer"))
              (t (when (= place -1)
                   (setf (third history) (editor-minibuffer-text editor)))
                 (setf (second history) next)
                 (let ((text (copy-seq (if (= next -1) (or typed "") (nth next answers)))))
                   (setf *minibuffer-initial-selected* nil
                         (editor-minibuffer-text editor) text
                         (editor-minibuffer-point editor) (length text)))))))))

(define-command minibuffer-previous-history (:interactive nil)
  "Put the answer given to this question before the one shown in the
minibuffer in place of the text typed, for a question that keeps its
answers (the patterns typed, the commands run by name)."
  (minibuffer-history-step 1))

(define-command minibuffer-next-history (:interactive nil)
  "Put the answer given to this question after the one shown in the
minibuffer in place of the text typed; past the newest, what was typed."
  (minibuffer-history-step -1))

(defun minibuffer-word-start (text p &optional (in-word #'tuatara.text:word-char-p))
  "Where the word before position P of TEXT starts: back over the characters
IN-WORD is false for, then over those it is true for (letters and digits), a
mark joined to a character going with it."
  (flet ((back-over (in)
           ;; the marks before P and the character they are on, together
           (loop while (plusp p)
                 do (let ((start (or (position-if-not #'tuatara.text:combining-mark-p text :end p :from-end t) 0)))
                      (if (eq in (and (funcall in-word (char text start)) t)) (setf p start) (return))))))
    (back-over nil)
    (back-over t)
    p))

(defun minibuffer-word-end (text p)
  "Where the word after position P of TEXT ends: on over what is not a letter
or a digit, then over the letters and digits after it and the marks joined to
them."
  (let ((end (length text)))
    (loop while (and (< p end) (not (tuatara.text:word-char-p (char text p)))) do (incf p))
    (loop while (and (< p end) (tuatara.text:word-goes-on-p (char text p) t)) do (incf p))
    p))

(define-command minibuffer-backward-kill-word (:interactive nil)
  "Delete the word before the minibuffer cursor: back over what is not a
letter or a digit, then over the letters and digits before it, so that in a
path one name goes at a time."
  (let ((p (editor-minibuffer-point *editor*)))
    (replace-minibuffer-text (minibuffer-word-start (editor-minibuffer-text *editor*) p) p "")))

(define-command minibuffer-backward-kill-to-space (:interactive nil)
  "Delete back from the minibuffer cursor to the space before it, over any
spaces first, as \\`C-w' does in a shell: a path goes whole."
  (let ((p (editor-minibuffer-point *editor*)))
    (replace-minibuffer-text (minibuffer-word-start (editor-minibuffer-text *editor*) p
                                                    (lambda (c) (not (tuatara.text:space-or-tab-char-p c))))
                             p "")))

(define-command minibuffer-kill-word (:interactive nil)
  "Delete the word after the minibuffer cursor: on over what is not a letter
or a digit, then over the letters and digits after it."
  (let ((p (editor-minibuffer-point *editor*)))
    (replace-minibuffer-text p (minibuffer-word-end (editor-minibuffer-text *editor*) p) "")))

(define-command minibuffer-backward-word (:interactive nil)
  "Move the minibuffer cursor back to the start of the word before it."
  (setf (editor-minibuffer-point *editor*)
        (minibuffer-word-start (editor-minibuffer-text *editor*) (editor-minibuffer-point *editor*))))

(define-command minibuffer-forward-word (:interactive nil)
  "Move the minibuffer cursor on to the end of the word after it."
  (setf (editor-minibuffer-point *editor*)
        (minibuffer-word-end (editor-minibuffer-text *editor*) (editor-minibuffer-point *editor*))))

(defun minibuffer-take-pasted (text)
  "Put TEXT at the minibuffer cursor, as pasted: in place of the text offered
when that is selected."
  (drop-offered-text)
  (minibuffer-insert text))

(define-command minibuffer-paste (:interactive nil)
  "Put at the cursor what is on the system clipboard, without the line ending
after it; when there is nothing there, the text killed last. A secret
\(READ-PASSWORD) comes from the clipboard alone and goes into the answer and
nowhere else, not the kill ring."
  (let* ((clipboard (and *use-system-clipboard* (tuatara.frontend:frontend-clipboard (editor-frontend *editor*))))
         (kill (and (not *minibuffer-hidden*) (first (editor-kill-ring *editor*))))
         (text (cond ((plusp (length clipboard)) clipboard)
                     ((stringp kill) kill))))
    (if text
        (let ((trimmed (string-right-trim '(#\Newline #\Return) text)))
          (minibuffer-take-pasted trimmed)
          ;; a secret pasted is left in the answer alone; the clipboard's text is the frontend's to keep
          (when (and *minibuffer-hidden* (not (eq trimmed text)))
            (wipe-string trimmed)))
        (message "Nothing to paste"))))

(defun install-minibuffer-keys (keymap)
  "Bind the editing keys of the minibuffer in KEYMAP."
  (define-keys keymap
    `(("RET" minibuffer-finish)
      ("C-g" minibuffer-cancel)
      ("ESC" minibuffer-cancel)
      ("DEL" minibuffer-backward-delete-char)
      ("C-h" minibuffer-backward-delete-char)
      ("C-d" minibuffer-delete-char)
      ("<delete>" minibuffer-delete-char)
      ("<left>" minibuffer-backward-char)
      ("C-b" minibuffer-backward-char)
      ("<right>" minibuffer-forward-char)
      ("C-f" minibuffer-forward-char)
      ("C-a" minibuffer-beginning)
      ("<home>" minibuffer-beginning)
      ("C-e" minibuffer-end)
      ("<end>" minibuffer-end)
      ("C-k" minibuffer-kill-line)
      ("C-y" minibuffer-paste)
      ("C-V" minibuffer-paste)
      ("S-<insert>" minibuffer-paste)
      ("C-u" minibuffer-clear)
      ("C-<backspace>" minibuffer-backward-kill-word)
      ("M-DEL" minibuffer-backward-kill-word)
      ("C-w" minibuffer-backward-kill-to-space)
      ("M-d" minibuffer-kill-word)
      ("M-b" minibuffer-backward-word)
      ("C-<left>" minibuffer-backward-word)
      ("M-f" minibuffer-forward-word)
      ("C-<right>" minibuffer-forward-word)
      (,*taller-panel-key* minibuffer-toggle-tall)
      ("C-n" minibuffer-next-candidate)
      ("<down>" minibuffer-next-candidate)
      ("C-p" minibuffer-previous-candidate)
      ("<up>" minibuffer-previous-candidate)
      ("TAB" minibuffer-complete)
      ("C-M-i" minibuffer-complete)
      ("M-TAB" minibuffer-complete)
      ("M-p" minibuffer-previous-history)
      ("M-n" minibuffer-next-history)
      ("C-j" minibuffer-submit-input)
      ("M-RET" minibuffer-submit-input))))

(defun read-typed-answer (prompt answers &key details fresh)
  "Ask PROMPT in the minibuffer, an answer typed and ended with \\`RET', for
a question whose answer cannot be had back (YES-OR-NO-P*). ANSWERS is a
list of (KEY WORD), KEY a character and WORD the word it stands for, such as
\((#\\y \"yes\") (#\\n \"no\") (#\\e \"execute\")). The prompt ends with the
keys, (y, n or e, then RET). Returns the KEY of the answer typed, the key or
its word, in any case and with spaces around; any other answer, none at all
too, says which answers it takes and asks again; \\`C-g' signals QUIT. A
question whose answer is easily undone is answered by one key instead
\(READ-KEY-CHOICE). DETAILS are shown beside it while it is asked, the
answers given again included (CALL-WITH-QUESTION-DETAILS). With FRESH, keys
typed before it was shown do not answer it, as they never do for a question
asked once work in the background is done (READ-STRING)."
  (ask-until-answered
   prompt (mapcar #'first answers) details
   (lambda (asked)
     (let ((typed (read-string asked :trim t :fresh fresh)))
       (first (find-if (lambda (answer)
                         (or (string-equal typed (string (first answer))) (string-equal typed (second answer))))
                       answers))))
   :typed t))

(defun yes-or-no-p* (prompt &key details fresh)
  "Ask PROMPT in the minibuffer, an answer typed and ended with \\`RET': for a
question whose yes destroys or writes over what cannot be had back (a file
deleted or written over, changes thrown away). The prompt ends with (y or n,
then RET). True for the answer y or yes, false for n or no, in any case and
with spaces around; any other answer, none at all too, says which answers it
takes and asks again; \\`C-g' signals QUIT (READ-TYPED-ANSWER). A question
whose answer is easily undone is answered by one key instead (Y-OR-N-P*).
DETAILS are shown beside it while it is asked (CALL-WITH-QUESTION-DETAILS).
With FRESH, keys typed before it was shown do not answer it, as they never do
once work in the background had to be waited for (READ-STRING)."
  (eql #\y (read-typed-answer prompt '((#\y "yes") (#\n "no")) :details details :fresh fresh)))
