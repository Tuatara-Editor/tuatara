;;;; src/command/editor.lisp --- The editor's state, the current buffer, and messages in the echo area.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The command loop is in parts: the panel under the prompt (panel.lisp),
;;;; reading keys and running commands (dispatch.lisp), painting frames through
;;;; the frontend (redisplay.lisp), the minibuffer (minibuffer.lisp), and
;;;; making and running the editor (session.lisp); windows side by side and one
;;;; above another are in windows.lisp.

(in-package #:tuatara.command)

(define-record (client (:constructor make-client (&key frontend directory environment (number 1)
                                                       (remote (and frontend t))))
                      (:copier nil))
  "Someone working with the editor on screens of their own (clients.lisp):
in an editor of its own, the one who started it, on its own screen
\(FRONTEND NIL, REMOTE false); in an editor running in the background, each
program that attached to show it (REMOTE true), painting what the remote
frontend FRONTEND sends, let go of once it ends.
NUMBER tells it apart from the others; DIRECTORY is the directory it was
started in, and ENVIRONMENT its variables laid over the editor's for the
programs started from its frames, each (NAME . VALUE); BEGAN, when it began,
and ENDED, when it ended or NIL, in universal time. STARTUP-BUFFERS
are the buffers of the files it was started with, in order: those a program
running it as its editor waits on. EXIT-CODE and EXIT-WORDS are the code it
ends with and what it says then; ENDINGS, functions of it called as it ends,
before those are given. HEIR is the client that took up its group. An ended
client keeps only what names its directory, its number, directory and times."
  (frontend nil
            :documentation "The remote frontend CLIENT paints, or NIL for the
editor's own screen or once CLIENT has ended.")
  (remote nil :read-only t :documentation "True when CLIENT shows an editor running in the
background, from a program of its own.")
  (number 1 :type fixnum :read-only t :documentation "The number telling CLIENT apart from the editor's other clients.")
  (directory nil :documentation "The directory CLIENT was started in, or NIL.")
  (environment '()
               :documentation "CLIENT's variables laid over the editor's for the programs
started from its frames, each (NAME . VALUE).")
  (began (get-universal-time) :documentation "When CLIENT began, in universal time.")
  (ended nil :documentation "When CLIENT ended, in universal time, or NIL while it works.")
  (startup-buffers '()
                   :documentation "The buffers of the files CLIENT was started with: those
a program running it as its editor waits on.")
  (exit-code 0 :documentation "The code CLIENT ends with: 0, or 1 for a program
running it as its editor to give up.")
  (exit-words nil :documentation "What CLIENT says as it ends, or NIL.")
  (endings '() :documentation "Functions of CLIENT called as it ends, newest first.")
  (heir nil :documentation "The client that took up CLIENT's group once it ended, or NIL."))

(setf (documentation 'make-client 'function)
      "A CLIENT on FRONTEND (NIL: the editor's own screen), started in DIRECTORY; REMOTE for one that showed an
editor running in the background, by default when it has a FRONTEND.")

(defvar *work-of-no-one* nil
  "True while the editor does what no client began: a tick function runs, or a
job begun in one is taken in. A buffer made then is every client's until a
client shows it (CLAIM-BUFFER-MADE).")

(define-record (frame (:constructor make-frame (frontend)) (:copier nil))
  "One screen of the editor. FRONTEND paints it and reads its events. WINDOW
is its selected window, the one commands act on, in a layout of one or more.
MINIBUFFER-PROMPT, MINIBUFFER-TEXT and MINIBUFFER-ACTIVE describe its echo
area. MESSAGE is transient text shown there. PENDING are the key specs of an
unfinished key sequence typed in it. UNREAD holds events read while the
editor waited on work of its own, to be handled next, in order. DEFERRED
holds the window closed or files dropped while a command was asking for
something, to be handled once it is done. LAST-COMMAND, REPEATABLE and
REPEAT-MAP are what the next command typed in it follows on from.
KEYS-RECORDING and KEYS-PLAYING are the keys being recorded in it and played
into it. PAINTED is what it showed when it was last painted while another
frame was worked in, for PAINT-OTHER-FRAMES, or NIL to be painted again.
HELD is, while its question waits for what is done in another frame to run
inside it (RUN-INSIDE-QUESTION), the variables of that question, their
values there and the buffers it is about, as (VARIABLES VALUES BUFFERS). It
is NIL otherwise. DELETED is true once the frame has left the editor. NAME is
what it is called, F1 for the first: the mode line shows it while frames take
turns on one display, as in a terminal. CLIENT is the one who works in it
\(CLIENT), whose buffers it shows first."
  (frontend nil :read-only t :documentation "The frontend that paints FRAME and reads its events.")
  (name "F1" :type string :documentation "What FRAME is called: F1, F2, the smallest number no other frame has.")
  (window nil :documentation "The selected window of FRAME, the one commands act on.")
  (minibuffer-prompt nil :documentation "The prompt shown while the minibuffer of FRAME is active.")
  (minibuffer-text nil :documentation "The text typed so far in the minibuffer of FRAME.")
  (minibuffer-point 0 :type fixnum :documentation "The cursor position within the minibuffer text of FRAME.")
  (minibuffer-count nil
                    :documentation "While a question that is no completing read counts something, what FRAME shows
before its prompt (3/12, or \"\" for its place kept empty); else NIL.")
  (minibuffer-active nil :documentation "True while the minibuffer of FRAME reads input.")
  (completion nil :documentation "The COMPLETION state while a completing read is active in FRAME, or NIL.")
  (popup nil :documentation "The list of completions shown beside the cursor in FRAME (COMPLETE-IN-TEXT), or NIL.")
  (note nil
        :documentation "The box of words shown under the cursor in FRAME (SHOW-NOTE), as (BUFFER POSITION PARAGRAPHS),
or NIL.")
  (minibuffer-completer nil
                        :documentation "While the minibuffer of FRAME reads, the function
\\<minibuffer>\\[minibuffer-complete] calls to complete the word at its cursor, or NIL.")
  (height 24 :type fixnum :documentation "Rows of the whole display of FRAME.")
  (width 80 :type fixnum :documentation "Columns of the whole display of FRAME.")
  (message nil :documentation "Transient text shown in the echo area of FRAME, or NIL.")
  (pending '() :documentation "Key specs of an unfinished key sequence typed in FRAME.")
  (prefix-argument nil :documentation "The numeric prefix argument for the current command, given in FRAME, or NIL.")
  (unread '()
          :documentation "Events of FRAME read while the editor waited on work of its own, to be handled next, in
order.")
  (collecting-prefix nil
                     :documentation "True while \\[universal-argument] collects digits for the prefix argument in FRAME:
:DIGITS once a digit has come since the last \\[universal-argument].")
  (prefix-digits nil
                 :documentation "True when the prefix argument for the current command in FRAME was typed as a number,
:MINUS when as a lone minus; NIL when it was given by \\[universal-argument] alone.")
  (this-key nil :documentation "The key that completed the current command's key sequence in FRAME.")
  (transient-map nil
                 :documentation "A keymap consulted before all others in FRAME while its commands keep it
\(SET-TRANSIENT-MAP), or NIL.")
  (transient-keep nil
                  :documentation "The function of a command that says whether the transient map of FRAME stays after
it.")
  (transient-exit nil :documentation "The function called when the transient map of FRAME goes, or NIL.")
  (transient-fresh nil
                   :documentation "True while the command that set the transient map of FRAME runs: that one is not
asked whether it keeps it.")
  (menu nil
        :documentation "The menu open now in FRAME, as a MENU-STATE holding the arguments it has on and those it
was opened with, or NIL (OPEN-MENU).")
  (on-screen nil
             :documentation "True while FRAME is what its display painted last. The display names it for the keys
typed there too, or names another that is yet to be painted (PAINT-FRAMES-NAMED).")
  (title-shown nil :documentation "The buffer name and *GUI-TITLE* the title of FRAME was last made from, as a list.")
  (deferred '()
            :documentation "Events that ended a command's question in FRAME, the window closed or files dropped, to be
handled once it is done, oldest first.")
  (given-up '()
            :documentation "The questions given up in FRAME as nobody could answer them (GIVE-UP-UNANSWERABLE), the last
first, their words, NIL for one not to be told.")
  (last-command nil :documentation "The command run before the current one in FRAME.")
  (repeatable nil
              :documentation "The last command run in FRAME other than repeat, the prefix argument it had and the key
that ran it, as (COMMAND ARGUMENT . KEY).")
  (repeat-map nil
              :documentation "The keymap of keys that repeat the command just run in FRAME by themselves
\(DEFINE-REPEAT-KEYS), while it is in force, or NIL.")
  (keys-recording nil :documentation "The keys being recorded in FRAME, a RECORDING, or NIL while none are.")
  (keys-playing nil
                :documentation "While recorded keys are played into FRAME, the PLAYING they are read from: READ-EVENT
gives its keys before any typed, and nothing is drawn; NIL otherwise.")
  (painted nil
           :documentation "What FRAME showed when it was last painted while another
frame was worked in, or NIL (PAINT-OTHER-FRAMES).")
  (held nil :documentation "While FRAME's question waits for another frame, its variables, their values and the
buffers it is about, as (VARIABLES VALUES BUFFERS).")
  (deleted nil :documentation "True once FRAME has left its editor (REMOVE-FRAME).")
  (client nil :documentation "The client who works in FRAME (CLIENT)."))

(setf (documentation 'make-frame 'function) "A FRAME painted through FRONTEND, with no window yet.")

(define-record (editor (:constructor %make-editor (frontend &aux (frame (make-frame frontend)) (frames (list frame))))
                      (:copier nil))
  "The editor state. FRAMES are its screens, a list replaced and never changed
in place, as other threads read it. FRAME is the one being worked in, between
commands the one you last typed in. EDITOR-WINDOW, EDITOR-MESSAGE,
EDITOR-LAST-COMMAND and the other names of a screen's state read and set that
frame's. SELECTIONS counts the times a window was selected. KILL-RING holds
killed text, newest first. STATE-KEYMAP is the modal state's map consulted
before the others (the modal layer's). OTHERS-PAINTED is when the frames not
worked in were last painted (PAINT-OTHER-FRAMES), in internal time, and
SETTINGS-WATCH what the settings held when they were last looked at for its
frontends (FOLLOW-SETTINGS). CLIENTS are those who work with it (CLIENT),
the one who started it first, and KEY-DIRECTORIES where the clients it has had
keep gpg's keys, lists replaced and never changed in place. IDLE-FRONTEND is,
in an editor running in the background, the frontend with no screen its frame
shows on while no client shows it, else NIL. RUNNING is false once the editor
should exit."
  (frames '() :type list :documentation "The frames of EDITOR, its screens.")
  (frame nil :type frame :documentation "The current frame of EDITOR, the screen being worked in.")
  (clients '() :type list :documentation "Those who work with EDITOR (CLIENT), the one who started it first.")
  (key-directories '() :type list
                       :documentation "The directories the GNUPGHOME of each client EDITOR has had names, full
paths, as named and where they led, each once: shown to no program shut in for as long as EDITOR runs, whether that
client has ended or its group was taken up, but for those gone from a temporary directory
\(FORGET-GONE-KEY-DIRECTORIES). Not given to gpg, which runs with the editor's own.")
  (key-directories-held '() :type list
                            :documentation "Those of EDITOR's KEY-DIRECTORIES kept also when they are gone, each
\(CLIENT . NAME) for a client still there that named it, or (NIL . NAME) for one that ended with nothing there, until
something is.")
  (idle-frontend nil
                 :documentation "The frontend with no screen EDITOR's frame shows on while no client shows it, or NIL.")
  (selections 0 :type fixnum :documentation "How many times a window of EDITOR has been
selected: the clock of WINDOW-USE-TIME.")
  (others-painted 0 :documentation "When the frames of EDITOR not worked in were
last painted, in internal time.")
  (settings-watch (tuatara.runtime:make-settings-watch)
                  :documentation "What the settings held when they were last looked at for
the frontends of EDITOR's frames (FOLLOW-SETTINGS).")
  (global-keymap (make-keymap :name "global") :documentation "EDITOR's global keymap, the last one consulted.")
  (state-keymap nil :type (or null keymap) :documentation "The modal state keymap consulted first, or NIL.")
  (fallback-keymap nil :type (or null keymap) :documentation "A keymap consulted after the buffer's own
and before the global one (the modal support keys), or NIL.")
  (minibuffer-keymap (make-keymap :name "minibuffer")
                     :documentation "The keymap active while the minibuffer reads input.")
  (key-hints t :documentation "True to show the bindings under a pending prefix key in the panel.")
  (kill-ring '() :documentation "Kills, newest first: strings, or ropes for kills
too large for the system clipboard.")
  (this-command nil :documentation "The command being run.")
  (running t :documentation "False once the editor should exit.")
  (self-insert-command nil :documentation "Command run for an unbound plain
character, or NIL to treat it as undefined.")
  (mode-line-function nil :documentation "Function of (EDITOR WINDOW) returning
the text of WINDOW's mode line and the spans of it in faces of their own, or NIL
for the default.")
  (cursor-shape-function nil :documentation "Function of (EDITOR) returning the
cursor's shape and colour, as *CURSOR-SHAPE* and *CURSOR-COLOUR* take them, NIL
for those; and as a third value, true while text is typed. NIL for
*CURSOR-SHAPE* and *CURSOR-COLOUR* always.")
  (post-command-functions '() :documentation "Functions called with (EDITOR) after every command.")
  (pre-command-functions '() :documentation "Functions called with (EDITOR
COMMAND) before every command runs."))

(defun document-frame-accessor (name reader)
  "Give NAME, a function of an editor, and its SETF when it has one, the
docstring of READER, the frame's own accessor, said of the editor's current
frame."
  (let ((text (format nil "~a~%FRAME is EDITOR's current frame (~a)." (documentation reader 'function) reader)))
    (setf (documentation name 'function) text)
    (when (fboundp `(setf ,name))
      (setf (documentation `(setf ,name) 'function) text))))

(defmacro define-frame-accessor (name slot &key read-only)
  "Define NAME, a function of an editor, as SLOT of the editor's current frame,
documented as the frame's slot is; SETF, INCF and PUSH on it change that
frame's, unless READ-ONLY."
  (let ((reader (symbolicate 'frame- slot)))
    `(progn
       (declaim (inline ,name ,@(unless read-only `((setf ,name)))))
       (defun ,name (editor)
         (,reader (editor-frame editor)))
       ,@(unless read-only
           `((defun (setf ,name) (value editor)
               (setf (,reader (editor-frame editor)) value))))
       (document-frame-accessor ',name ',reader))))

(define-frame-accessor editor-frontend frontend :read-only t)
(define-frame-accessor editor-window window)
(define-frame-accessor editor-minibuffer-prompt minibuffer-prompt)
(define-frame-accessor editor-minibuffer-text minibuffer-text)
(define-frame-accessor editor-minibuffer-point minibuffer-point)
(define-frame-accessor editor-minibuffer-count minibuffer-count)
(define-frame-accessor editor-minibuffer-active minibuffer-active)
(define-frame-accessor editor-completion completion)
(define-frame-accessor editor-popup popup)
(define-frame-accessor editor-note note)
(define-frame-accessor editor-minibuffer-completer minibuffer-completer)
(define-frame-accessor editor-height height)
(define-frame-accessor editor-width width)
(define-frame-accessor editor-message message)
(define-frame-accessor editor-pending pending)
(define-frame-accessor editor-prefix-argument prefix-argument)
(define-frame-accessor editor-unread unread)
(define-frame-accessor editor-prefix-digits prefix-digits)
(define-frame-accessor editor-collecting-prefix collecting-prefix)
(define-frame-accessor editor-this-key this-key)
(define-frame-accessor editor-transient-map transient-map)
(define-frame-accessor editor-transient-keep transient-keep)
(define-frame-accessor editor-transient-exit transient-exit)
(define-frame-accessor editor-transient-fresh transient-fresh)
(define-frame-accessor editor-menu menu)
(define-frame-accessor editor-title-shown title-shown)
(define-frame-accessor editor-deferred deferred)
(define-frame-accessor editor-last-command last-command)
(define-frame-accessor editor-repeatable repeatable)
(define-frame-accessor editor-repeat-map repeat-map)
(define-frame-accessor editor-keys-recording keys-recording)
(define-frame-accessor editor-keys-playing keys-playing)

(define-record (later (:constructor later (start)) (:copier nil))
  "An answer that is to come, as a feature that asks a program gives it: START,
a function of one argument, THEN, asks for it, and calls THEN with the
answer's values on the editor's thread once it comes, or never."
  (start nil :type function :read-only t :documentation "The function that asks for a LATER answer."))

(setf (documentation 'later 'function) "An answer to come that START asks for (see the structure LATER)."
      (documentation 'later-p 'function) "True when OBJECT is an answer to come, a LATER.")

(defun take-answer (buffer then answer &rest more)
  "Call THEN with ANSWER and MORE, the values of an answer given now; or when
ANSWER is a LATER, with the values it gives once they come, but only while
BUFFER is still the current buffer, its text and point as they were when it
was asked: an answer to a question no longer standing is let go."
  (if (later-p answer)
      (let ((version (tuatara.buffer:buffer-version buffer))
            (point (tuatara.buffer:buffer-point buffer)))
        (funcall (later-start answer)
                 (lambda (&rest values)
                   (when (and (eq buffer (current-buffer))
                              (eql version (tuatara.buffer:buffer-version buffer))
                              (eql point (tuatara.buffer:buffer-point buffer)))
                     (apply then values)))))
      (apply then answer more)))

(defun editor-frontends (editor)
  "The screens EDITOR's frames show on, each once: frames taking turns on one
display share its frontend."
  (remove-duplicates (mapcar #'frame-frontend (editor-frames editor))))

(defun wake-editor (editor)
  "Wake EDITOR, from any thread, to show what work in the background has for
it: its frames share one source of events, which is woken once, through the
frame being worked in; an error waking it is ignored."
  (tuatara.runtime:ignoring-errors-reported ("waking the editor")
    (tuatara.frontend:frontend-wake (frame-frontend (editor-frame editor)))))

(defvar *editor* nil
  "The editor whose command is running.")

(defvar *display-generation* 0
  "A count moved on whenever what every frame may show changes beside the text
of its buffers: work taken in from the background, a way of showing text
switched, a setting changed (FOLLOW-SETTINGS), a job's work or a message
taken in. A frame not worked in is painted again when it moved since it was
\(PAINT-OTHER-FRAMES).")

(defvar *background-work* nil
  "True when a tick function said at the last tick that work of its own runs
in the background. A frontend for tests ends its session only once nothing
runs.")

(defun prefix-argument ()
  "The prefix argument given the command running now, a number: 4 for
\\[universal-argument] alone, 16 for it twice, the digits typed after it, -1 for a
lone minus; NIL for none, or with no editor."
  (and *editor* (editor-prefix-argument *editor*)))

(defun prefix-count (&optional (minus -1))
  "The prefix argument given the command running now when it was typed as a
number, as \\[universal-argument] 3 gives 3; MINUS for a lone minus, -1 when
not said; NIL for none, or for \\[universal-argument] alone or twice. For a
command to which \\[universal-argument] alone is no count of 4; the others
read PREFIX-ARGUMENT."
  (and *editor*
       (case (editor-prefix-digits *editor*)
         ((nil) nil)
         (:minus minus)
         (t (editor-prefix-argument *editor*)))))

(defun set-prefix (editor argument &optional counted)
  "Make ARGUMENT the prefix argument of the command EDITOR runs
\(PREFIX-ARGUMENT), NIL for none; COUNTED is true when it was typed as a number,
:MINUS when as a lone minus (PREFIX-COUNT). Every prefix argument is set here, so that the argument and
whether it is a count are always set together."
  (setf (editor-prefix-argument editor) argument
        (editor-prefix-digits editor) (and argument counted)))

(defun prefix-given ()
  "The prefix argument given the command running now, to keep and give back
with SET-PREFIX: (ARGUMENT . COUNTED), COUNTED as SET-PREFIX takes it, or NIL
for none."
  (let ((argument (prefix-argument)))
    (and argument (cons argument (editor-prefix-digits *editor*)))))

(defun call-without-prefix (function)
  "Call FUNCTION as a command given no prefix argument, and give the command
running now its own back after, however FUNCTION ends (PREFIX-GIVEN). Returns
what FUNCTION returns."
  (let ((given (prefix-given)))
    (set-prefix *editor* nil)
    (unwind-protect (funcall function)
      (set-prefix *editor* (car given) (cdr given)))))

(define-record (completion (:constructor make-completion
                                        (table &key annotate require-match history (separator #\/) (filter t)
                                                    select reselect preview source default keep-order none taken
                                                    (prompt "") (paint-input t)))
                          (:copier nil))
  "State of a completing read. TABLE is a list of CANDIDATE or a function of
the input returning one. ANNOTATE is a function of a candidate returning an
annotation string or NIL. REQUIRE-MATCH true means
\\<minibuffer>\\[minibuffer-finish] must pick a candidate. HISTORY is a list of
previous inputs, most recent first (or a function of no arguments returning
one, for a list still growing). SEPARATOR, for a TABLE that is a function, is
the character after whose last occurrence the input is matched and completed
\(/ for file names, a comma for a list of words). FILTER false shows a function
TABLE's candidates as it gives them, matched and ordered already (a search of
files as you type).
SELECT, when given, is a function of the candidates first shown (a vector) and
the input. It returns the index of the one selected at first, or :INPUT for
the line typed itself. With RESELECT, it is called for those shown after each
change of the input too. Where the read takes what is typed (REQUIRE-MATCH
false), the line typed can be selected as a candidate is (INDEX -1). It is
when nothing matches, or SELECT says so, and one step above the first
candidate. PREVIEW is a function called with the selected candidate, or NIL
when none is, each time the selection changes. PREVIEWED is the candidate it
was last called with.
SOURCE, for candidates that arrive from work in the background, is a function
the minibuffer calls on the editor's thread whenever it is woken while the
read is open. It returns three values. The first is true when the candidates
may have changed (STALE is set then, and they are worked out again, the
selected one kept). The second is true while more may come (WORKING). The
third is how many things it has listed so far, or NIL for nothing to tell
\(LISTED), which the prompt tells while more come (SHOWN-PROMPT).
DEFAULT, when not NIL, is what \\[minibuffer-finish] takes while nothing is
typed, its candidate offered first then, and named in the prompt. KEEP-ORDER
true keeps the candidates matching in the order TABLE gives them, not sorted
best first. NONE is words the prompt says once all have come and there are
none. TAKEN is a list of names the read takes when they are typed whole,
though they are not among its candidates. PROMPT is the question as asked,
before those words are added to it (or a function of no arguments giving it).
DONE-PENDING is true when \\[minibuffer-finish] came while nothing could be
chosen yet and more was coming, to be done once it has come. MOVED is true
once a candidate was selected by hand for the input typed, which stays
selected as more come (else the best match is). TALLEST is the most rows of
candidates shown so far, the panel keeping that height while the question is
open, so that the windows above do not jump as typing narrows the list.
CANDIDATES holds the matches for the current input and INDEX the selected
one, -1 for the line typed. NARROWED is the last filtering, (ALL QUERY
MATCHES), so that a query typed on from that one is matched against MATCHES
alone."
  (table nil :read-only t :documentation "The candidate list or function of a COMPLETION.")
  (annotate nil :read-only t :documentation "The annotation function of a COMPLETION, or NIL.")
  (require-match nil :read-only t :documentation "True when the completing read only accepts a candidate.")
  (history '() :read-only t :documentation "Previous inputs of a COMPLETION, most recent first.")
  (separator #\/ :read-only t :documentation "The character after which a COMPLETION with a
function table matches and completes the input.")
  (filter t :read-only t :documentation "False when a COMPLETION shows its function
table's candidates as they come.")
  (select nil :read-only t :documentation "The function naming the candidate a COMPLETION
selects at first, or NIL.")
  (paint-input t :read-only t :documentation "True when the line typed is painted while a COMPLETION
has it selected; NIL for a question where typing adds to it.")
  (reselect nil :read-only t :documentation "True when a COMPLETION's SELECT names the
candidate selected after each change of the input too.")
  (preview nil :read-only t :documentation "The function a COMPLETION calls with the
selected candidate as the selection changes, or NIL.")
  (source nil :read-only t :documentation "The function a COMPLETION calls to take in
candidates found in the background, or NIL.")
  (default nil :read-only t :documentation "What a COMPLETION takes while nothing is typed, or NIL.")
  (keep-order nil :read-only t :documentation "True when a COMPLETION keeps its candidates in the order given.")
  (none nil :read-only t :documentation "The words a COMPLETION's prompt says when all have
come and there are none, or NIL.")
  (taken '() :read-only t :documentation "The names a COMPLETION takes when typed whole,
though they are not among its candidates.")
  (prompt "" :type (or string function) :read-only t :documentation "The question a COMPLETION asks, as asked.")
  (working nil :documentation "True while a COMPLETION's SOURCE said more candidates may come.")
  (listed nil :documentation "How many things a COMPLETION's SOURCE said it
has listed so far, or NIL.")
  (stale nil :documentation "True when a COMPLETION's candidates are to be
worked out again, its input unchanged.")
  (done-pending nil :documentation "True when a choice was asked of a
COMPLETION before anything could be chosen, more coming.")
  (moved nil :documentation "True when a COMPLETION's selection was moved by
hand since the input last changed.")
  (tallest 0 :documentation "The most rows of candidates a COMPLETION's
panel has shown, which it keeps while the question is open.")
  (tall nil :documentation "True while a COMPLETION's candidates take as many
rows as the frame has room for (\\[minibuffer-toggle-tall]).")
  (previewed :none :documentation "The candidate a COMPLETION's preview function
was last called with, or :NONE.")
  (candidates #() :type simple-vector :documentation "The candidates matching the current input.")
  (index 0 :type fixnum :documentation "The index of the selected candidate, -1 when it is the line typed.")
  (input-seen nil :documentation "The input the candidates were computed for.")
  (narrowed nil :documentation "The last filtering of a COMPLETION: (ALL QUERY MATCHES).")
  (rows-kept nil :documentation "What COMPLETION-ROWS made for each candidate shown, by candidate:
\(KEY ROW), the row made again only when KEY, what it was made for, is another."))

(setf (documentation 'make-completion 'function) "Return the state of a completing read over TABLE.")

(define-record (popup (:constructor %make-popup
                                   (target start end table annotate document constituent
                                    &optional keep-order auto again))
                     (:copier nil))
  "Completion in the text (COMPLETE-IN-TEXT). TARGET is the buffer the word is
in, or :MINIBUFFER. In a buffer, START and END are anchors at the word's ends,
END moving on with what is typed at it. In the minibuffer, START is the index
of the word's first character and END the text after the word, which stays as
it is. TABLE is the candidates, a list of CANDIDATE. ANNOTATE is a function of
a candidate returning what is said beside it, or NIL. DOCUMENT is one
returning its documentation, shown in the box beside the list, or NIL, then
with a second value true when it may come later and is to be asked for again.
CONSTITUENT is a function of a character, true for those a word is made of.
KEEP-ORDER true lists the matches in TABLE's order, not the best first. AUTO
is true for a list that opened by itself as the word was typed, with none
chosen at first. AGAIN, for a TABLE that is only a part of what there is, is
the function that asks for more as the word changes (COMPLETE-IN-TEXT), ASKING
true while it was asked and has not yet answered. CANDIDATES holds the matches
of the word, INDEX the chosen one (-1 for none) and SCROLL the first shown.
SEPARATOR is true once \\<popup>\\[popup-insert-separator] put a space in the
word, which then goes on past spaces. INPUT-SEEN is the word the candidates
were matched against. SHOWN is the documentation last shown, as (CANDIDATE
ROOM LINES WIDTH ROWS), ROWS the box made of it once drawn, and LIST-KEPT the
list last drawn, with what it was drawn from."
  (target nil :read-only t :documentation "The buffer the completed word is in, or :MINIBUFFER.")
  (start nil :read-only t :documentation "Where the completed word starts: an anchor in a
buffer, an index in the minibuffer.")
  (end nil :read-only t :documentation "Where the completed word ends: an anchor in a buffer,
the text after it in the minibuffer.")
  (table '() :type list :documentation "Every candidate of a completion in the text.")
  (annotate nil :read-only t :documentation "The function giving what is said beside a candidate, or NIL.")
  (document nil :read-only t :documentation "The function giving a candidate's documentation, or NIL.")
  (constituent nil :read-only t :documentation "The function saying which characters a word is made of.")
  (keep-order nil :read-only t :documentation "True when the matches are listed in the table's order.")
  (auto nil :read-only t :documentation "True for a list that opened by itself as the word was typed.")
  (again nil :documentation "The function asking for the candidates again as the word changes, or NIL.")
  (asking nil :documentation "True while the candidates for the word as it is now are asked for.")
  (candidates #() :type simple-vector :documentation "The candidates matching the word, best first.")
  (index 0 :type fixnum :documentation "The index of the chosen candidate, -1 while none is.")
  (scroll 0 :type fixnum :documentation "The index of the first candidate shown.")
  (separator nil :documentation "True once \\<popup>\\[popup-insert-separator] put
a space in the word.")
  (input-seen nil :documentation "The word the candidates were matched against.")
  (shown nil :documentation "The documentation last shown, as (CANDIDATE ROOM LINES
WIDTH ROWS): its lines broken for ROOM columns, the box WIDTH wide
\(DOCUMENTATION-LINES), and its rows once made (POPUP-DOCUMENTATION-BOX).")
  (list-kept nil :documentation "The list last drawn and what it was drawn from, as
\(FROM ROWS WIDTH) (POPUP-LIST-BOX), or NIL."))

(defun resize (editor width height)
  "Record the display size and lay the windows out on the rows the panel leaves."
  (setf (editor-width editor) (max 1 width) (editor-height editor) (max 3 height))
  (fit-windows editor))

(defvar *current-buffer* nil
  "The buffer commands and the Lisp one types act on when it is not the selected
window's: made so by WITH-BUFFER-CURRENT for its body.")

(defun current-buffer ()
  "Return the current buffer: the one commands act on, the selected window's
unless WITH-BUFFER-CURRENT made another current."
  (or *current-buffer* (selected-window-buffer *editor*)))

(defun call-with-buffer-current (buffer function)
  "Call FUNCTION with BUFFER current, as WITH-BUFFER-CURRENT says, and return
what it returns."
  (unless (and (typep buffer 'tuatara.buffer:buffer) (live-buffer-p buffer))
    (refuse "~s is not a live buffer" buffer))
  (let ((*current-buffer* buffer))
    (funcall function)))

(defmacro with-buffer-current ((buffer) &body body)
  "Run BODY with BUFFER, a live buffer, as the current buffer (CURRENT-BUFFER),
without showing it, and return the value of BODY's last form; the buffer
current before is current again afterwards."
  `(call-with-buffer-current ,buffer (lambda () ,@body)))

(defun buffer-list ()
  "Return a list of the live buffers, most recently made first."
  (copy-list tuatara.buffer:*buffers*))

(defun abbreviated-path (path)
  "PATH, a file's or a directory's (a pathname or a native name), as a
string with the home directory written ~, as messages and the mode line show
it, whichever name of the home directory it is by
\(TUATARA.IO:HOME-DIRECTORY-NAMES): ~/notes.org, ~/ for the home itself."
  (let ((name (tuatara.io:native path)))
    (dolist (home (tuatara.io:home-directory-names) name)
      (cond ((string= name home) (return "~/"))
            ((and (> (length name) (length home)) (string= home name :end2 (length home)))
             (return (concatenate 'string "~/" (subseq name (length home)))))))))

(defun buffer-given-directory (buffer)
  "The directory BUFFER was given to stand in, whatever file it visits: the
one a list of a directory lists (\\[rimu]), where a compile or a terminal's
program runs; NIL for a buffer that stands in its file's (BUFFER-DIRECTORY)."
  (tuatara.buffer:buffer-local buffer :directory))

(defun (setf buffer-given-directory) (directory buffer)
  "Have BUFFER stand in DIRECTORY, a native name (BUFFER-GIVEN-DIRECTORY); NIL
for its file's."
  (setf (tuatara.buffer:buffer-local buffer :directory) directory))

(defun buffer-directory (buffer)
  "The native name, ending in /, of the directory BUFFER stands in: the one it
lists, for a list of a directory (\\[rimu]); else that of its file; else the one
*NO-FILE-DIRECTORY* names. Files asked for from BUFFER are looked for there."
  (let ((listed (buffer-given-directory buffer))
        (file (tuatara.buffer:buffer-file buffer)))
    (cond (listed)
          (file (tuatara.io:parent-path file))
          (t (tuatara.io:native (tuatara.io:default-directory))))))

(defun selected-window-buffer (&optional (editor *editor*))
  "The buffer EDITOR's selected window shows, whatever buffer is current; NIL
when there is no editor or it has no window yet."
  (let ((window (and editor (editor-window editor))))
    (and window (tuatara.display:window-buffer window))))

(defun current-window ()
  "The selected window, the one commands act on."
  (editor-window *editor*))

(define-setting tuatara-user:*use-system-clipboard* t
  "Whether what is killed or copied goes on the system clipboard as well.
Other programs paste it from there, and what another program copied there is
pasted since.
- t: the system clipboard is used (the standard).
- nil: killed text stays with the editor."
  :values boolean)

(define-setting *messages-kept* 1000
  "The lines the *Messages* buffer keeps of the messages shown.
The oldest go first. Raise it to look back further, at the cost of the
memory of those lines.
- a whole number, 0 or more: that many lines; 1000 as standard.
- nil: none are kept."
  :values (or (member nil) (integer 0 *)))

(defun message-repeats (line)
  "LINE, a line of *Messages*, as the message it shows and how many times:
\"Saved [3 times]\" is \"Saved\" three times."
  (let ((open (search " [" line :from-end t)))
    (if (and open (> (length line) (+ open 9)) (string= " times]" line :start2 (- (length line) 7)))
        (let ((count (and (loop for i from (+ open 2) below (- (length line) 7) always (digit-char-p (char line i)))
                          (parse-integer line :start (+ open 2) :end (- (length line) 7)))))
          (if count (values (subseq line 0 open) count) (values line 1)))
        (values line 1))))

(defgeneric host-messages-made (host buffer)
  (:documentation "Give BUFFER, a log just made (*Messages*, *Debug*, LOG-BUFFER), what more it
has (its major mode); on the core's own host, nothing.")
  (:method ((host tuatara.runtime:host) buffer)
    (declare (ignore buffer))
    nil))

(defun log-buffer (name)
  "The log called NAME (*Messages*, *Debug*), made when there is none:
read-only, shown where *Messages* is, given what HOST-MESSAGES-MADE gives it
\(its mode), and added to with ADD-TO-LOG."
  (or (tuatara.buffer:find-buffer name)
      (let ((b (tuatara.buffer:make-buffer name)))
        (setf (tuatara.buffer:buffer-read-only-p b) t
              (buffer-kind b) :messages)
        (host-messages-made tuatara.runtime:*host* b)
        b)))

(defun messages-buffer ()
  "The *Messages* buffer, made when there is none (LOG-BUFFER)."
  (log-buffer "*Messages*"))

(defun add-to-log (buffer max change)
  "Call CHANGE with BUFFER, a log such as *Messages*, its read-only lifted for
it, then keep BUFFER's last MAX lines, the oldest going first (all of them
when MAX is NIL). A log never counts as modified and has no undo; a window
showing its end goes on showing it."
  (let* ((size (tuatara.buffer:buffer-size buffer))
         (following (and *editor*
                         (remove-if-not (lambda (window) (= (tuatara.display:window-point window) size))
                                        (buffer-windows buffer)))))
    (unwind-protect
         (tuatara.buffer:with-read-only-lifted (buffer :after t)
           (funcall change buffer)
           (when max
             (let ((lines (1- (tuatara.buffer:buffer-line-count buffer))))
               (when (> lines max)
                 (tuatara.buffer:buffer-delete buffer 0 (tuatara.buffer:buffer-goto-line buffer (- lines max)))))))
      (tuatara.buffer:forget-history buffer)
      (tuatara.buffer:buffer-mark-saved buffer))
    (dolist (window following)
      (setf (tuatara.display:window-point window) (tuatara.buffer:buffer-size buffer)))))

(defvar *secret-messages* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The messages said while a secret was at hand (TUATARA.RUNTIME:*SECRET-AT-HAND*),
shown but never kept in *Messages* (LOG-MESSAGE).")

(defun may-hold-secret-p (text)
  "True when TEXT, words shown in the echo area, may hold a secret: one is at
hand (TUATARA.RUNTIME:*SECRET-AT-HAND*), or was as TEXT was said. Such words are
kept nowhere, and told to nobody but the one they were shown to."
  (or tuatara.runtime:*secret-at-hand* (nth-value 1 (gethash text *secret-messages*))))

(defvar *messages-gathered* nil
  "While work runs on a thread away from the editor's: a list cell whose first
element gathers the messages it says, the newest first and each as (AT . TEXT),
for the editor to show once the work is taken in; NIL, as on the editor's own
thread, for messages to be shown at once.")

(defvar *said-at* nil
  "The time the message being kept was said (CLOCK-MILLISECONDS), when it was
said on another thread and is only now taken in; NIL for a message said now.")

(defvar *running-editor* nil
  "The editor whose session runs, and the thread it runs on, as a cons; NIL
when none does. Work on other threads finds it here.")

(defvar *messages-from-threads* '()
  "The messages said on other threads while an editor runs, the newest first,
each with the frame it is for (THREAD-FRAME) and the time it was said, as
(FRAME AT . TEXT), for the editor's thread to show and keep
\(TAKE-IN-THREAD-MESSAGES).")

(defvar *actions-from-threads* '()
  "The functions given to DEFER-ACTION on other threads while an editor runs,
the newest first, each with the frame it is for (THREAD-FRAME), as (FRAME .
FUNCTION), for the editor's thread to run (TAKE-IN-THREAD-MESSAGES).")

(defvar *logs-from-threads* '()
  "The texts given to LOG-MESSAGE on other threads while an editor runs, the
newest first, each with the frame it was said in and the time it was said, as
(FRAME AT . TEXT), for the editor's thread to keep in *Messages* without showing
them (TAKE-IN-THREAD-MESSAGES).")

(defvar *messages-from-threads-lock* (sb-thread:make-mutex :name "messages from threads")
  "Held while *MESSAGES-FROM-THREADS*, *ACTIONS-FROM-THREADS* or *LOGS-FROM-THREADS* is changed.")

(defun away-from-editor-p ()
  "True on a thread other than the one the running editor's session runs on:
the running editor and its thread then, as (EDITOR . THREAD); NIL on that
thread and while no editor runs."
  (let ((running *running-editor*))
    (and running (not (eq (cdr running) sb-thread:*current-thread*)) running)))

(defun on-editor-thread-p ()
  "True on the thread the running editor's session runs on; NIL on any other,
and while no editor runs."
  (and (running-editor) (not (away-from-editor-p))))

(defmethod tuatara.runtime:host-waits-briefly-p ((host editor-host))
  "True on the editor's own thread (ON-EDITOR-THREAD-P)."
  (on-editor-thread-p))

(sb-ext:defglobal **work-to-show** '()
  "What work done on other threads, a text parsed or coloured for one, woke
the editor to show (HOST-WAKE) and its thread has not looked at since: a list
of (BUFFERS . RANGES), BUFFERS those that may show differently, or T for any,
and RANGES the octets of them that may, NIL for all (SHOW-WORK-DONE).")

(defmethod tuatara.runtime:host-wake ((host editor-host) &optional (buffers t) ranges)
  "Wake the running editor (WAKE-EDITOR) from another thread, noting that work
done there has something to show (**WORK-TO-SHOW**), in the RANGES of BUFFERS
when they are given."
  (let ((running (away-from-editor-p)))
    (when running
      (sb-ext:atomic-update (symbol-value '**work-to-show**)
                            (lambda (noted) (adjoin (cons buffers ranges) noted :test #'equal)))
      (wake-editor (car running)))))

(defun thread-frame ()
  "The frame what is said or handed on from this thread is for: the one in which
the work the thread was made for is done (TUATARA.RUNTIME:*WORK-CARRIED*); NIL on
a thread kept for all work and on the editor's own, for the frame you are in."
  (car tuatara.runtime:*work-carried*))

(defmethod tuatara.runtime:host-work-here ((host editor-host))
  "The work done here as (FRAME . OF-NO-ONE), the frame it is done in and whether
it is no client's (*WORK-OF-NO-ONE*): on the editor's thread the frame worked in,
on another what the thread carries (TUATARA.RUNTIME:*WORK-CARRIED*), NIL when it
carries nothing. Part of a job is part of the work the job was begun in."
  (or tuatara.runtime:*work-carried*
      (and *editor* (not (away-from-editor-p)) (cons (editor-frame *editor*) *work-of-no-one*))))

(defmacro hand-to-editor-thread (item place)
  "Push ITEM onto PLACE, *MESSAGES-FROM-THREADS*, *ACTIONS-FROM-THREADS* or *LOGS-FROM-THREADS*,
with the frame it is for (THREAD-FRAME), under *MESSAGES-FROM-THREADS-LOCK*,
and wake the running editor to take it in."
  `(let ((entry (cons (thread-frame) ,item)))
     (sb-thread:with-mutex (*messages-from-threads-lock*)
       (push entry ,place))
     (let ((running *running-editor*))
       (when running
         (wake-editor (car running))))))

(defun log-message (text)
  "Add TEXT, a message just shown, to the *Messages* buffer (made when there is
none): a line of its own after the time it was said (STAMPED), or the last line
counted up, with this time, when it says the same (\"Saved [2 times]\"). The
buffer keeps *MESSAGES-KEPT* lines (ADD-TO-LOG).
A message said while a secret is, or was, at hand is not kept: its words may
hold the secret. A text held by a variable marked secret is left out
\(TUATARA.RUNTIME:SECRETS-HIDDEN). Called on a thread other than the running editor's, TEXT is
handed to the editor's thread, which keeps it when it is next woken
\(TAKE-IN-THREAD-MESSAGES)."
  (when (and *messages-kept* (plusp (length text))
             (not (may-hold-secret-p text)))
    (setf text (tuatara.runtime:secrets-hidden text))
    (when (away-from-editor-p)
      (hand-to-editor-thread (cons (tuatara.runtime:clock-milliseconds) text) *logs-from-threads*)
      (return-from log-message nil))
    (add-to-log (messages-buffer) *messages-kept*
                (lambda (buffer)
                  (let* ((size (tuatara.buffer:buffer-size buffer))
                         (last-start (if (zerop size) 0 (tuatara.buffer:buffer-line-start buffer (1- size))))
                         (last (and (plusp size)
                                    (tuatara.buffer:buffer-string buffer :start last-start :end (1- size))))
                         (at (or *said-at* (tuatara.runtime:clock-milliseconds)))
                         ;; where the last line's words begin, past its time
                         (words (and last
                                     (tuatara.runtime:stamp-length
                                      (lambda (i) (and (< i (length last)) (char last i)))))))
                    (multiple-value-bind (said count) (if words (message-repeats last) (values nil 0))
                      (if (and words (string= said text :start1 words))
                          (tuatara.buffer:buffer-replace
                           buffer last-start (1- size)
                           (tuatara.runtime:stamped (format nil "~a [~d times]" text (1+ count)) at))
                          (tuatara.buffer:buffer-insert
                           buffer size (format nil "~a~%" (tuatara.runtime:stamped text at))))))))))

(defun frame-or-current (editor frame)
  "FRAME while it is one of EDITOR's frames, else another of its client's
\(FRAME-IN-PLACE-OF), else the frame EDITOR works in: where what was meant for
FRAME is said once FRAME has gone."
  (or (frame-in-place-of editor frame) (editor-frame editor)))

(defun take-in-thread-messages (editor)
  "Show and keep in *Messages*, on EDITOR's thread, the messages said on other
threads since last time, in the order they were said, and have the functions
given to DEFER-ACTION there run as EDITOR's next commands, in that order too.
Each message shows in the frame it is for while that frame is open, else in the
frame you are in, but only in *Messages* while a question of one key waits in
that frame, the question staying in view. One that may hold a secret
\(MAY-HOLD-SECRET-P) is shown to its own client alone, to nobody once that has
gone. Each function waits among the things
to be done in that frame likewise (FRAME-DEFERRED), to run with it the one
worked in. The texts only to be kept (*LOGS-FROM-THREADS*) go into *Messages*
first. True when there was anything to take in."
  (when (or *messages-from-threads* *actions-from-threads* *logs-from-threads*)
    (let (texts actions logs)
      (sb-thread:with-mutex (*messages-from-threads-lock*)
        (setf texts (shiftf *messages-from-threads* '())
              actions (shiftf *actions-from-threads* '())
              logs (shiftf *logs-from-threads* '())))
      (loop for (nil at . text) in (reverse logs)
            do (let ((*said-at* at))
                 (tuatara.runtime:ignoring-errors-reported ("keeping a message in *Messages*") (log-message text))))
      (loop for (frame at . text) in (reverse texts)
            do (let ((shown (if (may-hold-secret-p text)
                                (frame-in-place-of editor frame)
                                (frame-or-current editor frame))))
                 (unless (or (null shown) (frame-key-question-p shown))
                   (setf (frame-message shown) text
                         (frame-painted shown) nil)))
               (let ((*said-at* at))
                 (tuatara.runtime:ignoring-errors-reported ("keeping a message in *Messages*") (log-message text))))
      (loop for (frame . action) in (reverse actions)
            do (let ((done-in (frame-or-current editor frame)))
                 (mark-unseen-action editor frame action)
                 (setf (frame-deferred done-in) (append (frame-deferred done-in) (list action)))))
      t)))

(defvar *command-notes* nil
  "While a command run from a key runs (RUN-COMMAND), a list cell whose car is
a property list of what is noted for that command alone: an answer given once
for all its edits, words to say with each of its later messages
\(SAY-WITH-COMMAND-MESSAGES). NIL when no command runs: a tick, work in the background,
a buffer edited from Lisp outside the command loop.")

(defun say-with-command-messages (control &rest arguments)
  "Say a formatted message, as MESSAGE does, and while a command runs have it
said too with each message the command says after it, joined to that one:
something the command did on the way that the person must see (a buffer
widened to show where it went), whatever the command goes on to say."
  (let ((text (apply #'message control arguments)))
    (when *command-notes*
      (setf (getf (car *command-notes*) :said-too) text))
    text))

(defun with-command-notes-said (text)
  "TEXT, a message, as the echo area shows it: followed by what the command
running had said too (SAY-WITH-COMMAND-MESSAGES), its first letter lower
case, when TEXT does not hold it already. When either may hold a secret, so may
the two joined (MAY-HOLD-SECRET-P)."
  (let ((also (and *command-notes* (getf (car *command-notes*) :said-too))))
    (if (and also (not (search also text)))
        (let ((joined (format nil "~a; ~a~a" text (string-downcase (subseq also 0 1)) (subseq also 1))))
          (when (or (may-hold-secret-p text) (may-hold-secret-p also))
            (setf (gethash joined *secret-messages*) t))
          joined)
        text)))

(defun own-marks-in-p (argument)
  "True when ARGUMENT, one for FORMAT, is a text the editor wrote keys into
\(MARKED-TEXT-P) or a list holding one."
  (typecase argument
    (string (marked-text-p argument))
    (cons (loop for tail = argument then (cdr tail)
                while (consp tail)
                  thereis (own-marks-in-p (car tail))))))

(defun stray-marks-p (argument)
  "True when ARGUMENT, one for FORMAT, may give marks of keys the editor did
not write (MARKED-TEXT-P): a text from elsewhere holding one, a list holding
such a text, a pathname whose name holds one, or anything else FORMAT may
write in its own way."
  (typecase argument
    (string (and (not (marked-text-p argument)) (find-if #'key-mark-p argument) t))
    ((or number null) nil)
    (pathname (handler-case (and (find-if #'key-mark-p (namestring argument)) t)
                (error () t)))
    (symbol (and (find-if #'key-mark-p (symbol-name argument)) t))
    (character (key-mark-p argument))
    (cons (loop for tail = argument then (cdr tail)
                while (consp tail)
                  thereis (stray-marks-p (car tail))
                finally (return (and tail (stray-marks-p tail)))))
    (t t)))

(defun own-marks-made (argument open close)
  "ARGUMENT, one for FORMAT, with the marks of keys in each text in it the
editor wrote keys into (MARKED-TEXT-P) made the characters OPEN and CLOSE
\(MARKS-TRADED); ARGUMENT itself when it has no such text."
  (typecase argument
    (string (if (marked-text-p argument) (marks-traded argument :into (cons open close)) argument))
    (cons (if (own-marks-in-p argument)
              (loop with made = '()
                    for tail = argument then (cdr tail)
                    while (consp tail)
                    do (push (own-marks-made (car tail) open close) made)
                    finally (return (nreconc made tail)))
              argument))
    (t argument)))

(defun unused-mark-pair (text)
  "Two characters of Unicode's private use plane 16 that TEXT does not hold,
as two values. Complexity: O(length of TEXT)."
  ;; of the length of TEXT plus two characters down from U+10FFFD, two are free
  (let* ((n (+ (length text) 2))
         (used (make-array n :element-type 'bit :initial-element 0)))
    (loop for c across text
          for i = (- #x10FFFD (char-code c))
          when (< -1 i n) do (setf (sbit used i) 1))
    (let* ((first (position 0 used))
           (second (position 0 used :start (1+ first))))
      (values (code-char (- #x10FFFD first)) (code-char (- #x10FFFD second))))))

(defun keys-formatted (control arguments)
  "CONTROL formatted with ARGUMENTS as FORMAT-WITH-KEYS formats them, the text
not noted as the editor's (MARKED-TEXT-P)."
  (let* ((control (substitute-command-keys control :marks t :for-format t))
         (text (apply #'format nil control arguments)))
    (cond ((or (not (find-if #'key-mark-p text)) (notany #'stray-marks-p arguments))
           text)
          ((not (or (and (stringp control) (find-if #'key-mark-p control)) (some #'own-marks-in-p arguments)))
           (marks-traded text))
          (t
           ;; the editor's marks stand in as two characters the text lacks while the rest are written out
           (multiple-value-bind (open close) (unused-mark-pair text)
             (marks-traded (apply #'format nil
                                  (if (stringp control) (marks-traded control :into (cons open close)) control)
                                  (mapcar (lambda (argument) (own-marks-made argument open close)) arguments))
                           :from (cons open close)))))))

(defun format-with-keys (destination control &rest arguments)
  "Format CONTROL with ARGUMENTS to DESTINATION, as FORMAT does, the keys it
names as SUBSTITUTE-COMMAND-KEYS reads them (\\=\\[COMMAND] and the rest)
written in as they are bound now and marked to be shown in their face
\(UNMARK-KEYS takes the marks out). The keys of an argument that is a text
FORMAT-WITH-KEYS, MARK-KEY or SUBSTITUTE-COMMAND-KEYS with :MARKS made, or a
list holding one, stay marked too (MARKED-TEXT-P). Any other mark of a key in
the text an argument gives, a file's name or text from elsewhere, is written
as its code, <FDD0> or <FDD1> (ESCAPE-KEY-MARKS): only the editor's own keys
are read as keys. Complexity: O(length of the text made); it is formatted once,
and once more only when an argument gives a mark the editor did not write, or
is a kind of object (not a text, number, symbol, character, pathname or list)
whose printed form may hold one."
  (let ((text (note-marked-text (keys-formatted control arguments))))
    (if destination (format destination "~a" text) text)))

(defmethod tuatara.runtime:host-write-keys ((host editor-host) control)
  "CONTROL with the keys it names written in (SUBSTITUTE-COMMAND-KEYS), for FORMAT."
  (substitute-command-keys control :for-format t))

(defun echo-area-text (control arguments)
  "CONTROL formatted with ARGUMENTS (FORMAT-WITH-KEYS) as the echo area shows
it: a text held by a variable marked secret left out
\(TUATARA.RUNTIME:SECRETS-HIDDEN), its control and direction characters written
out (ESCAPE-CONTROLS), so that it takes one line and hides nothing, and its
keys in their face. Made with a secret at hand it is one that may hold it from
then on (MAY-HOLD-SECRET-P)."
  ;; the secret first, as written out it is found no more
  (let ((text (unmark-keys (escape-controls (tuatara.runtime:secrets-hidden (keys-formatted control arguments))))))
    (when tuatara.runtime:*secret-at-hand*
      (setf (gethash text *secret-messages*) t))
    text))

(defun message (control &rest arguments)
  "Show a formatted message in the echo area until the next command, and keep
it in the *Messages* buffer (LOG-MESSAGE). The keys CONTROL names as
\\=\\[COMMAND] and the rest (SUBSTITUTE-COMMAND-KEYS) are those bound now, shown
in :help-key-binding. Said by work away from the editor's thread, while
*MESSAGES-GATHERED* holds a cell, it is kept there to be shown later; said there
otherwise, it is handed to the editor's thread, which shows it as soon as it
is woken. What the command running said too (SAY-WITH-COMMAND-MESSAGES) is
shown after it. Said while a secret is at hand, it is shown but not kept.
Control and direction characters in it, from a name or text from elsewhere,
are written out (ESCAPE-CONTROLS), so that it takes one line and hides
nothing, and (secret) stands for a text held by a variable marked secret."
  (let ((text (echo-area-text control arguments)))
    (cond (*messages-gathered*
           (push (cons (tuatara.runtime:clock-milliseconds) text) (car *messages-gathered*)))
          ((away-from-editor-p)
           (hand-to-editor-thread (cons (tuatara.runtime:clock-milliseconds) text) *messages-from-threads*))
          (t
           (when *editor*
             (setf (editor-message *editor*) (with-command-notes-said text)))
           (tuatara.runtime:ignoring-errors-reported ("keeping a message in *Messages*") (log-message text))))
    text))

(defvar *problem-noted* nil
  "A function called too with the text of each problem said (HOST-SAY-PROBLEM), as
while the init file is read; or NIL.")

(defmethod tuatara.runtime:host-say-problem ((host editor-host) text)
  "Say TEXT in the echo area and *Messages*, its controls written out, and have
*PROBLEM-NOTED* note it."
  (message "~a" text)
  (when *problem-noted* (funcall *problem-noted* text)))

(defmethod tuatara.runtime:host-keep-note ((host editor-host) text)
  "Keep TEXT in *Messages* while an editor runs (LOG-MESSAGE), else in the debug log."
  (if (running-editor) (log-message text) (call-next-method)))

(defun echo (control &rest arguments)
  "Show a formatted text in the echo area, as MESSAGE does, without keeping it
in *Messages*: the keys of a sequence being typed, prompts. Control and
direction characters in it are written out (ESCAPE-CONTROLS), as MESSAGE
writes them."
  (setf (editor-message *editor*) (echo-area-text control arguments)))

(defun keyboard-quit-signal (&optional words)
  "Signal QUIT: abandon the current command or minibuffer read, saying WORDS,
when given, of why in place of Quit. Keys being recorded are given up
\(GIVE-UP-KEYS-RECORDING)."
  (give-up-keys-recording)
  (error 'quit :words words))

(defun quit-asking (fresh)
  "Signal QUIT for a question given up with \\`C-g': with FRESH, one that came
unasked (READ-KEY's FRESH), leaving any recording of keys going; else as
KEYBOARD-QUIT-SIGNAL does."
  (if fresh (error 'quit) (keyboard-quit-signal)))

(defvar *key-question* nil
  "True while a question in the echo area waits for one key (READ-KEY): the
cursor stands after the question, the window's point drawn as a window's
the typing does not go to.")

(defvar *minibuffer-question-keymap* nil
  "The keys of the question the minibuffer asks now, consulted before the
minibuffer's own (READ-STRING's KEYMAP); NIL when it has none.")

(defvar *minibuffer-hidden* nil
  "True while the minibuffer reads a secret (READ-PASSWORD): what is typed is
shown as stars, and the keys of the commands run meanwhile are not noted in
debug mode's log.")

(defun minibuffer-shown-text (editor)
  "The text typed in EDITOR's minibuffer as it is shown: as stars while it reads a secret."
  (let ((text (editor-minibuffer-text editor)))
    (if *minibuffer-hidden* (make-string (length text) :initial-element #\*) text)))

(defun wait-for-clipboard-text (kept)
  "The clipboard's text as KEPT (TUATARA.FRONTEND:CLIPBOARD-KEPT) has it, once
the reads of a change under way are in, waited for a second at most while
the editor reads keys: \"Waiting for the clipboard...\" shows after a moment,
and \\`C-g' gives up. The second gone, the text kept before the change. Two
values: the text and true; NIL and true when \\`C-g' gave up; NIL and NIL
when KEPT keeps nothing (nothing read yet, or kept no more), for the frontend
to read the clipboard itself."
  (let ((deadline (tuatara.runtime:deadline-in 1)))
    (if (wait-until-interruptibly (lambda ()
                                    (or (tuatara.frontend:clipboard-kept-settled-p kept)
                                        (not (plusp (tuatara.runtime:seconds-left deadline)))))
                                  :message "Waiting for the clipboard..." :grace 1/5
                                  :wake (tuatara.frontend:clipboard-kept-wake kept))
        (tuatara.frontend:clipboard-kept-value kept)
        (values nil t))))
