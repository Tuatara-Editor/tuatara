;;;; lisp/selecting/split.lisp --- Split: cursors at many places, what is typed at one written at all.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A split holds places, stretches of one buffer, a cursor at each: those t
;;;; makes, or one at each match of f (cursors.lisp). What is typed at the place
;;;; point is in is written at every other place after each command, one change
;;;; for undo, and a deletion just past the place's edge takes as many
;;;; characters at every other place's edge.
;;;; The buffer is not saved while a split is written at, and a split typed at
;;;; ends before the buffer is read again from its file.
;;;; Over a large stretch the search runs in the background (split-jobs.lisp).
;;;; Past their limit only the cursors in sight are held, and what is done at
;;;; those is written on the other lines in the background.

(in-package #:tuatara.defaults)

;;; Places

(define-record (place (:constructor %make-place (start end)) (:copier nil))
  "A stretch of text a split holds, between the anchors START (which stays
before text put in at it) and END (which goes after it). A place is where its
cursor is and what the cursor selects. AT-END puts the cursor at the end rather
than the start. ANCHORED says the cursor selects from the other end. LINE says
that it selects its whole line. OFFSET says how far into that line it stands.
MEMORY is what the cursor keeps from one command to the next, its inactive mark
too (CURSOR-MEMORY), or NIL. MARK is the anchor of the cursor's active mark
while the cursors are typed at, or NIL."
  (start nil :documentation "The anchor where PLACE begins.")
  (end nil :documentation "The anchor where PLACE ends.")
  (at-end nil :documentation "True when PLACE's cursor is at its end rather than its start.")
  (anchored nil :documentation "True when PLACE's cursor selects from the place's other end.")
  (line nil :documentation "True when PLACE's cursor selects its whole line.")
  (offset 0 :documentation "How far into its line PLACE's cursor stands, when it selects the line.")
  (memory nil :documentation "What PLACE's cursor keeps from one command to the next (CURSOR-MEMORY).")
  (mark nil :documentation "The anchor of PLACE's cursor's mark while the cursors are typed at, or NIL."))

(setf (documentation 'place-p 'function) "True when OBJECT is a PLACE of a split.")

(defun make-place (buffer start end)
  "A place of BUFFER from START to END."
  (let ((version (tuatara.buffer:buffer-version buffer)))
    (%make-place (tuatara.text:make-anchor version start :bias :before)
                 (tuatara.text:make-anchor version end :bias :after))))

(defun place-bounds (buffer place)
  "Two values: where PLACE of BUFFER starts and ends now."
  (let ((version (tuatara.buffer:buffer-version buffer)))
    (values (tuatara.text:anchor-position (place-start place) version)
            (tuatara.text:anchor-position (place-end place) version))))

(defun move-place (buffer place start end)
  "Make PLACE of BUFFER run from START to END."
  (let ((version (tuatara.buffer:buffer-version buffer)))
    (tuatara.text:anchor-move (place-start place) version start)
    (tuatara.text:anchor-move (place-end place) version end)
    place))

(defun place-text (buffer place)
  "The text PLACE of BUFFER holds."
  (multiple-value-bind (start end) (place-bounds buffer place)
    (tuatara.buffer:buffer-string buffer :start start :end end)))

;;; The split

(define-record (split (:constructor make-split (buffer column)) (:copier nil))
  "The cursors in force: their BUFFER and PLACES (a vector, in buffer order),
one for each cursor, where it is and what it selects. PRIMARY is the place that
is point's, and TEXT is its text (as last seen), which the others follow. PHASE
is :SELECT while the cursors stand or :EDIT while typing at them. DID is what
the verb did, for the report. SCOPE is what was searched, named for the
reminder. AGREE is true when every place held the same text. TICK is the
buffer's content number when the split was made. SINCE is the undo stack as the
typing began. BOUNDS is the primary place's start and end as the last change
left them. EDGES is the deletions a command made just past the primary place.
STRAYED is true when a command changed text away from the places. VIRTUAL, for
cursors past their limit, holds what it needs to write at the places it does not
hold, those out of sight (a ROWS-VIRTUAL). No cursor is made at a match that a
fold hides any of; HIDDEN counts those left alone, for what the split says. LEFT
counts the places the typing left as they were when it ended, the text beside
them not what was deleted beside the others. REMINDER is what the echo area last
said while it lasts, with what that depends on (SPLIT-HINT). COLUMN is where new
cursors go, ORDER lists the cursors added after the first, newest first, LAST is
the command the cursors last ran, in the command LAST-IN, RUNNING is true in a mark run, whose steps are
HISTORY and REDO, and REPEAT is what \\<*cursor-keymap*>\\[cursors-repeat] runs
again."
  (buffer nil :documentation "The buffer SPLIT holds places in.")
  (places #() :documentation "SPLIT's places, a vector in buffer order.")
  (primary nil :documentation "The place of SPLIT that point is in, whose text the others follow.")
  (text "" :documentation "What SPLIT's primary place held when last looked at.")
  (phase :select :documentation "SPLIT's phase: :SELECT while the cursors stand, :EDIT while typing.")
  (did nil :documentation "What SPLIT's verb did, for the report as it ends:
:BEFORE, :AFTER, :LINE-STARTS, :LINE-ENDS, :OPENED-BELOW, :OPENED-ABOVE (typed
there), :CHANGED, :DELETED, :WRAPPED, :UNWRAPPED, :PASTED, :EDITED, or NIL for
nothing.")
  (scope "a column" :documentation "What SPLIT searched, named for the reminder.")
  (agree nil :documentation "True when every place of SPLIT held the same text.")
  (tick nil :documentation "The content number of SPLIT's buffer as the split was made.")
  (since nil :documentation "The undo stack of SPLIT's buffer as its typing began.")
  (bounds nil :documentation "The primary place's start and end, as the last change left them.")
  (edges nil :documentation "Deletions just past the primary place's edges, newest first, as (SIDE . TEXT).")
  (strayed nil :documentation "True when a command changed text away from SPLIT's places.")
  (virtual nil
           :documentation "For SPLIT past its limit, what it needs to write at the
places it does not hold (a ROWS-VIRTUAL), or NIL.")
  (hidden 0 :documentation "How many matches SPLIT left alone because a fold hides them.")
  (left 0 :documentation "How many places the typing at SPLIT left as they were when it ended.")
  (reminder nil :documentation "What the echo area last said while SPLIT lasts, as (WHAT-IT-DEPENDS-ON . TEXT).")
  (column 0 :documentation "The column on the screen new cursors of SPLIT go to.")
  (order nil :documentation "The cursors added to SPLIT after the first, newest first.")
  (last nil :documentation "The command SPLIT's cursors last ran together.")
  (last-in nil :documentation "The command of the key they ran it in, SPLIT's own for one of its keys.")
  (running nil :documentation "True while SPLIT's cursors are in a mark run.")
  (history nil :documentation "The steps of the cursors' mark run, newest first, for
\\<*mark-run-keymap*>\\[mark-run-step-back].")
  (redo nil :documentation "The steps \\<*mark-run-keymap*>\\[mark-run-step-back] took
back in the cursors' mark run, for \\[mark-run-step-forward].")
  (repeat nil :documentation "What \\<*cursor-keymap*>\\[cursors-repeat] runs again at
SPLIT's cursors."))

(define-record (rows-virtual (:conc-name virtual-) (:constructor make-rows-virtual) (:copier nil))
  "The cursors past a split's limit, what it needs to write on the lines it
holds no cursor on, those out of sight, when the work at those it holds is
done: the lines from the one starting at the anchor TOP to the one starting at
the anchor BOTTOM, a cursor on each at COLUMN (a number, or :END for the
line's end), but with SHOWN on those a fold or a search filter hides. The
place of the verb under way on each row runs from column LEFT to column RIGHT,
or with AT-END is the line's end, a row short of LEFT padded out to it when
PAD; the columns count characters, or with TAB-WIDTH they are on the screen, a
tab that many columns at most, as a rectangle's are. MODE is what the verb did
to the places first: :START or :END, narrowed to that edge, or :CLEAR,
emptied. COUNT is how many places there are, at least unless EXACT; LIMIT the
most the split holds, and SETTING the setting it comes from, for what is said.
STARTED is true once a job was started for it. PASSED lists the places come
into sight while typing that were let go, emptying them taking part of the
text a fold hides, so that they are not held again. SEEN is what the places in
sight were last looked for in: the text's version, the places held, what the
verb made of them, and the stretches in sight (VIRTUAL-FILL)."
  (mode :start
        :documentation "What the verb did to the places of ROWS-VIRTUAL first: :START or :END, narrowed to that edge,
or :CLEAR, emptied.")
  (count 0 :documentation "How many places ROWS-VIRTUAL has, at least unless EXACT.")
  (exact nil :documentation "True when the COUNT of ROWS-VIRTUAL is exact rather than a lower bound.")
  (limit 0 :documentation "The most places the split of ROWS-VIRTUAL holds.")
  (setting nil :documentation "The setting the LIMIT of ROWS-VIRTUAL comes from, for what is said.")
  (started nil :documentation "True once a job was started for ROWS-VIRTUAL.")
  (passed '()
          :documentation "The places come into sight while typing that ROWS-VIRTUAL let go, so that they are not held
again.")
  (seen nil
        :documentation "What the places of ROWS-VIRTUAL in sight were last looked for in: the text's version, the
places held, what the verb made of them, and the stretches in sight.")
  (top nil :documentation "The anchor at the start of the first line of ROWS-VIRTUAL.")
  (bottom nil :documentation "The anchor at the start of the last line of ROWS-VIRTUAL.")
  (shown nil :documentation "True when ROWS-VIRTUAL passes over the lines a fold or a search filter hides.")
  (column 0 :documentation "The column of the cursor on each row of ROWS-VIRTUAL: a number, or :END for the line's
end.")
  (left 0 :documentation "The column where the place of ROWS-VIRTUAL on each row starts.")
  (right 0 :documentation "The column where the place of ROWS-VIRTUAL on each row ends.")
  (at-end nil :documentation "True when the place of ROWS-VIRTUAL on each row is the line's end.")
  (pad nil :documentation "True when a row of ROWS-VIRTUAL short of LEFT is padded out to it.")
  (tab-width nil
             :documentation "The most columns a tab takes on the screen in ROWS-VIRTUAL, or NIL when the columns count
characters."))

(define-record (split-diff (:constructor %make-split-diff) (:copier nil))
  "What turns a place holding one text into one holding another. First comes
whether the text CHANGED. Then come the deletions just past its edges (EDGES
true), BEFORE and AFTER it, and where their line breaks fall. The new text is
WHOLE, and MIDDLE is what differs, as octets. The octets the two share at the
start and end are PREFIX-OCTETS and SUFFIX-OCTETS, and OLD-OCTETS is the old
text's."
  (changed nil :documentation "True when the text of SPLIT-DIFF changed.")
  (edges nil :documentation "True when there are deletions just past the edges of the place.")
  (before "" :documentation "The text deleted just before the place in SPLIT-DIFF.")
  (after "" :documentation "The text deleted just after the place in SPLIT-DIFF.")
  (before-breaks nil :documentation "Where the line breaks fall in the BEFORE text of SPLIT-DIFF.")
  (after-breaks nil :documentation "Where the line breaks fall in the AFTER text of SPLIT-DIFF.")
  (whole nil :documentation "The new text of SPLIT-DIFF.")
  (middle nil :documentation "What differs between the old and new text of SPLIT-DIFF, as octets.")
  (prefix-octets 0 :documentation "How many octets the old and new text of SPLIT-DIFF share at the start.")
  (suffix-octets 0 :documentation "How many octets the old and new text of SPLIT-DIFF share at the end.")
  (old-octets 0 :documentation "The length in octets of the old text of SPLIT-DIFF."))

(defvar *split* nil
  "The split in force, or NIL.")

(defvar *split-keeping* nil
  "True while the split takes its own keys down on purpose, so that it stays.")

(defvar *split-copying* nil
  "True while the split writes its places itself, which are not its reader's changes.")

(define-record (split-typing (:constructor make-split-typing (original)) (:copier nil))
  "The typing under way at the cursors of a split: the primary place's ORIGINAL
text as it began, the deletions just past its edges since then (EDGES, oldest
first, each (SIDE . TEXT)), and the places written as it goes (LIVE, a set); the
others are written once it ends. COVERED is where in the split's places, the
vector PLACES, those looked at in sight so far are: (FROM . TO) runs of their
indices, in order (PLACES-COME-INTO-SIGHT)."
  (original "" :documentation "The primary place's text as the typing of SPLIT-TYPING began.")
  (edges '()
         :documentation "The deletions just past the edges of the primary place since SPLIT-TYPING began, oldest
first, each (SIDE . TEXT).")
  (live (make-hash-table :test 'eq) :documentation "The places SPLIT-TYPING has written as it goes, a set.")
  (covered '()
           :documentation "The runs (FROM . TO) of indices into PLACES that SPLIT-TYPING has looked at in sight so
far, in order.")
  (places nil :documentation "The vector of the places of the split of SPLIT-TYPING."))

(defvar *split-typing* nil
  "The typing at the split in force, or NIL: while it lasts, each key is written
only at the places in sight, the others when it ends, so that a key costs the
same at a hundred places as at a million.")

(defvar *split-sight-octets* 65536
  "How far before and after what a window shows, and around point, the places
written as each key is typed reach at least, so that those the typing itself
brings into sight are written by then.")

(defvar *virtual-words* "the other lines"
  "What the places past a split's limit that it does not hold are called.")

(defun split-here-p (&optional (buffer (current-buffer)))
  "True when a split is in force in BUFFER."
  (and *split* (eq (split-buffer *split*) buffer) (plusp (length (split-places *split*)))))

(defun places-phrase (n)
  "N written as a count of cursors."
  (format nil "~:d cursor~:[s~;~]" n (= n 1)))

(defun split-places-phrase (split)
  "The cursors of SPLIT counted, for what the echo area says: past their limit,
those held and how many there are in all."
  (let ((n (length (split-places split))) (virtual (split-virtual split)))
    (if virtual
        (format nil "~a of ~:[more than ~;~]~:d" (places-phrase n)
                (virtual-exact virtual) (virtual-count virtual))
        (places-phrase n))))

(defun split-hint (split)
  "What the echo area says while SPLIT lasts, worked out again only when
something it says has changed."
  (let* ((n (length (split-places split)))
         (virtual (split-virtual split))
         (phase (split-phase split))
         (mood (split-hint-mood split))
         (kept (and (eq phase :edit)
                    (or virtual (and *split-typing* (< (hash-table-count (split-typing-live *split-typing*)) n)))
                    t))
         (key (list phase mood kept n (and virtual (virtual-exact virtual))
                    (and virtual (virtual-count virtual)) (split-scope split) (split-hidden split)
                    tuatara.command:*keymaps-generation*))
         (said (split-reminder split)))
    (declare (dynamic-extent key))
    (if (equal key (car said))
        (cdr said)
        (cdr (setf (split-reminder split) (cons (copy-list key) (split-hint-text split kept mood)))))))

(defun split-edit-hint (split kept finish)
  "What the echo area says while typing at SPLIT's places, the places out of
sight still to be written when KEPT, FINISH saying what
\\<insert>\\[tuatara-normal] does."
  (format-with-keys nil
                    "Split: writing at ~a~:[~;, those out of sight as you finish~]; \\<insert>\\[tuatara-normal] ~a"
                    (split-places-phrase split) kept finish))

(defparameter *split-did-words*
  '((:before . "typed before") (:after . "typed after") (:line-starts . "typed at the line starts of")
    (:line-ends . "typed at the line ends of") (:opened-below . "typed on new lines below")
    (:opened-above . "typed on new lines above") (:changed . "changed") (:deleted . "deleted")
    (:wrapped . "wrapped") (:unwrapped . "unwrapped") (:pasted . "pasted at") (:edited . "edited at"))
  "What a split says its verb did (SPLIT-DID) to its places as it ends.")

(defun places-left-words (n)
  "What is said of N places left as they were when the typing at a split's
places ended, as a job at the places out of sight says it (JOB-REPORT); \"\"
for none."
  (if (plusp n) (format nil "; ~:d left as they were, the text beside them not the same" n) ""))

(defun split-report (split)
  "What to say as SPLIT ends: what its verb did, and to how many places, how
many the typing left as they were, and how many matches it left alone because
a fold hides them."
  (let* ((written (- (length (split-places split)) (split-left split)))
         (places (if (split-virtual split)
                     (format nil "~a in sight~:[~;, ~a in the background (~a stops it)~]"
                             (places-phrase written)
                             (virtual-started (split-virtual split)) *virtual-words*
                             (substitute-command-keys "\\[stop-job]"))
                     (places-phrase written)))
         (did (and (not (eql (split-tick split) (tuatara.buffer:buffer-content-number (split-buffer split))))
                   (cdr (assoc (split-did split) *split-did-words*)))))
    (format nil "~:[Split ended: ~a left alone~;Split: ~:*~a ~a~]~a~a"
            did places (places-left-words (split-left split)) (hidden-left-words (split-hidden split)))))

(defun close-split-edit (split &key (background t))
  "End the typing at SPLIT's places: the places it has not written yet are
written, each judged alone, and all it wrote becomes one change for undo. A
place where the text deleted beside the others is not there is left as it
was, and counted (SPLIT-LEFT). Past the limit, the places not held are then
written in the background, unless BACKGROUND is NIL."
  (when (eq (split-phase split) :edit)
    (let ((typing *split-typing*)
          (left (write-pending-places split)))
      (setf (split-left split) left)
      (when (plusp left)
        (message "Written at ~a~a" (places-phrase (- (length (split-places split)) left))
                 (places-left-words left)))
      (tuatara.buffer:merge-undo-groups (split-buffer split) (split-since split))
      (setf (tuatara.buffer:buffer-change-functions (split-buffer split))
            (remove 'split-note-change (tuatara.buffer:buffer-change-functions (split-buffer split))))
      (setf (split-phase split) :select)
      ;; past the limit, the places not held are written as those held were
      (when (and typing background (split-virtual split))
        (start-virtual-job split :typing typing)))))

(defun dissolve-split (&key quiet (background t) (keep t))
  "Take the split in force down, saying what it did unless QUIET; BACKGROUND NIL
leaves the places past its limit that it does not hold as they are. Its keys go
with it, whichever keymap it armed (ARM-SPLIT). Its cursors, when it has more
than one and unless KEEP is NIL, are kept in its buffer's position ring, for
\\[jump-back] to bring back (KEEP-ENDED-CURSORS). Unless a selection stays in
the buffer, the kind of selection the cursors were making is forgotten."
  (let ((split *split*))
    (when split
      (setf *split* nil)
      (unless (tuatara.buffer:buffer-mark-active-p (split-buffer split))
        (setf (tuatara.buffer:buffer-local (split-buffer split) 'linear-selection) nil))
      (when (and keep (> (length (split-places split)) 1))
        (keep-ended-cursors (split-buffer split) (copy-seq (split-places split)) (split-primary split)
                            (split-column split)))
      (close-split-edit split :background background)
      (unless quiet (message "~a" (split-report split)))
      (when (eq (editor-transient-exit *editor*) #'split-exit)
        (let ((*split-keeping* t)) (clear-transient-map *editor*))))))

(defun split-exit ()
  "When the split's keys are taken down by a key they do not have: end it."
  (unless *split-keeping* (dissolve-split)))

(defvar *split-undo-commands* '(undo cursors-undo)
  "The commands that take a change back. Before one runs, the typing at a
split's places ends, so that it is one change at every place, and a job still
writing out of sight what the undo takes back is stopped (SPLIT-BEFORE-UNDO).")

(defvar *split-redo-commands* '(redo cursors-redo)
  "The commands that make a change undone again. Before one runs, the typing at
a split's places ends, as before an undo (SPLIT-BEFORE-UNDO).")

(defun split-before-undo (editor command)
  "Before COMMAND runs, when it is an undo or a redo (*SPLIT-UNDO-COMMANDS*,
*SPLIT-REDO-COMMANDS*) and a split is typed at in the current buffer: end the
split first. The places it holds are written and all that was typed is one
change, so that the undo takes it back at every place, those out of sight
too, and a redo makes it again at them all. The places past its limit that it
does not hold are left as they are. Before an undo, a job still writing out of
sight what the undo takes back in sight is stopped too (STOP-SPLIT-WRITER)."
  (declare (ignore editor))
  (let ((undo (member command *split-undo-commands*)))
    (when (or undo (member command *split-redo-commands*))
      (let ((split *split*))
        (when (and split (eq (split-buffer split) (current-buffer)) (eq (split-phase split) :edit))
          (dissolve-split :quiet t :background nil)
          (message "Split ended: what was typed at its places is one change")))
      (when undo (stop-split-writer (current-buffer))))))

(defun split-before-reload (buffer)
  "Before BUFFER is read again from its file while typing at the places of a
split there: end the split first, the places it holds written and what was
typed one change for undo, the reading again a step of its own; the places past
its limit that it does not hold are left as they are. Returns what to say of
it, or NIL."
  (let ((split *split*))
    (when (and split (eq (split-buffer split) buffer) (eq (split-phase split) :edit))
      (dissolve-split :quiet t :background nil)
      "the split typed at ended first")))

(defun split-save-refusal (buffer)
  "Why BUFFER may not be saved yet, for *SAVE-REFUSALS*: typing at a split's
places there, or a split's writing at the places out of sight still under way;
NIL when it may."
  (let ((split *split*) (writer (split-writer buffer)))
    (cond ((and split (eq (split-buffer split) buffer) (eq (split-phase split) :edit))
           (substitute-command-keys
            "Not saved: the split is still being typed at; \\<insert>\\[tuatara-normal] ends it, then save again"))
          ((and writer (rewrite-p (second writer)) (eq (rewrite-status (second writer)) :running))
           (format nil "Not saved: the split is still writing at ~a (~d%); save again when it is done"
                   (third writer) (rewrite-progress (second writer))))
          (writer
           (format nil "Not saved: the split's writing at ~a is not done yet; save again when it is" (third writer))))))

;;; Finding the places

(defun split-ranges ()
  "The stretches of the current buffer a split searches, (START . END) in
order, and what they are called: what is selected (SELECTED-RANGES, a
rectangle's block and not its rows' whole lines), or the line at point, its
newline included, as a replacement takes it (LINE-WITH-ITS-END)."
  (multiple-value-bind (ranges words) (selected-ranges nil)
    (if ranges
        (values ranges words)
        (values (list (multiple-value-call #'cons (line-with-its-end (current-buffer) (point)))) "this line"))))

(defun selected-ranges (wide)
  "What is selected in the current buffer, as the stretches a split or a
replacement acts on, (START . END) in order, and what they are called: the
cursors' selections, or their lines, a line once however many cursors are on it,
each line with its line end as the line at point is taken (LINE-WITH-ITS-END),
an empty one too, and none run on into the next; a rectangle's block, or with
WIDE its rows' whole lines (for a rectangle over more than *REWRITE-THRESHOLD*,
a BLOCK-SCOPE in place of the list, its rows read as the search comes to them);
banked lines with a selection made at the time; the selection. NIL when nothing
is."
  (let ((b (current-buffer)))
    (cond ((split-here-p b)
           (let* ((places (coerce (split-places *split*) 'list))
                  (selected (some #'cursor-selecting-p places)))
             ;; cursors sharing a line give that line once; lines next to each other stay apart
             (values (tuatara.text:merge-ranges
                      (mapcar (lambda (place)
                                (multiple-value-call #'cons
                                  (if selected
                                      (place-bounds b place)
                                      (line-with-its-end b (cursor-position b place)))))
                              places)
                      :touching selected)
                     (if selected "the cursors' selections" "the cursors' lines"))))
          ((and (rectangle-live-p b) (large-rectangle-p b))
           (values (region-block-scope b wide) (if wide "the block's rows" "the block")))
          ((rectangle-live-p b)
           (values (mapcar (lambda (row)
                             (if wide
                                 (cons (tuatara.buffer:buffer-line-start b (first row))
                                       (tuatara.buffer:buffer-line-end b (first row)))
                                 (cons (first row) (second row))))
                           (region-rectangle-rows b))
                   (if wide "the block's rows" "the block")))
          ((banked-p b)
           (let* ((banked (coerce (banked-spans-now b) 'list))
                  (lines (span-line-count b banked)))
             (multiple-value-bind (start end) (selection-range)
               (values (tuatara.text:merge-ranges
                        (append (mapcar (lambda (span)
                                          (cons (car span)
                                                (if (member (buffer-char-before b (cdr span)) '(#\Newline #\Return))
                                                    (tuatara.buffer:buffer-forward-char b (cdr span) -1)
                                                    (cdr span))))
                                        banked)
                                (and start (< start end) (list (cons start end)))))
                       (format nil "~d banked line~:p~:[~; and the selection~]" lines (and start (< start end)))))))
          (t (multiple-value-bind (start end) (selection-range)
               (and start (< start end)
                    (values (list (cons start end)) "the selection")))))))

(defvar *split-budget* nil
  "Octets of heap a split may plan to use, or NIL for a quarter of what is free
when it is made. Its places are counted against it as they are found, so that a
split too large for the memory is refused before the heap runs out.")

(defconstant +split-key-octets+ 256
  "The heap each key typed at a place of a split keeps, for undo, with room to spare.")

(defconstant +split-place-octets+ (* 3 +split-key-octets+)
  "The heap a place of a split is planned to take: itself, and what typing at
it keeps for undo, written once when the typing ends, with room to spare.")

(defun place-limit ()
  "Three values: the most cursors a split may hold now, the lower of
*CURSORS-LIMIT* (NIL for none but the memory's) and what the memory
allows (*SPLIT-BUDGET*); :MEMORY when it is the memory's, else :SETTING; and
the memory's alone."
  (let ((memory (floor (heap-budget *split-budget*) +split-place-octets+))
        (setting *cursors-limit*))
    (if (and setting (<= setting memory))
        (values setting :setting memory)
        (values memory :memory memory))))

(defun place-count-cap ()
  "How many cursors to count, at most, before PAST-LIMIT-CHOICE: one more than
there may be (PLACE-LIMIT), or than the memory has room for when the question
may be asked (*SPLIT-LIMIT-ASK*)."
  (multiple-value-bind (limit why memory) (place-limit)
    (1+ (if (and (eq why :setting) *split-limit-ask*) memory limit))))

(defun past-limit-choice (n exact)
  "Whether to hold every one of N cursors, or only those in sight, the others
written in the background. The answer is :ALL when they are no more than there
may be (PLACE-LIMIT). Past *CURSORS-LIMIT* the question is asked, when
*SPLIT-LIMIT-ASK* is true, N is counted EXACT and the memory has room. It is
asked the same for \\<normal>\\[add-cursor-below] and \\[tuatara-change] on a
rectangle. The answer is :ALL when it is answered yes, else :IN-SIGHT."
  (multiple-value-bind (limit why memory) (place-limit)
    (if (or (<= n limit)
            (and (eq why :setting) *split-limit-ask* exact (<= n memory)
                 (y-or-n-p* (format nil "Hold all ~:d cursors?" n)
                            :details (format nil "y    holds them all, every key slow at that many~%~
                                                  n    holds those in sight, the others written in the background"))))
        :all
        :in-sight)))

(defun split-room-to-write-p (split)
  "True when the heap has room, twice over, for one more key typed at the
places of SPLIT it is written at: those written so far and in sight while the
typing writes as it goes, else every place."
  (heap-room-p (* 2 +split-key-octets+
                  (if *split-typing*
                      (+ (hash-table-count (split-typing-live *split-typing*)) 4096)
                      (length (split-places split))))))

(defun split-search (matcher ranges &key limit halt)
  "Every match of MATCHER (SPLIT-MATCHER) in RANGES of the current buffer,
\(START . END) in order, the empty match at a range's end too. Each range is
searched as a piece of the search in the background is (PIECE-SEARCH): the empty
line after the last newline holds no match, and neither does text a fold hides.
Three values: the matches, NIL, and how many a fold hides. With LIMIT, the
search ends on finding that many, giving NIL and true. HALT, when given, is
asked now and then whether to give way (SEARCH-STOPPER): NIL then, with :BUDGET
when its time ran out and :STOPPED for a key."
  (let* ((b (current-buffer)) (rope (tuatara.buffer:buffer-text b)) (folds (tuatara.display:folds-now b))
         (offsets (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))
         (counter (list 0)) (hidden (list 0)))
    (dolist (range ranges)
      (when (piece-search offsets rope matcher (list range) (list (list range)) (car range) (cdr range)
                          :limit limit :counter counter
                          :folds folds :hidden hidden :halt halt)
        (return-from split-search (values nil t (car hidden))))
      (let ((why (and halt (funcall halt))))
        (when why
          (return-from split-search (values nil (if (eq why :budget) :budget :stopped) (car hidden))))))
    (values (loop for k from 0 below (length offsets) by 2 collect (cons (aref offsets k) (aref offsets (1+ k))))
            nil (car hidden))))

(defun split-where (rope position)
  "Where POSITION of the text ROPE is, in words: on which line (from
*LINE-NUMBER-START*), or at which octet while the lines of a large text are
still being counted."
  (if (tuatara.text:rope-indexed-p rope)
      (format nil "on line ~:d" (user-count-number (tuatara.text:byte->line rope position) :line))
      (format nil "at octet ~:d" position)))

(defun places-agree-p (buffer places)
  "True when every one of PLACES of BUFFER holds the text the first holds."
  (or (<= (length places) 1)
      (multiple-value-bind (s e) (place-bounds buffer (aref places 0))
        (let ((size (- e s)))
          ;; the lengths first, which cost no text
          (and (loop for i from 1 below (length places)
                     always (multiple-value-bind (s2 e2) (place-bounds buffer (aref places i)) (= (- e2 s2) size)))
               (or (zerop size)
                   (let ((first (tuatara.buffer:buffer-string buffer :start s :end e)))
                     (loop for i from 1 below (length places)
                           always (string= first (place-text buffer (aref places i)))))))))))

(defvar *split-commands*
  '(split-wrap split-wrap-key cursors-quit)
  "The commands after which a split stays; the cursors' add to them.")

(defvar *split-inert-commands* '(tuatara-normal-inert universal-argument recenter scroll-by-wheel)
  "Commands that change nothing a split holds, which keep it:
\\<normal>\\[tuatara-normal-inert], a count, \\[recenter], the mouse wheel.")

(defun split-own-command-p (command)
  "True when COMMAND is one the cursors answer as it is, for itself: one of
their own keys' (*SPLIT-COMMANDS*), one that changes nothing they hold, or
one that jumps to a match or splits the selection."
  (or (member command *split-commands*) (member command *split-inert-commands*)
      (member command '(jump-to-match split-selection))))

(defun split-keep-p (command)
  "True while the split stays after COMMAND: one of its own, one that changes
nothing, or \\<normal>\\[jump-to-match] and \\[split-selection], which leave the
cursors where nothing matches; and for cursors in sight, any command but one
that took you to another buffer, came from the mouse (CURSORS-TAKING-COMMANDS)
or narrowed the buffer so that some cursors are no longer shown; for cursors
past their limit, a command named at the minibuffer that they answer as its keys
\(PAST-LIMIT-NAMED-P). Never once the split is gone: its keys then go after the
command."
  (and *split*
       (or (split-own-command-p command)
           (and (cursors-taking-commands :select) (not (places-hidden-p *split*)))
           (and (past-limit-named-p (editor-this-command *editor*))
                (cursors-taking-commands :select :past-limit t)))))

(defun arm-split (split map)
  "Put MAP before every other keymap for SPLIT, the split ending when a key it
does not have is pressed."
  (setf (split-phase split) :select)
  (let ((*split-keeping* t))
    (set-transient-map *editor* map #'split-keep-p #'split-exit)))

(defun touching-words (rope a b)
  "What is said of the matches A and B of the text ROPE, each (START . END),
that touch: where they are, and their text, no more than 60 octets of it."
  (format nil "Matches touch ~a (~a)" (split-where rope (car a))
          (tuatara.text:rope-string rope :start (car a)
                                         :end (tuatara.text:rope-char-start rope (min (cdr b) (+ (car a) 60))))))

(defun spans-touch (buffer spans)
  "Why SPANS, matches in BUFFER in order, cannot each hold a cursor: where two
touch, cursors that meet being one, as what to say; NIL when none do."
  (let ((touching (loop for (a b) on spans
                        when (and b (tuatara.text:ranges-meet-p (car a) (cdr a) (car b) (cdr b)))
                        return (list a b))))
    (when touching
      (format nil "~a: matches that touch cannot each hold a cursor"
              (touching-words (tuatara.buffer:buffer-text buffer) (first touching) (second touching))))))

(defun begin-split (split)
  "SPLIT, new, made the split of its buffer about to be held, the split in
force ended and the selection let go first."
  (let ((buffer (split-buffer split)))
    (when *split* (dissolve-split :quiet t))
    (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)
    (fresh-selection buffer)
    (setf (split-tick split) (tuatara.buffer:buffer-content-number buffer))
    split))

(defun banked-for-split (buffer)
  "The lines banked in BUFFER that a split about to be made there spends: none
while a split or a rectangle is there."
  (and (not (split-here-p buffer)) (not (rectangle-live-p buffer))
       (coerce (banked-spans-now buffer) 'list)))

(defun hold-split (buffer regexp spans scope &key (move t) (hidden 0))
  "Hold SPANS of BUFFER, the matches of REGEXP found in SCOPE, as a split of
cursors with every key the cursors answer: each cursor at the end of its
match, selecting it from its start, an empty match an empty selection; with
*SPLIT-SELECTS-MATCHES* false, each at its match's start, selecting nothing.
The lines banked for it are spent. The real cursor is the first, or unless
MOVE the first at or after point, else the last: point goes to it. HIDDEN is
how many matches were left alone because a fold hides them, for what the split
says (SPLIT-HIDDEN). Returns what to say: the split's reminder, or why it is
not held."
  (let ((touching (spans-touch buffer spans)))
    (cond ((null spans) (format nil "Nothing matched ~a~a" regexp (hidden-left-words hidden)))
          (touching touching)
          (t
           ;; the matches are what is selected now, no selection being grown
           (setf (tuatara.buffer:buffer-local buffer 'linear-selection) nil)
           (let* ((banked (banked-for-split buffer))
                  (point (tuatara.buffer:buffer-point buffer))
                  (split (begin-cursor-split buffer (tuatara.display:buffer-screen-column buffer point)))
                  (places (map 'simple-vector
                               (lambda (span)
                                 (let ((place (make-place buffer (car span) (cdr span))))
                                   (if *split-selects-matches*
                                       (set-cursor buffer place (cdr span) (car span) nil nil)
                                       (set-cursor buffer place (car span) nil nil nil))))
                               spans)))
             (setf (split-places split) places
                   (split-primary split) (or (and (not move)
                                                  (find-if (lambda (place) (>= (place-bounds buffer place) point))
                                                           places))
                                             (aref places (if move 0 (1- (length places)))))
                   (split-scope split) scope
                   (split-hidden split) hidden
                   *split* split)
             (arm-split split *cursor-keymap*)
             (settle-cursors split)
             ;; spent once the split stands, as y and d spend them
             (when banked (spend-banks buffer banked))
             (split-hint split))))))

(defun split-in-background-p (scope)
  "True when a split's search over SCOPE runs in the background at once: a
large rectangle's rows (a BLOCK-SCOPE), or stretches of *REWRITE-THRESHOLD*
octets or more in all, however many."
  (or (block-scope-p scope)
      (>= (scope-extent scope) *rewrite-threshold*)))

(defun split-regexp (text regex)
  "The regular expression TEXT, typed at the question of
\\<normal>\\[jump-to-match] or \\[split-selection], means, REGEX telling
whether it was typed as one. It is read as a replacement's pattern is
\(TYPED-PATTERN), so literal text means the same in both: \\/ is a slash and
\\\\ a backslash."
  (pattern-regex (typed-pattern text regex) regex))

(defun within-search-budget (look)
  "Call LOOK, a function of a HALT (SEARCH-STOPPER), for a search made on the
editor's thread that may take no longer than
TUATARA.RUNTIME:*SLOW-CALL-SECONDS*: one slow scan is cut short, and so is
the whole of it once its time is up, HALT answering then. A key that waits
cuts nothing short, so the search is finished, or handed on, before the key
typed after it is read. Returns LOOK's values, or NIL and :SLOW when a scan
was cut short."
  (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
    (funcall look (search-stopper nil nil tuatara.runtime:*slow-call-seconds* nil))))

(defun scope-stretches (buffer scope function)
  "Call FUNCTION with each stretch of SCOPE of BUFFER, (START . END) in order:
SCOPE's own when it is a list of them, or the columns of each row of a
BLOCK-SCOPE, read one at a time as a split reads them, a wide character across
the right edge left out. A stretch with no text is passed over, as it holds no
match (PIECE-MATCHES). Stops, returning true, once FUNCTION returns true."
  (if (block-scope-p scope)
      (let ((left (block-scope-left scope)) (right (block-scope-right scope))
            (top (tuatara.buffer:buffer-line-number buffer (block-scope-top scope)))
            (bottom (tuatara.buffer:buffer-line-number buffer (max (block-scope-top scope)
                                                                   (1- (block-scope-high scope))))))
        (loop for line from top to bottom
              for at = (tuatara.buffer:buffer-goto-line buffer line)
                thereis (multiple-value-bind (start end)
                            (if (block-scope-wide scope)
                                (values at (tuatara.buffer:buffer-line-end buffer at))
                                (tuatara.display:buffer-screen-slice buffer at left right))
                          (and (< start end) (funcall function (cons start end))))))
      (loop for range in scope thereis (and (< (car range) (cdr range)) (funcall function range)))))

(defun nth-match-after (buffer matcher scope from count halt &optional after)
  "The COUNTth match of MATCHER in SCOPE of BUFFER (SCOPE-STRETCHES) that
starts after FROM, going round to SCOPE's start past its end, as (START .
END); NIL when SCOPE has fewer than COUNT matches. A match that a fold hides
any of is passed over. Each stretch is scanned whole from its start, as a
split or a replacement scans it, so the matches found are theirs. AFTER, when
given, is the end of a match of the same scan starting at FROM: the stretch
holding FROM is then scanned on from there, as the scan goes on past that
match. The pattern sees no text past a stretch's end. As a second value, why
the looking stopped short, HALT asked now and then as SEARCH-STOPPER makes
it."
  (let ((rope (tuatara.buffer:buffer-text buffer))
        (folds (tuatara.display:folds-now buffer))
        (found nil) (n 0) (why nil) (round nil))
    (labels ((scan (low end)
               ;; true once the COUNTth is found, or the looking has come round to FROM
               (or (stretch-matches (lambda (s e m g)
                                      (declare (ignore m g))
                                      (cond ((and round (> s from)) t)
                                            ((and (not round) (<= s from)) nil)
                                            ((and folds (tuatara.display:folds-hiding folds s e)) nil)
                                            (t (setf found (cons s e))
                                               (>= (incf n) count))))
                                    rope matcher low end t nil
                                    (and halt (lambda () (setf why (funcall halt))))
                                    end)
                   why))
             (ahead (range)
               (destructuring-bind (start . end) range
                 (and (< from end)
                      (scan (if (and after (<= start from after end)) after start) end))))
             (behind (range)
               (or (> (car range) from) (scan (car range) (cdr range)))))
      (unless (scope-stretches buffer scope #'ahead)
        (setf round t)
        (scope-stretches buffer scope #'behind))
      (cond (why (values nil why))
            ((>= n count) found)))))

(defun growing-selection-p (buffer)
  "True when what BUFFER, or its cursors, select is a selection being made
with \\<normal>\\[start-selection] or \\[select-lines], or at the cursors with
\\<*cursor-keymap*>\\[cursors-select] or \\[cursors-select-lines], which motions grow:
\\<normal>\\[jump-to-match] then moves as a motion does, the selection following."
  (if (split-here-p buffer)
      (and (cursors-selecting-p *split*)
           (or (tuatara.buffer:buffer-local buffer 'linear-selection)
               (some #'place-line (split-places *split*))))
      (and (tuatara.buffer:buffer-mark-active-p buffer)
           (or (tuatara.buffer:buffer-local buffer 'linear-selection) (line-selection-anchor buffer))
           t)))

(defun jump-targets (buffer)
  "Where \\<normal>\\[jump-to-match] looks in BUFFER, as four values: a list of
\(FROM . SCOPE), one for each cursor of the split there, else one for point, FROM
where it stands and SCOPE what it looks in (SCOPE-STRETCHES); the stretches of
them all, for the count before the question; what they are called; and a list of
where the match at each FROM ends, or NIL each. Right after a jump that is still
where it left them (JUMP-STATE), the scopes it looked in and the ends of the
matches it went to; else, while a selection is being grown
\(GROWING-SELECTION-P), each cursor's line, or the line at point; else at the
cursors each one's selection, or its line, its newline included; else what is
selected (SELECTED-RANGES), or the line at point."
  (let ((state (jump-state buffer)))
    (cond (state (values (first state) (second state) (third state) (sixth state)))
          ((growing-selection-p buffer)
           (let ((targets (loop for p in (if (split-here-p buffer)
                                             (loop for place across (split-places *split*)
                                                   collect (cursor-position buffer place))
                                             (list (point)))
                                collect (cons p (list (multiple-value-call #'cons (line-with-its-end buffer p)))))))
             (values targets
                     (tuatara.text:merge-ranges (mapcar #'second targets))
                     (if (split-here-p buffer) "on the cursors' lines" "on this line"))))
          ((split-here-p buffer)
           (let ((targets (loop for place across (split-places *split*)
                                for p = (cursor-position buffer place)
                                collect (cons p (list (multiple-value-call #'cons
                                                        (if (cursor-selecting-p place)
                                                            (place-bounds buffer place)
                                                            (line-with-its-end buffer p))))))))
             (values targets
                     (tuatara.text:merge-ranges (mapcar #'second targets))
                     (if (cursors-selecting-p *split*) "in the cursors' selections" "on the cursors' lines"))))
          (t (multiple-value-bind (ranges words) (split-ranges)
               (values (list (cons (point) ranges))
                       (if (block-scope-p ranges) '() ranges)
                       (format nil "~:[in~;on~] ~a" (string= words "this line") words)))))))

(defun jump-state (buffer)
  "What the last \\<normal>\\[jump-to-match] in BUFFER left, as JUMP-TARGETS
gives it, while it still stands: the text unchanged, nothing selected, and
point, or the cursors, where it left them; NIL otherwise. The jump after
goes on in the same scopes."
  (let ((state (tuatara.buffer:buffer-local buffer 'jump-state)))
    (and state
         (eql (fourth state) (tuatara.buffer:buffer-version buffer))
         (if (split-here-p buffer)
             (let ((places (split-places *split*)))
               (and (eq (fifth state) *split*)
                    (= (length places) (length (first state)))
                    (loop for place across places
                          for (from) in (first state)
                          always (and (not (cursor-selecting-p place)) (= from (cursor-position buffer place))))))
             (and (null (fifth state))
                  (not (tuatara.buffer:buffer-mark-active-p buffer))
                  (= (car (first (first state))) (point))))
         state)))

(defun jump-moves (buffer regexp targets count ends)
  "Find for each of TARGETS, (FROM . SCOPE) as JUMP-TARGETS gives them, the
COUNTth match of REGEXP after FROM in SCOPE, going round (NTH-MATCH-AFTER),
the scan going on from where the match at FROM ends when ENDS, a list beside
TARGETS, gives it. The looking takes no longer than a search may on the
editor's thread (WITHIN-SEARCH-BUDGET). A list of the matches, (START . END)
or NIL each, and as a second value why the looking stopped short."
  (let ((matcher (split-matcher regexp nil)))
    (within-search-budget
     (lambda (halt)
       (loop for (from . scope) in targets
             for rest = ends then (cdr rest)
             collect (multiple-value-bind (match why)
                         (nth-match-after buffer matcher scope from count halt (car rest))
                       (when why (return (values nil why)))
                       match))))))

(defun scope-count (counter buffer stretches text regex)
  "The count before the question of \\<normal>\\[jump-to-match] and
\\[split-selection]: every match in STRETCHES of BUFFER of TEXT, typed as a
regular expression when REGEX is true, kept up to date by COUNTER, for
READ-PATTERN's COUNT (STRETCH-PATTERN-COUNT)."
  (stretch-pattern-count counter buffer stretches (split-regexp text regex) t :every t))

(defun move-cursors-to-matches (split found regexp)
  "Move each cursor of SPLIT to the start of its match in FOUND, a list
beside the cursors of (START . END) or NIL, its selection following while one
is being grown; drop those with none (DROP-CURSORS), saying what was done,
REGEXP what \\<normal>\\[jump-to-match] looked for. O(cursors)."
  (let* ((b (split-buffer split))
         (states (and (some #'null found) (map 'list (lambda (place) (cursor-state b place)) (split-places split)))))
    (loop with growing = (growing-selection-p b)
          for place across (split-places split)
          for match in found
          when match
            do (if growing
                   ;; the selection follows, from where it is anchored
                   (destructuring-bind (place cursor anchor line memory) (cursor-state b place)
                     (declare (ignore cursor))
                     (set-cursor b place (car match) anchor line memory))
                   (set-cursor b place (car match) nil nil nil)))
    (if states
        (drop-cursors split
                      (loop for place across (split-places split)
                            for match in found
                            unless match collect place)
                      states
                      (format nil "~a ~a" (command-keys-words 'jump-to-match) regexp))
        (let ((all (length found)))
          (settle-cursors split)
          (message "Moved ~:d of ~a to ~a" all (places-phrase all) regexp)))))

(define-command jump-to-match ()
  "Jump to the next match of a regexp after point, on the line at point or in
what is selected, going round to the first there when none is after; with a
count, as \\<normal>\\[universal-argument] 3 \\[jump-to-match], to the third.
Point goes to the start of the match, selecting nothing, whatever its length;
while a selection is being made with \\[start-selection] or \\[select-lines], it
moves as a motion does, on the line, the selection following, at each cursor
too. \\[jump-to-match] again goes on from there in the same text: the line, the
selection, a rectangle's block or banked lines, as long as nothing was changed
or selected meanwhile. From cursors, each moves to the next match in its own
selection, or on its own line; a cursor with none is dropped, the echo area
saying how many moved and how many were dropped, and \\[cursors-bring-back]
brings them back; \\[repeat] there asks for a regexp again and jumps once more
at the cursors left. With no match at any cursor, nothing changes. As the
regexp is typed, how many matches there are to go to shows before the prompt.
Case is ignored when the regexp has no capital letter. A match a fold hides any
of is passed over. The regexp is read as \\[split-selection] reads it, and a
match is one that \\[split-selection] holds and \\[replace-regexp] replaces.
The looking is cut short when it takes longer than a moment, saying so."
  (let* ((b (current-buffer)) (counter (make-pattern-count)) (tuatara.syntax:*scan-cut-short* (list nil)))
    (multiple-value-bind (targets stretches words ends) (jump-targets b)
      (let ((regexp (multiple-value-call #'split-regexp
                      (unwind-protect
                           ;; a large rectangle's block, whose rows are not gathered, shown as split shows it
                           (with-asked-scope (b (if (and (null stretches) (block-scope-p (cdr (first targets))))
                                                    (cdr (first targets))
                                                    stretches))
                             (read-pattern "jump to" :escapes t
                                                     :count (lambda (text regex)
                                                              (scope-count counter b stretches text regex))))
                        (tuatara.runtime:stop-background-work (pattern-count-job counter)))))
            (count (or (prefix-count 1) 1)))
        (cond
          ((zerop (length regexp)) (message "Nothing to jump to"))
          ;; cursors past their limit move only alike, and a search takes each its own way
          ((and (split-here-p b) (split-virtual *split*)) (cursors-past-limit-refuse))
          (t
           (multiple-value-bind (found why) (jump-moves b regexp targets count ends)
             (cond
               (why (note-command-failed) (message "Stopped looking for ~a ~a: it took too long" regexp words))
               ((notany #'identity found)
                (note-command-failed)
                (if (split-here-p b)
                    (message "~:[No match~;~:*Fewer than ~d matches~] at any cursor~a" (and (> count 1) count)
                             (split-missed-words tuatara.syntax:*scan-cut-short* (split-matcher regexp nil)))
                    (message "~:[No match~;~:*Fewer than ~d matches~] for ~a ~a~a" (and (> count 1) count) regexp words
                             (split-missed-words tuatara.syntax:*scan-cut-short* (split-matcher regexp nil)))))
               (t
                (let* ((split (and (split-here-p b) *split*))
                       ;; each cursor that moves, with the scope it looked in and where its match ends
                       (moved (if split
                                  (loop for place across (split-places split)
                                        for (nil . scope) in targets
                                        for match in found
                                        when match collect (list place scope (cdr match)))
                                  (list (list nil (cdr (first targets)) (cdr (first found)))))))
                  (if split
                      (progn (move-cursors-to-matches split found regexp)
                             (setf (split-repeat split) (list :verb 'jump-to-match (prefix-given))))
                      (progn
                        (unless (growing-selection-p b)
                          (fresh-selection b)
                          (setf (tuatara.buffer:buffer-mark-active-p b) nil))
                        (goto (car (first found)))))
                  ;; the next jump goes on in the same scopes from where this one left them
                  (setf (tuatara.buffer:buffer-local b 'jump-state)
                        (list (loop for (place scope) in moved
                                    collect (cons (if place (cursor-position b place) (point)) scope))
                              stretches words (tuatara.buffer:buffer-version b) split
                              (mapcar #'third moved)))))))))))))

(defun hold-matches (buffer regexp scope words)
  "Find every match of REGEXP in SCOPE of BUFFER, the current one, stretches
\(START . END) in order named WORDS, or a BLOCK-SCOPE, and hold them as cursors
\(HOLD-SPLIT). No more are held than there may be cursors (PLACE-LIMIT): one
more is a refusal, saying so (TOO-MANY-MATCHES-WORDS). The search is tried at
once for no longer than a search may take on the editor's thread
\(WITHIN-SEARCH-BUDGET), then goes on in the background, as it does from the
start over a large text; a key typed meanwhile is read once the matches are
held or the search handed on."
  (if (split-in-background-p scope)
      (start-split-search buffer regexp scope words)
      (let ((cap (place-limit)) (matcher (split-matcher regexp nil)) (tuatara.syntax:*scan-cut-short* (list nil)))
        (multiple-value-bind (spans why hidden)
            (within-search-budget
             (lambda (halt)
               ;; one more than may be held: finding it is the refusal
               (split-search matcher scope :limit (1+ cap) :halt halt)))
          (case why
            ((:slow :budget) (start-split-search buffer regexp scope words))
            (:stopped (message "Stopped: nothing split"))
            ((t) (message "~a" (too-many-matches-words cap :replace (not (split-here-p buffer))
                                                           :folds (plusp hidden))))
            (t (message "~a~a" (hold-split buffer regexp spans words :hidden hidden)
                        (split-missed-words tuatara.syntax:*scan-cut-short* matcher))))))))

(defun too-many-matches-words (cap &key replace folds)
  "What \\<normal>\\[split-selection] says when it finds more matches than CAP,
the most it holds (PLACE-LIMIT), and holds nothing. With REPLACE it names the
replacements that take as many, each by its key and its command, and the key
that brings the pattern back there; with FOLDS too, that a replacement
reaches the matches folds hide, which \\[split-selection] leaves out."
  (flet ((named (command)
           (substitute-command-keys (format nil "\\<normal>\\[~(~a~)] (~:*~(~a~))" command))))
    (format nil "More than ~:d matches~@[~a~]" cap
            (and replace
                 (format nil ": ~a or ~a, then ~a, replaces them~:[~;, in folds too~]"
                         (named 'replace-regexp) (named 'query-replace-regexp)
                         (substitute-command-keys "\\<search>\\[minibuffer-previous-history]") folds)))))

(define-command split-selection ()
  "Put a cursor at every match of a regexp on the line at point or in what is
selected, each selecting its match, the cursor at its end (with
*SPLIT-SELECTS-MATCHES* false, at its start, selecting nothing). Every key the
cursors answer works at them all, \\<*cursor-keymap*>\\[cursors-insert]
\\[cursors-append] \\[cursors-change] \\[cursors-delete] among them, any
delimiter wraps the matches (or the character under a cursor selecting nothing),
\\[cursors-quit] lets go of the selections and again of the cursors. What is
typed at one cursor appears at all of them, and the writing is one change for
undo. The selection says what is searched: a rectangle's block, banked lines
with any selection made at the time, the selection, each cursor's selection or
line, or else the line at point, its newline included;
\\<normal>\\[select-whole-buffer] first for the whole buffer. As the regexp is
typed, how many matches will be held shows before the prompt. Only what is shown
is acted on: a match that a fold hides any of gets no cursor, and the echo says
how many were (a folded headline's line selected is the line shown, not what its
fold hides). Case is ignored when the regexp has no capital letter. Matches that
touch are refused. No more matches are held than *CURSORS-LIMIT*: one more is
refused, the selection left as it was and the pattern kept, so that
\\[replace-regexp], then the pattern brought back, replaces them all; from
cursors, the cursors stay as they are. From cursors past their limit nothing is
searched. A key the cursors do not answer ends them, doing its own job, as
moving to another line does. A large text is searched in the background, on all
but two cores at once, the mode line saying how far it has got (\\[stop-job]
stops it); the cursors stand when the search ends, the real one at the first
match at or after point, unless the text has changed or another buffer is shown
by then, or a selection or other cursors were made meanwhile, which it leaves
alone. From the cursors, the matches held take the cursors' place. A match of
more than 4 KB (4,096 characters of ASCII) that runs across lines and needs text
further on, as BEGIN[\\s\\S]*?END around a large block, can be missed, which
is said; \\[split-selection-thorough] finds every match of up to a megabyte."
  (let* ((b (current-buffer)) (counter (make-pattern-count)))
    (multiple-value-bind (scope words) (split-ranges)
      (let ((regexp (multiple-value-call #'split-regexp
                      (unwind-protect
                           (with-asked-scope (b scope)
                             (read-pattern "split on" :escapes t
                                                      :count (lambda (text regex)
                                                               (scope-count counter b
                                                                            (if (block-scope-p scope) '() scope)
                                                                            text regex))))
                        (tuatara.runtime:stop-background-work (pattern-count-job counter))))))
        (cond
          ((zerop (length regexp)) (message "Nothing to split on"))
          ;; cursors past their limit move only alike, and a search takes each its own way
          ((and (split-here-p b) (split-virtual *split*)) (cursors-past-limit-refuse))
          (t (hold-matches b regexp scope words)))))))

(define-thorough-command split-selection-thorough split-selection
  "Put a cursor at every match of a regexp, as \\<normal>\\[split-selection]
does, finding every match of up to a megabyte (about a million characters of
ASCII) whole however many lines it spans, where \\[split-selection] may miss one
of more than 4 KB that runs across lines and needs text further on. A match of
more than a megabyte is still cut short, or missed when it needs text further
on. As quick as \\[split-selection] for a pattern kept within a line or no
longer than 4 KB; about twice as slow for one that may run on across lines
without end. In its place, in the init file: (bind-key \"s\"
'split-selection-thorough :map :normal).")

;;; Past the limit: the places in sight held, the others written in the background

(defun virtual-now (buffer anchor)
  "Where ANCHOR stands in BUFFER now."
  (tuatara.text:anchor-position anchor (tuatara.buffer:buffer-version buffer)))

(defun lines-around (buffer from to)
  "Two values: the start of the line of BUFFER that FROM is on, and the end of
the line TO is on."
  (let ((rope (tuatara.buffer:buffer-text buffer)))
    (values (tuatara.text:rope-line-start rope from) (tuatara.text:rope-line-end rope to))))

(defun virtual-spans (virtual buffer from to)
  "The places of VIRTUAL in BUFFER's text from the line FROM is on to the end
of the line TO is on, (START . END) in order: on each row there the columns
LEFT to RIGHT, or the line's end, but on the lines VIRTUAL passes over
\(SHOWN)."
  (multiple-value-bind (from to) (lines-around buffer from to)
    (let ((a (max (virtual-now buffer (virtual-top virtual)) from))
          (z (min (1+ to) (1+ (virtual-now buffer (virtual-bottom virtual)))))
          (folds (and (virtual-shown virtual) (tuatara.display:folds-now buffer)))
          (spans '()))
      (when (< a z)
        (apply
         #'tuatara.text:map-line-slices
         (lambda (line s e start-column end-column line-end)
           (declare (ignore start-column end-column))
           (unless (and folds (tuatara.display:folds-hide-line-p folds line))
             (push (if (virtual-at-end virtual) (cons line-end line-end) (cons s e)) spans)))
         (tuatara.buffer:buffer-text buffer) a z (virtual-left virtual) (virtual-right virtual)
         (tuatara.display:screen-slice-keys (buffer-crlf-p buffer) (virtual-tab-width virtual))))
      (nreverse spans))))

(defun virtual-held-p (virtual split span)
  "True when SPLIT, past its limit as VIRTUAL says, holds the place SPAN,
\(START . END), already, or let it go (VIRTUAL-PASSED): a place reaching into
its line."
  (let* ((b (split-buffer split))
         (start (tuatara.buffer:buffer-line-start b (car span)))
         (end (tuatara.buffer:buffer-line-end b (car span))))
    (and (or (places-in split start end)
             (some (lambda (place) (<= start (place-bounds b place) end)) (virtual-passed virtual)))
         t)))

(defun virtual-sight-key (virtual tail)
  "TAIL, a list, with what the places of VIRTUAL in sight depend on besides the
text, the places held and the mode put before it: the cursors' column and how
each row's place is made (VIRTUAL-FILL)."
  (list* (virtual-column virtual) (virtual-left virtual) (virtual-right virtual)
         (virtual-at-end virtual) (virtual-pad virtual) tail))

(defun clear-padding (virtual buffer start end)
  "Two values for a place of VIRTUAL in BUFFER from START to END about to be
emptied: the spaces put before what is typed there, and those left after it. A
row short of its block's left column is padded out to it (with PAD), and with
the columns on the screen, a tab across either edge of the block leaves its
columns outside it as spaces."
  (let* ((tabs (virtual-tab-width virtual))
         (column (if tabs
                     #'tuatara.display:buffer-screen-column
                     #'tuatara.buffer:buffer-column)))
    (values (if (or (virtual-pad virtual) (and (< start end) tabs))
                (max 0 (- (virtual-left virtual) (funcall column buffer start)))
                0)
            (if (and (< start end) tabs)
                (max 0 (- (funcall column buffer end) (virtual-right virtual)))
                0))))

(defun catch-up-places (split places)
  "Make PLACES, just held by SPLIT while typing at its places, what the typing
made the others: narrowed to the edge they were narrowed to, or emptied (a
block's row padded out to its column), then what was typed written; from then
on each key is written at them as it is typed. A place whose emptying would
take part of the text a fold hides, but not all of it, is let go first, left
as it is. Returns the places kept."
  (let* ((b (split-buffer split)) (virtual (split-virtual split)) (typing *split-typing*)
         (since (and typing (split-diff (split-typing-original typing)
                                        (split-text split) (split-typing-edges typing)))))
    (labels ((pass (other)
               (when other
                 (let ((gone (make-hash-table :test 'eq)))
                   (dolist (place other) (setf (gethash place gone) t))
                   (flet ((kept (places) (remove-if (lambda (place) (gethash place gone)) places)))
                     (setf places (kept places)
                           (split-places split) (kept (split-places split))
                           (virtual-passed virtual) (append other (virtual-passed virtual)))))))
             (let-go-hidden ()
               ;; a place whose emptying would take part of what a fold hides
               (let ((folds (tuatara.display:folds-now b)))
                 (when folds
                   (pass (remove-if-not (lambda (place)
                                          (multiple-value-bind (s e) (place-bounds b place)
                                            (tuatara.display:folds-cut folds s e)))
                                        places))))))
      (if (eq (virtual-mode virtual) :clear)
          ;; emptied as one change (joining the typing's), a block's short rows padded out
          (progn
            (let-go-hidden)
            (let ((tails '()))
              (when places
                (let ((*split-copying* t))
                  (delete-spans b (held-spans-of b places) :folds-checked t :group (and typing t)
                                :replacements
                                (loop for place in places
                                      collect (multiple-value-bind (pad tail)
                                                  (multiple-value-call #'clear-padding virtual b
                                                    (place-bounds b place))
                                                (push tail tails)
                                                (and (plusp (+ pad tail)) (spaces (+ pad tail))))))))
              ;; each place is now its padding: the cursor goes after it, before the spaces past the block
              (loop for place in places
                    for tail in (nreverse tails)
                    do (let ((e (- (nth-value 1 (place-bounds b place)) tail))) (move-place b place e e)))))
          (progn
            (dolist (place places)
              (multiple-value-bind (s e) (place-bounds b place)
                (if (eq (virtual-mode virtual) :end) (move-place b place e e) (move-place b place s s)))))))
    (when typing
      (when since (write-places split (mapcar (lambda (place) (cons place since)) places)))
      (dolist (place places) (setf (gethash place (split-typing-live typing)) t)))
    places))

(defun virtual-fill (split &key prepare)
  "Hold the places of SPLIT's virtual part that have come into sight
(SIGHT-RANGES), as many as it may hold: a cursor at each of a split of cursors,
and while typing, or with PREPARE, each made what the verb made the others
(CATCH-UP-PLACES). Nothing is looked for again while the text, the places,
what the verb made of them and what is in sight are as they were. Returns
those held."
  (let* ((virtual (split-virtual split))
         (b (split-buffer split))
         (room (and virtual (- (virtual-limit virtual) (length (split-places split)))))
         (ranges (and room (plusp room) (sight-ranges b)))
         (seen (and ranges (list* (tuatara.buffer:buffer-version b) (length (split-places split))
                                  (virtual-sight-key virtual (cons (virtual-mode virtual) ranges))))))
    (when (and seen (not (equal seen (virtual-seen virtual))))
      (setf (virtual-seen virtual) seen)
      (let ((new '())
            (taken (make-hash-table)))
        (dolist (range ranges)
          (dolist (span (virtual-spans virtual b (car range) (cdr range)))
            (unless (or (gethash (car span) taken) (virtual-held-p virtual split span))
              (setf (gethash (car span) taken) t)
              (push span new))))
        (when new
          (let* ((sorted (sort new #'< :key #'car))
                 (places (mapcar (lambda (span) (make-place b (car span) (cdr span)))
                                 (subseq sorted 0 (min room (length sorted))))))
            (unless (or (eq (split-phase split) :edit) prepare)
              (ready-new-places split places))
            (setf (split-places split)
                  (merge 'simple-vector (copy-seq (split-places split)) (coerce places 'simple-vector) #'<
                         :key (lambda (place) (place-bounds b place))))
            (if (or prepare (eq (split-phase split) :edit))
                (catch-up-places split places)
                places)))))))

(defun held-spans-of (buffer places)
  "Where PLACES of BUFFER are now, (START . END), in their order, as a vector."
  (map 'simple-vector (lambda (place) (multiple-value-bind (s e) (place-bounds buffer place) (cons s e))) places))

(defun held-spans (split)
  "Where the places SPLIT holds are now, (START . END), in order, as a vector."
  (held-spans-of (split-buffer split) (split-places split)))

(defun held-lines (buffer spans)
  "The starts of the lines of BUFFER that SPANS, (START . END), reach into, as keys of a hash table."
  (let ((lines (make-hash-table)))
    (loop for (start . end) across spans
          do (loop for line = (tuatara.buffer:buffer-line-start buffer start)
                   then (next-line-start buffer line)
                   do (setf (gethash line lines) t)
                   while (< (tuatara.buffer:buffer-line-end buffer line) end)))
    lines))

;;; The verbs

(defun delete-places (split)
  "Delete the text of every place of SPLIT, one change (DELETE-SPANS); returns
what they held. When that would take part of the text a fold hides, but not
all of it, nothing is deleted: the fold is shown instead."
  (let* ((b (split-buffer split))
         (texts (map 'list (lambda (place) (place-text b place)) (split-places split))))
    (delete-spans b (held-spans split))
    texts))

(defun check-places-shown (split)
  "Refuse, saying so, when a place of SPLIT lies outside the part of its buffer
shown, as when the buffer was narrowed after the places were made: nothing is
done at a place that cannot be seen."
  (when (places-hidden-p split)
    (refuse "Some cursors are outside the part of ~a shown: widen shows them again"
            (tuatara.buffer:buffer-name (split-buffer split)))))

(defun places-hidden-p (split)
  "True when a place of SPLIT lies outside the part of its buffer shown, the
buffer narrowed after the places were made. O(places) in a narrowed buffer,
else O(1)."
  (let ((b (split-buffer split)))
    (and (tuatara.buffer:buffer-narrowed-p b)
         (multiple-value-bind (low high) (tuatara.buffer:buffer-bounds b)
           (find-if (lambda (place) (multiple-value-bind (s e) (place-bounds b place) (or (< s low) (> e high))))
                    (split-places split)))
         t)))

(defun ready-for-verb (split)
  "Before a verb changes anything at the places of SPLIT: refuse, saying so,
when its buffer is read-only (CHECK-WRITABLE), or a place lies outside the part
of it shown (CHECK-PLACES-SHOWN)."
  (check-writable (split-buffer split))
  (check-places-shown split))

(defun enter-split-edit (split clear where &key (since (tuatara.buffer:buffer-undo-stack (split-buffer split))))
  "Start typing at every place of SPLIT: point at the primary place's start,
or its end when WHERE is :END; with CLEAR, every place emptied first, what
they held on the kill ring. Places that differ are narrowed to that edge, so
only what is typed is copied. What is changed from SINCE, the buffer's undo
stack before the verb began (as it is now by default), to the typing's end is
one change for undo, the emptying with the typing, as
\\<normal>\\[tuatara-change] is at every kind of many places: cursors, a
rectangle's rows. Refused, nothing changed, in a read-only buffer and while a
place lies outside the part of the buffer shown (READY-FOR-VERB)."
  (ready-for-verb split)
  (let* ((b (split-buffer split)) (virtual (split-virtual split)) (primary (split-edit-primary split)))
    (unless (or clear (split-agree split))
      (loop for place across (split-places split)
            do (multiple-value-bind (s e) (place-bounds b place)
                 (let ((edge (if (eq where :end) e s))) (move-place b place edge edge)))))
    (when clear
      (let ((texts (delete-places split)))
        ;; past the limit only the places in sight are known: nothing to the kill ring
        (unless virtual (kill-in-parts texts))))
    (setf (split-did split) (cond (clear :changed) ((eq where :end) :after) (t :before)))
    (let ((*split-keeping* t)) (clear-transient-map *editor*))
    (multiple-value-bind (s e) (place-bounds b primary)
      (goto (if (eq where :end) e s))
      (setf (split-primary split) primary
            (split-text split) (place-text b primary)
            (split-bounds split) (cons s e)
            (split-edges split) '()
            (split-strayed split) nil
            (split-since split) since
            (split-phase split) :edit)
      ;; written as it goes where it can be seen, the rest at the end
      (setf *split-typing* (let ((typing (make-split-typing (split-text split))))
                             (setf (gethash primary (split-typing-live typing)) t)
                             typing)))
    (pushnew 'split-note-change (tuatara.buffer:buffer-change-functions b))
    (tuatara-insert)
    (echo "~a" (split-hint split))))

(defun wrap-places (split char)
  "Wrap what every cursor of SPLIT selects, or the character under one
selecting nothing (WRAP-TARGETS), in the pair of the wrap key CHAR
\(WRAP-PAIR), or take it off where it stands outside every one; one change
\(DELETE-SPANS), the places still held inside, a cursor that selected nothing
still on its character."
  (ready-for-verb split)
  (multiple-value-bind (open close) (wrap-pair char)
    (let* ((b (split-buffer split))
           (targets (wrap-targets split)))
      (if (null targets)
          (message "~a is undefined" (pressed-key-name))
          (multiple-value-bind (positions off)
              (wrap-spans b (mapcar #'rest targets) open close)
            ;; each place goes back between its pair, or where the pair was; a cursor on its character
            (loop with closing = (tuatara.text:string-octet-length (string close))
                  for (place) in targets
                  for i from 0 by 2
                  for start = (aref positions i)
                  do (move-place b place start
                                 (cond ((not (cursor-selecting-p place)) start)
                                       (off (aref positions (1+ i)))
                                       (t (- (aref positions (1+ i)) closing)))))
            (setf (split-did split) (if off :unwrapped :wrapped)
                  (split-text split) (place-text b (split-primary split)))
            (when (split-virtual split)
              (start-virtual-job split :kind (if off :unwrap :wrap)))
            (adopt-cursor-places split)
            (echo "~a" (split-hint split)))))))

(define-command split-wrap ()
  "Wrap every place of the split in the pair of the delimiter asked for, or
take the pair off where it stands outside every place already. The split
stays, so pairs nest and a verb can still follow."
  (wrap-places (live-cursors) (read-typed-char "Wrap every place in: " "to wrap in")))

(define-command split-wrap-key ()
  "Wrap every place of the split in the pair of the delimiter pressed, or take
it off; see split-wrap."
  (let ((key (editor-this-key *editor*)))
    (wrap-places (live-cursors) (tuatara.frontend:key-base key))))

;;; Typing at every place

(defun note-edge (split side octets)
  "Note that the command deleted OCTETS just past SIDE (:BEFORE or :AFTER) of SPLIT's primary place."
  (push (cons side (tuatara.text:octets-string octets)) (split-edges split)))

(defun split-note-change (buffer batch)
  "After each change to the split's buffer while typing at its places: note a
deletion reaching past the primary place's edges, and a change away from the
places, and follow the primary place's bounds, through a background job's
result taken in too (which is no typing of yours)."
  (let ((split *split*))
    (when (and split (eq buffer (split-buffer split)) (eq (split-phase split) :edit))
      (destructuring-bind (s . e) (split-bounds split)
        (unless (or *split-copying* (tuatara.text:batch-swap batch))
          (loop for k from 0 below (tuatara.text:batch-edit-count batch)
                for a = (tuatara.text:batch-edit-start batch k)
                for z = (tuatara.text:batch-edit-end batch k)
                for inserts = (plusp (tuatara.text:batch-edit-insert-length batch k))
                do (multiple-value-bind (deleted from) (tuatara.text:batch-edit-deleted batch k)
                     (flet ((taken (start end) (subseq deleted (+ from start) (+ from end))))
                       (cond ((and (<= s a) (<= z e)))
                             ((and (not inserts) (< a s) (>= z s) (<= z e))
                              (note-edge split :before (taken 0 (- s a))))
                             ((and (not inserts) (<= s a e) (> z e))
                              (note-edge split :after (taken (- e a) (- z a))))
                             ((and (not inserts) (< a s) (> z e))
                              (note-edge split :before (taken 0 (- s a)))
                              (note-edge split :after (taken (- e a) (- z a))))
                             (t (setf (split-strayed split) t)))))))
        (setf (split-bounds split) (cons (tuatara.text:map-position s batch :before)
                                         (tuatara.text:map-position e batch :after)))))))

(defun place-at (split position)
  "The place of SPLIT that POSITION is in or at the edge of, or NIL."
  (let* ((b (split-buffer split)) (places (split-places split))
         (lo (tuatara.runtime:bisect (mid 0 (length places)) (<= (place-bounds b (aref places mid)) position))))
    ;; the last place starting at or before POSITION, or the one after when an
    ;; empty place stands just there
    (loop for i from (max 0 (- lo 1)) below (min (length places) (+ lo 1))
          do (multiple-value-bind (s e) (place-bounds b (aref places i))
               (when (<= s position e) (return (aref places i)))))))

(defun line-break-offsets (text)
  "The offsets of the line breaks in TEXT."
  (loop for i from 0 below (length text) when (char= (char text i) #\Newline) collect i))

(defun common-ends (old new)
  "Two values: how many characters OLD and NEW share at the start, and at the
end after that."
  (let* ((prefix (or (mismatch old new) (length old)))
         (room (- (min (length old) (length new)) prefix))
         (suffix (loop for k from 0 below room
                       while (char= (char old (- (length old) 1 k)) (char new (- (length new) 1 k)))
                       count t)))
    (values prefix suffix)))

(defun edge-texts (edges)
  "The text deleted just before a place and the text deleted just after it,
as two values, from EDGES (oldest first, each (SIDE . TEXT), SIDE :BEFORE or
:AFTER)."
  (values (with-output-to-string (out)
            (dolist (edge (reverse edges)) (when (eq (car edge) :before) (write-string (cdr edge) out))))
          (with-output-to-string (out)
            (dolist (edge edges) (when (eq (car edge) :after) (write-string (cdr edge) out))))))

(defun split-diff (old new edges)
  "What turns a place holding OLD into one holding NEW, EDGES (oldest first,
each (SIDE . TEXT)) deleted just past its edges: a SPLIT-DIFF, or NIL when
nothing changes."
  (multiple-value-bind (before after) (edge-texts edges)
    (let ((changed (string/= old new)))
      (when (or changed edges)
        (multiple-value-bind (prefix suffix) (common-ends old new)
          (%make-split-diff :changed changed :edges (and edges t)
                            :before before :after after
                            :before-breaks (line-break-offsets before) :after-breaks (line-break-offsets after)
                            :whole (tuatara.text:string-octets new)
                            :middle (tuatara.text:string-octets (subseq new prefix (- (length new) suffix)))
                            :prefix-octets (tuatara.text:string-octet-length old :end prefix)
                            :suffix-octets (tuatara.text:string-octet-length old :start (- (length old) suffix))
                            :old-octets (tuatara.text:string-octet-length old)))))))

(defun char-steps (buffer text)
  "How many steps of BUFFER-FORWARD-CHAR in BUFFER pass over TEXT: its
characters, a carriage return and the newline after it one step where
BUFFER's lines end with both."
  (if (buffer-crlf-p buffer)
      (- (length text) (count-substring tuatara.buffer:+crlf+ text))
      (length text)))

(defun place-edit (buffer place diff previous-end)
  "Two values: the edit that changes PLACE of BUFFER as DIFF says (NIL when
none is needed), and where the place then reaches to. :DIFFERS when the
deletions past its edges cannot be made there the same way, that is the same
number of characters with the line breaks where they were; :MEETS when they
would reach PREVIOUS-END, the end of the place before (when given)."
  (multiple-value-bind (s e) (place-bounds buffer place)
    (let* ((before (split-diff-before diff))
           (after (split-diff-after diff))
           (from (if (plusp (length before))
                     (tuatara.buffer:buffer-forward-char buffer s (- (char-steps buffer before))) s))
           (to (if (plusp (length after)) (tuatara.buffer:buffer-forward-char buffer e (char-steps buffer after)) e)))
      (flet ((same-p (there text breaks)
               (and (= (length there) (length text)) (equal (line-break-offsets there) breaks))))
        (cond ((not (and (or (zerop (length before))
                             (same-p (tuatara.buffer:buffer-string buffer :start from :end s)
                                     before (split-diff-before-breaks diff)))
                         (or (zerop (length after))
                             (same-p (tuatara.buffer:buffer-string buffer :start e :end to)
                                     after (split-diff-after-breaks diff)))))
               :differs)
              ((and previous-end (<= from previous-end)) :meets)
              (t (values (flet ((octets (vector) (and (plusp (length vector)) vector)))
                           (cond ((or (split-diff-edges diff) (/= (- e s) (split-diff-old-octets diff)))
                                  (tuatara.text:make-edit from to (octets (split-diff-whole diff))))
                                 ((split-diff-changed diff)
                                  (tuatara.text:make-edit (+ s (split-diff-prefix-octets diff))
                                                          (- e (split-diff-suffix-octets diff))
                                                          (octets (split-diff-middle diff))))))
                         to)))))))

(defun place-index (split place index)
  "Where PLACE is in the places of SPLIT, INDEX tried first; NIL when it is
none of them."
  (let ((places (split-places split)))
    (if (and (< -1 index (length places)) (eq (aref places index) place))
        index
        (let ((start (place-bounds (split-buffer split) place)))
          (position place places :start (max 0 (1- (places-index-range split start start))))))))

(defun write-places (split items &key check leave)
  "Write ITEMS of SPLIT, each (PLACE . DIFF): as the SPLIT-DIFF says, nothing
for NIL or :HERE (the primary place, as it should be already); one change
joining the command's for undo. With CHECK, ITEMS are in the order of their
places, each checked against the place before it (PLACE-EDIT), as that place
is written here or stands; the primary place too, whose deletion is made
already. A deletion past the edges is made where as many characters
are. True when written; else, writing nothing, NIL and why: :DIFFERS when the
text beside a place is not the same, :MEETS when a deletion would reach the
place before. With LEAVE, a place that cannot be written so is left as it is
and the others are written: the third value counts those left."
  (let ((b (split-buffer split)) (places (split-places split)) (left 0)
        (edits '()) (previous-end -1) (index -1))
    (loop for (place . diff) in items
          do (when check
               (let ((here (place-index split place (1+ index))))
                 (when here
                   ;; the place before, when not written just now, as it stands
                   (unless (= here (1+ index))
                     (setf previous-end
                           (if (plusp here) (nth-value 1 (place-bounds b (aref places (1- here)))) -1)))
                   (setf index here))))
             (if (or (null diff) (eq diff :here))
                 (multiple-value-bind (s e) (place-bounds b place)
                   ;; the deletion made here already has reached the place before
                   (when (and check (eq diff :here) (<= s previous-end))
                     (return-from write-places (values nil :meets)))
                   (setf previous-end e))
                 (multiple-value-bind (edit end) (place-edit b place diff (and check previous-end))
                   (cond ((not (member edit '(:differs :meets)))
                          (setf previous-end end)
                          (when edit (push edit edits)))
                         (leave
                          (incf left)
                          (setf previous-end (nth-value 1 (place-bounds b place))))
                         (t (return-from write-places (values nil edit)))))))
    (when edits
      (let ((*split-copying* t))
        (tuatara.buffer:buffer-edit b (coerce (sort edits #'< :key #'tuatara.text:edit-start) 'simple-vector)
                                    :group t)))
    (values t nil left)))

(defun write-every-place (split step here)
  "Write STEP (a SPLIT-DIFF, or NIL) at every place of SPLIT but HERE, each
checked against its neighbours; the places the typing has not written yet
(*SPLIT-TYPING*) are brought up to the primary place as last copied first,
each judged alone, one where that cannot be done left as it was; from then on
every key is written at them all. True when STEP is written; else NIL and
why, as WRITE-PLACES says. The third value counts the places left as they
were."
  (let ((typing *split-typing*) (left 0))
    (when typing
      (let ((since (split-diff (split-typing-original typing) (split-text split) (split-typing-edges typing)))
            (live (split-typing-live typing)))
        (when since
          (setf left (nth-value 2 (write-places split
                                                (loop for place across (split-places split)
                                                      collect (cons place (and (not (gethash place live)) since)))
                                                :check t :leave t))))
        (loop for place across (split-places split) do (setf (gethash place live) t))))
    (multiple-value-bind (written why)
        (or (null step)
            (write-places split (loop for place across (split-places split)
                                      collect (cons place (if (eq place here) :here step)))
                          :check t))
      (values written why left))))

(defun sight-ranges (buffer)
  "The stretches of BUFFER in sight or near it, as (FROM . TO) in order, none
touching another: in every window showing it, from a little before each
stretch of text the window shows to a little after it (what a fold or a search
filter hides between them left out), and around point."
  (let* ((size (tuatara.buffer:buffer-size buffer))
         (point (tuatara.buffer:buffer-point buffer))
         (ranges (list (cons (max 0 (- point *split-sight-octets*)) (min size (+ point *split-sight-octets*))))))
    (dolist (window (frames-windows *editor*))
      (when (eq (tuatara.display:window-buffer window) buffer)
        (let ((start (min size (tuatara.display:window-start window)))
              (rows (tuatara.display:window-rows window)))
          (loop for (from . to) in (or (tuatara.display:shown-ranges rows :buffer buffer) (list (cons start start)))
                for margin = (max *split-sight-octets* (* 4 (- to from)))
                do (push (cons (max 0 (- from margin)) (min size (+ to margin))) ranges)))))
    (tuatara.text:merge-ranges ranges)))

(defun places-come-into-sight (split typing)
  "The places of SPLIT come in sight or near it (SIGHT-RANGES) since TYPING, its
typing, last looked, in order. Each stretch in sight is found among the places
by halves, and only the places not looked at before are gone through, so that
a key costs the same however many places are already in sight."
  (let ((places (split-places split)) (new '()))
    (unless (eq places (split-typing-places typing))
      (setf (split-typing-places typing) places (split-typing-covered typing) '()))
    (loop for (from . to) in (sight-ranges (split-buffer split))
          do (multiple-value-bind (lo hi) (places-index-range split from to)
               (let ((i lo) (covered (split-typing-covered typing)))
                 (loop for (done-from . done-to) in covered
                       while (< i hi)
                       do (loop for j from i below (min hi done-from) do (push (aref places j) new))
                       (setf i (max i done-to)))
                 (when (< i hi)
                   (loop for j from i below hi do (push (aref places j) new))
                   (setf (split-typing-covered typing) (tuatara.text:merge-ranges (acons lo hi covered)))))))
    (nreverse new)))

(defun write-places-in-sight (split typing here step text edges)
  "Write while TYPING at SPLIT's places: STEP (a SPLIT-DIFF, or NIL) at the
places it has written, but HERE, where it was typed; and at the places come
into sight since it last looked (PLACES-COME-INTO-SIGHT), and HERE when not
written yet, all that was typed since it began, the primary place holding TEXT
and EDGES deleted past its edges by this command as well. Those are written
from then on. A deletion past the edges is checked against the neighbours of
the places written. True when written; else NIL and why, as WRITE-PLACES says."
  (let ((live (split-typing-live typing))
        (b (split-buffer split))
        (since :unknown)
        (items '()))
    (loop for place being the hash-keys of live
          do (push (cons place (if (eq place here) :here step)) items))
    (dolist (place (if (gethash here live)
                       (places-come-into-sight split typing)
                       (cons here (places-come-into-sight split typing))))
      (unless (gethash place live)
        (when (eq since :unknown)
          (setf since (split-diff (split-typing-original typing) text (append (split-typing-edges typing) edges))))
        (push (cons place since) items)
        (setf (gethash place live) t)))
    (if (find-if (lambda (item) (and (split-diff-p (cdr item)) (split-diff-edges (cdr item)))) items)
        (write-places split (sort items #'< :key (lambda (item) (place-bounds b (car item)))) :check t)
        (write-places split items))))

(defun copy-to-places (split here)
  "Write what the command did at the place HERE onto the other places of
SPLIT: its text, and the deletions just past its edges, one change joining the
command's for undo. While typing (*SPLIT-TYPING*), only at the places in sight
or near it, and those written so before (WRITE-PLACES-IN-SIGHT); the others
once the typing ends (WRITE-PENDING-PLACES). True when written; else, the
command's change left at HERE alone and the split as it was before it, NIL
and why (WRITE-PLACES)."
  (let* ((b (split-buffer split))
         (typing *split-typing*)
         (old (split-text split))
         (new (place-text b here))
         (edges (reverse (split-edges split)))
         (step (split-diff old new edges)))
    (setf (split-edges split) '())
    (multiple-value-bind (written why)
        (cond ((null step) t)
              ((null typing) (write-every-place split step here))
              (t (write-places-in-sight split typing here step new edges)))
      (when written
        (when (and typing edges)
          (setf (split-typing-edges typing) (append (split-typing-edges typing) edges)))
        (setf (split-text split) new))
      (values written why))))

(defun write-pending-places (split)
  "The typing at SPLIT's places is over: write the places it has not written
yet as the primary place stood when last copied, one change. Returns how many
were left as they were, the deletion past the edges not to be made there the
same way."
  (prog1 (if *split-typing* (nth-value 2 (write-every-place split nil nil)) 0)
    (setf *split-typing* nil)))

(defun split-sync (editor)
  "After every command while a split lasts: copy what was typed at the place
point is in onto the others, end the split when the typing is over or went
astray, and keep its reminder up."
  (let ((split *split*))
    (when split
      (let ((b (split-buffer split)))
        (when (and (split-virtual split) (live-buffer-p b) (eq (current-buffer) b)
                   (or (not (eq (split-phase split) :edit)) (eq (modal-state b) :insert)))
          (virtual-fill split))
        (cond ((not (live-buffer-p b)) (setf *split* nil *split-typing* nil))
              ((not (eq (split-phase split) :edit))
               (when (and (null (editor-message editor)) (eq (current-buffer) b))
                 (echo "~a" (split-hint split))))
              ((not (eq (modal-state b) :insert))
               ;; the typing is over
               (close-split-edit split)
               (resume-cursors split))
              ((split-strayed split)
               (dissolve-split :quiet t)
               (message "Split ended: an edit away from the places"))
              (t (sync-typing split)))))))

(defun sync-typing (split)
  "After a command typed at SPLIT's places: copy what it did at the place
point is in onto the others, or end the split when that cannot be done."
  (let* ((b (split-buffer split))
         (here (place-at split (tuatara.buffer:buffer-point b))))
    (cond ((null here) (dissolve-split))
          (t
           (unless (eq here (split-primary split))
             ;; the place moved into holds what was last copied, as the places in sight then do
             (when *split-typing*
               (write-places-in-sight split *split-typing* here nil (split-text split) '()))
             (multiple-value-bind (s e) (place-bounds b here)
               (setf (split-primary split) here
                     (split-text split) (place-text b here)
                     (split-bounds split) (cons s e))))
           (if (not (split-room-to-write-p split))
               ;; the heap would run out: the split ends before it does
               (let ((n (length (split-places split))))
                 (dissolve-split :quiet t)
                 (message "Split ended: no room in memory to write at ~:d places; what was typed is at one of them"
                          n))
               (multiple-value-bind (written why) (copy-to-places split here)
                 (cond (written
                        (when (null (editor-message *editor*)) (echo "~a" (split-hint split))))
                       (t (dissolve-split :quiet t)
                          (message (if (eq why :differs)
                                       "Split ended: the text deleted beside this place differs at another; ~
it was deleted here only"
                                       "Split ended: an edit beside a place could not be made at every place"))))))))))

;;; Showing the places and their cursors

(defun places-index-range (split from to)
  "Where the places of SPLIT that reach into FROM to TO are in its places, as
two values: the index of the first and the index after the last."
  (let* ((b (split-buffer split)) (places (split-places split)) (n (length places))
         ;; the first place ending at or after FROM, the first starting after TO
         (lo (tuatara.runtime:bisect (mid 0 n) (< (nth-value 1 (place-bounds b (aref places mid))) from))))
    (values lo (tuatara.runtime:bisect (mid lo n) (<= (place-bounds b (aref places mid)) to)))))

(defun places-in (split from to)
  "The places of SPLIT that reach into FROM to TO."
  (multiple-value-bind (lo hi) (places-index-range split from to)
    (loop for i from lo below hi collect (aref (split-places split) i))))

(defun split-highlights (editor window rows)
  "What each cursor of the split selects among ROWS of WINDOW: the real
cursor's selection in :region, the others' in :region-secondary; while the
cursors are typed at, the others' regions from the mark each kept, the real
cursor's being the buffer's own."
  (declare (ignore editor))
  (let ((split *split*))
    (when (and split (eq (tuatara.display:window-buffer window) (split-buffer split)) (plusp (length rows)))
      (let* ((b (split-buffer split))
             (offset (and (eq (split-phase split) :edit) (tuatara.buffer:buffer-mark-active-p b)
                          (- (tuatara.buffer:buffer-point b) (car (split-bounds split))))))
        ;; nothing is made for a cursor that selects nothing
        (loop with places = (split-places split) and primary = (split-primary split)
              for (from . to) in (tuatara.display:shown-ranges rows :buffer b)
              nconc (multiple-value-bind (lo hi) (places-index-range split from to)
                      (loop for i from lo below hi
                            for place = (aref places i)
                            when (cursor-selecting-p place)
                              nconc (multiple-value-bind (s e) (place-bounds b place)
                                      (and (< s e)
                                           (list (list s e (if (eq place primary) :region :region-secondary)))))
                            when (and offset (place-mark place) (not (eq place primary)))
                              nconc (multiple-value-bind (s e) (place-bounds b place)
                                      (let ((cursor (max s (min e (+ s offset))))
                                            (mark (tuatara.text:anchor-position (place-mark place)
                                                                                (tuatara.buffer:buffer-version b))))
                                        (and (/= cursor mark)
                                             (list (list (min cursor mark) (max cursor mark)
                                                         :region-secondary))))))))))))

(defun split-cursor-positions (editor window rows)
  "Where the split's cursors are drawn in ROWS of WINDOW besides point: at every
other cursor, or while typing as far into its place as point is into its own."
  (declare (ignore editor))
  (let ((split *split*))
    (when (and split (eq (tuatara.display:window-buffer window) (split-buffer split)))
      (let* ((b (split-buffer split))
             (offset (and (eq (split-phase split) :edit)
                          (- (tuatara.buffer:buffer-point b) (car (split-bounds split))))))
        (loop with places = (split-places split)
              for (from . to) in (tuatara.display:shown-ranges rows :buffer b)
              nconc (multiple-value-bind (lo hi) (places-index-range split from to)
                      (loop for i from lo below hi
                            for place = (aref places i)
                            unless (eq place (split-primary split))
                              collect (if offset
                                          (multiple-value-bind (s e) (place-bounds b place)
                                            (max s (min e (+ s offset))))
                                          (cursor-position b place)))))))))

(defun split-mode-line-place (editor window)
  "Where the real cursor is while the cursors stand in WINDOW's buffer, for its
mode line to show its line and column though a scroll took point elsewhere;
NIL otherwise. O(1)."
  (declare (ignore editor))
  (let ((split *split*))
    (and split (eq (split-phase split) :select) (eq (tuatara.display:window-buffer window) (split-buffer split))
         (split-primary split)
         (cursor-position (split-buffer split) (split-primary split)))))

(defun install-split (editor)
  "Bind the split's keys, and have EDITOR copy what is typed at its places and
show them, the mode line giving the real cursor's line and column; a buffer
is not saved while a split is written at there, and a split typed at ends
before its buffer is read again from its file, and before an undo or a redo."
  (add-highlight-function 'split-highlights :selections)
  (pushnew 'split-cursor-positions *other-cursor-functions*)
  (pushnew 'split-mode-line-place *mode-line-place-functions*)
  (pushnew 'split-save-refusal *save-refusals*)
  (pushnew 'split-before-reload *before-reload-functions*)
  (pushnew 'split-before-undo (editor-pre-command-functions editor))
  (pushnew 'split-sync (editor-post-command-functions editor)))
