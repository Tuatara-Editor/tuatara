;;;; lisp/selecting/cursors.lisp --- Cursors in a column, and commands run at every one of them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A split of cursors, a SPLIT (split.lisp), holds a place for each
;;;; cursor: where it is and what it selects. Motions and selections run once at
;;;; every cursor, each kept on its own line; deleting, copying and pasting are
;;;; one change at them all; typing is written at every cursor as at the places
;;;; of f.

(in-package #:tuatara.defaults)

;;; A cursor

(defun cursor-selecting-p (place)
  "True when the cursor of PLACE has a selection."
  (or (place-line place) (place-anchored place)))

(defun cursor-position (buffer place)
  "Where the cursor of PLACE in BUFFER is."
  (multiple-value-bind (s e) (place-bounds buffer place)
    (cond ((place-line place) (min e (+ s (place-offset place))))
          ((place-at-end place) e)
          (t s))))

(defun cursor-anchor (buffer place)
  "Where the selection of PLACE's cursor in BUFFER is anchored, or NIL."
  (when (place-anchored place)
    (multiple-value-bind (s e) (place-bounds buffer place)
      (if (place-at-end place) s e))))

(defun cursor-line-bounds (buffer place)
  "Two values: the start and end of the line of PLACE's cursor in BUFFER, its newline left out."
  (let ((p (cursor-position buffer place)))
    (values (tuatara.buffer:buffer-line-start buffer p) (tuatara.buffer:buffer-line-end buffer p))))

(defvar *cursor-selections-changed* 0
  "A count moved on each time a cursor comes to select something or lets it go
\(SET-CURSOR), so that what is worked out from whether the cursors select
\(CURSORS-SELECTING-P) is kept until it moves.")

(defvar *cursors-selecting-seen* (list nil nil nil)
  "What CURSORS-SELECTING-P found last: the places it looked over, the count of
selections changed then (*CURSOR-SELECTIONS-CHANGED*), and its answer.")

(defun cursors-selecting-p (split)
  "True when a cursor of SPLIT selects something: looked over again only once
the cursors are others, or one's selection has come or gone."
  (destructuring-bind (places count answer) *cursors-selecting-seen*
    (if (and (eq places (split-places split)) (eql count *cursor-selections-changed*))
        answer
        (let ((answer (and (some #'cursor-selecting-p (split-places split)) t)))
          (setf *cursors-selecting-seen* (list (split-places split) *cursor-selections-changed* answer))
          answer))))

(defun selection-of (buffer start end lines)
  "The selection from START to END of BUFFER as MAP-SELECTIONS gives it, a
list (START END KIND): with LINES the whole lines it touches (WHOLE-LINES),
else the text when there is any, else the place START alone."
  (cond (lines (multiple-value-bind (s e) (whole-lines buffer start end :visible t) (list s e :lines)))
        ((< start end) (list start end :text))
        (t (list start start :point))))

(defun map-selections (function &optional (buffer (current-buffer)))
  "Call FUNCTION with START, END and KIND for each selection in BUFFER, in the
order of the text: one for each cursor while there are cursors, those past
their limit held out of sight among them; else one for each row of a
rectangle (\\[rectangle-mark-mode]), as a block of cursors would select it,
its columns on that line, a row short of them left out; else the one
selection, or point when nothing is selected. KIND is :LINES for a selection
of whole lines (a line selection, at a cursor too), START at the start of its
first line and END after the line end of its last; :TEXT for selected text,
from START below END; :POINT for a cursor that selects nothing, START and END
both where it is. How many there were. Complexity: O(cursors log cursors),
each line past the limit a cursor; O(the rectangle's text) for a rectangle."
  (let ((selections '()))
    (if (split-here-p buffer)
        (let* ((split *split*) (virtual (split-virtual split)))
          (loop for place across (split-places split)
                do (multiple-value-bind (s e) (place-bounds buffer place)
                     (push (cond ((or (place-line place) (cursor-line-selection-p place))
                                  (selection-of buffer s e t))
                                 ((place-anchored place) (selection-of buffer s e nil))
                                 (t (let ((at (cursor-position buffer place))) (list at at :point))))
                           selections)))
          (when virtual
            (dolist (span (virtual-spans virtual buffer (virtual-now buffer (virtual-top virtual))
                                         (virtual-now buffer (virtual-bottom virtual))))
              (unless (virtual-held-p virtual split span)
                (push (list (car span) (car span) :point) selections))))
          (setf selections (stable-sort (nreverse selections) #'< :key #'first)))
        (let ((point (tuatara.buffer:buffer-point buffer)))
          (if (rectangle-live-p buffer)
              (setf selections (loop for (start end) in (region-rectangle-rows buffer)
                                     when (< start end) collect (list start end :text)))
              (push (if (tuatara.buffer:buffer-mark-active-p buffer)
                        (multiple-value-bind (s e) (tuatara.buffer:buffer-region buffer)
                          (selection-of buffer s e (line-selection-anchor buffer)))
                        (list point point :point))
                    selections))))
    (dolist (selection selections (length selections))
      (apply function selection))))

(defun drop-selections (&optional (buffer (current-buffer)))
  "End each selection MAP-SELECTIONS gives in BUFFER, as a command done with
them does: every cursor stays where it is and selects nothing, or without
cursors the one selection is dropped (DROP-SELECTION). Complexity:
O(cursors)."
  (when (split-here-p buffer)
    (loop for place across (split-places *split*)
          do (set-cursor buffer place (cursor-position buffer place) nil nil nil)))
  (drop-selection buffer))

(defun set-cursor (buffer place cursor anchor line memory)
  "Put PLACE's cursor at CURSOR in BUFFER, selecting from ANCHOR, or its whole
LINE, or nothing; MEMORY is what the selecting keys left there."
  (unless (eq (and (cursor-selecting-p place) t) (and (or line anchor) t))
    (incf *cursor-selections-changed*))
  (cond (line
         (let ((start (tuatara.buffer:buffer-line-start buffer cursor)))
           (move-place buffer place start (tuatara.buffer:buffer-line-end buffer cursor))
           (setf (place-offset place) (- cursor start))))
        (anchor (move-place buffer place (min cursor anchor) (max cursor anchor)))
        (t (move-place buffer place cursor cursor)))
  (setf (place-anchored place) (and anchor (not line) t)
        (place-at-end place) (and anchor (not line) (> cursor anchor))
        (place-line place) (and line t)
        (place-memory place) memory)
  place)

(defun cursor-state (buffer place)
  "PLACE's cursor in BUFFER as SET-CURSOR takes it back: (PLACE CURSOR ANCHOR LINE MEMORY)."
  (list place (cursor-position buffer place) (cursor-anchor buffer place) (place-line place) (place-memory place)))

(define-record (cursor-memory (:constructor make-cursor-memory (run line-anchor mark mark-ring goal named))
                              (:copier nil))
  "What each cursor keeps for itself from one command to the next, the
buffer's and the window's own while a command runs at it (TAKE-CURSOR-MEMORY)."
  (run nil :documentation "What the last command kept to go on from when it is run again (WITH-LAST-RUN).")
  (line-anchor nil :documentation "The anchor of a selection of whole lines, or NIL.")
  (mark nil :documentation "The anchor of the mark, active or not, or NIL.")
  (mark-ring nil :documentation "The mark ring.")
  (goal nil :documentation "The column vertical motions aim for (the window's goal column).")
  (named nil :documentation "What the last command named itself after what it
did there (EDITOR-THIS-COMMAND), as (COMMAND . NAME), when it did."))

(defun cursor-line-selection-p (place)
  "True when PLACE's cursor selects whole lines, as a line selection
\(SELECT-LINES) made or grown at it leaves them."
  (and (place-anchored place)
       (place-memory place)
       (cursor-memory-line-anchor (place-memory place))
       t))

(defun cursor-memory-now (buffer &optional command)
  "The CURSOR-MEMORY a cursor keeps once COMMAND has run at it, from BUFFER and
the current window."
  (let ((mark (tuatara.buffer:buffer-mark buffer)) (named (editor-this-command *editor*)))
    (make-cursor-memory (tuatara.buffer:buffer-local buffer 'command-run)
                        (line-selection-anchor buffer)
                        (and mark (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) mark :bias :before))
                        (mark-ring buffer)
                        (tuatara.display:window-goal-column (current-window))
                        (and command (not (eq command named)) (cons command named)))))

(defun take-cursor-memory (buffer memory)
  "Give BUFFER and the current window what a cursor kept, MEMORY, a
CURSOR-MEMORY, or NIL for a cursor that has kept nothing."
  (let ((mark (and memory (cursor-memory-mark memory))))
    (setf (tuatara.buffer:buffer-local buffer 'command-run) (and memory (cursor-memory-run memory))
          (tuatara.buffer:buffer-local buffer 'line-selection-anchor) (and memory (cursor-memory-line-anchor memory))
          (tuatara.buffer:buffer-local buffer 'mark-ring) (and memory (cursor-memory-mark-ring memory))
          (tuatara.display:window-goal-column (current-window)) (and memory (cursor-memory-goal memory))
          (tuatara.buffer:buffer-mark buffer)
          (and mark (tuatara.text:anchor-position mark (tuatara.buffer:buffer-version buffer))))))

(defun command-last-at (split place)
  "The command SPLIT's cursors ran last, as it named itself at PLACE's cursor."
  (let ((named (and (place-memory place) (cursor-memory-named (place-memory place)))) (last (split-last split)))
    (if (and named (eq (car named) last)) (cdr named) last)))

(defun memory-without-selection (memory)
  "A cursor's MEMORY, or NIL, once it selects nothing: a line selection's anchor let go."
  (if (and memory (cursor-memory-line-anchor memory))
      (let ((memory (copy-structure memory)))
        (setf (cursor-memory-line-anchor memory) nil)
        memory)
      memory))

(defun cursors-meet-p (buffer place other)
  "True when the cursors of PLACE and OTHER in BUFFER meet: they are at the same
position, or what they select touches or overlaps (TUATARA.TEXT:RANGES-MEET-P)."
  (multiple-value-bind (start end) (place-bounds buffer place)
    (multiple-value-bind (other-start other-end) (place-bounds buffer other)
      (tuatara.text:ranges-meet-p start end other-start other-end))))

(defun join-cursor (split kept other)
  "Make the cursors of KEPT and OTHER in SPLIT, which meet, the one cursor of
KEPT: it selects what the two selected together, as OTHER selected when KEPT
selected nothing, and is the real cursor when OTHER was."
  (let ((b (split-buffer split)))
    (multiple-value-bind (start end) (place-bounds b kept)
      (multiple-value-bind (other-start other-end) (place-bounds b other)
        (let ((low (min start other-start)) (high (max end other-end)))
          (cond ((not (cursor-selecting-p kept))
                 (copy-cursor-flags other kept)
                 (setf (place-memory kept) (place-memory other)))
                ;; a selected line joined by a selection that leaves the line is a selection
                ((and (place-line kept) (or (< low start) (> high end)))
                 (setf (place-line kept) nil (place-anchored kept) t (place-at-end kept) t)))
          (move-place b kept low high))))
    (when (eq other (split-primary split)) (setf (split-primary split) kept))))

(defun settle-cursors (split)
  "Fit SPLIT's cursors after they moved: each place fitted to what its cursor
selects, the cursors in order, those that meet made one (CURSORS-MEET-P, the
first kept, selecting what they selected together), point at the real one.
Nothing is made anew while the cursors keep their order and none meet.
O(cursors)."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          do (cond ((place-line place)
                    (set-cursor b place (cursor-position b place) nil t (place-memory place)))
                   ((not (place-anchored place))
                    (let ((s (place-bounds b place))) (move-place b place s s)))))
    (unless (loop for place across (split-places split)
                  for start = (place-bounds b place)
                  for before = nil then after
                  for after = start
                  always (or (null before) (<= before after)))
      (setf (split-places split)
            (stable-sort (copy-seq (split-places split)) #'< :key (lambda (place) (values (place-bounds b place))))))
    (let ((places (split-places split)))
      ;; in order of their starts, some cursors meet only where two neighbours do
      (when (loop for i from 1 below (length places)
                  thereis (cursors-meet-p b (aref places (1- i)) (aref places i)))
        (let ((kept (list (aref places 0))))
          (loop for i from 1 below (length places)
                for place = (aref places i)
                do (if (cursors-meet-p b (first kept) place)
                       (join-cursor split (first kept) place)
                       (push place kept)))
          (setf (split-places split) (coerce (nreverse kept) 'simple-vector)))))
    (unless (find (split-primary split) (split-places split))
      (setf (split-primary split) (aref (split-places split) 0)))
    (goto (cursor-position b (split-primary split)))
    (setf (split-text split)
          (if (cursor-selecting-p (split-primary split)) (place-text b (split-primary split)) ""))))

(defun cursor-line-leads (split)
  "A list as long as SPLIT's cursors, in their order: true where a cursor is
the first on its line, for what is done once a line. O(cursors)."
  (let ((b (split-buffer split)) (line nil))
    (loop for place across (split-places split)
          for this = (tuatara.buffer:buffer-line-start b (cursor-position b place))
          collect (prog1 (not (eql this line)) (setf line this)))))

(defun line-leading-places (split)
  "The places of SPLIT's cursors that are the first on their line, a vector in order."
  (coerce (loop for place across (split-places split)
                for lead in (cursor-line-leads split)
                when lead collect place)
          'simple-vector))

(defun cursor-reach (buffer places i)
  "Two values: how far the cursor at I in PLACES, a split's cursors in BUFFER
in order, may reach on its line without coming into another cursor's part.
From the end of the cursor before it on the line, or the line's start, to the
start of the one after it, or the line's end. O(1)."
  (multiple-value-bind (start end) (cursor-line-bounds buffer (aref places i))
    (values (if (plusp i) (max start (nth-value 1 (place-bounds buffer (aref places (1- i))))) start)
            (if (< (1+ i) (length places)) (min end (values (place-bounds buffer (aref places (1+ i))))) end))))

(defun deselect-cursors (split)
  "Let go of every cursor's selection, keeping the cursors."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          do (set-cursor b place (cursor-position b place) nil nil nil))
    (setf (tuatara.buffer:buffer-local b 'linear-selection) nil)
    (settle-cursors split)))

(defun adopt-cursor-places (split)
  "Put every cursor of SPLIT back on its place after the places moved: a
selection keeps its direction, and an empty place is its cursor."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          do (multiple-value-bind (s e) (place-bounds b place)
               (if (= s e)
                   (set-cursor b place s nil nil nil)
                   (let ((back (and (place-anchored place) (not (place-at-end place)))))
                     (set-cursor b place (if back s e) (if back e s) nil nil)))))
    (settle-cursors split)))

(defun resume-cursors (split)
  "Take a split of cursors back to its cursors once the typing at them is
over: each as far into its place as point is into its own, the marks they
kept while typed at let go."
  (let* ((b (split-buffer split))
         (primary (split-primary split))
         (offset (- (tuatara.buffer:buffer-point b) (place-bounds b primary))))
    (drop-cursor-marks split)
    (loop for place across (split-places split)
          do (multiple-value-bind (s e) (place-bounds b place)
               (set-cursor b place (max s (min e (+ s offset))) nil nil
                           (memory-without-selection (place-memory place)))))
    (setf (split-running split) nil (split-last split) nil)
    (arm-split split (if (split-virtual split) *virtual-cursor-keymap* *cursor-keymap*))
    ;; armed after the command's keys were weighed: the next key is weighed as ever
    (setf (editor-transient-fresh *editor*) nil)
    (settle-cursors split)
    (virtual-resume split)
    (echo "~a" (split-hint split))))

;;; What the cursors say, and how they answer a verb

(defun split-hint-mood (split)
  "What, besides its phase and cursors, the echo area's words for SPLIT depend
on (SPLIT-HINT): :RUNNING in a mark run, :SELECTING when a cursor selects
something, else :CURSORS."
  (cond ((split-running split) :running)
        ((and (eq (split-phase split) :select) (not (split-virtual split)) (cursors-selecting-p split)) :selecting)
        (t :cursors)))

(defun split-hint-text (split kept mood)
  "What the echo area says while the cursors of SPLIT last: what typing writes
at, the cursors out of sight still to be written when KEPT, or the keys they
answer now, MOOD as SPLIT-HINT-MOOD gave it."
  (cond ((eq (split-phase split) :edit)
         (split-edit-hint split kept "back to the cursors"))
        ((split-virtual split)
         (format-with-keys nil "Split: ~a, those out of sight written in the background; ~
\\<*tuatara-normal-keymap*>\\[backward-char] \\[forward-char] \\[beginning-of-line] \\[end-of-line] move all; ~
\\<*virtual-cursor-keymap*>\\[cursors-insert] \\[cursors-append] \\[cursors-insert-line] \\[cursors-append-line] ~
\\[cursors-change] \\[cursors-delete], \\[cursors-quit]"
                           (split-places-phrase split)))
        ((eq mood :running)
         (format-with-keys nil "Split: ~a, mark run; ~
\\<*mark-run-keymap*>\\[select-word] \\[select-symbol] \\[select-word-backward] \\[select-symbol-backward] ~
\\[select-sentence] \\[select-sentence-backward] grow, \\[backward-char] \\[forward-char] ~
\\[mark-run-line-start] \\[mark-run-line-end] \\[mark-run-exchange] adjust, \\[repeat] again, ~
\\[mark-run-step-back] \\[mark-run-step-forward] step, \\[mark-run-cancel] or \\<*cursor-keymap*>\\[cursors-quit] ends"
                           (places-phrase (length (split-places split)))))
        (t
         (format-with-keys nil "Split: ~a~:[~; selecting~]~a; ~
\\<*cursor-keymap*>\\[add-cursor-below] \\[add-cursor-above] add, \\[drop-last-cursor] drop, ~
\\[align-cursors] line up, \\[cursors-select] \\[cursors-select-lines] \\`m' \\[cursors-run-toggle] select, ~
\\[cursors-insert] \\[cursors-append] \\[cursors-insert-line] \\[cursors-append-line] ~
\\[cursors-open-below] \\[cursors-open-above] \\[cursors-change] \\[cursors-delete] ~
\\[cursors-copy] \\[cursors-yank] \\[cursors-kill-line], \\[jump-to-match] \\[split-selection] find, \\[cursors-quit]"
                           (places-phrase (length (split-places split))) (eq mood :selecting)
                           (hidden-left-words (split-hidden split))))))

(defun split-edit-primary (split)
  "Make SPLIT ready for the typing a verb starts, noting whether its cursors
agree, every one holding the same text, and return the real cursor, where the
typing starts."
  (setf (split-agree split) (places-agree-p (split-buffer split) (split-places split)))
  (split-primary split))

(defun wrap-targets (split)
  "The cursors of SPLIT a wrap acts on, in order, each as (PLACE START END),
what it wraps: what the cursor selects, or the character under a cursor
selecting nothing. A cursor at its line's end selecting nothing, and one
holding an empty selection, an empty match, have none."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          for (s e) = (multiple-value-list (place-bounds b place))
          if (< s e)
            collect (list place s e)
          else if (and (not (cursor-selecting-p place)) (< s (tuatara.buffer:buffer-line-end b s)))
                 collect (list place s (tuatara.buffer:buffer-forward-char b s 1)))))

(define-command cursors-quit ()
  "End the cursors, keeping what they changed. In a mark run, or with a cursor
selecting, let go of the selections and keep the cursors: a second press ends
them."
  (let ((split *split*))
    (cond ((null split))
          ((or (split-running split) (some #'cursor-selecting-p (split-places split)))
           (when (split-running split) (end-cursors-run split))
           (deselect-cursors split))
          (t (dissolve-split)))))

(defun let-cursors-go (buffer)
  "End the cursors in BUFFER, when there are any, as \\[cursors-quit] pressed
twice does: their selections let go first, then the cursors, the real one
left as point, selecting nothing."
  (when (split-here-p buffer)
    (deselect-cursors *split*)
    (dissolve-split)
    (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)))

(defun ready-new-places (split places)
  "Give each of PLACES, just held by SPLIT as they came into sight, its
cursor, at its start, selecting nothing."
  (let ((b (split-buffer split)))
    (dolist (place places)
      (set-cursor b place (place-bounds b place) nil nil nil))))

;;; Making cursors

(defvar *cursor-keymap* (make-keymap :name "cursors")
  "The keys a split of cursors answers, made from NORMAL state's as it starts.")

(defvar *cursor-run-keymap* (make-keymap :name "cursors' mark run")
  "The keys of a mark run at the cursors, before the cursors' own.")

(defun refuse-cursors (n)
  "Refuse N cursors, more than there may be (PLACE-LIMIT), saying why."
  (multiple-value-bind (limit why) (place-limit)
    (if (eq why :memory)
        (refuse "~:d cursors would be more than the memory has room for (~:d)" n limit)
        (refuse "~:d cursors would pass *cursors-limit* (~:d)" n limit))))

(defun cursors-in-sight-p (n)
  "True when only those in sight of N cursors are to be made, past the most
there may be (PAST-LIMIT-CHOICE, which may ask)."
  (eq (past-limit-choice n t) :in-sight))

(defun start-cursors (column &key did)
  "A split of cursors with one cursor, at point; new ones go to COLUMN. DID,
when given, is what its verb did already, for the report as it ends
\(SPLIT-DID)."
  (let* ((b (current-buffer))
         (split (begin-cursor-split b column))
         (first (make-place b (point) (point))))
    (setf (split-places split) (vector first)
          (split-primary split) first
          *split* split)
    (when did (setf (split-did split) did))
    (arm-split split *cursor-keymap*)
    split))

(defun copy-cursor-flags (from to)
  "Give the place TO the cursor of the place FROM, where it stands aside: which
end point is at, whether it selects, a whole line, and its offset. Returns TO."
  (setf (place-at-end to) (place-at-end from)
        (place-anchored to) (place-anchored from)
        (place-line to) (place-line from)
        (place-offset to) (place-offset from))
  to)

(defun same-cursor-flags-p (place other)
  "True when the places PLACE and OTHER have the same cursor flags, those
COPY-CURSOR-FLAGS copies."
  (and (eq (place-at-end place) (place-at-end other))
       (eq (place-anchored place) (place-anchored other))
       (eq (place-line place) (place-line other))
       (eql (place-offset place) (place-offset other))))

(defun copy-place (buffer place)
  "A place of BUFFER of its own where PLACE is now, its cursor as PLACE's:
where it stands, what it selects and how."
  (refill-place buffer (make-place buffer 0 0) place))

(defun place-as-copy-p (buffer place copy)
  "True when the cursor of PLACE in BUFFER stands where that of COPY, made by
COPY-PLACE or REFILL-PLACE, does, selecting the same."
  (multiple-value-bind (s e) (place-bounds buffer place)
    (multiple-value-bind (cs ce) (place-bounds buffer copy)
      (and (= s cs) (= e ce) (same-cursor-flags-p place copy)))))

(defun refill-place (buffer copy place)
  "Make COPY, a place of BUFFER made by COPY-PLACE, a copy of PLACE as it is
now, making nothing anew."
  (multiple-value-bind (start end) (place-bounds buffer place)
    (move-place buffer copy start end)
    (copy-cursor-flags place copy)))

(defun formation-of (split entry)
  "ENTRY, a CURSORS-PLACE kept from before or NIL, made what the cursors of
SPLIT are now: its places refilled when it has as many, else a new one."
  (let* ((b (split-buffer split)) (live (split-places split))
         (places (if (and entry (= (length (cursors-place-places entry)) (length live)))
                     (let ((kept (cursors-place-places entry)))
                       (dotimes (i (length live) kept)
                         (refill-place b (aref kept i) (aref live i))))
                     (map 'simple-vector (lambda (place) (copy-place b place)) live)))
         (primary (aref places (or (position (split-primary split) live) 0))))
    (if (and entry (eq places (cursors-place-places entry)))
        (progn (setf (cursors-place-primary entry) primary
                     (cursors-place-column entry) (split-column split))
               entry)
        (make-cursors-place places primary (split-column split)))))

(defun track-cursors (buffer command)
  "After COMMAND, when the cursors of the split in BUFFER moved during it and
the text did not change, keep the formation they left as the newest entry of
BUFFER's position ring (a CURSORS-PLACE), for \\[jump-back] to bring back one
movement at a time, as point's previous place is kept when it moves; what
they are now is then noted for the next command. While they stand still,
nothing is made; after an edit or a \\[jump-back], what they are now is
noted in the places already kept. O(N) for N cursors. True while a split is
in BUFFER."
  (let ((split *split*) (trail (tuatara.buffer:buffer-local buffer 'cursors-trail)))
    (cond ((not (and split (eq (split-buffer split) buffer)))
           (when trail (setf (tuatara.buffer:buffer-local buffer 'cursors-trail) nil))
           nil)
          ((not (and trail (eq (first trail) split)
                     (= (length (cursors-place-places (third trail))) (length (split-places split)))))
           ;; new cursors, or as many no longer: nothing they left to go back to
           (setf (tuatara.buffer:buffer-local buffer 'cursors-trail)
                 (list split (tuatara.buffer:buffer-version buffer) (formation-of split nil)))
           t)
          ((loop with b = buffer
                 for place across (split-places split)
                 for copy across (cursors-place-places (third trail))
                 always (place-as-copy-p b place copy))
           t)
          ((and (eql (second trail) (tuatara.buffer:buffer-version buffer)) (not (eq command 'jump-back)))
           (let ((past (push-position buffer (third trail))))
             (setf (third trail) (formation-of split (and (cursors-place-p past) past))))
           t)
          (t (setf (second trail) (tuatara.buffer:buffer-version buffer))
             (formation-of split (third trail))
             t))))

(defun bring-back-cursors (buffer entry words)
  "Make the cursors ENTRY keeps, a CURSORS-PLACE of BUFFER's position ring, the
cursors in force again, each with its selection, wherever the edits since have
moved them, those that now meet made one (SETTLE-CURSORS), point at the real
one, in NORMAL state; said with WORDS, which name the position."
  ;; the cursors left are not kept, as a jump back keeps no point it leaves
  (when *split* (dissolve-split :quiet t :keep nil))
  (let* ((split (begin-cursor-split buffer (cursors-place-column entry)))
         (kept (cursors-place-places entry))
         ;; places of their own, so that the entry stays as the cursors ended however these move
         (places (map 'simple-vector (lambda (place) (copy-place buffer place)) kept)))
    (setf (split-places split) places
          (split-primary split) (aref places (or (position (cursors-place-primary entry) kept) 0))
          *split* split)
    (arm-split split *cursor-keymap*)
    (settle-cursors split)
    (when (and *modal-editing* (not (eq (modal-state buffer) :normal)))
      (set-modal-state :normal buffer))
    (message "~a back, ~a" (string-capitalize (split-places-phrase split) :end 1) words)))

;;; Cursors a motion finds nothing at

(defun formation-of-states (split states)
  "The cursors of SPLIT as STATES had them, each as CURSOR-STATE gives it, the
text unchanged since, as a CURSORS-PLACE of places of its own. O(cursors)."
  (let* ((b (split-buffer split))
         (places (map 'simple-vector
                      (lambda (state)
                        (destructuring-bind (place cursor anchor line memory) state
                          (declare (ignore place))
                          (set-cursor b (make-place b cursor cursor) cursor anchor line memory)))
                      states))
         (primary (or (position (split-primary split) states :key #'first) 0)))
    (make-cursors-place places (aref places primary) (split-column split))))

(defun drop-cursors (split dropped states words)
  "Drop the cursors of SPLIT at the places DROPPED, where a motion found
nothing, keeping STATES, the cursors as they stood before it (CURSOR-STATE),
for \\[cursors-bring-back] and as the newest place of the position ring for
\\[jump-back]; settle the others and say, after WORDS (the motion's keys), how
many moved and how many were dropped. As a motion that found nothing, it
stops recorded keys being played (NOTE-COMMAND-FAILED). O(cursors)."
  (let* ((b (split-buffer split))
         (all (length (split-places split)))
         (before (formation-of-states split states))
         (gone (let ((set (make-hash-table :test 'eq)))
                 (dolist (place dropped set) (setf (gethash place set) t))))
         (gone-p (lambda (place) (gethash place gone))))
    ;; fewer cursors after: TRACK-CURSORS keeps nothing of them, so the formation they left is kept here
    (push-position b before)
    (setf (tuatara.buffer:buffer-local b 'cursors-before-drop) before
          (split-places split) (remove-if gone-p (split-places split))
          (split-order split) (remove-if gone-p (split-order split)))
    (settle-cursors split)
    (note-command-failed)
    (message "~a: ~:d of ~a moved, ~:d without a match dropped"
             words (- all (length dropped)) (places-phrase all) (length dropped))))

(define-command cursors-bring-back (:cursors :once)
  "Bring back the cursors as they stood before the last motion that dropped
some for finding nothing there (\\<normal>\\[jump-to-match] with no match on a
cursor's line), each with its selection, wherever the edits since have moved
them, in place of the cursors there are now. Nothing in the text changes."
  (let* ((b (current-buffer)) (entry (tuatara.buffer:buffer-local b 'cursors-before-drop)))
    (if entry
        (bring-back-cursors b entry "as before the last motion dropped some")
        (message "No cursors were dropped here"))))

(defun begin-cursor-split (buffer column)
  "A new split of cursors in BUFFER whose new cursors go to COLUMN, its keys
made from those NORMAL state has now (BEGIN-SPLIT)."
  (prog1 (begin-split (make-split buffer column))
    (build-cursor-keymaps)))

(defun add-cursors (split spots)
  "Add a cursor to SPLIT at each of SPOTS, noting them for
\\<*cursor-keymap*>\\[drop-last-cursor]."
  (let* ((b (split-buffer split))
         (added (mapcar (lambda (spot) (make-place b spot spot)) spots)))
    (setf (split-places split) (concatenate 'simple-vector (split-places split) added)
          (split-order split) (append (reverse added) (split-order split)))
    (settle-cursors split)
    (message "~a" (split-hint split))))

(defun cursor-spots (buffer from column n above)
  "The N positions at COLUMN on the screen on the lines after FROM's, or
before it when ABOVE, nearest first
\(TUATARA.DISPLAY:BUFFER-MOVE-TO-SCREEN-COLUMN, as moving a line down finds
them); a shorter line gives its end. The lines are those a window shows: the
text a fold hides is passed over with the line whose end it hides, and a
narrowed buffer has none outside the part shown. Refuses when there are not N
lines that way; the empty line after the last newline is not one, nor is the
line that starts where the part shown ends."
  (multiple-value-bind (low high) (tuatara.buffer:buffer-bounds buffer)
    (let ((line (tuatara.display:visible-line-start buffer from))
          (way (if above "above" "below"))
          (spots '()))
      (dotimes (i n (nreverse spots))
        (let ((next (if above
                        (and (> line low)
                             (tuatara.display:visible-line-start buffer
                                                                 (tuatara.buffer:buffer-forward-char buffer line -1)))
                        (let ((end (tuatara.display:visible-line-end buffer line)))
                          (and (< end high) (tuatara.buffer:buffer-forward-char buffer end))))))
          (when (and next (not above) (>= next high)) (setf next nil))
          (unless next
            (if spots
                (refuse "Only ~d line~:p ~a" (length spots) way)
                (refuse "No line ~a" way)))
          (setf line next)
          (push (tuatara.buffer:within-narrowing
                 buffer (tuatara.display:buffer-move-to-screen-column buffer line column))
                spots))))))

(defun span-lines (buffer start end cap)
  "Two values: how many lines of BUFFER start from START, a line start, below
END, a line start or the text's end; and true when that is the exact count.
While the lines of a large file are still being counted, they are read here,
and the reading stops once there are more than CAP: the count is then more
than CAP, not exact."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (tail (if (and (> end start) (not (tuatara.text:rope-line-start-p rope end))) 1 0)))
    (if (tuatara.text:rope-indexed-p rope)
        (values (+ (- (tuatara.text:byte->line rope end) (tuatara.text:byte->line rope start)) tail) t)
        (let ((lines 0) (pos start))
          (loop while (and (< pos end) (<= lines cap))
                do (let ((to (min end (+ pos 65536))))
                     (incf lines (tuatara.text:rope-count-newlines rope pos to))
                     (setf pos to)))
          (values (+ lines tail) (>= pos end))))))

(defun line-spots (buffer start end column here rows)
  "Where a cursor goes on each of the ROWS lines of BUFFER from START, a line
start, below END, but the line starting at HERE: at COLUMN on the screen
\(TUATARA.DISPLAY:BUFFER-MOVE-TO-SCREEN-COLUMN), or at the line's end where it
is shorter; top first. The lines are read a block at a time, or, when they are
long, each found by its number."
  (let ((rope (tuatara.buffer:buffer-text buffer)))
    (if (and (tuatara.text:rope-indexed-p rope) (> (- end start) (* 4096 (max 1 rows))))
        (loop with first = (tuatara.text:byte->line rope start)
              for i from 0 below rows
              for line = (tuatara.text:line->byte rope (+ first i))
              unless (= line here) collect (tuatara.display:buffer-move-to-screen-column buffer line column))
        (let ((spots '()))
          (apply #'tuatara.text:map-line-slices
                 (lambda (line s e start-column end-column line-end)
                   (declare (ignore s start-column end-column line-end))
                   (unless (= line here) (push e spots)))
                 rope start end column column (tuatara.display:buffer-slice-keys buffer))
          (nreverse spots)))))

(defun shown-line-starts (buffer start end cap)
  "The starts of the lines a window shows of BUFFER from START, a line start,
below END, top first: the lines a fold or a search filter hides are passed
over with the line before them. No more than CAP + 1 are read. Two values:
the starts, and true when they are all there are."
  (let ((size (tuatara.buffer:buffer-size buffer)) (line start) (count 0) (starts '()))
    (loop while (and (< line end) (<= count cap))
          do (push line starts)
             (incf count)
             (let ((line-end (tuatara.display:visible-line-end buffer line)))
               (setf line (if (< line-end size) (tuatara.buffer:buffer-forward-char buffer line-end) end))))
    (values (nreverse starts) (>= line end))))

(defun cursors-on-selected-lines (buffer)
  "With more than one line selected in BUFFER, put a cursor on every one of
them a window shows (SELECTED-LINES; a line selection or a rectangle takes the
line its end is at the start of), at point's column (at each line's start for
a visual-line selection), the real one on point's line (CURSORS-ON-LINES).
NIL, doing nothing, when no more than a line is selected."
  (multiple-value-bind (start end)
      (selected-lines buffer :columns (or (line-selection-anchor buffer) (rectangle-live-p buffer)))
    (and start
         (cursors-on-lines buffer (list (list start end))
                           (if (line-selection-anchor buffer) 0 (tuatara.display:buffer-screen-column buffer (point)))
                           (point-line buffer)))))

(defun cursors-on-lines (buffer runs column here)
  "Put a cursor on every line a window shows of RUNS in BUFFER, a list of
\(START END) top first and apart, each START a line start and each run taking
the lines that start before its END: at COLUMN on the screen, or at a shorter
line's end, the real one on the line starting at HERE when that is one of
them, else on the first. The lines a fold or a search filter hides get none.
Past the most cursors there may be (PLACE-LIMIT), those in sight of one run
stand and the others are written in the background once a verb is done
\(HOLD-VIRTUAL-CURSORS), or all of them are put when the question past the
limit is answered yes (PAST-LIMIT-CHOICE); over several runs nothing is put
then. The lines are counted before a cursor is made. NIL, doing nothing, when
there are no more than one."
  (let ((cap (place-count-cap))
        (start (first (first runs)))
        (end (second (first (last runs))))
        (starts nil))
    (multiple-value-bind (rows exact)
        (if (or (rest runs) (tuatara.buffer:buffer-local buffer :folds) (tuatara.display:hidden-bounds buffer))
            (let ((all t) (count 0) (gathered '()))
              (dolist (run runs)
                (if (> count cap)
                    (setf all nil)
                    (multiple-value-bind (shown every)
                        (shown-line-starts buffer (first run) (second run) (- cap count))
                      (incf count (length shown))
                      (push shown gathered)
                      (unless every (setf all nil)))))
              (setf starts (reduce #'append (nreverse gathered) :from-end t))
              (values count all))
            (span-lines buffer start end cap))
      (when (> rows 1)
        (unless (if starts (member here starts) (and (<= start here) (< here end)))
          (setf here (if starts (first starts) start)))
        (cond ((eq (past-limit-choice rows exact) :all)
               (line-cursors buffer start end column here rows starts))
              ((rest runs)
               (message "No more than ~:d cursors may be put over lines apart" (place-limit)))
              (t
               (message "~a" (hold-virtual-cursors buffer start end column here rows exact :shown (and starts t)))))
        t))))

(defun cursors-on-lines-they-select (split)
  "When a cursor of SPLIT selects more than one line, or several cursors each
select their whole line, end the cursors and put one on every line they
selected (CURSORS-ON-LINES): at each line's start when they select whole
lines, else at the real cursor's column. NIL, leaving the cursors as they are,
otherwise."
  (let* ((b (split-buffer split))
         (selecting (remove-if-not #'cursor-selecting-p (coerce (split-places split) 'list)))
         (runs (let ((spans (sort (mapcar (lambda (place)
                                            (multiple-value-bind (s e) (place-bounds b place)
                                              (list (tuatara.buffer:buffer-line-start b s) e)))
                                          selecting)
                                  #'< :key #'first))
                     (merged '()))
                 (dolist (span spans (nreverse merged))
                   (if (and merged (<= (first span) (second (first merged))))
                       (setf (second (first merged)) (max (second span) (second (first merged))))
                       (push span merged))))))
    (when (or (some (lambda (run) (> (span-lines b (first run) (second run) 2) 1)) runs)
              (and (rest runs) (every #'place-line selecting)))
      (let* ((real (cursor-position b (split-primary split)))
             (column (if (tuatara.buffer:buffer-local b 'linear-selection)
                         (tuatara.display:buffer-screen-column b real)
                         0))
             (here (tuatara.buffer:buffer-line-start b real)))
        (let-cursors-go b)
        (cursors-on-lines b runs column here)))))

(defun point-line (buffer)
  "The start of the line point is on in BUFFER, the line before when point is
on the empty line after the last newline."
  (let ((p (tuatara.buffer:buffer-point buffer)) (size (tuatara.buffer:buffer-size buffer)))
    (tuatara.buffer:buffer-line-start
     buffer (if (and (= p size) (plusp p) (= p (tuatara.buffer:buffer-line-start buffer p)))
                (tuatara.buffer:buffer-forward-char buffer p -1)
                p))))

(defun line-cursors (buffer start end column here rows &optional starts)
  "Put a cursor on each of the ROWS lines of BUFFER from START, a line start,
below END, or on the lines starting at STARTS when given, at COLUMN on the
screen or at a shorter line's end, the real one on the line starting at HERE."
  (let ((spots (if starts
                   (loop for line in starts
                         unless (= line here) collect (tuatara.display:buffer-move-to-screen-column buffer line column))
                   (line-spots buffer start end column here rows))))
    (goto (tuatara.display:buffer-move-to-screen-column buffer here column))
    (add-cursors (start-cursors column) spots)))

(defun cursors-here ()
  "The split of cursors in force in this buffer, or NIL."
  (and (split-here-p) *split*))

(defun live-cursors ()
  "The split of cursors in force in this buffer; refuses when there is none."
  (or (cursors-here) (refuse "No cursors here")))

(defun cursors-over-selected-lines ()
  "Put a cursor on every line selected in this buffer: the lines the cursors
select when there are cursors (CURSORS-ON-LINES-THEY-SELECT), else point's
\(CURSORS-ON-SELECTED-LINES). NIL, doing nothing, when no more than a line is
selected."
  (let ((split (cursors-here)))
    (if split (cursors-on-lines-they-select split) (cursors-on-selected-lines (current-buffer)))))

(define-command add-cursor-below ()
  "Add a cursor on the line below, at the same column. The first press makes
cursors of point and the line below, each one after adds one below the last,
and a count adds that many (negative, above). A shorter line gets its cursor
at its end. With lines selected (\\<normal>\\[select-lines],
\\[start-selection], or a rectangle), a press puts a cursor on every one of
them instead: at each line's start for \\[select-lines], else at point's
column. When the cursors select lines, it ends them and puts one on every line
they selected. Every cursor then does what the real one does: it moves,
selects, types, deletes, copies and pastes on the keys below, a delimiter
wraps, and any other key ends the cursors and does its own job. A cursor never
leaves its line. Cursors may share a line, and become one only when they meet:
at one place, or with selections that touch or overlap. In a narrowed buffer
only the lines of the part shown take cursors.
\\{*cursor-keymap*}
Past *CURSORS-LIMIT* (or what the memory has room for), the cursors in sight
stand, and the others are written in the background as each verb is done at
those; only these keys work then, the motions moving every cursor alike:
\\{*virtual-cursor-keymap*}"
  (let ((count (prefix-argument)))
    (unless (cursors-over-selected-lines)
      (add-cursors-beside (max 1 (abs (or count 1))) (and count (minusp count))))))

(defun add-cursors-beside (n above)
  "Add N cursors below the last, or above the first with ABOVE, at the
cursors' column, from point's line when there are no cursors yet; past the
most there may be, those in sight (COUNTED-CURSORS-IN-SIGHT)."
  (let* ((b (current-buffer))
         (split (cursors-here))
         (column (if split (split-column split) (tuatara.display:buffer-screen-column b (point)))))
    ;; counted before a line is looked at
    (if (cursors-in-sight-p (+ n (if split (length (split-places split)) 1)))
        (counted-cursors-in-sight b split n above)
        (let* ((places (and split (split-places split)))
               (from (if split
                         (cursor-position b (aref places (if above 0 (1- (length places)))))
                         (point))))
          ;; the lines found before a cursor is made: with none that way, nothing is begun
          (let ((spots (cursor-spots b from column n above)))
            (add-cursors (or split (start-cursors column)) spots))))))

(defun counted-cursors-in-sight (buffer split n above)
  "Past the most cursors there may be (PLACE-LIMIT), the N cursors a count
asks for go below the last of SPLIT's cursors, or above the first with ABOVE,
or below or above point's line with no cursors yet. They are held as the
cursors of selected lines are (HOLD-VIRTUAL-CURSORS), those in sight standing
and the others written in the background once a verb is done, SPLIT's cursors
taken in. Refused when there are not N lines that way, the empty line after
the last newline not one, and when SPLIT's cursors do not stand alone on lines
one after another. The lines are those of the part of BUFFER shown when it is
narrowed. Counts BUFFER's lines first, as goto-line does."
  (let* ((places (and split (sort (copy-seq (split-places split)) #'< :key (lambda (p) (cursor-position buffer p)))))
         (lines (and split (map 'list (lambda (p)
                                        (tuatara.buffer:buffer-line-number buffer (cursor-position buffer p))) places)))
         (total (+ n (if split (length places) 1))))
    (when (and split (not (and (every (lambda (p) (multiple-value-bind (s e) (place-bounds buffer p) (= s e))) places)
                               (loop for (a b) on lines while b always (= b (1+ a))))))
      (refuse-cursors total))
    (let* ((rope (tuatara.buffer:buffer-text buffer))
           (low (tuatara.buffer:buffer-start buffer))
           (size (tuatara.buffer:buffer-end buffer))
           (here (tuatara.buffer:buffer-line-start
                  buffer (if split (cursor-position buffer (split-primary split)) (point-line buffer))))
           (top (if split (first lines) (tuatara.buffer:buffer-line-number buffer here)))
           (bottom (if split (car (last lines)) top))
           (final (tuatara.buffer:buffer-line-number
                   buffer (if (and (> size low) (= (tuatara.text:rope-octet rope (1- size)) 10)) (1- size) size)))
           (room (if above (- top (tuatara.buffer:buffer-line-number buffer low)) (- final bottom))))
      (when (< room n)
        (if (plusp room)
            (refuse "Only ~:d line~:p ~a" room (if above "above" "below"))
            (refuse "No line ~a" (if above "above" "below"))))
      (let* ((from (if above (- top n) top))
             (to (if above bottom (+ bottom n)))
             (start (tuatara.buffer:buffer-goto-line buffer from))
             (end (if (< to (tuatara.text:rope-lines rope))
                      (min size (tuatara.buffer:buffer-goto-line buffer (1+ to)))
                      size)))
        (message "~a" (hold-virtual-cursors buffer start end
                                            (if split
                                                (split-column split)
                                                (tuatara.display:buffer-screen-column buffer (point)))
                                            here (1+ (- to from)) t))))))

(define-command add-cursor-above ()
  "Add a cursor on the line above, at the same column: the first press makes
cursors of point and the line above, each one after adds one above the
first, and a count adds that many (negative, below). With lines selected, by
point or by the cursors, a press puts a cursor on every one of them, as
\\<normal>\\[add-cursor-below] does. Cursors may share a line, and become one
only when they meet. See add-cursor-below."
  (let ((count (prefix-argument)))
    (cond ((cursors-over-selected-lines))
          ((and count (minusp count))
           (set-prefix *editor* (- count) (and (prefix-count) t))
           (add-cursor-below))
          (t (add-cursors-beside (max 1 (or count 1)) t)))))

(define-command drop-last-cursor ()
  "Take back the cursor added last, keeping the others; the real cursor is
never taken back, and \\<*cursor-keymap*>\\[cursors-quit] ends the cursors."
  (let* ((split (live-cursors))
         (standing (let ((set (make-hash-table :test 'eq)))
                     (loop for place across (split-places split) do (setf (gethash place set) t))
                     set))
         (candidates (remove-if-not (lambda (place)
                                      (and (gethash place standing) (not (eq place (split-primary split)))))
                                    (split-order split)))
         (place (or (first candidates)
                    (find-if (lambda (place) (not (eq place (split-primary split))))
                             (reverse (coerce (split-places split) 'list))))))
    (if (null place)
        (message "Only the real cursor is left; \\<*cursor-keymap*>\\[cursors-quit] ends the split")
        (progn (setf (split-order split) (remove place (split-order split))
                     (split-places split) (remove place (split-places split)))
               (settle-cursors split)
               (echo "~a" (split-hint split))))))

(define-command align-cursors ()
  "Put every cursor at the real cursor's column, or its line's end where the
line is shorter; with cursors selecting, wrap the selections in = as any
delimiter does."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (if (some #'cursor-selecting-p (split-places split))
        (wrap-places split #\=)
        (let ((column (tuatara.display:buffer-screen-column b (point))))
          (loop for place across (split-places split)
                unless (eq place (split-primary split))
                do (multiple-value-bind (start) (cursor-line-bounds b place)
                     (set-cursor b place (tuatara.display:buffer-move-to-screen-column b start column) nil nil nil)))
          (setf (split-column split) column)
          (settle-cursors split)))))

;;; Cursors past the limit: those in sight held, the others written in the background

(defvar *virtual-cursor-keymap* (make-keymap :name "cursors past the limit")
  "The keys cursors past their limit answer, made from the cursors' own:
\\<*virtual-cursor-keymap*>\\[cursors-insert] \\[cursors-append]
\\[cursors-insert-line] \\[cursors-append-line] type,
\\[cursors-change] changes and \\[cursors-delete]
deletes, and \\[cursors-quit] ends them.")

(defparameter *virtual-cursor-verbs*
  '(cursors-insert cursors-append cursors-insert-line
    cursors-append-line cursors-change cursors-delete)
  "The cursors' verbs that cursors past their limit answer too, the cursors out
of sight written in the background.")

(defparameter *virtual-cursor-motions* '(backward-char forward-char beginning-of-line end-of-line)
  "The NORMAL state motions cursors past their limit follow, those out of sight
too: each moves every cursor alike, so that the rows out of sight keep one
column (\\<*virtual-cursor-keymap*>\\[cursors-move-past-limit] and the rest).")

(define-command cursors-move-past-limit ()
  "Move cursors past their limit, those out of sight with those in sight, by
the NORMAL state motion of the keys pressed: a character right or left (with
a count, that many), or to the start or the end of the line. Those in sight
move as cursors do; those out of sight keep one column, moved as theirs, and
what is done there on a line shorter than that column is done at its end."
  (let* ((split (live-cursors))
         (b (split-buffer split))
         (virtual (split-virtual split))
         (command (lookup-key *tuatara-normal-keymap* *this-command-keys*))
         ;; a negative count moves the other way, in sight and out of it alike
         (n (prefix)))
    (unless (member command *virtual-cursor-motions*)
      (refuse "~a does not move cursors past their limit"
              (tuatara.frontend:key-sequence-description *this-command-keys*)))
    (if (eq command 'end-of-line)
        (cursors-line-end)
        (run-at-cursors split command (prefix-given)))
    (when virtual
      (let* ((column (virtual-column virtual))
             (new (ecase command
                    (end-of-line :end)
                    (beginning-of-line 0)
                    ;; right by N (left when negative); from a line's end, leftwards from the
                    ;; column the cursor here has come to, rightwards staying at the end
                    ((forward-char backward-char)
                     (let ((right (if (eq command 'forward-char) n (- n))))
                       (cond ((not (eq column :end)) (max 0 (+ column right)))
                             ((minusp right)
                              (max 0 (tuatara.display:buffer-screen-column b (tuatara.buffer:buffer-point b))))
                             (t :end)))))))
        (rows-at-column virtual b new)))))

(define-command cursors-past-limit-refuse (:interactive nil)
  "Say what cursors past their limit answer, leaving them as they are: those out
of sight move only alike (\\<*virtual-cursor-keymap*>\\[cursors-move-past-limit]
and the line's start and end), and a motion that would take each its own way,
or a verb they have not, is refused."
  (message "Cursors past the limit move only alike: ~
\\<*tuatara-normal-keymap*>\\[backward-char], \\[forward-char], \\[beginning-of-line], \\[end-of-line]; ~
\\<*virtual-cursor-keymap*>\\[cursors-insert] \\[cursors-append] \\[cursors-insert-line] \\[cursors-append-line] ~
\\[cursors-change] \\[cursors-delete] edit; \\[cursors-quit] ends them"))

(defun start-lines-job (buffer virtual kind &key (text "") (back 0) (forward 0) skip joins)
  "Write at the rows of VIRTUAL in BUFFER, but those the places of SKIP (a
vector of (START . END)) reach into, in the background on all but two cores:
KIND :TYPE puts TEXT at each row's place (TYPED-ROW, BACK and FORWARD
characters beside it deleted too), :DELETE deletes the place; a row where that
would take part of the text a fold hides, but not all of it, is left as it is,
and so is a line VIRTUAL passes over (VIRTUAL-SHOWN).
One change for undo, joining JOINS's (REWRITE), said as every job at many
places says it (JOB-WORDS, JOB-REPORT). Returns the job, or :QUEUED when
another job runs or waits in BUFFER, or its lines are still being counted: it
then waits its turn, its rows and SKIP's places followed."
  (let ((top (virtual-now buffer (virtual-top virtual)))
        (bottom (virtual-now buffer (virtual-bottom virtual)))
        (left (virtual-left virtual)) (right (virtual-right virtual))
        (at-end (virtual-at-end virtual)) (pad (virtual-pad virtual))
        (what (job-words kind :doing "the lines out of sight"))
        (refused (list 0))
        (hidden (list 0)))
    (flet ((start (top bottom skip)
             (start-rows-job buffer
                             (rows-job-spec buffer kind top bottom left right
                                            :text text :pad pad :at-end at-end :back back :forward forward
                                            :skip (held-lines buffer skip) :shown (virtual-shown virtual)
                                            :refused refused :hidden hidden
                                            :tab-width (virtual-tab-width virtual))
                             (rows-between buffer top bottom)
                             :joins joins :what what :verb (job-words kind :verb "the lines out of sight")
                             :leaves "the lines out of sight are as they were"
                             :report (job-report kind (lambda (n) (format nil "~:d more line~:p, out of sight," n))
                                                 "the lines out of sight" :refused refused :hidden hidden)
                             :announce :none)))
      (if (or (job-busy-p buffer) (queued-in buffer) (lines-uncounted-p buffer))
          (let ((followed (spans-followed buffer skip)))
            (queue-if-busy buffer what (list (cons top :before) (cons bottom :before))
                           (lambda (top bottom) (start top bottom (funcall followed)))
                           :shade (block-shade buffer left (max right (1+ left)) :wide at-end
                                               :tab-width (virtual-tab-width virtual))
                           :counted t)
            :queued)
          (start top bottom skip)))))

(defun hold-virtual-cursors (buffer start end column here rows exact &key shown)
  "Put a cursor on each of the ROWS lines of BUFFER from START, a line start,
below END (more, unless EXACT), at COLUMN, the real one on the line starting
at HERE; with SHOWN, the lines a fold or a search filter hides are passed over
and not counted in ROWS. These are more than there may be (PLACE-LIMIT of
*CURSORS-LIMIT*), so those in sight are held, as many as there may be, and the
others are written in the background once a verb is done at those held.
Returns what to say."
  (multiple-value-bind (limit why) (place-limit)
    (let ((version (tuatara.buffer:buffer-version buffer))
          (bottom (tuatara.buffer:buffer-line-start buffer (max start (1- end)))))
      (goto (tuatara.display:buffer-move-to-screen-column buffer here column))
      (let ((split (start-cursors column)))
        (setf (split-virtual split)
              (make-rows-virtual :top (tuatara.text:make-anchor version start :bias :before)
                                 :bottom (tuatara.text:make-anchor version bottom :bias :before) :shown shown
                                 :column column :left column :right column
                                 :tab-width (tuatara.display:tab-width-of buffer)
                                 :count (if exact rows limit) :exact exact :limit limit :setting why))
        (virtual-fill split)
        (settle-cursors split)
        (arm-split split *virtual-cursor-keymap*)
        (split-hint split)))))

(defun virtual-verb-place (split &key (shift 0) line-start at-end (width 0) (mode :start))
  "For cursors past their limit, where the verb about to run acts on each row
out of sight: the cursors' column moved by SHIFT (their lines' ends when they
stand there), or with LINE-START the line's start, or with AT-END its end,
WIDTH columns from there emptied first when MODE is :CLEAR."
  (let ((virtual (split-virtual split)))
    (when virtual
      (let ((column (virtual-column virtual)))
        (cond ((and (not line-start) (or at-end (eq column :end)))
               (setf (virtual-at-end virtual) t (virtual-left virtual) 0 (virtual-right virtual) 0))
              (t (let ((left (if line-start 0 (+ column shift))))
                   (setf (virtual-at-end virtual) nil (virtual-left virtual) left
                         (virtual-right virtual) (+ left width)))))
        (setf (virtual-pad virtual) nil (virtual-mode virtual) mode)))))

(defun virtual-resume (split)
  "After the typing at the cursors of SPLIT past their limit: the column the
cursors stand at now, for the next verb."
  (let ((virtual (split-virtual split)) (b (split-buffer split)))
    (when virtual
      (rows-at-column virtual b (if (virtual-at-end virtual)
                                    :end
                                    (tuatara.display:buffer-screen-column b (tuatara.buffer:buffer-point b)))))))

(defun rows-at-column (virtual buffer column)
  "Make the cursors out of sight of VIRTUAL, a ROWS-VIRTUAL of BUFFER, stand at
COLUMN on the screen, or at their lines' ends for :END, for the next verb."
  (setf (virtual-column virtual) column
        (virtual-at-end virtual) (eq column :end)
        (virtual-mode virtual) :start
        (virtual-pad virtual) nil
        (virtual-tab-width virtual) (tuatara.display:tab-width-of buffer))
  (unless (eq column :end)
    (setf (virtual-left virtual) column (virtual-right virtual) column)))

(defun hold-virtual-block (buffer top bottom left right rows exact)
  "\\<normal>\\[tuatara-change] on a rectangle of BUFFER taller than there may be
cursors (*CURSORS-LIMIT*): the lines from the one starting at TOP to the
one starting at BOTTOM, ROWS of them (more, unless EXACT), between the columns
LEFT and RIGHT. The block goes to the rectangle store as a copy takes it
\(RECTANGLE-KEPT); the rows in sight are emptied and hold a cursor each, the
real one on point's, and typing begins; the others are emptied and written in
the background when it ends. While search filters hide lines, ROWS counts
those shown alone, and the hidden lines, and those folds hide, are passed
over."
  (multiple-value-bind (limit why) (place-limit)
    (store-rectangle (rectangle-kept buffer) buffer)
    (let* ((version (tuatara.buffer:buffer-version buffer))
           (here (point-line buffer))
           (before (tuatara.buffer:buffer-undo-stack buffer))
           (split (begin-cursor-split buffer left)))
      (setf (split-virtual split)
            (make-rows-virtual :top (tuatara.text:make-anchor version top :bias :before)
                               :bottom (tuatara.text:make-anchor version bottom :bias :before)
                               :shown (and (tuatara.display:hidden-bounds buffer) t)
                               :column left :left left :right right :pad t :mode :clear
                               :tab-width (tuatara.display:tab-width-of buffer)
                               :count (if exact rows limit) :exact exact :limit limit :setting why))
      ;; point's row first, so that the real cursor is where it was
      (let ((span (first (virtual-spans (split-virtual split) buffer here here))))
        (when span
          (let ((place (make-place buffer (car span) (cdr span))))
            (setf (split-places split) (vector place))
            (catch-up-places split (list place)))))
      (virtual-fill split :prepare t)
      (let ((primary (or (find-if (lambda (place)
                                    (= here (tuatara.buffer:buffer-line-start buffer (place-bounds buffer place))))
                                  (split-places split))
                         (aref (split-places split) 0))))
        (setf (split-primary split) primary
              (split-did split) :changed
              *split* split)
        (goto (place-bounds buffer primary))
        (setf (split-text split) "")
        (enter-split-edit split nil :start :since before)))))

;;; Running a key at every cursor

(defun take-cursor-selection (buffer place edit start end)
  "Make the cursor of PLACE in BUFFER point, and its selection the buffer's, as
a command run there sees them. With EDIT :ANY, a cursor selecting its line has
it as a line selection, as \\<normal>\\[select-lines] makes one; with EDIT
true, the mark at START and point at END, the lines its selection reaches
into; else its selection as it is, or none."
  (let ((cursor (cursor-position buffer place)) (anchor (cursor-anchor buffer place)))
    (goto cursor)
    (take-cursor-memory buffer (place-memory place))
    (cond ((and (eq edit :any) (place-line place))
           (fresh-selection buffer)
           (setf (tuatara.buffer:buffer-local buffer 'line-selection-anchor) cursor)
           (line-selection-update))
          ((and edit (place-line place))
           (setf (tuatara.buffer:buffer-mark buffer) start (tuatara.buffer:buffer-mark-active-p buffer) t)
           (goto end))
          (anchor (setf (tuatara.buffer:buffer-mark buffer) anchor (tuatara.buffer:buffer-mark-active-p buffer) t))
          (t (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)))))

(defun replay-at (split place command given edit)
  "Run COMMAND with prefix GIVEN at PLACE's cursor, as the real cursor would:
point, the selection and the selecting keys' state are the cursor's while it
runs, and what it leaves is kept on the cursor's line, or for a cursor that
selects, within the lines its selection reaches into. EDIT says COMMAND
changes text: the cursor is left where COMMAND leaves it, its selection let
go; one that selected its line stays at the character it was at, followed
through the change. EDIT :ANY is for a command not known to change text or
not: the cursor goes wherever COMMAND leaves it, the selection kept unless
COMMAND changed text, and a cursor selecting its line has it as a line
selection, as \\<normal>\\[select-lines] would make it, which a motion grows
by whole lines. Returns true when COMMAND changed text there, or :LEFT,
nothing noted, when it took the editor to another buffer."
  (let* ((b (split-buffer split))
         (any (eq edit :any))
         (version (tuatara.buffer:buffer-version b))
         (cursor (cursor-position b place))
         (followed (and edit (place-line place)
                        (tuatara.text:make-anchor (tuatara.buffer:buffer-version b) cursor :bias :before))))
    (multiple-value-bind (start end) (if (place-anchored place)
                                         (multiple-value-bind (s e) (place-bounds b place)
                                           (values (tuatara.buffer:buffer-line-start b s)
                                                   (tuatara.buffer:buffer-line-end b e)))
                                         (cursor-line-bounds b place))
      (take-cursor-selection b place edit start end)
      (setf (editor-last-command *editor*) (command-last-at split place)
            (editor-this-command *editor*) command)
      (set-prefix *editor* (car given) (cdr given))
      (funcall (or *repeated* (find-command command)))
      (when (and any (not (eq (selected-window-buffer) b)))
        (return-from replay-at :left))
      (let* ((edit (if any (not (eq version (tuatara.buffer:buffer-version b))) edit))
             (p (point))
             (mark (and (tuatara.buffer:buffer-mark-active-p b) (not edit) (tuatara.buffer:buffer-mark b)))
             (beyond (and mark (not any) (or (and (< p start) (< mark start)) (and (> p end) (> mark end))))))
        ;; a line selection still on the cursor's own line stays its line
        (if (and any mark (place-line place) (line-selection-anchor b)
                 (= (min mark p) start) (= (max mark p) end))
            (set-cursor b place cursor nil t (cursor-memory-now b command))
            (set-cursor b place
                        (cond ((and followed edit)
                               (tuatara.text:anchor-position followed (tuatara.buffer:buffer-version b)))
                              ((or edit any) p)
                              (beyond cursor)
                              (t (max start (min end p))))
                        (cond (beyond cursor) ((and mark any) mark) (mark (max start (min end mark))))
                        (and (not mark) (not edit) (place-line place))
                        (cursor-memory-now b command)))
        (and edit t)))))

(defun call-at-every-cursor-or-none (split edit function)
  "Call FUNCTION, which does something at the cursors of SPLIT one after
another, with the cursors as they stand (a list, each as CURSOR-STATE gives it)
and the buffer's undo stack. Every cursor has it done or none has: when
FUNCTION fails at one, all are put back as they were, point too, and with EDIT
(FUNCTION changes text) what it changed is taken back everywhere. Returns
what FUNCTION returns."
  (let* ((b (split-buffer split))
         (states (map 'list (lambda (place) (cursor-state b place)) (split-places split)))
         (since (tuatara.buffer:buffer-undo-stack b))
         (point (tuatara.buffer:buffer-point b))
         (done nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function states since)
           (setf done t))
      (unless done
        (when edit (tuatara.buffer:undo-back-to b since))
        (dolist (state states) (apply #'set-cursor b state))
        (goto point)))))

(defun parts-by-place (kill places)
  "The parts KILL was made of (KILL-PARTS), each by the place of PLACES, a
vector, it goes with, in order, as a table; NIL when KILL was not made of as
many parts."
  (let ((parts (kill-parts kill (length places))))
    (when parts
      (let ((table (make-hash-table :test 'eq)))
        (loop for place across places
              for part in parts
              do (setf (gethash place table) part))
        table))))

(defun call-with-kill-at (index kill function)
  "Call FUNCTION with KILL in place of kill INDEX of the kill ring, 0 the
newest, the ring put back after, or with KILL NIL as the ring is; return what
FUNCTION returns."
  (if (null kill)
      (funcall function)
      (let ((ring (editor-kill-ring *editor*)))
        (setf (editor-kill-ring *editor*) (append (subseq ring 0 index) (list kill) (nthcdr (1+ index) ring)))
        (unwind-protect (funcall function)
          (setf (editor-kill-ring *editor*) ring)))))

(defun kill-at-cursors (places kills continued)
  "Make what the cursors of PLACES killed, KILLS (a table from a place to its
text), one kill of a part a cursor, a cursor that killed nothing giving an
empty part; with CONTINUED, the kill it joins to is replaced, not kept."
  (when continued (pop (editor-kill-ring *editor*)))
  (kill-in-parts (map 'list (lambda (place)
                              (let ((kill (gethash place kills "")))
                                (if (stringp kill) kill (tuatara.text:rope-string kill))))
                      places)))

(defun say-cursors-met (split before)
  "When SPLIT has fewer cursors than BEFORE, some having met and become one,
say so after what the command itself said."
  (let ((now (length (split-places split))))
    (when (< now before)
      (let ((said (editor-message *editor*)))
        (echo "~@[~a; ~]~a: cursors that met are one"
              (and said (string-right-trim "." said)) (places-phrase now))))))

(defun call-at-cursor-finding (function refusals)
  "Call FUNCTION, which runs a command at one cursor. Two values: what it
returns, and whether the command found nothing there, which is T when it said
so (NOTE-NOTHING-FOUND), or with REFUSALS true, the REFUSAL it was refused
with. Without REFUSALS a refusal is not caught."
  (let ((*nothing-found* (list nil)))
    (if refusals
        (handler-case (let ((done (funcall function)))
                        (values done (car *nothing-found*)))
          (refusal (condition) (values nil condition)))
        (let ((done (funcall function)))
          (values done (car *nothing-found*))))))

(defun cursor-drop-outcome (dropped all refusal changed)
  "What becomes of the cursors after a command ran at ALL of them and found
nothing at DROPPED of them, a count. When it found something at every
cursor, they are kept (:KEEP). When it changed text, a refusal at any cursor,
REFUSAL, is signalled again, so that the whole run is taken back; without one
the cursors are kept. Otherwise those that found nothing are dropped (:DROP),
or when none found anything, all are left as they were (:NONE)."
  (cond ((zerop dropped) :keep)
        (changed (when refusal (error refusal)) :keep)
        ((< dropped all) :drop)
        (t :none)))

(defun command-keys-words (command)
  "The keys just pressed, written out, for what is said of COMMAND run at the
cursors, or COMMAND's name when they were none."
  (if (plusp (length *this-command-keys*))
      (tuatara.frontend:key-sequence-description *this-command-keys*)
      (string-downcase (symbol-name command))))

(defun replay-at-each (split order command given edit &key finding continued yanked kills)
  "Run COMMAND with prefix GIVEN at the cursors of SPLIT in ORDER, a list of
places, one after another (REPLAY-AT, EDIT as it takes it), what it asks
answered once (*ANSWER-REPLAY*) and only the last cursor's messages kept. With
FINDING, a cursor where the command finds nothing is noted
\(CALL-AT-CURSOR-FINDING), with FINDING :REFUSALS a refusal there too. CONTINUED
and YANKED give each cursor its part of the kill before or the kill pasted, by
place, and KILLS gathers what each kills. Four values: true when it changed text
\(with FINDING, anywhere at all, even at a cursor where it then found nothing);
true when it took the editor to another buffer (the cursors after the real one
then left alone); the places it found nothing at; and the first refusal there."
  (let* ((replay (cons nil nil)) (last (car (last order))) (any (eq edit :any)) (b (split-buffer split))
         (yank-index (if yanked (kill-asked-for (and (cdr given) (car given))) 0))
         (version (tuatara.buffer:buffer-version b)) (changed nil) (left nil) (dropped '()) (refusal nil))
    (let ((*answer-replay* replay))
      (loop for place in order
            do (setf (car replay) (reverse (cdr replay)))
               (let ((*kills-gathered* (and any (list (and continued (gethash place continued))))))
                 (multiple-value-bind (done found-nothing)
                     (let ((*messages-kept* (and (eq place last) *messages-kept*)))
                       (flet ((run ()
                                (call-with-kill-at yank-index (and yanked (gethash place yanked))
                                                   (lambda () (replay-at split place command given edit)))))
                         (if finding (call-at-cursor-finding #'run (eq finding :refusals)) (run))))
                   (when (and any (car *kills-gathered*))
                     (setf (gethash place kills) (car *kills-gathered*)))
                   (when found-nothing
                     (push place dropped)
                     (when (and (typep found-nothing 'refusal) (null refusal))
                       (setf refusal found-nothing)))
                   (if (eq done :left) (setf left t) (when done (setf changed t)))))
            until left))
    (when (and finding (not (eq version (tuatara.buffer:buffer-version b))))
      (setf changed t))
    (values changed left dropped refusal)))

(defun say-no-match-at-cursors (split refusal)
  "Settle the cursors of SPLIT, put back as they were after a command found
nothing at any of them, and say so, with the words of REFUSAL when it was
refused. Returns NIL."
  (setf (tuatara.buffer:buffer-mark-active-p (split-buffer split)) nil)
  (settle-cursors split)
  (note-command-failed)
  (message "No match at any cursor~@[ (~a)~]"
           (and refusal (tuatara.runtime:failure-words refusal :said t)))
  nil)

(defun note-cursors-ran (split command)
  "Note that SPLIT's cursors ran COMMAND together, in the command under way, or
as \\[repeat] ran it again, after which the last command is still the one before."
  (let ((this (editor-this-command *editor*)))
    (setf (split-last split) command
          (split-last-in split) (if (member this *not-repeatable*) (editor-last-command *editor*) this))))

(defun cursors-last-command (split)
  "The command SPLIT's cursors last ran together, or NIL when another command
has run since, but for those that change nothing (*SPLIT-INERT-COMMANDS*, a
key refused in a mark run)."
  (let ((last (editor-last-command *editor*)))
    (and (or (eq last (split-last-in split))
             (eq last 'cursors-run-refuse)
             (member last *split-inert-commands*))
         (split-last split))))

(defun runs-at-cursors (split &optional version)
  "The COMMAND-RUN each cursor of SPLIT kept of the command they last ran, or
NIL, as a list; with VERSION, the number of the buffer's version, only one
made there. A cursor lets go of any other, whose run is over. O(cursors)."
  (loop for place across (split-places split)
        for memory = (place-memory place)
        for run = (and memory (cursor-memory-run memory))
        collect (and run
                     (setf (cursor-memory-run memory)
                           (run-in-force run (command-last-at split place)
                                         (or version (command-run-version run)))))))

(defun end-cursors-command (split command primary)
  "Once COMMAND has run at every cursor of SPLIT, PRIMARY the real one: what
each keeps made good for the next run, the real cursor's mark and state the
buffer's again, as they are with one cursor, and the command noted."
  (let ((b (split-buffer split)))
    (note-cursors-ran split command)
    (end-runs-at-cursors b (runs-at-cursors split))
    (take-cursor-memory b (place-memory primary))
    (setf (tuatara.buffer:buffer-mark-active-p b) nil)))

(defun real-cursor-memory (split)
  "Have the real cursor of SPLIT keep the mark and the mark ring its buffer
has now, and return what it keeps."
  (let* ((primary (split-primary split)) (kept (place-memory primary)) (now (cursor-memory-now (split-buffer split))))
    (setf (cursor-memory-run now) (and kept (cursor-memory-run kept))
          (cursor-memory-line-anchor now) (and kept (cursor-memory-line-anchor kept))
          (cursor-memory-goal now) (and kept (cursor-memory-goal kept))
          (cursor-memory-named now) (and kept (cursor-memory-named kept))
          (place-memory primary) now)))

(defun call-keeping-command-names (function)
  "Call FUNCTION, which may give the command under way and the one before it
other names, and put both back however it ends. Returns what FUNCTION returns."
  (let ((this (editor-this-command *editor*)) (last (editor-last-command *editor*)))
    (unwind-protect (funcall function)
      (setf (editor-this-command *editor*) this
            (editor-last-command *editor*) last))))

(defun run-at-cursors (split command given &optional edit once-a-line)
  "Run COMMAND with prefix GIVEN at every cursor of SPLIT, or with ONCE-A-LINE at
the first cursor of each line, an EDIT then letting go of every cursor's
selection. EDIT is true for a command that changes text, :ANY for one that may
\(REPLAY-AT): that one runs at the real cursor first, and what it kills at the
cursors is one kill of a part a cursor, joined to the parts of the kill before
when that came from the cursors too; a paste (\\[yank]) of a kill made of a part
a cursor gives each cursor its own part. Every cursor runs it or none does: when
it fails at one, all are put back, and what it changed is taken back everywhere
\(CALL-AT-EVERY-CURSOR-OR-NONE). But a motion or selection (EDIT NIL) refused at
some cursors, or any command but one that changes text saying it found nothing
there (NOTE-NOTHING-FOUND), drops those cursors (DROP-CURSORS); when it finds
nothing at any, every cursor stays as it was, and that is said
\(CURSOR-DROP-OUTCOME). The changes are one change for undo. What the command
asks for, a key or an answer typed in the minibuffer, is asked once
\(*ANSWER-REPLAY*). Only the last cursor's messages are kept. A command that
takes the editor to another buffer runs at the real cursor alone, the cursors
then left to end. Refused while a cursor is outside the part of the buffer
shown, as when cursors were made before it was narrowed."
  ;; what another program copied comes first, so that the parts are those of the kill pasted
  (when (eq command 'yank) (take-in-clipboard))
  (let* ((b (split-buffer split))
         (places (if once-a-line (line-leading-places split) (split-places split)))
         (any (eq edit :any))
         (primary (split-primary split))
         (order (if (and any (find primary places))
                    (cons primary (remove primary (coerce places 'list)))
                    (coerce places 'list)))
         (last (setf (split-last split) (cursors-last-command split)))
         (*cursors-run-began* (cons (tuatara.text:version-number (tuatara.buffer:buffer-version b))
                                    (tuatara.buffer:buffer-undo-stack b)))
         (ring (editor-kill-ring *editor*))
         ;; the parts of a kill at the cursors before, each by its cursor: joined to by a kill
         ;; again, each given back by a paste
         (continued (and any (kill-command-p last) (parts-by-place (first ring) places)))
         (yanked (and (eq command 'yank) ring
                      (parts-by-place (nth (kill-asked-for (and (cdr given) (car given))) ring) places)))
         (kills (and any (make-hash-table :test 'eq)))
         (count (length (split-places split)))
         (outcome :keep) (before nil) (own nil) (changed nil) (left nil) (dropped '()) (refusal nil))
    (when (eq edit t) (check-writable (split-buffer split)))
    (check-places-shown split)
    (runs-at-cursors split (car *cursors-run-began*))
    (setf own (real-cursor-memory split))
    ;; what any command changed is taken back with the cursors, a motion's too
    (call-at-every-cursor-or-none
     split t
     (lambda (states since)
       (unwind-protect
            (multiple-value-setq (changed left dropped refusal)
              (call-keeping-command-names
               (lambda ()
                 (replay-at-each split order command given edit
                                 :finding (cond ((or (eq edit t) once-a-line) nil) (edit t) (t :refusals))
                                 :continued continued :yanked yanked :kills kills))))
         (take-cursor-memory b own))
       (setf outcome (cursor-drop-outcome (if left 0 (length dropped)) (length order) refusal changed))
       (if (eq outcome :none)
           (dolist (state states) (apply #'set-cursor b state))
           (progn
             (when (eq outcome :drop) (setf before states))
             (when (if any changed edit)
               (tuatara.buffer:merge-undo-groups b since)
               (setf (split-did split) :edited))
             (when (and (split-running split) (not changed) (not (eq edit t)))
               (push states (split-history split))
               (setf (split-redo split) '()))))))
    (when (eq outcome :none)
      (return-from run-at-cursors (say-no-match-at-cursors split refusal)))
    ;; in another buffer now: the cursors end after the command (SPLIT-KEEP-P)
    (when left (return-from run-at-cursors nil))
    (setf (split-repeat split) (list :run command given edit once-a-line))
    (when (and kills (plusp (hash-table-count kills)))
      (kill-at-cursors places kills continued))
    (end-cursors-command split command primary)
    (cond ((eq outcome :drop) (drop-cursors split dropped before (command-keys-words command)))
          ;; the cursors a line's first stood in for let go of their selections as it did
          ((and edit once-a-line) (deselect-cursors split))
          (t (settle-cursors split)))
    (when any (say-cursors-met split (if (eq outcome :drop) (- count (length dropped)) count)))))

(defparameter *cursor-replayed-commands*
  '(backward-char forward-char backward-word forward-word backward-sexp forward-sexp beginning-of-line
    select-word select-word-backward select-symbol select-symbol-backward
    select-sentence select-sentence-backward select-inside-pair select-pair
    select-sexp-inside select-sexp)
  "The NORMAL state commands every cursor runs at its own place.")

(defparameter *cursor-run-replayed-commands*
  '(select-word select-word-backward select-symbol select-symbol-backward
    select-sentence select-sentence-backward backward-char forward-char
    mark-run-line-start mark-run-line-end mark-run-exchange)
  "The mark run's commands every cursor runs while the cursors are in a run.")

(define-command cursors-replay ()
  "Run the command of the keys just pressed at every cursor: the NORMAL state
motion or selection they are on, or in a mark run, the run's."
  (let* ((split (live-cursors))
         (keys *this-command-keys*)
         (run (and (split-running split) (lookup-key *mark-run-keymap* keys)))
         (command (if (member run *cursor-run-replayed-commands*) run (lookup-key *tuatara-normal-keymap* keys))))
    (unless (and command (member command (if (eq command run)
                                             *cursor-run-replayed-commands*
                                             *cursor-replayed-commands*)))
      (refuse "~a is not run at every cursor" (tuatara.frontend:key-sequence-description keys)))
    (run-at-cursors split command (prefix-given))))

;;; What the cursors do

(define-command cursors-select ()
  "Start a selection at every cursor, where each is: the motions then grow them."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (loop for place across (split-places split)
          do (let ((cursor (cursor-position b place))) (set-cursor b place cursor cursor nil nil)))
    (setf (tuatara.buffer:buffer-local b 'linear-selection) t)
    (settle-cursors split)))

(define-command cursors-select-lines ()
  "Select every cursor's whole line, or let go where every cursor has."
  (let* ((split (live-cursors)) (b (split-buffer split))
         (all (every #'place-line (split-places split))))
    (loop for place across (split-places split)
          do (set-cursor b place (cursor-position b place) nil (not all) nil))
    (settle-cursors split)))

(defun type-at-cursors (split where)
  "Put every cursor of SPLIT at WHERE on its line (:START or :END) and type at them all."
  (ready-for-verb split)
  (let ((b (split-buffer split)))
    (if (eq where :end) (virtual-verb-place split :at-end t) (virtual-verb-place split :line-start t))
    (loop for place across (split-places split)
          do (multiple-value-bind (start end) (cursor-line-bounds b place)
               (set-cursor b place (if (eq where :end) end start) nil nil nil)))
    (settle-cursors split)
    (enter-split-edit split nil :start)
    (setf (split-did split) (if (eq where :end) :line-ends :line-starts))))

(define-command cursors-insert ()
  "Type before every cursor, or its selection: what is typed at one appears
at all. \\<insert>\\[tuatara-normal] comes back to the cursors."
  (let ((split (live-cursors)))
    (virtual-verb-place split)
    (enter-split-edit split nil :start)))

(define-command cursors-append ()
  "Type after the character under every cursor, or after its selection; a
cursor at its line's end types there."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (ready-for-verb split)
    (virtual-verb-place split :shift 1)
    (loop for place across (split-places split)
          do (set-cursor b place
                         (if (cursor-selecting-p place)
                             (nth-value 1 (place-bounds b place))
                             (min (nth-value 1 (cursor-line-bounds b place))
                                  (cluster-forward b (cursor-position b place))))
                         nil nil nil))
    (settle-cursors split)
    (enter-split-edit split nil :start)
    (setf (split-did split) :after)))

(define-command cursors-insert-line ()
  "Type at the start of every cursor's line."
  (type-at-cursors (live-cursors) :start))

(define-command cursors-append-line ()
  "Type at the end of every cursor's line."
  (type-at-cursors (live-cursors) :end))

(define-command cursors-line-end ()
  "Put every cursor at the end of its line, keeping its selection."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (loop for place across (split-places split)
          do (set-cursor b place (nth-value 1 (cursor-line-bounds b place))
                         (and (not (place-line place)) (cursor-anchor b place))
                         (place-line place) (place-memory place)))
    (note-cursors-ran split 'end-of-line)
    (settle-cursors split)))

(defun cursor-span (buffer place count whole-lines &optional low high)
  "Three values for what PLACE's cursor acts on, the start and end, and
whether it is a selection: the selection, with WHOLE-LINES a selected line or
line selection with its last newline, or else COUNT characters from the
cursor within its line, as a reader counts them, a letter with its accents
one (CLUSTER-FORWARD), and no further than LOW and HIGH when they are given
\(CURSOR-REACH)."
  (let ((cursor (cursor-position buffer place)))
    (multiple-value-bind (start end) (cursor-line-bounds buffer place)
      (when (cursor-line-selection-p place)
        (multiple-value-bind (s e) (place-bounds buffer place)
          (setf start (tuatara.buffer:buffer-line-start buffer s) end (tuatara.buffer:buffer-line-end buffer e))))
      (cond ((and whole-lines (or (place-line place) (cursor-line-selection-p place)))
             (values start (if (< end (tuatara.buffer:buffer-size buffer))
                               (tuatara.buffer:buffer-forward-char buffer end)
                               end) t))
            ((cursor-selecting-p place)
             (multiple-value-bind (s e) (place-bounds buffer place) (values s e t)))
            (t (let ((far (max (or low start) (min (or high end) (cluster-forward buffer cursor count)))))
                 (values (min cursor far) (max cursor far) nil)))))))

(defun cursor-spans (split count whole-lines)
  "What every cursor of SPLIT acts on, in their order, each (START END
SELECTED) as CURSOR-SPAN gives them: COUNT characters from a cursor stop at
the next cursor on its line, or for a negative count at the one before, so
that no cursor's part is another's."
  (let ((b (split-buffer split)) (places (split-places split)))
    (loop for i below (length places)
          collect (multiple-value-bind (low high) (cursor-reach b places i)
                    (multiple-value-list (cursor-span b (aref places i) count whole-lines low high))))))

(define-command cursors-change ()
  "Empty every cursor's selection, or the count's characters at every cursor,
then type there; a selection goes on the kill ring as one kill. The emptying
and the typing are one change for undo. When that would take part of the text
a fold hides, but not all of it, nothing is emptied: the fold is shown
instead, and the key pressed again empties."
  (let* ((split (live-cursors)) (b (split-buffer split)) (since (tuatara.buffer:buffer-undo-stack b)))
    (refuse-negative-past-limit split)
    (ready-for-verb split)
    (if (some #'cursor-selecting-p (split-places split))
        (enter-split-edit split t :start)
        (progn
          (delete-spans b (cursor-spans split (prefix) nil))
          (virtual-verb-place split :width (max 0 (prefix)) :mode :clear)
          (settle-cursors split)
          (enter-split-edit split nil :start :since since)))))

(defun refuse-negative-past-limit (split)
  "Refuse a negative count when SPLIT has cursors past their limit: those out
of sight change only forward of their column, so the two would differ."
  (when (and (split-virtual split) (minusp (prefix)))
    (refuse "A negative count does not reach the cursors out of sight: nothing changed")))

(defun cursor-spans-too-large-p (spans what)
  "True, saying so, when SPANS, each (START END ...) of the cursors' text, hold
more octets together than WHAT (Copying at every cursor) does on the editor's
thread at once (TOO-LARGE-HERE-P)."
  (too-large-here-p 0 (loop for (s e) in spans sum (abs (- e s))) what))

(define-command cursors-delete ()
  "Delete every cursor's selection, a selected line with its newline, or the
count's characters at every cursor; one change, the cursors kept. What was
selected goes on the kill ring as one kill. When that would take part of the
text a fold hides, but not all of it, nothing is deleted: the fold is shown
instead, and the key pressed again deletes; a line out of sight where that
would be is left as it is."
  (let* ((split (live-cursors)) (b (split-buffer split))
         (spans (cursor-spans split (prefix) t)))
    ;; what is selected is put on the kill ring: its size is what counts
    (unless (cursor-spans-too-large-p (remove-if-not #'third spans) "Deleting at every cursor")
      (let ((kills (loop for (s e selected) in spans when selected
                         collect (tuatara.buffer:buffer-string b :start s :end e))))
        (refuse-negative-past-limit split)
        (ready-for-verb split)
        (setf (split-repeat split) (list :verb 'cursors-delete (prefix-given)))
        (if (and (every (lambda (span) (= (first span) (second span))) spans) (not (split-virtual split)))
            (message "Nothing to delete")
            (progn (delete-spans b spans)
                   (when (and kills (not (split-virtual split))) (kill-in-parts kills))
                   (setf (split-did split) :deleted)
                   (when (and (split-virtual split) (not (eq (virtual-column (split-virtual split)) :end)))
                     (virtual-verb-place split :width (max 0 (prefix)) :mode :clear)
                     (start-virtual-job split :kind :delete))
                   (deselect-cursors split)))))))

(define-command cursors-copy ()
  "Copy every cursor's selection, or the count's characters at every cursor,
as one kill, one line a cursor; the selections are let go."
  (let* ((split (live-cursors)) (b (split-buffer split))
         (spans (cursor-spans split (prefix) t)))
    (when (cursor-spans-too-large-p spans "Copying at every cursor")
      (return-from cursors-copy))
    (let ((texts (loop for (s e) in spans collect (region-text b s e :string t))))
      (if (every (lambda (text) (zerop (length text))) texts)
          (message "Nothing to copy")
          (progn (kill-in-parts texts)
                 (message "Copied at ~a" (places-phrase (length texts)))
                 (deselect-cursors split))))))

(define-command cursors-yank ()
  "Paste at every cursor, over its selection. A kill made of as many parts
\(KILL-PARTS), at as many cursors or a rectangle of as many rows, gives each
cursor its own part back, top to bottom. Another kill with as many lines as
there are cursors gives each its own line. Else each gets the whole kill. A
count pastes that many copies, one at least. A selection of lines is replaced
as whole lines: a paste that ends with a newline slots in as complete lines,
one that does not keeps the line's newline. One change. When a selection
replaced would take part of the text a fold hides, but not all of it, nothing
is pasted: the fold is shown instead, and the key pressed again pastes."
  (take-in-clipboard)
  (let* ((split (live-cursors)) (b (split-buffer split))
         (text (first (editor-kill-ring *editor*)))
         (places (split-places split)))
    (ready-for-verb split)
    (setf (split-repeat split) (list :verb 'cursors-yank (prefix-given)))
    (cond
      ((or (null text) (zerop (kill-size text)))
       (message "Nothing to paste"))
      ((not (stringp text))
       (message "The last kill (~a) is too large to paste at every cursor" (octets-words (kill-size text))))
      ((> (* (length places) (length text) (max 1 (prefix))) *rewrite-threshold*)
       (message "Pasting the last kill (~a) ~:[~;~:*~:d times ~]at ~a would write ~a, more than is written at once (~a)"
                (octets-words (kill-size text)) (and (> (prefix) 1) (prefix)) (places-phrase (length places))
                (octets-words (* (length places) (length text) (max 1 (prefix)))) (octets-words *rewrite-threshold*)))
      (t
       (let* ((pieces (or (kill-parts text (length places))
                          ;; another kill with as many lines as there are cursors: a line to each
                          (let ((lines (mapcar (lambda (line) (string-right-trim '(#\Return) line))
                                               (uiop:split-string (if (kill-ends-line-p text)
                                                                      (subseq text 0 (1- (length text)))
                                                                      text)
                                                                  :separator '(#\Newline)))))
                            (and (> (length places) 1) (= (length lines) (length places)) lines))
                          (make-list (length places) :initial-element text)))
              (n (max 1 (prefix)))
              (spans (map 'list (lambda (place) (multiple-value-list (cursor-paste-span b place))) places))
              (positions (delete-spans
                          b spans
                          :replacements (loop for place across places
                                              for piece in pieces
                                              for (s e) in spans
                                              collect (let ((copies (repeated-text (text-for-buffer piece b) n)))
                                                        (if (place-line place)
                                                            (values (paste-keeping-line-end b s e copies))
                                                            copies))))))
         (when positions
           (loop for place across places
                 for i from 0
                 do (set-cursor b place (aref positions i) nil nil nil)))
         (setf (split-did split) :pasted)
         (settle-cursors split))))))

(defun cursor-paste-span (buffer place)
  "Two values, the start and end of what a paste at PLACE's cursor replaces:
a selected line with its newline, the selection, or nothing at the cursor."
  (cond ((place-line place) (cursor-span buffer place 1 t))
        ((cursor-selecting-p place) (place-bounds buffer place))
        (t (let ((c (cursor-position buffer place))) (values c c)))))

(defun cursor-kill-line-span (buffer places i)
  "The start and end, as a list, of what killing to the line's end takes at
the cursor at I in PLACES, a split's cursors in BUFFER in order: to the end of
its line, or as far as the next cursor on the line. With only spaces and tabs
left before the line's end, and no other cursor there, the newline too, as
\\[kill-line] does at one cursor. In a narrowed buffer, no further than the end
of the part shown. O(log n + blanks passed)."
  (let* ((c (cursor-position buffer (aref places i)))
         (end (nth-value 1 (cursor-reach buffer places i)))
         (line-end (tuatara.buffer:buffer-line-end buffer c)))
    (list c (if (and (= end line-end)
                     (= end (skip-blanks buffer c :octets '(32 9)))
                     (or (= (1+ i) (length places))
                         (> (values (place-bounds buffer (aref places (1+ i)))) line-end)))
                (tuatara.buffer:within-narrowing buffer (tuatara.buffer:next-line-start buffer c))
                end))))

(define-command cursors-kill-line ()
  "Kill from every cursor to the end of its line, or as far as the next cursor
on the line, as one kill and one change; a cursor with only spaces and tabs
left before its line's end kills the newline too, as \\[kill-line] does at one
cursor. When that would take part of the text a fold hides, but not all of
it, nothing is killed: the fold is shown instead, and the key pressed again
kills."
  (let* ((split (live-cursors)) (b (split-buffer split))
         (places (split-places split))
         (spans (loop for i below (length places) collect (cursor-kill-line-span b places i)))
         (texts (if (cursor-spans-too-large-p spans "Killing at every cursor")
                    (return-from cursors-kill-line)
                    (loop for (s e) in spans collect (tuatara.buffer:buffer-string b :start s :end e)))))
    (ready-for-verb split)
    (setf (split-repeat split) (list :verb 'cursors-kill-line nil))
    (if (every (lambda (text) (zerop (length text))) texts)
        (message "Nothing to kill")
        (progn (delete-spans b spans)
               (kill-in-parts texts)
               (setf (split-did split) :deleted)
               (deselect-cursors split)))))

(defun cursor-line-spans (split)
  "Every cursor's whole line of SPLIT, its newline included, as (START . END),
a line once however many cursors are on it."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          for lead in (cursor-line-leads split)
          when lead collect (let ((c (cursor-position b place))) (whole-lines-span b c c)))))

(define-command cursors-bank ()
  "Bank every cursor's line, or take them all out where every one is banked;
the bank is there for \\<normal>\\[copy-selection-or-char], \\[delete-selection-or-char] and
\\[split-selection] once the cursors end."
  (let* ((split (live-cursors)) (b (split-buffer split))
         (spans (cursor-line-spans split))
         (unbanking (every (lambda (span) (lines-banked-p b span)) spans)))
    (setf (split-repeat split) (list :verb 'cursors-bank nil))
    (if unbanking (spend-banks b spans) (dolist (span spans) (bank-span b span)))
    (message "~:[Banked~;Unbanked~] ~a (~d banked in all)" unbanking (places-phrase (length spans))
             (banked-line-count b))))

(define-command cursors-unbank ()
  "Take every cursor's line out of the bank, leaving every other bank alone."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (setf (split-repeat split) (list :verb 'cursors-unbank nil))
    (spend-banks b (cursor-line-spans split))
    (message "Unbanked at ~a (~d banked in all)" (places-phrase (length (split-places split)))
             (banked-line-count b))))

(defun open-at-cursors (split above)
  "Open a line below every cursor's line of SPLIT, or ABOVE it, indented as
the mode indents it, and type at them all; the opening is one change. A line
with several cursors has one line opened, where they become one cursor. A line
is opened at every cursor or at none: when it cannot be at one, those opened
are taken back and the cursors put back (CALL-AT-EVERY-CURSOR-OR-NONE)."
  (ready-for-verb split)
  (let ((b (split-buffer split)))
    (call-at-every-cursor-or-none
     split t
     (lambda (states since)
       (declare (ignore states))
       ;; a line's cursors after its first go to the line opened for the first
       (loop for place across (split-places split)
             for lead in (cursor-line-leads split)
             do (when lead
                  (goto (cursor-position b place))
                  (if above
                      (progn (goto (tuatara.buffer:buffer-line-start b (point)))
                             (let ((*indent-new-lines* nil)) (newline))
                             (char-motion -1)
                             (indent-typed-line b :group t))
                      (progn (goto (tuatara.buffer:buffer-line-end b (point)))
                             (newline))))
             (set-cursor b place (point) nil nil nil))
       (tuatara.buffer:merge-undo-groups b since)))
    (settle-cursors split)
    (enter-split-edit split nil :start)
    (setf (split-did split) (if above :opened-above :opened-below))))

(define-command cursors-open-below ()
  "Open a line below every cursor's line and type on all of them."
  (open-at-cursors (live-cursors) nil))

(define-command cursors-open-above ()
  "Open a line above every cursor's line and type on all of them."
  (open-at-cursors (live-cursors) t))

(define-command cursors-indent ()
  "Indent every cursor's line as the mode indents it, a line once however many cursors are on it."
  (run-at-cursors (live-cursors) 'indent-selection-or-line nil t t))

(define-command cursors-comment ()
  "Comment or uncomment every cursor's line, a line once however many cursors are on it."
  (run-at-cursors (live-cursors) 'toggle-comment-lines nil t t))

(defun case-at-cursors (how verb)
  "Change the case of every cursor's selection, or of the count's words from
every cursor, never past its line or the next cursor on it, to HOW (see
CASE-CHANGED); one change, run again by
\\<*cursor-keymap*>\\[cursors-repeat] as VERB. A cursor with nothing selected
moves over the words."
  (let* ((split (live-cursors)) (b (split-buffer split)) (n (max 1 (prefix))) (edits '())
         (places (split-places split))
         (spans (loop for i below (length places)
                      for place = (aref places i)
                      collect (multiple-value-list
                               (cond ((place-line place) (cursor-line-bounds b place))
                                     ((cursor-selecting-p place) (place-bounds b place))
                                     (t (let ((c (cursor-position b place))
                                              (high (nth-value 1 (cursor-reach b places i))))
                                          (values c (words-forward b c n high)))))))))
    (when (cursor-spans-too-large-p spans "Changing the case at every cursor")
      (return-from case-at-cursors))
    (ready-for-verb split)
    (setf (split-repeat split) (list :verb verb (prefix-given)))
    ;; where each span ends once every change before it is made: a cursor that stops at the next
    ;; cursor stands before it, whatever is written there
    (let* ((grown 0)
           (ends (loop for (s e) in spans
                       collect (let* ((text (tuatara.buffer:buffer-string b :start s :end e))
                                      (new (case-changed text how)))
                                 (unless (string= text new)
                                   (let ((octets (tuatara.text:string-octets new)))
                                     (push (tuatara.text:make-edit s e octets) edits)
                                     (incf grown (- (length octets) (- e s)))))
                                 (+ e grown)))))
      (when edits (tuatara.buffer:buffer-edit b (coerce (nreverse edits) 'simple-vector)))
      ;; the cursor goes over the words, as M-u goes over them
      (loop for place across (split-places split)
            for end in ends
            unless (cursor-selecting-p place)
              do (set-cursor b place end nil nil nil)))
    (setf (split-did split) :edited)
    (settle-cursors split)))

(define-command cursors-upcase ()
  "Put every cursor's selection in upper case, or the count's words from every cursor."
  (case-at-cursors :up 'cursors-upcase))

(define-command cursors-downcase ()
  "Put every cursor's selection in lower case, or the count's words from every cursor."
  (case-at-cursors :down 'cursors-downcase))

(define-command cursors-capitalise ()
  "Capitalise every cursor's selection, or the count's words from every cursor."
  (case-at-cursors :capital 'cursors-capitalise))

(define-command cursors-undo ()
  "Undo, keeping the cursors: a change made at them all is taken back at all;
with a count, that many changes."
  (let ((split (live-cursors)))
    (undo)
    (settle-cursors split)))

(define-command cursors-redo ()
  "Redo, keeping the cursors; with a count, that many changes."
  (let ((split (live-cursors)))
    (redo)
    (settle-cursors split)))

(define-command cursors-repeat ()
  "Run the cursors' last command again at every cursor, with the count it had:
a motion, a selection, or deleting, pasting, killing and banking."
  (let* ((split (live-cursors)) (repeat (split-repeat split)))
    (case (first repeat)
      (:run (destructuring-bind (command given edit once-a-line) (rest repeat)
              (run-at-cursors split command given edit once-a-line)))
      (:verb (destructuring-bind (command given) (rest repeat)
               (set-prefix *editor* (car given) (cdr given))
               (funcall (find-command command))))
      (t (message "Nothing to repeat at the cursors")))))

;;; A mark run at the cursors

(define-command cursors-run-toggle ()
  "Start a mark run at every cursor, or end it and let go of the selections:
each cursor keeps what it selected, or selects its word, and the run's keys
\\<*mark-run-keymap*>\\[select-word] \\[select-symbol]
\\[select-word-backward] \\[select-symbol-backward]
\\[select-sentence] \\[select-sentence-backward] grow and
\\[backward-char] \\[forward-char]
\\[mark-run-line-start] \\[mark-run-line-end]
\\[mark-run-exchange] adjust every selection at once;
\\[mark-run-step-back] and \\[mark-run-step-forward] step them
back and forward. The run's keys that would leave the line refuse."
  (let* ((split (live-cursors)) (b (split-buffer split)))
    (if (split-running split)
        (progn (end-cursors-run split)
               (deselect-cursors split))
        (progn
          (if (some (lambda (place) (multiple-value-bind (s e) (place-bounds b place) (< s e))) (split-places split))
              (progn (loop for place across (split-places split)
                           when (place-line place)
                           do (multiple-value-bind (start end) (cursor-line-bounds b place)
                                (set-cursor b place start end nil nil)))
                     (note-cursors-ran split 'mark-run-adopt))
              (unless (ignoring-errors-reported ("selecting the words at the cursors")
                                                (run-at-cursors split 'select-word nil)
                                                t)
                (setf (split-last split) nil)))
          (setf (split-running split) t (split-history split) '() (split-redo split) '())
          (arm-split split *cursor-run-keymap*)
          (settle-cursors split)))))

(define-command cursors-run-refuse (:interactive nil)
  "Refuse a mark run key the cursors do not run, and keep the run: a cursor stays on its line."
  (message "~a is not run at the cursors: each stays on its line"
           (tuatara.frontend:key-sequence-description *this-command-keys*)))

(defun restore-cursors (split snapshot)
  "Make SPLIT's cursors those SNAPSHOT had, as it had them: those a step
dropped, or that met and became one, come back. O(cursors)."
  (let ((b (split-buffer split)))
    (setf (split-places split) (map 'simple-vector #'first snapshot))
    (dolist (state snapshot)
      (apply #'set-cursor b state))
    (note-cursors-ran split 'mark-run-step-back)
    (settle-cursors split)))

(defun step-cursors-run (split back)
  "Put SPLIT's cursors back a step of their mark run with BACK, else forward
again a step taken back; the cursors as they are now become the step the
other way."
  (let ((b (split-buffer split)))
    (if (null (if back (split-history split) (split-redo split)))
        (message (if back "No earlier step in this run" "No later step in this run"))
        (let ((now (map 'list (lambda (place) (cursor-state b place)) (split-places split))))
          (if back
              (progn (push now (split-redo split))
                     (restore-cursors split (pop (split-history split))))
              (progn (push now (split-history split))
                     (restore-cursors split (pop (split-redo split)))))))))

(define-command cursors-run-step-back ()
  "Put every cursor's selection back where the run's last press found it."
  (step-cursors-run (live-cursors) t))

(define-command cursors-run-step-forward ()
  "Put every cursor's selection forward again, a step
\\<*mark-run-keymap*>\\[mark-run-step-back] took back."
  (step-cursors-run (live-cursors) nil))

(defparameter *cursor-run-keeps*
  '(cursors-replay cursors-run-toggle cursors-repeat
    cursors-run-refuse cursors-run-step-back cursors-run-step-forward
    universal-argument)
  "The commands after which a mark run at the cursors goes on.")

(defun end-cursors-run (split)
  "End the mark run at SPLIT's cursors, keeping them: the cursors' own keys
answer again."
  (setf (split-running split) nil)
  (arm-split split *cursor-keymap*))

(defun cursors-run-end (editor)
  "After a command that is not the run's, end a mark run at the cursors, keeping them."
  (let ((split *split*))
    (when (and split (split-running split)
               (not (member (editor-this-command editor) *cursor-run-keeps*))
               (eq (editor-transient-map editor) *cursor-run-keymap*))
      (end-cursors-run split)
      (setf (editor-transient-fresh editor) nil))))

;;; The cursors' keys

(defparameter *cursor-verbs*
  '((start-selection . cursors-select)
    (select-lines . cursors-select-lines)
    (tuatara-insert . cursors-insert)
    (tuatara-insert-after . cursors-append)
    (tuatara-insert-line-start . cursors-insert-line)
    (tuatara-insert-line-end . cursors-append-line)
    (end-of-line . cursors-line-end)
    (tuatara-change . cursors-change)
    (delete-selection-or-char . cursors-delete)
    (copy-selection-or-char . cursors-copy)
    (yank-over-selection . cursors-yank)
    (kill-line . cursors-kill-line)
    (bank-lines . cursors-bank)
    (bank-release-line . cursors-unbank)
    (tuatara-open-below . cursors-open-below)
    (tuatara-open-above . cursors-open-above)
    (indent-selection-or-line . cursors-indent)
    (toggle-comment-lines . cursors-comment)
    (toggle-comment-lines-ret . cursors-comment)
    (repeat . cursors-repeat)
    (undo . cursors-undo)
    (redo . cursors-redo)
    (wrap-selection-with-key . split-wrap-key)
    (add-cursor-below . add-cursor-below)
    (add-cursor-above . add-cursor-above)
    (jump-to-match . jump-to-match)
    (split-selection . split-selection)
    (mark-run-toggle . cursors-run-toggle))
  "Each NORMAL state command the cursors answer, and what answers it on the
same keys.")

(defparameter *cursor-global-verbs*
  '((upcase-word . cursors-upcase) (upcase-dwim . cursors-upcase)
    (downcase-word . cursors-downcase) (downcase-dwim . cursors-downcase)
    (capitalize-word . cursors-capitalise) (capitalize-dwim . cursors-capitalise))
  "Each command of the global keys the cursors answer, on its one-key bindings
(\\[upcase-word] \\[downcase-word] \\[capitalize-word]), and what answers it.")

(defparameter *past-limit-ending-verbs*
  '(cursors-undo cursors-redo cursors-repeat add-cursor-below add-cursor-above jump-to-match split-selection)
  "The cursors' verbs whose commands end cursors past their limit and do their
own job: undo, redo, repeating and making cursors.")

(defun past-limit-answer (command)
  "What cursors past their limit answer COMMAND with, by its keys or by
\\[execute-extended-command]: one of their verbs (*VIRTUAL-CURSOR-VERBS*),
CURSORS-MOVE-PAST-LIMIT for a motion they follow, CURSORS-PAST-LIMIT-REFUSE,
leaving them as they are, for another of the cursors' verbs or a command
they replay; NIL for any other command, which ends them and does its own job."
  (let ((verb (cdr (assoc command *cursor-verbs*))))
    (cond ((member verb *virtual-cursor-verbs*) verb)
          ((member command *virtual-cursor-motions*) 'cursors-move-past-limit)
          ((member command *cursor-replayed-commands*) 'cursors-past-limit-refuse)
          ((and verb (not (member verb *past-limit-ending-verbs*))) 'cursors-past-limit-refuse)
          ((assoc command *cursor-global-verbs*) 'cursors-past-limit-refuse))))

(defun past-limit-named-p (command)
  "True when COMMAND, named by \\[execute-extended-command] with cursors
past their limit, is answered as its keys are: one of their verbs runs, or
it is refused, the cursors staying. A motion they follow by its keys is not:
named, it ends them as other commands do."
  (let ((answer (past-limit-answer command)))
    (and answer (or (eq answer 'cursors-past-limit-refuse) (member answer *virtual-cursor-verbs*)) t)))

(defun short-keys-of (command keymap)
  "The key sequences of one or two keys KEYMAP runs COMMAND on, as strings."
  (remove-if (lambda (keys) (> (length (tuatara.frontend:parse-key-sequence keys)) 2))
             (where-is command (list keymap))))

(defvar *cursor-keymaps-made* nil
  "The count of bindings made (TUATARA.COMMAND:*KEYMAPS-GENERATION*) and the
pairs (PAIR-DELIMITERS) as the cursors' keymaps were last made, as a cons, or
NIL before then.")

(defun build-cursor-keymaps ()
  "Make the cursors' keymaps from the keys NORMAL state and the mark run have
now and each delimiter of *PAIR-DELIMITERS*: again only once a key has been
bound or the delimiters have changed since they were last made."
  (let ((pairs (pair-delimiters)))
    (unless (and *cursor-keymaps-made*
                 (eql (car *cursor-keymaps-made*) *keymaps-generation*)
                 (eq (cdr *cursor-keymaps-made*) pairs))
      (make-cursor-keymaps)
      (setf *cursor-keymaps-made* (cons *keymaps-generation* pairs)))))

(defun make-cursor-keymaps ()
  "Make the cursors' keymaps from the keys NORMAL state and the mark run have
now, each delimiter of *PAIR-DELIMITERS* wrapping where its key is free."
  (setf *cursor-keymap* (make-keymap :name "cursors")
        *cursor-run-keymap* (make-keymap :name "cursors' mark run" :parent *cursor-keymap*))
  (define-key *cursor-keymap* "=" 'align-cursors)
  (flet ((bind (map keys command)
           ;; the first binding a map is given for a key stays; the run's keys
           ;; shadow the cursors' own, the run map's parent
           (unless (lookup-key map (tuatara.frontend:parse-key-sequence keys) :parents nil)
             (define-key map keys command))))
    (dolist (command *cursor-replayed-commands*)
      (dolist (keys (short-keys-of command *tuatara-normal-keymap*))
        (bind *cursor-keymap* keys 'cursors-replay)))
    (loop for (command . verb) in *cursor-verbs*
          do (dolist (keys (short-keys-of command *tuatara-normal-keymap*))
               (bind *cursor-keymap* keys verb)))
    (loop for (command . verb) in *cursor-global-verbs*
          do (dolist (keys (where-is command (list *global-keymap*)))
               (when (= 1 (length (tuatara.frontend:parse-key-sequence keys)))
                 (bind *cursor-keymap* keys verb))))
    (define-key *cursor-keymap* "DEL" 'drop-last-cursor)
    (define-key *cursor-keymap* "C-g" 'cursors-quit)
    ;; each delimiter wraps the selections, where the key is free
    (bind-free-delimiter-keys *cursor-keymap* 'split-wrap-key)
    ;; past the limit, each key of the cursors bound to what answers its command there
    (setf *virtual-cursor-keymap* (make-keymap :name "cursors past the limit"))
    (dolist (command (remove-duplicates (append (mapcar #'car *cursor-verbs*) *cursor-replayed-commands*
                                                *virtual-cursor-motions*)))
      (let ((answer (past-limit-answer command)))
        (when answer
          (dolist (keys (short-keys-of command *tuatara-normal-keymap*))
            (bind *virtual-cursor-keymap* keys answer)))))
    (loop for (command) in *cursor-global-verbs*
          do (dolist (keys (where-is command (list *global-keymap*)))
               (when (= 1 (length (tuatara.frontend:parse-key-sequence keys)))
                 (bind *virtual-cursor-keymap* keys (past-limit-answer command)))))
    (define-key *virtual-cursor-keymap* "C-g" 'cursors-quit)
    (loop for (keys command) in *mark-run-bindings*
          do (bind *cursor-run-keymap* keys
                   (cond ((member command *cursor-run-replayed-commands*) 'cursors-replay)
                         ((eq command 'mark-run-cancel) 'cursors-run-toggle)
                         ((eq command 'repeat) 'cursors-repeat)
                         ((eq command 'mark-run-step-back) 'cursors-run-step-back)
                         ((eq command 'mark-run-step-forward) 'cursors-run-step-forward)
                         (t 'cursors-run-refuse))))
    ;; a paragraph leaves the line: refused at the cursors, wherever it is bound
    (dolist (command '(select-paragraph select-paragraph-backward))
      (dolist (keys (short-keys-of command *tuatara-normal-keymap*))
        (bind *cursor-run-keymap* keys 'cursors-run-refuse)))
    (define-key *cursor-run-keymap* "C-g" 'cursors-quit)))

;;; Every other command at every cursor

(defvar *running-at-cursors* nil
  "True while a command runs at every cursor in turn, so that what it runs
itself runs once there.")

(defun cursors-taking-commands (phase &key past-limit)
  "The split of cursors that the command about to run is to run at, or NIL:
cursors in the buffer shown, a key of the keyboard, no question open, the
cursors not already running a command, and not past their limit, or with
PAST-LIMIT only past it; and in PHASE, :SELECT for cursors with their own
keys up, :EDIT for cursors typed at in INSERT state."
  (let ((split *split*) (key (editor-this-key *editor*)))
    (and split
         (not *running-at-cursors*)
         (eq (split-phase split) phase)
         (eq (and (split-virtual split) t) past-limit)
         (eq (split-buffer split) (selected-window-buffer))
         (not (editor-minibuffer-active *editor*))
         (not (and (tuatara.frontend:key-p key) (tuatara.frontend:key-column key)))
         (ecase phase
           (:select (eq (editor-transient-exit *editor*) #'split-exit))
           (:edit (eq (modal-state (split-buffer split)) :insert)))
         split)))

(defparameter *cursors-typing-commands*
  '(self-insert-command newline delete-backward-char delete-forward-char delete-char tuatara-normal)
  "The commands that type at the cursors as at one place, what they do at the
real cursor copied to the others (typing, a new line, deleting beside the
cursor), and the one that ends the typing. Others run at every cursor, and so
does a deletion that takes a selection (DELETES-SELECTION-P).")

(defun keep-cursor-marks (split)
  "Before the typing at SPLIT's cursors opens again: each cursor's selection,
as the command run at the cursors left it, becomes the mark it keeps while
typed at (PLACE-MARK), and the cursor is left selecting nothing. True when
the real cursor keeps one. O(cursors)."
  (let ((b (split-buffer split)))
    (loop for place across (split-places split)
          do (let ((mark (cursor-anchor b place)))
               (setf (place-mark place)
                     (and mark (tuatara.text:make-anchor (tuatara.buffer:buffer-version b) mark :bias :before)))
               (when mark
                 (set-cursor b place (cursor-position b place) nil nil
                             (memory-without-selection (place-memory place))))))
    (settle-cursors split)
    (and (place-mark (split-primary split)) t)))

(defun drop-cursor-marks (split)
  "Let go of the marks SPLIT's cursors kept while typed at (PLACE-MARK). O(cursors)."
  (loop for place across (split-places split) do (setf (place-mark place) nil)))

(defun cursor-mark (buffer place)
  "Where the mark PLACE's cursor kept while typed at is in BUFFER, or NIL."
  (let ((mark (place-mark place)))
    (and mark (tuatara.text:anchor-position mark (tuatara.buffer:buffer-version buffer)))))

(defun run-at-cursors-typing (split command)
  "Run COMMAND at every cursor of SPLIT while it is typed at: the typing is
written at every place and closed, every cursor put as far into its place as
point is into its own, with the mark it kept while the real cursor's mark is
active, COMMAND run at each (RUN-AT-CURSORS), and the typing opened again
where the cursors then are, each keeping the mark COMMAND left it. All of it
stays one change with the typing for undo. A command that takes you to
another buffer ends the cursors."
  (let* ((b (split-buffer split))
         (since (split-since split))
         (primary (split-primary split))
         (offset (- (tuatara.buffer:buffer-point b) (place-bounds b primary)))
         (marks (tuatara.buffer:buffer-mark-active-p b)))
    (close-split-edit split :background nil)
    (loop for place across (split-places split)
          do (multiple-value-bind (s e) (place-bounds b place)
               (set-cursor b place (max s (min e (+ s offset)))
                           (and marks (if (eq place primary) (tuatara.buffer:buffer-mark b) (cursor-mark b place)))
                           nil (memory-without-selection (place-memory place)))))
    (drop-cursor-marks split)
    (settle-cursors split)
    (unwind-protect (run-at-cursors split command (prefix-given) :any)
      (cond ((not (eq *split* split)))
            ((eq (selected-window-buffer) b)
             (let ((marked (keep-cursor-marks split)))
               (enter-split-edit split nil :start :since since)
               ;; the real cursor's mark is the buffer's, shown and seen as one cursor's is
               (when marked
                 (setf (tuatara.buffer:buffer-mark b) (cursor-mark b (split-primary split))
                       (tuatara.buffer:buffer-mark-active-p b) t))))
            (t (dissolve-split :quiet t))))))

(defmethod host-run-command ((host defaults-host) command function)
  "Run COMMAND at every cursor while there are cursors (RUN-AT-CURSORS), as
one change: the cursors' own version of it where they have one (undo is
theirs, M-u is CURSORS-UPCASE), once, at the real cursor, on its selection,
for one made with :CURSORS :ONCE (ONCE-AT-CURSORS-P); with no cursors, once.
An alias runs as its command does. While the cursors are typed at, the typing
commands (*CURSORS-TYPING-COMMANDS*) type at them all as they always do, and
any other command runs at every cursor (RUN-AT-CURSORS-TYPING). Past their
limit, a command named at the minibuffer is answered as its keys are
\(PAST-LIMIT-NAMED-P)."
  (let* ((split (cursors-taking-commands :select))
         (typing (and (null split) (cursors-taking-commands :edit)))
         (command (alias-target command))
         (verb (and split (or (cdr (assoc command *cursor-verbs*)) (cdr (assoc command *cursor-global-verbs*))))))
    (cond ((and (null split) (null typing) (cursors-taking-commands :select :past-limit t)
                (past-limit-named-p command))
           ;; named at the minibuffer, as its keys answer it past the limit
           (funcall (find-command (past-limit-answer command))))
          ((and typing
                (not (or (and (member command *cursors-typing-commands*)
                              (not (deletes-selection-p command (split-buffer typing))))
                         (eq command (editor-self-insert-command *editor*))
                         (member command *split-undo-commands*) (member command *split-redo-commands*)
                         (split-own-command-p command) (once-at-cursors-p command))))
           (let ((*running-at-cursors* t)) (run-at-cursors-typing typing command)))
          ((or (null split) (split-own-command-p command)) (funcall function))
          (verb (let ((*running-at-cursors* t)) (funcall (find-command verb))))
          ((once-at-cursors-p command)
           ;; run once, on the real cursor's selection, when it has one, as the buffer's own
           (let ((b (split-buffer split)) (primary (split-primary split)))
             (when (cursor-selecting-p primary)
               (multiple-value-call #'take-cursor-selection b primary :any (cursor-line-bounds b primary))))
           (funcall function))
          (t (let ((*running-at-cursors* t))
               (run-at-cursors split command (prefix-given)
                               (if (member command *cursor-replayed-commands*) nil :any)))))))

(defun install-cursors (editor)
  "Let the split's keys keep the cursors, and have EDITOR end a mark run at
them when another key is pressed."
  (dolist (command (append '(cursors-replay drop-last-cursor align-cursors
                             cursors-move-past-limit cursors-past-limit-refuse
                             cursors-run-refuse cursors-run-step-back
                             cursors-run-step-forward add-cursor-below
                             add-cursor-above)
                           (set-difference (mapcar #'cdr *cursor-verbs*) '(jump-to-match split-selection))
                           (mapcar #'cdr *cursor-global-verbs*)))
    (pushnew command *split-commands*))
  (build-cursor-keymaps)
  (pushnew 'cursors-run-end (editor-post-command-functions editor)))
