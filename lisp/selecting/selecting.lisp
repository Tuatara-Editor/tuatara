;;;; lisp/selecting/selecting.lisp --- Selecting and acting on the selection: the verbs that take it, or a character
;;;; without one.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A selection is started at point and grown by any motion (start-selection),
;;;; or by whole lines (select-lines); delete-selection-or-char,
;;;; copy-selection-or-char and yank-over-selection act on it, or on the
;;;; character at point without one. The selections of a word, a sentence, a
;;;; paragraph and a pair are in selection-objects.lisp; of an expression and of
;;;; the pieces of syntax tree-sitter names (functions, types, parameters ...)
;;;; here. Banking, the mark run, split, cursors, rectangles, wrapping and
;;;; digraphs are in files of their own. The modal layer (lisp/modal/) binds
;;;; them to its keys; every one is a command of its own, to bind or run with
;;;; M-x.

(in-package #:tuatara.defaults)

(defparameter *position-ring-max* 10
  "How many previous positions the jump-back ring keeps per buffer.")

(defun drop-selection (&optional (buffer (current-buffer)))
  "Drop the selection of BUFFER, the current buffer unless given, as the keys
that enter INSERT state do: the mark goes inactive, and a line selection or a
rectangle ends with it. Banked lines stay; \\<normal>\\[tuatara-change] is the
key that acts on them."
  (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)
  (end-rectangle buffer)
  (line-selection-clear buffer))

(define-setting *cursors-limit* 2000
  "The most cursors there may be at once: those \\<normal>\\[add-cursor-below]
and \\[add-cursor-above] make, the rows \\[tuatara-change] on a rectangle
(\\[rectangle-mark-mode]) puts a cursor on, and the matches
\\[split-selection] holds. Every key but typing runs once at every cursor, so
a great many make every key slow; what is typed is written as it is typed only
at the cursors in sight, the others when the typing ends. With more lines
selected than this, or a taller rectangle, the cursors in sight stand, as many
as this, and the others are written in the background as each verb is done at
those. More matches than this are refused: a replacement takes any number.
- a whole number, 0 or more: the most cursors; 2000 as standard.
- nil: as many as the memory has room for."
  :values (or (member nil) (integer 0 *)))

(define-setting *split-selects-matches* t
  "Whether each cursor \\<normal>\\[split-selection] puts at a match selects
it, from its start, the cursor at its end.
- t: each match is selected, an empty one an empty selection; moving on grows
  the selection past it.
- nil: each cursor stands at its match's start, selecting nothing."
  :values boolean)

(define-setting *split-limit-ask* nil
  "Whether to be asked, when the cursors would pass *CURSORS-LIMIT*, to hold
them all the same, the memory having room, rather than those in sight only:
the cursors of \\<normal>\\[add-cursor-below] (a count past the limit too) and
those of \\[tuatara-change] on a rectangle. It is one question, the same for
both.
- t: ask.
- nil: hold those in sight (the standard)."
  :values boolean)

;;; Selections: the mark, and visual-line sessions started with V

(defun line-selection-anchor (&optional (buffer (current-buffer)))
  "The octet offset of the line where the visual-line session started, or NIL."
  (tuatara.buffer:buffer-local buffer 'line-selection-anchor))

(defun line-selection-clear (&optional (buffer (current-buffer)))
  "End the visual-line session of BUFFER, if any."
  (setf (tuatara.buffer:buffer-local buffer 'line-selection-anchor) nil))

(defun line-selection-active-p ()
  "True while a visual-line session is live: it was started and the region is still active."
  (and (line-selection-anchor) (tuatara.buffer:buffer-mark-active-p (current-buffer))))

(defparameter *linear-selection-hint*
  "Linear selection: any motion extends, \\<normal>\\[start-selection] re-anchors, \\[tuatara-quit] to cancel"
  "What the echo area says while a selection started with v lasts.")

(defparameter *line-selection-hint*
  (concatenate 'string "Lines: \\<normal>\\[select-next-line]/\\[select-previous-line] whole lines, "
               "\\[next-line]/\\[previous-line] by char, \\[select-lines] to cancel")
  "What the echo area says while a visual-line session lasts.")

(defparameter *rectangle-hint*
  "Rectangle: any motion sizes the block, \\<normal>\\[rectangle-mark-mode] or \\[tuatara-quit] to cancel"
  "What the echo area says while a rectangle lasts.")

(defparameter *selection-hint-motions*
  '(next-line previous-line forward-char backward-char forward-word backward-word
    forward-sexp backward-sexp beginning-of-line end-of-line beginning-of-buffer end-of-buffer)
  "The motions after which the reminder of the selection being made is shown again.")

(defun fresh-selection (&optional (buffer (current-buffer)))
  "Forget the kind of selection BUFFER had, a new one being made: a rectangle,
a visual-line session, a selection started with \\<normal>\\[start-selection]."
  (end-rectangle buffer)
  (line-selection-clear buffer)
  (setf (tuatara.buffer:buffer-local buffer 'linear-selection) nil))

(defun selection-remind (editor)
  "After a motion, show the reminder of the selection being made again: a
rectangle's, a visual-line session's or one started with \\<normal>\\[start-selection]."
  (when (and (null (editor-message editor))
             (not (editor-minibuffer-active editor))
             (member (editor-this-command editor) *selection-hint-motions*))
    (let ((b (tuatara.display:window-buffer (editor-window editor))))
      (when (tuatara.buffer:buffer-mark-active-p b)
        (cond ((rectangle-live-p b) (echo "~a" (substitute-command-keys *rectangle-hint* :marks t)))
              ((line-selection-anchor b) (echo "~a" (substitute-command-keys *line-selection-hint* :marks t)))
              ((tuatara.buffer:buffer-local b 'linear-selection)
               (echo "~a" (substitute-command-keys *linear-selection-hint* :marks t))))))))

(defun pressed-key-name ()
  "The name of the key that ran the current command, as the echo area writes keys."
  (let ((key (editor-this-key *editor*)))
    (if key (tuatara.frontend:key-description (tuatara.frontend:key-spec key)) "That key")))

(defun line-selection-update ()
  "Set mark and point to show the line selection from the anchor line
to the current line: whole lines, the final newline not highlighted. A line
whose end a fold hides is taken with all the fold hides; the lines search
filters hide are not taken."
  (let* ((b (current-buffer)) (anchor (line-selection-anchor)) (p (point)))
    (cond ((>= p anchor)
           (setf (tuatara.buffer:buffer-mark b) (tuatara.display:visible-line-start b anchor :hidden nil))
           (goto (tuatara.display:visible-line-end b p :hidden nil)))
          (t
           (setf (tuatara.buffer:buffer-mark b) (tuatara.display:visible-line-end b anchor :hidden nil))
           (goto (tuatara.display:visible-line-start b p :hidden nil))))
    (setf (tuatara.buffer:buffer-mark-active-p b) t)))

(defun line-after (buffer position)
  "Where the line a window shows after POSITION's line of BUFFER starts, or
the text's end: past a line whose end a fold hides, after all the fold hides,
but never past the lines search filters hide; the line after it is then one
of those."
  (let ((line-end (tuatara.display:visible-line-end buffer position :hidden nil)))
    (if (< line-end (tuatara.buffer:buffer-size buffer))
        (tuatara.buffer:buffer-forward-char buffer line-end)
        line-end)))

(defun whole-lines (buffer start end &key visible columns)
  "Two values, the start and end of the whole lines from START to END of
BUFFER: from the start of the first to after the newline of the last, or to
the text's end. END at the start of a line past START belongs to the line
before it (RANGE-LAST-PLACE), unless COLUMNS, when that line is taken too.
With VISIBLE, lines are those a window shows: a line whose end a fold hides
is whole with all the fold hides, as a folded headline with its body; a line
shown is whole without the lines search filters hide after it. Of a
narrowed buffer, the lines of the part shown, cut at its edges."
  (let* ((low (min start end)) (high (max start end))
         (last (if columns high (range-last-place buffer low high))))
    (multiple-value-bind (from to)
        (if visible
            (values (tuatara.display:visible-line-start buffer low :hidden nil) (line-after buffer last))
            (let* ((rope (tuatara.buffer:buffer-text buffer))
                   (newline (tuatara.text:rope-find-line-end rope :start last)))
              (values (tuatara.text:rope-line-start rope low)
                      (if newline (1+ newline) (tuatara.text:rope-octet-length rope)))))
      (values (tuatara.buffer:within-narrowing buffer from) (tuatara.buffer:within-narrowing buffer to)))))

(defun whole-lines-span (buffer start end)
  "The whole lines a window shows from START to END of BUFFER (WHOLE-LINES,
VISIBLE) as (START . END)."
  (multiple-value-call #'cons (whole-lines buffer start end :visible t)))

(defun selection-range (&key widen)
  "Two values, the start and end of the active selection, or NIL. With WIDEN
true a visual-line session covers whole lines including the final newline,
as \\<normal>\\[copy-selection-or-char], \\[delete-selection-or-char] and
\\[yank-over-selection] take it; without, it is the highlighted text, as
\\[tuatara-change] takes it. A line whose end a fold hides is whole with all the
fold hides."
  (let ((b (current-buffer)))
    (when (tuatara.buffer:buffer-mark-active-p b)
      (multiple-value-bind (start end) (tuatara.buffer:buffer-region b)
        (if (and widen (line-selection-anchor))
            (let ((span (whole-lines-span b start end)))
              (values (car span) (cdr span)))
            (values start end))))))

(define-command start-selection ()
  "Start a selection at point: any motion extends it. Pressed again it starts
afresh from where point is; \\[tuatara-quit] lets go."
  (let ((b (current-buffer)))
    (fresh-selection b)
    (setf (tuatara.buffer:buffer-mark b) (point)
          (tuatara.buffer:buffer-mark-active-p b) t
          (tuatara.buffer:buffer-local b 'linear-selection) t)
    (message "~a" (substitute-command-keys *linear-selection-hint* :marks t))))

(define-command select-whole-buffer ()
  "Select the whole buffer: point at the start, the mark at the end."
  (fresh-selection)
  (mark-whole-buffer))

(define-command select-lines ()
  "Start a line selection anchored on the current line, or cancel a live one.
With a count, select that many rows from the current line (negative goes up)."
  (let ((count (prefix-argument)))
    (cond ((and (null count) (line-selection-active-p))
           (line-selection-clear)
           (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) nil)
           (message "Line selection cancelled"))
          (t
           (fresh-selection)
           (setf (tuatara.buffer:buffer-local (current-buffer) 'line-selection-anchor) (point))
           (when (and count (/= count 0))
             (vertical-motion (if (plusp count) (1- count) (1+ count))))
           (line-selection-update)
           (message "~a" (substitute-command-keys *line-selection-hint* :marks t))))))

(defun select-line-away (count motion)
  "Move COUNT lines down (up when negative), extending the line selection if
one is active, else as MOTION, the command moving by a line, would."
  (if (line-selection-active-p)
      (progn
        (goto (line-start-away (current-buffer) (point) count))
        (line-selection-update))
      (progn (funcall motion)
             ;; as MOTION, so that j and J keep to one column together
             (setf (editor-this-command *editor*) motion))))

(define-command select-next-line ()
  "Move down, extending the line selection if one is active."
  (select-line-away (prefix) 'next-line))

(define-command select-previous-line ()
  "Move up, extending the line selection if one is active."
  (select-line-away (- (prefix)) 'previous-line))

;;; Delete, change, copy, paste

(defun char-span (count)
  "Two values: the octet range of COUNT characters after point (before it when
COUNT is negative), a letter with its accents or an emoji with its skin tone
one (CLUSTER-FORWARD), clipped to the text, or NIL for a zero count."
  (unless (zerop count)
    (let* ((b (current-buffer)) (p (point)) (q (cluster-forward b p count)))
      (values (min p q) (max p q)))))

(defun kill-selection-or-chars (&key widen)
  "Kill the selection into the kill ring, a line selection widened to whole
lines when WIDEN is true (SELECTION-RANGE); without one, delete COUNT
characters at point, which are not saved. What would take part of the text a
fold hides, but not all of it, is not deleted: the fold is shown instead."
  (multiple-value-bind (start end) (selection-range :widen widen)
    (if start
        (progn (setf (tuatara.buffer:buffer-mark (current-buffer)) start) (goto end)
               (kill-region) (line-selection-clear))
        (multiple-value-bind (s e) (char-span (prefix))
          (when s (multiple-value-setq (s e) (tuatara.buffer:whole-line-ends (current-buffer) s e)))
          (when (and s (< s e))
            (refuse-hidden-deletion (current-buffer) s e)
            (tuatara.buffer:buffer-delete (current-buffer) s e) (goto s))))))

(define-command delete-selection-or-char ()
  "Delete the selection into the kill ring; without one, delete COUNT characters
at point, which are not saved: a character under the cursor is a typo being
fixed, not a cut. A line selection is widened to whole lines. A rectangle goes
to the rectangle store instead, where \\<normal>\\[yank-rectangle] pastes it
from. With lines banked (\\[bank-lines]), they are killed, with the lines of any
selection, as one. What would take part of the text a fold hides, but not all of
it, is not deleted: the fold is shown instead, and the key pressed again
deletes."
  (cond ((rectangle-live-p (current-buffer)) (delete-selected-rectangle))
        ((banked-p) (delete-banked))
        (t (kill-selection-or-chars :widen t))))

(defun end-copied-lines (buffer end)
  "Give the kill just made of whole lines of BUFFER, the last ending at END,
its line end when that line is the text's last and has none, so that it pastes
as lines."
  (when (and (= end (tuatara.buffer:buffer-size buffer))
             (not (kill-ends-line-p (first (editor-kill-ring *editor*)))))
    (kill-text (string #\Newline) :append t)))

(define-command copy-selection-or-char ()
  "Copy the selection, or COUNT characters at point when nothing is selected. A
line selection is widened to whole lines, the last line given its line end when
the text ends without one, so that it pastes as a line of its own. At the end of
the buffer there is nothing to copy. A rectangle is copied to the rectangle
store, where \\<normal>\\[yank-rectangle] pastes it from; the kill ring and the
system clipboard are left alone. With lines banked (\\[bank-lines]), they are
copied, with the lines of any selection, as one. The lines search filters hide
\(\\[search-filter-regex]) are left out, in a rectangle too: only the lines
shown are copied."
  (when (rectangle-live-p (current-buffer))
    (return-from copy-selection-or-char (copy-selected-rectangle)))
  (when (banked-p)
    (return-from copy-selection-or-char (copy-banked)))
  (multiple-value-bind (start end) (selection-range :widen t)
    (let ((b (current-buffer)) (lines (and start (line-selection-anchor))))
      (unless start
        (multiple-value-setq (start end) (char-span (prefix))))
      (cond ((and start (< start end))
             (copy-region-text b start end)
             (when lines (end-copied-lines b end))
             (setf (tuatara.buffer:buffer-mark-active-p b) nil)
             (line-selection-clear))
            (t (message "Nothing to copy"))))))

(defun paste-keeping-line-end (buffer start end copies)
  "COPIES, a paste in place of the whole lines of BUFFER from START to END,
with BUFFER's line end after it when those lines end with one and COPIES does
not, so that the lines below stay lines of their own. True as a second value
when the line end was put after it."
  (if (and (< start end)
           (member (buffer-char-before buffer end) '(#\Newline #\Return))
           (plusp (kill-size copies))
           (not (kill-ends-line-p copies)))
      (values (kill-join copies (tuatara.buffer:buffer-newline buffer)) t)
      copies))

(define-command yank-over-selection ()
  "Paste the last kill COUNT times, replacing the selection if there is one,
its lines ending as the buffer's do; what another program copied to the system
clipboard since counts as the last kill. A line selection is replaced as whole
lines: a kill that ends with a newline slots in as complete lines, one that
does not keeps the taken newline. Not over a rectangle, whose shape a kill
does not have: \\<normal>\\[yank-rectangle] pastes the rectangle store. Lines
banked (\\[bank-lines]) are a selection too: the paste replaces them, with the
lines of any selection made. A rectangle killed or copied with \\[kill-region]
or \\[kill-ring-save] goes in as a block, as \\[yank] puts it, each row COUNT
times across. What would replace part of the text a fold hides, but not all of
it, is not pasted over: the fold is shown instead, and the key pressed again
pastes."
  (when (rectangle-live-p (current-buffer))
    (return-from yank-over-selection (message "~a is undefined on a rectangle" (pressed-key-name))))
  (take-in-clipboard)
  (let* ((kill (first (editor-kill-ring *editor*)))
         (text (and kill (text-for-buffer kill (current-buffer)))))
    (if (null text)
        (message "The kill ring is empty")
        (let ((b (current-buffer))
              (copies (kill-copies text (max 1 (prefix)))))
          (multiple-value-bind (start end) (selection-range :widen t)
            (cond ((and (eq (nth-value 1 (kill-parts kill)) :block) (not (banked-p b)))
                   (let ((rows (repeated-rows (kill-parts kill) (max 1 (prefix)))))
                     (when start (delete-spans b (list (cons start end))))
                     (setf (tuatara.buffer:buffer-mark-active-p b) nil)
                     (line-selection-clear)
                     (when start (goto start))
                     (paste-rows-at-point rows)))
                  ((banked-p b)
                   (if (stringp copies)
                       (yank-over-banked copies)
                       (message "The last kill (~a) is too large to paste over banked lines"
                                (octets-words (kill-size copies)))))
                  (start
                   (let ((after (delete-spans b (list (cons start end))
                                              :replacements (list (if (line-selection-anchor)
                                                                      (paste-keeping-line-end b start end copies)
                                                                      copies)))))
                     (setf (tuatara.buffer:buffer-mark-active-p b) nil)
                     (line-selection-clear)
                     (goto (if after (aref after 0) start))))
                  (t (goto (tuatara.buffer:buffer-insert b (point)
                                                         (if (stringp copies)
                                                             (tuatara.buffer:unjoined-line-ends b (point) copies)
                                                             copies))))))))))

;;; Lines

(define-command join-selected-lines ()
  "Pull the following line up onto this one, COUNT times; with a selection,
join the lines it touches into one, or the line it touches and the next.
In the background when the lines hold more than *REWRITE-THRESHOLD* octets."
  (let ((b (current-buffer)))
    (multiple-value-bind (start end) (selection-range)
      (let* ((top (tuatara.buffer:buffer-line-start b (or start (point))))
             (last (if start
                       (max (tuatara.buffer:buffer-forward-char b end -1) (tuatara.buffer:next-line-start b top))
                       (let ((line top))
                         (dotimes (i (max 0 (prefix)) line)
                           (setf line (tuatara.buffer:next-line-start b line)))))))
        (when start
          (setf (tuatara.buffer:buffer-mark-active-p b) nil)
          (line-selection-clear))
        (join-lines b top last)))))

;;; The position ring and jump-back

(define-record (cursors-place (:constructor make-cursors-place (places primary column)) (:copier nil))
  "Cursors that ended, kept as one entry of a buffer's position ring for
\\[jump-back]: PLACES, a vector of each cursor's place (a PLACE of a split),
whose two anchors follow the edits made since, with what it selected; PRIMARY,
the one point was in; COLUMN, where cursors added to them go."
  (places #() :documentation "The places of the cursors that ended, a vector.")
  (primary nil :documentation "The place of the cursors that ended that point was in.")
  (column 0 :documentation "The column on the screen cursors added to them go to."))

(setf (documentation 'make-cursors-place 'function)
      "A CURSORS-PLACE of the cursors' PLACES, PRIMARY and COLUMN.")

(defun push-position (buffer entry)
  "Put ENTRY, an anchor or a CURSORS-PLACE, first in BUFFER's position ring, the
oldest let go past *POSITION-RING-MAX*, the next \\[jump-back] going to it.
Returns the entry let go, or NIL."
  (let* ((ring (cons entry (tuatara.buffer:buffer-local buffer 'position-ring '())))
         (past (nthcdr (1- *position-ring-max*) ring))
         (gone (and past (cadr past))))
    (when past (setf (cdr past) nil))
    (setf (tuatara.buffer:buffer-local buffer 'position-ring) ring
          (tuatara.buffer:buffer-local buffer 'position-index) 0)
    gone))

(defun keep-ended-cursors (buffer places primary column)
  "Keep the cursors of BUFFER that end, at PLACES, PRIMARY the one point is in
and COLUMN where new ones went, as one entry of its position ring, the newest,
for \\[jump-back] to bring back (CURSORS-PLACE): their anchors follow the
edits made from now on, kept only while the ring keeps the entry. Point's own
place before the command is not kept beside it."
  (push-position buffer (make-cursors-place places primary column))
  (setf (tuatara.buffer:buffer-local buffer 'selection-last-anchor) nil))

(defun track-position (editor)
  "After every command, record the previous point in the buffer's position ring
when point moved, or while cursors stand there, the formation they left when
they moved (TRACK-CURSORS). The previous point is kept as an anchor made while
it was valid, so it follows the text through whatever the command changed;
one not put in the ring is moved along, not made again. Runs from the
post-command functions."
  (let* ((b (tuatara.display:window-buffer (editor-window editor)))
         (version (tuatara.buffer:buffer-version b))
         (now (tuatara.buffer:buffer-point b))
         (last (tuatara.buffer:buffer-local b 'selection-last-anchor))
         (cursors (track-cursors b (editor-this-command editor))))
    (when (and last
               (not cursors)
               (/= (tuatara.text:anchor-position last version) now)
               (not (eq (editor-this-command editor) 'jump-back)))
      (push-position b last)
      (setf last nil))
    (if last
        (tuatara.text:anchor-move last version now)
        (setf (tuatara.buffer:buffer-local b 'selection-last-anchor) (tuatara.text:make-anchor version now)))))

(define-command jump-back (:cursors :once)
  "Rotate to the next stored position in the ring and jump there; press again
to cycle. Meant for taking back a mis-keyed jump. Cursors that ended (a key
they do not have, \\`C-g' twice, a click) are one position of the ring, and
so is each place cursors moved from, whatever moved them: reaching it brings
every one of them back there, each with its selection, in NORMAL state, one
movement further back at each press."
  (let* ((b (current-buffer))
         (ring (tuatara.buffer:buffer-local b 'position-ring '())))
    (if (null ring)
        (message "No positions recorded yet")
        (let* ((index (mod (+ (tuatara.buffer:buffer-local b 'position-index 0) (1- (max 1 (prefix)))) (length ring)))
               (entry (nth index ring)))
          (setf (tuatara.buffer:buffer-local b 'position-index) (mod (1+ index) (length ring)))
          (if (cursors-place-p entry)
              (bring-back-cursors b entry (format nil "position ~a of ~a" (1+ index) (length ring)))
              (progn (goto (tuatara.text:anchor-position entry (tuatara.buffer:buffer-version b)))
                     (message "Position ~a of ~a" (1+ index) (length ring))))))))

;;; Marking the expression around point

(defun expression-pairs (buffer position count)
  "The COUNT bracketed expressions around POSITION in BUFFER, innermost first,
as (START . END) from an opening bracket to after its closing one: by the
grammar where BUFFER has one, so brackets in strings, comments and character
literals do not count, else by the brackets in the text."
  (let ((syntax (ready-syntax buffer)))
    (if syntax
        (tuatara.syntax:enclosing-pairs syntax position count)
        (tuatara.syntax:text-enclosing-pairs (tuatara.buffer:buffer-text buffer) position count))))

(defun select-expression-at (inner)
  "Select the bracketed expression around point, without its brackets when
INNER; see select-sexp-inside."
  (let* ((b (current-buffer))
         (state (and (eq (editor-last-command *editor*) (editor-this-command *editor*))
                     (tuatara.buffer:buffer-mark-active-p b)
                     (tuatara.buffer:buffer-local b 'select-sexp-state)))
         (anchor (if state (car state) (point)))
         (levels (+ (if state (cdr state) 0) (max 1 (prefix))))
         (pairs (expression-pairs b anchor levels)))
    (if (< (length pairs) levels)
        (progn (message "Not inside a balanced expression") (note-nothing-found))
        (destructuring-bind (open . close) (car (last pairs))
          (let ((start (if inner (1+ open) open))
                (end (if inner (1- close) close)))
            (if (and inner (>= start end))
                (progn (message "Empty expression") (note-nothing-found))
                (progn
                  (fresh-selection b)
                  (setf (tuatara.buffer:buffer-mark b) end
                        (tuatara.buffer:buffer-mark-active-p b) t
                        (tuatara.buffer:buffer-local b 'select-sexp-state) (cons anchor levels))
                  (goto start)
                  (message (if inner "Marked inner expression" "Marked outer expression")))))))))

(define-command select-sexp-inside ()
  "Select what is inside the bracketed expression around point, its brackets
left out: point at the start, the mark at the end. Point on a bracket means
that bracket's pair. In a language with a grammar, brackets in strings,
comments and character literals do not count. With \\[universal-argument] N, the Nth pair out;
pressed again at once, the next pair out."
  (select-expression-at t))

(define-command select-sexp ()
  "Select the bracketed expression around point, its brackets included: point
at the start, the mark at the end. As select-sexp-inside for which pair."
  (select-expression-at nil))

;;; Selecting functions, types, parameters, comments, tests, entries and elements

(define-command select-function-inside ()
  "Select the body of the function around point: the block of a Rust fn or
closure, the body of a shell function, the forms of a Lisp defun, defmacro,
defgeneric, defmethod or lambda after its lambda list. Point at the start,
the mark at the end. Pressed again at once, or with \\[universal-argument] N,
the next function out."
  (mark-text-object "function" t))

(define-command select-function ()
  "Select all of the function around point. Pressed again at once, or with
\\[universal-argument] N, the next function out."
  (mark-text-object "function" nil))

(define-command select-type-inside ()
  "Select the body of the type around point: the fields, variants or items of
a Rust struct, enum, union, trait or impl; in Lisp, what follows the name in a
defclass, defstruct, define-condition or deftype. Pressed again at once, or
with \\[universal-argument] N, the next type out."
  (mark-text-object "class" t))

(define-command select-type ()
  "Select all of the type around point. Pressed again at once, or with
\\[universal-argument] N, the next type out."
  (mark-text-object "class" nil))

(define-command select-parameter-inside ()
  "Select the parameter or argument around point: of a Rust function's
parameters, a call's arguments or a generic's parameters; of a shell command's
arguments; of a Lisp lambda list or a call's arguments. Pressed again at once,
or with \\[universal-argument] N, the next one out."
  (mark-text-object "parameter" t))

(define-command select-parameter ()
  "Select the parameter or argument around point with the comma after it.
Pressed again at once, or with \\[universal-argument] N, the next one out."
  (mark-text-object "parameter" nil))

(define-command select-comment-inside ()
  "Select the comment around point."
  (mark-text-object "comment" t))

(define-command select-comment ()
  "Select the comment around point with the comment lines right before and
after it."
  (mark-text-object "comment" nil))

(define-command select-test-inside ()
  "Select the body of the test around point: a Rust function marked #[test], a
Python function whose name begins with test, a Go TestX or BenchmarkX, and the
tests of Zig, Elixir, Dart, Julia and others, as the language's rules know
them. Pressed again at once, or with \\[universal-argument] N, the next test
out."
  (mark-text-object "test" t))

(define-command select-test ()
  "Select all of the test around point. Pressed again at once, or with
\\[universal-argument] N, the next test out."
  (mark-text-object "test" nil))

(define-command select-entry-inside ()
  "Select the key or the value at point of the entry around it: of a key and
its value in JSON, YAML or TOML, a field of a struct, an item of a list, as
the language's rules know them. Pressed again at once, or with
\\[universal-argument] N, the next one out."
  (mark-text-object "entry" t))

(define-command select-entry ()
  "Select all of the entry around point, its key and value or the list's
item. Pressed again at once, or with \\[universal-argument] N, the next entry
out."
  (mark-text-object "entry" nil))

(define-command select-element-inside ()
  "Select what is between the tags of the element around point: in HTML, XML,
JSX, Svelte and Vue. Pressed again at once, or with \\[universal-argument] N,
the next element out."
  (mark-text-object "xml-element" t))

(define-command select-element ()
  "Select all of the element around point, its tags too. Pressed again at
once, or with \\[universal-argument] N, the next element out."
  (mark-text-object "xml-element" nil))

;;; Commenting lines

(defun on-selected-lines (function)
  "Call FUNCTION with the current buffer and the start and end of its
selection, or point twice when it has none, for the lines they touch; the
selection ends. Returns what FUNCTION returns."
  (let ((b (current-buffer)))
    (multiple-value-bind (start end) (region-or-point b)
      (prog1 (funcall function b start end)
        (setf (tuatara.buffer:buffer-mark-active-p b) nil)))))

(define-command toggle-comment-lines ()
  "Comment the lines the selection touches, or the current line, or uncomment
them when they are all commented: with the language's marker (;; in Lisp, //
in Rust, # in shell scripts and Org) at their smallest indentation, or each
line between the two a comment has where it has an end (<!-- --> in HTML,
/* */ in CSS). The selection ends."
  (comment-lines-said (on-selected-lines #'comment-or-uncomment-lines)))

;;; Indenting lines

(define-command indent-selection-or-line ()
  "Indent the lines the selection touches, or the current line, as the
language's mode indents them. The selection ends."
  (when (eq (on-selected-lines (lambda (buffer start end) (indent-lines buffer start end :later t))) :none)
    (message "No indentation rules for ~a" (or (buffer-mode-name (current-buffer)) "this buffer"))))

;;; Repeating a change with its selection

(defvar *text-object-commands-found* nil
  "TEXT-OBJECT-COMMANDS as last found, with the keymap generation it was
found in: (GENERATION . COMMANDS).")

(defun text-object-commands ()
  "The commands NORMAL state selects a text object with: those it binds under
\\`m' that make a selection of a kind (a word, a sentence, a pair ...). Found
again only when keys have changed."
  (let ((kept *text-object-commands-found*))
    (if (and kept (eql (car kept) *keymaps-generation*))
        (cdr kept)
        (let ((prefix (lookup-key *tuatara-normal-keymap* (tuatara.frontend:parse-key-sequence "m")))
              (commands '()))
          (when (keymap-p prefix)
            (map-keymap-bindings (lambda (keys command)
                                   (declare (ignore keys))
                                   (when (uiop:string-prefix-p "SELECT-" (symbol-name command))
                                     (pushnew command commands)))
                                 (list prefix)))
          (cdr (setf *text-object-commands-found* (cons *keymaps-generation* commands)))))))

(defparameter *repeat-selection-largest* (* 64 1024)
  "The most octets a selection may hold to be made again when the command
that took it is repeated (\\[repeat]); a larger one is not measured.")

(defun selection-remaker (buffer)
  "A function of no arguments that makes again, from point, a selection like
BUFFER's active one: the text object that made it, as many times; else the
same number of whole lines, a rectangle as many rows by as many columns, or
the same number of characters, counted only when it is called. NIL when
BUFFER has none, or one larger than *REPEAT-SELECTION-LARGEST*."
  (when (and (tuatara.buffer:buffer-mark-active-p buffer)
             (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer)
               (<= (- end start) *repeat-selection-largest*)))
    (let ((maker (tuatara.buffer:buffer-local buffer 'selection-maker))
          (rope (tuatara.buffer:buffer-text buffer)))
      (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer)
        (cond ((consp maker)
               (destructuring-bind (command . count) maker
                 (lambda ()
                   (set-prefix *editor* (and (> count 1) count) t)
                   (funcall (find-command command)))))
              ((rectangle-live-p buffer)
               (multiple-value-bind (left right) (rectangle-columns buffer)
                 (lambda ()
                   (rectangle-mark-mode)
                   (vertical-motion (tuatara.text:rope-count-newlines rope start end))
                   (char-motion (- right left 1)))))
              ((line-selection-anchor buffer)
               (let ((last (max start (tuatara.buffer:buffer-forward-char buffer end -1))))
                 (lambda ()
                   (set-prefix *editor* (1+ (tuatara.text:rope-count-newlines rope start last)) t)
                   (select-lines))))
              (t
               (lambda ()
                 (let ((characters (if (tuatara.text:rope-indexed-p rope)
                                       (- (tuatara.text:byte->char rope end) (tuatara.text:byte->char rope start))
                                       (tuatara.text:rope-count-chars rope start end))))
                   (start-selection)
                   (char-motion characters)))))))))

(defun note-selection-before (editor command)
  "Before COMMAND runs, keep how to make the active selection again, should
COMMAND act on it (NOTE-SELECTION-AFTER)."
  (declare (ignore command))
  (setf (tuatara.buffer:buffer-local (current-buffer) 'selection-before)
        (and (editor-window editor) (selection-remaker (current-buffer)))))

(defun note-selection-after (editor)
  "After a command: one that took the selection it found (no selection after
it) is repeated with that selection made again (*REPEAT-SELECTION*); one that
made or grew a selection is noted as what made it, a text object's command
with how many it took, anything else as a selection to measure."
  (let* ((buffer (current-buffer))
         (before (tuatara.buffer:buffer-local buffer 'selection-before))
         (command (editor-this-command editor))
         (entry (editor-repeatable editor)))
    (setf (tuatara.buffer:buffer-local buffer 'selection-before) nil)
    (cond ((not (tuatara.buffer:buffer-mark-active-p buffer))
           (setf (tuatara.buffer:buffer-local buffer 'selection-maker) nil)
           (when (and before entry (eq (car entry) command))
             (setf *repeat-selection* (cons entry before))))
          ((member command (text-object-commands))
           (let ((maker (tuatara.buffer:buffer-local buffer 'selection-maker)))
             (setf (tuatara.buffer:buffer-local buffer 'selection-maker)
                   (cons command (+ (if (and (consp maker) (eq (car maker) command) before) (cdr maker) 0)
                                    (max 1 (or (second entry) 1)))))))
          (t (setf (tuatara.buffer:buffer-local buffer 'selection-maker) :measured)))))

