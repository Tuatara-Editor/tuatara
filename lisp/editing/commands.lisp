;;;; lisp/editing/commands.lisp --- Base editing commands with Emacs-like behaviour.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; One implementation per behaviour: the standard bindings and the modal keys
;;;; both call these.

(in-package #:tuatara.defaults)

(defun prefix (&optional (default 1))
  "The numeric prefix argument of the current command, or DEFAULT."
  (or (prefix-argument) default))

(defparameter *insert-count-limit* 10000000
  "The most characters or lines a count may insert at once (C-u 100 x): more
would take the editor away for too long.")

(defun repeated-text (text count)
  "TEXT COUNT times over, as one string."
  (let ((out (make-string (* count (length text)))))
    (dotimes (i count out)
      (replace out text :start1 (* i (length text))))))

(defun insert-blank-lines (buffer position count &key group)
  "Insert COUNT line ends of BUFFER's kind (a newline, or a carriage return
and a newline in a Windows file) at POSITION, as one change with the one
before when GROUP is true, and return where they end. Each makes a blank
line; a carriage return before POSITION or a newline after it is never split
from its partner (UNJOINED-LINE-ENDS)."
  (tuatara.buffer:buffer-insert buffer position
                                (tuatara.buffer:unjoined-line-ends
                                 buffer position (repeated-text (tuatara.buffer:buffer-newline buffer) count))
                                :group group))

(defun insert-count (&optional (n (prefix)))
  "The count of a command that inserts that many: N, the prefix argument (or
1) unless given; an error when it is negative or more than
*INSERT-COUNT-LIMIT*."
  (cond ((minusp n) (refuse "Repetition argument has to be non-negative"))
        ((> n *insert-count-limit*)
         (refuse "~:d is more than can be inserted at once (at most ~:d)" n *insert-count-limit*))
        (t n)))

;;; Point kept out of folds

(defvar *point-before-command* nil
  "The buffer of the selected window and its point before the command running, (BUFFER . POINT).")

(defvar *version-before-command* nil
  "The version of the selected window's buffer before the command running, to
tell whether the command changed it.")

(defun note-point-before-command (editor command)
  "Pre-command function: remember the selected buffer's point and version, for
KEEP-POINT-OUT-OF-FOLDS and the functions run after a command that look at
what it changed."
  (declare (ignore command))
  (let ((buffer (selected-window-buffer editor)))
    (when buffer
      (setf *point-before-command* (cons buffer (tuatara.buffer:buffer-point buffer))
            *version-before-command* (tuatara.buffer:buffer-version buffer)))))

(defun keep-point-out-of-folds (editor)
  "Post-command function: a point the command moved into a fold, or into the
lines search filters hide, goes to its end when it came from before the
fold, else to its start (TUATARA.DISPLAY:POINT-OUT-OF-FOLDS)."
  (let* ((buffer (selected-window-buffer editor))
         (before (and buffer (eq (car *point-before-command*) buffer) (cdr *point-before-command*))))
    (when (and buffer (tuatara.display:buffer-hides-p buffer))
      (tuatara.display:point-out-of-folds buffer before))))

(defun widen-to-show (buffer byte)
  "Widen BUFFER when the octet BYTE is outside the part of it shown, saying
so, for a jump there: one never lands at the edge instead. Made while
BUFFER's narrowing is lifted for a change, the jump has it stay widened."
  (when (or (/= byte (tuatara.buffer:within-narrowing buffer byte))
            (tuatara.buffer:lifted-narrowing-outside-p buffer byte))
    (tuatara.buffer:widen-buffer buffer)
    (tuatara.buffer:let-go-of-lifted-narrowing buffer)
    (let ((line (tuatara.io:buffer-known-line-number buffer byte)))
      ;; seen whatever the command says after it
      (say-with-command-messages "Widened ~a to show line ~:[…~;~:*~:d~]"
                                 (tuatara.buffer:buffer-name buffer)
                                 (and line (user-count-number line :line))))))

(defun goto-shown (buffer byte &key (open byte))
  "Put BUFFER's point at the octet BYTE, the fold that hides OPEN (BYTE unless
given) opened first, so that point is never inside what is hidden; BUFFER
widened first, and that said, when BYTE is outside the part of it shown."
  (widen-to-show buffer byte)
  (let ((fold (tuatara.display:fold-at buffer open)))
    (when fold (tuatara.display:unfold-region buffer (car fold) (cdr fold))))
  (setf (tuatara.buffer:buffer-point buffer) byte))

(defun point ()
  "Point of the current buffer."
  (tuatara.buffer:buffer-point (current-buffer)))

(defun goto (byte)
  "Move point of the current buffer to BYTE."
  (setf (tuatara.buffer:buffer-point (current-buffer)) byte))

;;; Motion

(defparameter *beyond-plain-octets* (cons 13 (loop for octet from 128 below 256 collect octet))
  "The octets that may be part of a character of more than one: those past ASCII, and a carriage return.")

(defun plain-steps (rope byte count forward)
  "How many characters of ROPE on from BYTE (back from it unless FORWARD), no
more than COUNT, are sure to be an octet each: a run of ASCII, but for the
last of it, which an accent may follow, or a newline whose carriage return is
before it. 0 in a file not all arrived yet. O(log n + COUNT)."
  (let* ((size (tuatara.text:rope-octet-length rope))
         (beside (if forward byte (1- byte))))
    (if (or (not (< -1 beside size)) (tuatara.text:rope-holes rope) (>= (tuatara.text:rope-octet rope beside) 128))
        0
        (let* ((bound (if forward (min size (+ byte count 1)) (max 0 (- byte count 1))))
               (end (if forward
                        (or (tuatara.text:rope-find-any-octet rope *beyond-plain-octets* :start byte :end bound) bound)
                        (let ((at (tuatara.text:rope-find-any-octet rope *beyond-plain-octets*
                                                                    :start bound :end byte :from-end t)))
                          (if at (1+ at) bound)))))
          (max 0 (min count (1- (abs (- end byte)))))))))

(defun cluster-forward (buffer byte &optional (count 1))
  "Byte offset COUNT characters as a reader counts them after BYTE in BUFFER
\(before, for a negative COUNT), clamped to the text: grapheme clusters, a
letter with its accents or an emoji with its skin tone one step
\(TUATARA.TEXT:ROPE-NEXT-BOUNDARY), a carriage return and the newline after it
one step in a :CRLF buffer (TUATARA.BUFFER:BUFFER-FORWARD-CHAR). For a large
COUNT, runs of ASCII are stepped over at once (PLAIN-STEPS)."
  (let ((rope (tuatara.buffer:buffer-text buffer)) (left (abs count)) (forward (plusp count)))
    (loop while (plusp left)
          do (let ((plain (if (> left 64) (plain-steps rope byte left forward) 0)))
               (if (plusp plain)
                   (setf byte (if forward (+ byte plain) (- byte plain)) left (- left plain))
                   (let ((next (if forward
                                   (max (tuatara.buffer:buffer-forward-char buffer byte)
                                        (tuatara.text:rope-next-boundary rope byte t))
                                   (min (tuatara.buffer:buffer-forward-char buffer byte -1)
                                        (tuatara.text:rope-previous-boundary rope byte t)))))
                     (when (= next byte) (return))
                     (setf byte next)
                     (decf left)))))
    byte))

(defun rectangle-char-motion (count)
  "Move the corner of the rectangle at point COUNT characters along its line
(back when negative): past the end of the line a column at a time, where the
corner stands in the columns beyond, but never back past its start."
  (let* ((b (current-buffer))
         (p (point))
         (start (tuatara.buffer:buffer-line-start b p))
         (end (tuatara.buffer:buffer-line-end b p))
         ;; the columns the corner stands past the line's end
         (beyond (- (rectangle-point-column b) (tuatara.display:buffer-screen-column b p)))
         (n (abs count)))
    (if (plusp count)
        (loop while (and (plusp n) (zerop beyond) (< p end))
              do (setf p (cluster-forward b p)) (decf n)
              finally (incf beyond n))
        (let ((back (min n beyond)))
          (decf beyond back) (decf n back)
          (loop while (and (plusp n) (> p start))
                do (setf p (cluster-forward b p -1)) (decf n))))
    (goto p)
    (keep-rectangle-column b (+ (tuatara.display:buffer-screen-column b p) beyond))))

(defun char-motion (count)
  "Move point COUNT characters on, back when negative, across lines, a letter
with its accents or an emoji with its skin tone one character (CLUSTER-FORWARD);
in the hex view, COUNT octets."
  (unless (hex-motion :octet count)
    (goto (let* ((target (cluster-forward (current-buffer) (point) count))
                 (rope (tuatara.buffer:buffer-text (current-buffer)))
                 (hole (tuatara.text:rope-hole-at rope target)))
            (cond ((null hole) target)
                  ((plusp count) (tuatara.text:rope-next-boundary rope (1- (cdr hole))))
                  (t (tuatara.text:rope-char-start rope (max 0 (1- (car hole))))))))))

(defun edge-words (forward narrowed)
  "What is said of a motion or a change that found nowhere to go: \"End of
buffer\" when FORWARD, else \"Beginning of buffer\"; \"End of the part
shown\" and \"Beginning of the part shown\" when NARROWED."
  (if narrowed
      (if forward "End of the part shown" "Beginning of the part shown")
      (if forward "End of buffer" "Beginning of buffer")))

(defun fail-play-at-edge (forward)
  "While recorded keys play, fail the play (NOTE-COMMAND-FAILED): a motion
found nowhere to go at the end of the current buffer when FORWARD, else at its
start (of the part shown, when it is narrowed), which the echo area says
\(EDGE-WORDS). Outside a play, nothing is said."
  (when (keys-playing-p)
    (message "~a" (edge-words forward (tuatara.buffer:buffer-narrowed-p (current-buffer))))
    (note-command-failed)))

(defvar *nothing-found* nil
  "While a command runs at one of many cursors, a list of one element, made
true when the command finds nothing there to go to or select
\(NOTE-NOTHING-FOUND), so that the cursor is dropped; NIL otherwise.")

(defun note-nothing-found ()
  "Say that the command running now found nothing to go to or select, as a
search with no match: the command failed (NOTE-COMMAND-FAILED), and run at
many cursors, the cursor it ran at is dropped."
  (when *nothing-found*
    (setf (car *nothing-found*) t))
  (note-command-failed))

(defun motion-place (by-line)
  "Where the cursor is, as a motion compares it before and after: in the hex
view, its octet; with BY-LINE, the start of its line, or of its row where long
lines wrap at a word's edge; else point."
  (let ((b (current-buffer)))
    (cond ((hex-view-here-p) (tuatara.display:hex-point b))
          ((not by-line) (point))
          ((and (buffer-soft-wrap b) (not (rectangle-live-p b)))
           (tuatara.display:window-row-start (current-window) (point)))
          (t (tuatara.buffer:buffer-line-start b (point))))))

(declaim (inline call-failing-play-at-edge))
(defun call-failing-play-at-edge (count by-line motion)
  "Call MOTION, a function moving the cursor COUNT characters, or lines with
BY-LINE (back when COUNT is negative). While recorded keys play, a motion that
leaves the cursor where it was, or on the same line, has met the buffer's start
or end and fails the play (FAIL-PLAY-AT-EDGE)."
  (if (or (zerop count) (not (keys-playing-p)))
      (funcall motion)
      (let ((before (motion-place by-line)))
        (funcall motion)
        (when (= before (motion-place by-line))
          (fail-play-at-edge (plusp count))))))

(define-command forward-char ()
  "Move point forward one character (or the prefix argument's worth); in the
hex view, one octet. In a rectangle, the corner at point moves on past the end
of the line rather than on to the next. While recorded keys play, moving at
the end of the buffer fails the play."
  (let ((n (prefix)))
    (if (rectangle-live-p (current-buffer))
        (rectangle-char-motion n)
        (call-failing-play-at-edge n nil (lambda () (char-motion n))))))

(define-command backward-char ()
  "Move point backward one character (or the prefix argument's worth); in the
hex view, one octet. In a rectangle, the corner at point stops at the start of
the line. While recorded keys play, moving at the start of the buffer fails
the play."
  (let ((n (- (prefix))))
    (if (rectangle-live-p (current-buffer))
        (rectangle-char-motion n)
        (call-failing-play-at-edge n nil (lambda () (char-motion n))))))

(defun move-to-line-start ()
  "Move point to the start of its line; in the hex view, of its row of octets."
  (unless (hex-motion :row-start)
    (goto (tuatara.buffer:buffer-line-start (current-buffer) (point)))))

(defun move-to-line-end ()
  "Move point to the end of its line, before its newline; in the hex view, of
its row of octets."
  (unless (hex-motion :row-end)
    (goto (tuatara.buffer:buffer-line-end (current-buffer) (point)))))

(defun soft-wrap-row (buffer)
  "The row of the selected window that point is on, where BUFFER's long lines
wrap at a word's edge (\\[soft-wrap-mode]) and no rectangle is live; else NIL."
  (when (and (buffer-soft-wrap buffer) (not (rectangle-live-p buffer)))
    (let ((window (current-window)))
      (aref (tuatara.display:window-layout-rows window (tuatara.display:window-row-start window (point)) 1) 0))))

(define-command beginning-of-line ()
  "Move point to the start of the current line; where long lines wrap at a
word's edge (\\[soft-wrap-mode]), of the screen row it is on; in the hex
view, of the row of octets."
  (let ((row (soft-wrap-row (current-buffer))))
    (if row
        (goto (tuatara.display:row-start row))
        (move-to-line-start))))

(define-command end-of-line ()
  "Move point to the end of the current line, before its newline; where long
lines wrap at a word's edge (\\[soft-wrap-mode]), of the screen row it is
on; in the hex view, of the row of octets."
  (let ((row (soft-wrap-row (current-buffer))))
    (if row
        (goto (tuatara.display:row-position-at row most-positive-fixnum))
        (move-to-line-end))))

(defun buffer-tenths (buffer count)
  "The start of the line after the place COUNT tenths of the way through BUFFER, or through the part of it shown."
  (let* ((start (tuatara.buffer:buffer-start buffer)) (end (tuatara.buffer:buffer-end buffer))
         (place (max start (min end (+ start (floor (* count (- end start)) 10))))))
    (min end (next-line-start buffer (tuatara.text:rope-char-start (tuatara.buffer:buffer-text buffer) place)))))

(defun jump-to-edge (edge tenths)
  "Go to EDGE of the current buffer or, with a count, TENTHS tenths of the way
through it (BUFFER-TENTHS), the mark left where point was unless the region is
active or \\[universal-argument] alone was given."
  (let ((b (current-buffer)) (count (prefix-count)))
    (unless (or (region-active-p b) (and (prefix-argument) (not count)))
      (push-mark))
    (goto (if count (buffer-tenths b tenths) edge))))

(define-command beginning-of-buffer ()
  "Move point to the start of the buffer. In a narrowed buffer, to the start of
the part shown (\\[narrow-to-region]). With a count N, to the start of a line N
tenths of the way through it. The mark is left where point was (the mark
before on the mark ring), unless the region is active or
\\[universal-argument] was given."
  (unless (hex-motion :start)
    (jump-to-edge 0 (prefix))))

(define-command end-of-buffer ()
  "Move point to the end of the buffer. In a narrowed buffer, to the end of
the part shown (\\[narrow-to-region]). With a count N, to the start of a line N
tenths of the way back from it. The mark is left where point was (the mark
before on the mark ring), unless the region is active or
\\[universal-argument] was given."
  (unless (hex-motion :end)
    (jump-to-edge (tuatara.buffer:buffer-size (current-buffer)) (- 10 (prefix)))))

(defvar *vertical-motion-commands* '(next-line previous-line)
  "The commands that move point up and down: run one after another, they keep
to the column the first started from.")

(defun text-line-start-away (buffer position lines)
  "The start of the line LINES lines below the one holding POSITION in BUFFER
(above when negative), the first or last line when there are fewer, folds or
not: by the line numbers where they are known, else by looking for the
newlines, so that moving never waits for a large file's lines to be counted."
  (if (tuatara.buffer:buffer-indexed-p buffer)
      (let ((line (tuatara.buffer:buffer-line-number buffer position)))
        (tuatara.buffer:buffer-goto-line
         buffer (max 0 (min (+ line lines) (1- (tuatara.buffer:buffer-line-count buffer))))))
      (tuatara.display:step-lines (tuatara.buffer:buffer-text buffer) position lines)))

(defun lines-between (buffer from to)
  "How many lines there are from the line starting at FROM in BUFFER down to
the one starting at TO, FROM not after TO: by the line numbers where they are
known, else by looking for the newlines between."
  (if (tuatara.buffer:buffer-indexed-p buffer)
      (- (tuatara.buffer:buffer-line-number buffer to) (tuatara.buffer:buffer-line-number buffer from))
      (let ((rope (tuatara.buffer:buffer-text buffer)) (n 0) (line from))
        (loop while (< line to)
              do (setf line (1+ (tuatara.text:rope-line-end rope line)))
                 (incf n))
        n)))

(defun visible-line-start-away (buffer position lines)
  "The start of the line LINES lines a window shows below the one holding
POSITION in BUFFER (above when negative), the first or last when there are
fewer: a line whose end a fold hides, and the text the fold hides, count as
one line. The lines between folds are stepped over at once, as
TEXT-LINE-START-AWAY steps; each fold on the way is found by halving."
  (let ((pos (tuatara.display:visible-line-start buffer position))
        (left (abs lines)))
    (if (plusp lines)
        (loop
          (let ((target (text-line-start-away buffer pos left))
                (fold (tuatara.display:fold-from buffer pos)))
            (when (or (null fold) (>= (car fold) target)) (return target))
            ;; the plain lines down to the one the fold hides the end of, then that line as one
            (let ((line (tuatara.buffer:buffer-line-start buffer (car fold))))
              (decf left (lines-between buffer pos line))
              (when (<= left 0) (return line))
              (let* ((end (tuatara.display:visible-line-end buffer line))
                     (next (text-line-start-away buffer end 1)))
                (when (<= next end) (return line))
                (setf pos next)
                (when (zerop (decf left)) (return pos))))))
        (loop
          (let ((target (text-line-start-away buffer pos (- left)))
                (fold (tuatara.display:fold-before buffer pos)))
            (when (or (null fold) (< (cdr fold) target)) (return target))
            ;; the plain lines up to the one after the fold, then the fold's line as one
            (let ((after (text-line-start-away buffer (cdr fold) 1)))
              (when (or (<= after (cdr fold)) (> after pos)) (return target))
              (decf left (lines-between buffer after pos))
              (when (<= left 0) (return target))
              (setf pos (tuatara.display:visible-line-start buffer (1- after)))
              (when (zerop (decf left)) (return pos))))))))

(defun line-start-away (buffer position lines)
  "The start of the line LINES lines below the one holding POSITION in BUFFER
(above when negative), the first or last line when there are fewer. Lines
are those a window shows: where BUFFER has folds, a line whose end a fold
hides goes with the text hidden as one line (VISIBLE-LINE-START-AWAY), and
the lines search filters hide are passed over."
  (if (and (/= lines 0) (tuatara.display:buffer-hides-p buffer))
      (visible-line-start-away buffer position lines)
      (text-line-start-away buffer position lines)))

(defun vertical-motion (lines)
  "Move point LINES lines down (up if negative), keeping the goal column across
consecutive vertical motions; in the hex view, LINES rows of octets. The corner
of a rectangle keeps its column on a shorter line, standing past its end."
  (when (hex-motion :row lines) (return-from vertical-motion nil))
  (when (and (buffer-soft-wrap (current-buffer)) (not (rectangle-live-p (current-buffer))))
    (return-from vertical-motion (row-motion (current-window) (current-buffer) lines)))
  (let* ((b (current-buffer)) (w (current-window))
         (vertical-p (member (editor-last-command *editor*) *vertical-motion-commands*))
         ;; the column on the screen, a tab and a wide character as wide as shown; a
         ;; rectangle's corner where it stands, past a short line's end too
         (goal (or (and vertical-p (tuatara.display:window-goal-column w))
                   (rectangle-point-column b)))
         (line (line-start-away b (point) lines)))
    (setf (tuatara.display:window-goal-column w) goal)
    (goto (tuatara.display:buffer-move-to-screen-column b line goal))
    (keep-rectangle-column b goal)))

(defun row-motion (window buffer lines)
  "Move point LINES rows of WINDOW down (up when negative), where BUFFER's long
lines wrap at a word's edge, keeping its column in the row across vertical
motions one after another."
  (let* ((point (tuatara.buffer:buffer-point buffer))
         (vertical-p (member (editor-last-command *editor*) *vertical-motion-commands*))
         (start (tuatara.display:window-row-start window point))
         (here (aref (tuatara.display:window-layout-rows window start 1) 0))
         (goal (or (and vertical-p (tuatara.display:window-goal-column window))
                   (tuatara.display:row-column-of here point)
                   0))
         (target (tuatara.display:row-away window point lines)))
    (setf (tuatara.display:window-goal-column window) goal)
    (goto (tuatara.display:row-position-at target goal))))

(define-command next-line ()
  "Move point down one line (or the prefix argument's worth), keeping the column
when possible; where long lines wrap at a word's edge (\\[soft-wrap-mode]), one
row. While recorded keys play, moving down on the last line fails the play."
  (let ((n (prefix)))
    (call-failing-play-at-edge n t (lambda () (vertical-motion n)))))

(define-command previous-line ()
  "Move point up one line (or the prefix argument's worth), keeping the column
when possible; where long lines wrap at a word's edge (\\[soft-wrap-mode]), one
row. While recorded keys play, moving up on the first line fails the play."
  (let ((n (- (prefix))))
    (call-failing-play-at-edge n t (lambda () (vertical-motion n)))))

(define-command forward-word ()
  "Move point to the end of the next word (or the prefix argument's worth,
back with a negative one): past what is not a word, then past the word. No
further than *TEXT-SCAN-LIMIT* octets, which is said at once."
  (let ((n (prefix)))
    (goto (if (minusp n) (words-backward (current-buffer) (point) (- n)) (words-forward (current-buffer) (point) n)))))

(define-command backward-word ()
  "Move point to the start of the previous word (or the prefix argument's
worth, forward with a negative one). No further than *TEXT-SCAN-LIMIT*
octets, which is said at once."
  (let ((n (prefix)))
    (goto (if (minusp n) (words-forward (current-buffer) (point) (- n)) (words-backward (current-buffer) (point) n)))))

(defun parse-line-number (string)
  "The integer in STRING, ignoring the commas, underscores and spaces people
use to group digits (100,000,000); NIL when there is none."
  (parse-integer (remove-if (lambda (c) (find c ",_ ")) string) :junk-allowed t))

(define-command goto-line ()
  "Move point to the start of a line number read from the minibuffer, the
first line numbered as *LINE-NUMBER-START* says (1 as standard), the mark left
where it was unless the region is active; a number past the last line goes to
the last, one below the first is refused. Digits may be grouped as the mode
line shows them: 100,000,000. In the hex view, go to an offset instead (0x for
hex). While a large file's lines are still being counted, a line in its first
64 MB is found at once; one further in waits until the count has passed it,
not for the whole file. A line outside the part shown of a narrowed buffer
widens it, and that is said."
  (if (hex-view-here-p)
      (hex-goto-offset)
      (let ((n (parse-line-number (read-string "Go to line: ")))
            (b (current-buffer)))
        (if n
            (let ((line (user-count-index n :line)))
              (unless (region-active-p b) (push-mark))
              (goto-shown b (or (and (not (tuatara.buffer:buffer-indexed-p b))
                                     (or (tuatara.buffer:buffer-scan-line b line)
                                         (wait-for-counting b line)))
                                (tuatara.buffer:buffer-goto-line b line))))
            (message "Not a number")))))

(defun scroll-by-count (window direction)
  "Scroll WINDOW as a scroll command does, DIRECTION 1 forward or -1 back: with
a prefix argument, that many rows, the other way when it is negative; else by
nearly a screenful, the rows it shows, where long lines wrap, the other way
with a minus alone. Where lines are cut off at the edge and the window can go
no further that way, a screenful goes along point's line instead, sideways
\(WINDOW-PAGE-SIDEWAYS)."
  (if (and (prefix-argument) (not (eq (prefix-count :other-way) :other-way)))
      (tuatara.display:window-scroll window (* direction (prefix)))
      (let ((start (tuatara.display:window-start window)) (direction (if (prefix-argument) (- direction) direction)))
        (when (= start (tuatara.display:window-scroll
                        window (* direction (max 1 (- (tuatara.display:window-height window) 2)))))
          (tuatara.display:window-page-sideways window direction)))))

(define-command scroll-up-command (:cursors :once)
  "Scroll the window forward by nearly a screenful: by the rows it shows, where
long lines wrap. With a count, that many rows; back when it is negative, and
with a minus alone back by nearly a screenful."
  (scroll-by-count (current-window) 1))

(define-command scroll-down-command (:cursors :once)
  "Scroll the window backward by nearly a screenful: by the rows it shows, where
long lines wrap. With a count, that many rows; forward when it is negative, and
with a minus alone forward by nearly a screenful."
  (scroll-by-count (current-window) -1))

(define-setting *wheel-scroll-lines* 3
  "How many lines a turn of the mouse wheel scrolls the window under the
mouse (\\[scroll-by-wheel]).
- a whole number, 1 or more: the lines. 3 as standard."
  :values (integer 1 *))

(define-command scroll-by-wheel (:cursors :once)
  "Scroll the window under the mouse, else the selected one, as the mouse wheel
turned: *WHEEL-SCROLL-LINES* lines on for \\`<wheel-down>', back for
\\`<wheel-up>'; that window's point stays in view."
  (let* ((key (editor-this-key *editor*))
         (column (and key (tuatara.frontend:key-column key)))
         (row (and key (tuatara.frontend:key-row key))))
    (tuatara.display:window-scroll (or (and row (window-at-cell column row)) (current-window))
                                   (* (if (and key (eq (tuatara.frontend:key-base key) :wheel-up)) -1 1)
                                      *wheel-scroll-lines*))))

(define-command recenter (:cursors :once)
  "Scroll so that the current line is in the middle of the window."
  (tuatara.display:window-recenter (current-window)))

;;; Balanced expressions

(defparameter *sexp-boundary-octets*
  (append tuatara.text:*blank-octets* tuatara.text:*bracket-octets*)
  "The octets of the characters that end a symbol: blanks and brackets.")

(defun sexp-boundary-p (char)
  "True for the characters that end a symbol (*SEXP-BOUNDARY-OCTETS*), and for
NIL, the end of the text."
  (or (null char) (and (find (char-code char) *sexp-boundary-octets*) t)))

(defparameter *text-scan-limit* (* 64 1024 1024)
  "The most octets looked through, about a tenth of a second's worth, for
what is found by the text alone: a bracket's partner (past it the brackets
count as not balancing), a paragraph's end, a delimiter's pair. So that a
stray bracket, or a file of gigabytes without a blank line, costs no more.")

(defun scan-limit-words ()
  "*TEXT-SCAN-LIMIT* in words: \"64 MB\"."
  (let ((mb (/ *text-scan-limit* (* 1024 1024))))
    (if (>= mb 1) (format nil "~d MB" (round mb)) (format nil "~d bytes" *text-scan-limit*))))

(defun symbol-run-end (buffer position &key backward)
  "Where the symbol at POSITION of BUFFER ends, or with BACKWARD where the one
before POSITION begins: the next character that ends a symbol
(SEXP-BOUNDARY-P), or the end of the text. Refused when *TEXT-SCAN-LIMIT*
comes first."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (scan (if backward (max 0 (- position *text-scan-limit*)) (min size (+ position *text-scan-limit*))))
         (found (if backward
                    (tuatara.text:rope-find-any-octet rope *sexp-boundary-octets* :start scan :end position :from-end t)
                    (tuatara.text:rope-find-any-octet rope *sexp-boundary-octets* :start position :end scan))))
    (cond (found (if backward (1+ found) found))
          ((= scan (if backward 0 size)) scan)
          (t (refuse "No ~:[end~;start~] of the expression within ~a" backward (scan-limit-words))))))

;;; Words, read by their octets

(defparameter *word-or-wide-octets*
  (loop for octet below 256 when (or (>= octet 128) (alphanumericp (code-char octet))) collect octet)
  "The octets that may make a word character (WORD-CHAR-P): an ASCII letter or
digit, or any octet past ASCII, which only its character can tell.")

(defparameter *not-ascii-word-octets*
  (loop for octet below 256 unless (and (< octet 128) (alphanumericp (code-char octet))) collect octet)
  "The octets that are not an ASCII letter or digit.")

(defun word-run-end (buffer position word limit)
  "The first position from POSITION in BUFFER, below LIMIT, whose character is
not a word character (WORD-CHAR-P) when WORD is true, or is one when WORD is
NIL, a mark joined to a character (COMBINING-MARK-P) going with it; LIMIT when
there is none. Octets that settle nothing, ASCII ones, are
passed over a window at a time."
  (let ((rope (tuatara.buffer:buffer-text buffer)) (p position))
    (loop
      (when (>= p limit) (return limit))
      (let ((q (tuatara.text:rope-find-any-octet rope (if word *not-ascii-word-octets* *word-or-wide-octets*)
                                                 :start p :end limit)))
        (cond ((null q) (return limit))
              ((< (tuatara.text:rope-octet rope q) 128) (return q))
              (t (let ((char (tuatara.buffer:buffer-char-at buffer q)))
                   (if (or (combining-mark-p char) (eq (not (word-char-p char)) (not word)))
                       (setf p (tuatara.buffer:buffer-forward-char buffer q))
                       (return q)))))))))

(defun word-run-start (buffer position word limit)
  "The last position back from POSITION in BUFFER, above LIMIT, where the
character before is not a word character (WORD-CHAR-P) when WORD is true, or
is one when WORD is NIL, a mark joined to a character (COMBINING-MARK-P) going
with it; LIMIT when there is none. Octets that settle nothing, ASCII ones, are passed over a window at a time."
  (let ((rope (tuatara.buffer:buffer-text buffer)) (p position))
    (loop
      (when (<= p limit) (return limit))
      (let ((q (tuatara.text:rope-find-any-octet rope (if word *not-ascii-word-octets* *word-or-wide-octets*)
                                                 :start limit :end p :from-end t)))
        (cond ((null q) (return limit))
              ((< (tuatara.text:rope-octet rope q) 128) (return (1+ q)))
              (t
               ;; the octet past ASCII ends a character: that character decides, or the one its marks are on
               (let* ((start (tuatara.buffer:buffer-forward-char buffer (1+ q) -1))
                      (char (tuatara.buffer:buffer-char-at buffer start)))
                 (loop while (and (combining-mark-p char) (> start limit))
                       do (setf start (tuatara.buffer:buffer-forward-char buffer start -1)
                                char (tuatara.buffer:buffer-char-at buffer start)))
                 (if (or (combining-mark-p char) (eq (not (word-char-p char)) (not word)))
                     (setf p start)
                     (return (1+ q))))))))))

(defun words-forward (buffer position count &optional (limit (tuatara.buffer:buffer-end buffer)))
  "Where COUNT words forward of POSITION end in BUFFER, as forward-word goes:
past what is not a word, then past the word; no further than LIMIT (the end
of the text, or of the part shown of a narrowed buffer), where it stops at
once whatever the count. Refused when *TEXT-SCAN-LIMIT* comes first."
  (let* ((scan (min limit (+ position *text-scan-limit*))) (p position))
    (loop repeat count
          until (>= p limit)
          do (setf p (word-run-end buffer p nil scan))
             (when (and (= p scan) (< scan limit)) (refuse "No word within ~a" (scan-limit-words)))
             (setf p (word-run-end buffer p t scan))
             (when (and (= p scan) (< scan limit)) (refuse "No end of the word within ~a" (scan-limit-words))))
    p))

(defun words-backward (buffer position count &optional (limit (tuatara.buffer:buffer-start buffer)))
  "Where COUNT words back from POSITION begin in BUFFER, as backward-word goes;
no further back than LIMIT (the start of the text, or of the part shown of a
narrowed buffer), where it stops at once whatever the count.
Refused when *TEXT-SCAN-LIMIT* comes first."
  (let* ((scan (max limit (- position *text-scan-limit*))) (p position))
    (loop repeat count
          until (<= p limit)
          do (setf p (word-run-start buffer p nil scan))
             (when (and (= p scan) (> scan limit)) (refuse "No word within ~a before point" (scan-limit-words)))
             (setf p (word-run-start buffer p t scan))
             (when (and (= p scan) (> scan limit)) (refuse "No start of the word within ~a" (scan-limit-words))))
    p))

(defun quoted-group-start (buffer position)
  "Where the expression whose opening bracket is at POSITION of BUFFER starts:
at the quote characters before the bracket (' ` , # and @, as in '(a b)), or
at the bracket when there are none or they go with what stands before them, a
word or another group's end."
  (let ((p position))
    (loop repeat 8
          while (member (buffer-char-before buffer p) '(#\' #\` #\, #\# #\@))
          do (setf p (tuatara.buffer:buffer-forward-char buffer p -1)))
    (let ((before (buffer-char-before buffer p)))
      (if (or (null before) (blank-char-p before) (find before tuatara.text:*openers*)) p position))))

(defun sexp-end-after (buffer position)
  "The byte offset where the balanced expression after POSITION in BUFFER ends,
by the text alone: skipping whitespace, then a bracketed group with any quote
before it, or a symbol. Brackets in strings and comments are not told apart. A
second value is false when the brackets do not balance (no partner before the
end of the text, or within *TEXT-SCAN-LIMIT* octets); the offset is then just
after the bracket. A symbol without its end within *TEXT-SCAN-LIMIT* is
refused."
  (let* ((p (skip-blanks buffer position)) (balanced t)
         (c (tuatara.buffer:buffer-char-at buffer p)))
    (flet ((opener-at-p (p)
             (let ((c (tuatara.buffer:buffer-char-at buffer p)))
               (and c (find c tuatara.text:*openers*)))))
      (unless (or (null c) (find c tuatara.text:*closers*))
        (let ((end (if (opener-at-p p) p (symbol-run-end buffer p))))
          (if (and (opener-at-p end) (or (= end p) (= p (quoted-group-start buffer end))))
              (let ((partner (tuatara.text:rope-bracket-match (tuatara.buffer:buffer-text buffer) end
                                                              :limit *text-scan-limit*)))
                (setf p (or partner (tuatara.buffer:buffer-forward-char buffer end))
                      balanced (and partner t)))
              (setf p end)))))
    (values p balanced)))

(defun sexp-start-before (buffer position)
  "The byte offset where the balanced expression ending at or before POSITION in
BUFFER begins, by the text alone: skipping whitespace backward, then a bracketed
group or a symbol with any quote before it. Brackets in strings and comments are
not told apart. A second value is false when the brackets do not balance (no
partner after the start of the text, or within *TEXT-SCAN-LIMIT* octets); the
offset is then that of the bracket. A symbol without its start within
*TEXT-SCAN-LIMIT* is refused."
  (let ((p position) (balanced t))
    (setf p (skip-blanks buffer p :backward t))
    (let ((c (buffer-char-before buffer p)))
      (cond ((null c))
            ((find c tuatara.text:*closers*)
             (let ((start (tuatara.text:rope-bracket-match (tuatara.buffer:buffer-text buffer) p :backward t
                                                           :limit *text-scan-limit*)))
               (if start
                   (setf p (quoted-group-start buffer start))
                   (setf p (tuatara.buffer:buffer-forward-char buffer p -1) balanced nil))))
            ((find c tuatara.text:*openers*))
            (t (setf p (symbol-run-end buffer p :backward t)))))
    (values p balanced)))

(defun ready-syntax (buffer)
  "BUFFER's syntax tree once it is up to date, after a moment's wait for a
parse under way; NIL when BUFFER is not parsed."
  (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
    (and syntax (tuatara.syntax:syntax-ready-tree syntax) syntax)))

(defun skip-blanks (buffer position &key backward (octets tuatara.text:*blank-octets*))
  "POSITION of BUFFER moved over spaces, tabs and line ends, or over the
characters of OCTETS, a list of ASCII codes: forward to the first character
that is none of them, or the end of the text; with BACKWARD, back to just after
the last one before it that is none of them, or the start. In a narrowed
buffer, the end and start of the part shown; POSITION itself when it is past
them already. O(log n + distance moved)."
  (let ((bound (if backward (tuatara.buffer:buffer-start buffer) (tuatara.buffer:buffer-end buffer))))
    (if (if backward (<= position bound) (>= position bound))
        position
        (tuatara.text:rope-skip-octets (tuatara.buffer:buffer-text buffer) position octets
                                       :backward backward :bound bound))))

(defun sexp-end-at (buffer position)
  "Where the balanced expression after POSITION in BUFFER ends, as
forward-sexp moves: the position after it, or the end of the text when only
blanks follow. Else NIL and why, as a second value: :END when a closing
bracket comes first, POSITION being at the end of the expression around it;
:UNBALANCED when the next bracket has no partner."
  (let* ((syntax (ready-syntax buffer))
         (end (if syntax (tuatara.syntax:expression-end syntax position) :text)))
    (case end
      ((nil) (values nil :end))
      (:unbalanced (values nil :unbalanced))
      (:text (if (find (tuatara.buffer:buffer-char-at buffer (skip-blanks buffer position)) tuatara.text:*closers*)
                 (values nil :end)
                 (multiple-value-bind (end balanced) (sexp-end-after buffer position)
                   (if balanced (values end nil) (values nil :unbalanced)))))
      (t (values end nil)))))

(defun sexp-start-at (buffer position)
  "Where the balanced expression before POSITION in BUFFER starts, as
backward-sexp moves, a quote before it included: its first position, or the
start of the text when only blanks come before. Else NIL and why: :START when
an opening bracket comes first, POSITION being at the start of the
expression around it; :UNBALANCED when the bracket before has no partner."
  (let* ((syntax (ready-syntax buffer))
         (start (if syntax (tuatara.syntax:expression-start syntax position) :text)))
    (case start
      ((nil) (values nil :start))
      (:unbalanced (values nil :unbalanced))
      (:text (let ((before (skip-blanks buffer position :backward t)))
               (if (and (plusp before)
                        (find (tuatara.buffer:buffer-char-at buffer
                                                             (tuatara.buffer:buffer-forward-char buffer before -1))
                              tuatara.text:*openers*))
                   (values nil :start)
                   (multiple-value-bind (start balanced) (sexp-start-before buffer position)
                     (if balanced (values start nil) (values nil :unbalanced))))))
      (t (values start nil)))))

(defun sexp-motion (buffer position count)
  "Where COUNT balanced expressions on from POSITION in BUFFER end, or where
COUNT back from it start when COUNT is negative, as forward-sexp moves; else
NIL and why, as SEXP-END-AT and SEXP-START-AT say it, for the first that
fails."
  (let ((p position))
    (dotimes (i (abs count) p)
      (multiple-value-bind (next why) (if (plusp count) (sexp-end-at buffer p) (sexp-start-at buffer p))
        (unless next (return (values nil why)))
        (setf p next)))))

(defun sexp-failure-message (why)
  "Say why a balanced expression could not be moved over: WHY as SEXP-END-AT
and SEXP-START-AT give it."
  (message (ecase why
             (:end "At the end of the expression around point")
             (:start "At the start of the expression around point")
             (:unbalanced "The brackets do not balance"))))

(defun move-by-sexps (count)
  "Move point over COUNT balanced expressions, back when COUNT is negative,
one at a time, saying why when it cannot go on."
  (let ((b (current-buffer)))
    (dotimes (i (abs count))
      (multiple-value-bind (next why) (sexp-motion b (point) (if (plusp count) 1 -1))
        (unless next (sexp-failure-message why) (return))
        (goto next)))))

(define-command forward-sexp ()
  "Move forward over a balanced expression. In a language with a grammar that
is the next expression as the grammar reads it: a word, or a bracketed group,
a string or a quoted form taken whole, comments passed over; strings, comments
and character literals never count as brackets. Elsewhere it is a symbol, or a
bracketed group with the quote before it. At a closing bracket it stops: the
expression around point ends there. With a count, that many; a negative count
moves backward."
  (move-by-sexps (prefix)))

(define-command backward-sexp ()
  "Move backward over a balanced expression, the opposite of forward-sexp: a
quote before the expression goes with it. At an opening bracket it stops: the
expression around point starts there. With a count, that many; a negative
count moves forward."
  (move-by-sexps (- (prefix))))

;;; Inserting and deleting

(defvar *post-self-insert-functions* '()
  "Functions called with the buffer and the character just typed, after
self-insert-command put it in (not under a count, and not in the hex view):
what closes a delimiter as it is typed. Their changes join the character's
undo step.")

(defvar *before-self-insert-functions* '()
  "Functions asked, with the buffer and the character just typed, before
self-insert-command puts it in (not under a count, not with an input method,
and not in the hex view): the first to answer true has dealt with the key
itself, and nothing is inserted.")

(defvar *delete-backward-functions* '()
  "Functions asked, with the buffer, before \\[delete-backward-char] deletes the
character before point without a count: the first to answer true has done the
deleting itself (both halves of an empty pair, say).")

(define-command self-insert-command ()
  "Insert the character that invoked this command, prefix-argument times.
Consecutively typed characters form one undo group. With an input method on
\(\\[set-input-method]), and no count, the character goes through its rules."
  (let* ((key (editor-this-key *editor*))
         (method (and key (null (prefix-argument)) (buffer-input-method))))
    (when (and key (characterp (tuatara.frontend:key-base key)))
      (flet ((typed () (make-string (insert-count) :initial-element (tuatara.frontend:key-base key))))
        (cond
          ((and method (not (hex-view-here-p)))
           ;; through the buffer's input method; what it takes as typed goes on as typing does
           (when (input-method-type (current-buffer) method (tuatara.frontend:key-base key))
             (run-hook *post-self-insert-functions* (current-buffer) (tuatara.frontend:key-base key))))
          ((hex-view-here-p)
           ;; the hex view types over octets: hex digits, or characters in its text
           (hex-type (typed)))
          ((and *before-self-insert-functions* (not (prefix-argument))
                (run-hook-until-success *before-self-insert-functions* (current-buffer)
                                        (tuatara.frontend:key-base key)))
           nil)
          (t
           (goto (tuatara.buffer:buffer-insert (current-buffer) (point) (typed) :group (typing-goes-on-p)))
           (unless (prefix-argument)
             (run-hook *post-self-insert-functions* (current-buffer) (tuatara.frontend:key-base key)))))))))

(defun insert-lines-alone (buffer lines)
  "Put LINES, strings, in BUFFER at point each on a line of its own and return
the octet where the first starts and the octet after the last. On a line
holding only blanks they replace the blanks; elsewhere the line is split at
point, so that no text of it shares a line with them. Point is left after them."
  (flet ((text-between-p (start end)
           (not (tuatara.text:blank-text-p (tuatara.buffer:buffer-string buffer :start start :end end)))))
    (let* ((point (tuatara.buffer:buffer-point buffer))
           (line-start (tuatara.buffer:buffer-line-start buffer point))
           (line-end (tuatara.buffer:buffer-line-end buffer point))
           (blank (not (text-between-p line-start line-end)))
           (newline (tuatara.buffer:buffer-newline buffer))
           (before (and (not blank) (text-between-p line-start point)))
           (after (and (not blank) (text-between-p point line-end)))
           (text (format nil "~{~a~}" (loop for (line . more) on lines collect line when more collect newline)))
           (from (if blank line-start point))
           (first (+ from (if before (length newline) 0)))
           (end (+ first (length (tuatara.text:string-octets text)))))
      (tuatara.buffer:buffer-edit
       buffer (vector (tuatara.text:make-edit
                       from (if blank line-end point)
                       (tuatara.text:string-octets
                        (concatenate 'string (if before newline "") text (if after newline ""))))))
      (setf (tuatara.buffer:buffer-point buffer) end)
      (values first end))))

;;; Indenting lines

(defvar *typed-line* nil
  "True while the line being indented was just begun (by \\`RET' or NORMAL state's
\\<normal>\\[tuatara-open-below]): a node that ends on the line before reaches
on to it where the indentation rules allow (@extend), so that the new line is
indented as inside that node.")

(defun line-indentation (buffer line)
  "The number of spaces and tabs the line starting at LINE in BUFFER begins
with, whether the line holds nothing else, and the column its text starts at
(a tab to the next tab stop, BUFFER-TAB-WIDTH), as three values."
  (rope-line-blanks (tuatara.buffer:buffer-text buffer) line (buffer-tab-width buffer)))

(defun range-last-place (buffer start end)
  "A place on the last line of BUFFER's range START below END: END, or the
octet before it when END is a line's start, so that a range ending there
leaves that line out."
  (if (and (> end start) (= end (tuatara.buffer:buffer-line-start buffer end)))
      (tuatara.buffer:buffer-forward-char buffer end -1)
      end))

(defun code-block-window (rope from to first stop width)
  "Which lines of a block of code in ROPE from octet FROM below TO are read to
indent its lines from the one starting at FIRST to the one starting at STOP,
and the column they are read from, as three values: where the lines read
begin and end, and the block's own indentation, the column its first line
holding more than blanks begins at (that of the line opening the block when it
has none), a tab going to the next of the stops WIDTH columns apart. A line at
that column or less is one of the code's top level. The lines read begin at
the block's start or at the nearest such line above FIRST with a blank line
before it, where a definition or statement of the top level begins, and end
after the first such line below STOP, so that the language reads the whole of
what holds the lines. They reach at most *INJECTION-REACH* octets each way,
past which they begin at the nearest line of the top level above FIRST, else
at the least indented line, and are read from its column or FIRST's, the
smaller. So the block's own indentation and the first line read come from the
block, wherever in a long block the lines are. Complexity: O(the lines looked
at)."
  (let* ((reach tuatara.syntax:*injection-reach*)
         (base (loop for line = from then (1+ (tuatara.text:rope-line-end rope line))
                     while (and (< line to) (<= (- line from) reach))
                     do (multiple-value-bind (count blank column) (rope-line-blanks rope line width)
                          (declare (ignore count))
                          (unless blank (return column)))
                     finally (return (nth-value 2 (rope-line-blanks rope (tuatara.text:rope-line-start
                                                                          rope (max 0 (1- from)))
                                                                    width)))))
         (cut nil)
         (low (loop with nearest = nil and least = first and least-column = most-positive-fixnum and below = nil
                    for line = first then above
                    while (> line from)
                    for above = (tuatara.text:rope-line-start rope (1- line))
                    while (<= (- first above) reach)
                    do (multiple-value-bind (count blank column) (rope-line-blanks rope above width)
                         (declare (ignore count))
                         (cond (blank (when below (return below)))
                               (t (when (< column least-column) (setf least above least-column column))
                                  (when (and (<= column base) (null nearest)) (setf nearest above))))
                         (setf below (and (not blank) (<= column base) above)))
                    finally (return (cond ((<= line from) from)
                                          (nearest)
                                          ((= least first) first)
                                          (t (multiple-value-bind (count blank column)
                                                 (rope-line-blanks rope first width)
                                               (declare (ignore count))
                                               (setf cut (max base (if blank
                                                                       least-column
                                                                       (min least-column column)))))
                                             least)))))
         (high (loop with after = (1+ (tuatara.text:rope-line-end rope stop))
                     for line = after then (1+ (tuatara.text:rope-line-end rope line))
                     while (and (< line to) (<= (- line after) reach))
                     do (multiple-value-bind (count blank column) (rope-line-blanks rope line width)
                          (declare (ignore count))
                          (when (and (not blank) (<= column base))
                            (return (min to (1+ (tuatara.text:rope-line-end rope line))))))
                     finally (return (min to line)))))
    (values low high (or cut base))))

(defun code-block-indents (buffer from to code-mode start end blank-lines)
  "How the lines of a block of code in BUFFER from octet FROM below TO, in a
language of its own (MODE-CODE-BLOCKS) edited in the major mode CODE-MODE, are
indented from the line holding START to the one holding END, as
MODE-INDENT-LINES gives it: by CODE-MODE's rules, the block's lines read as
the text of a file of that language, with the block's own indentation, the
column its first line holding more than blanks begins at, kept as the column
they begin from; a line less indented than that is set in to it. Only the
lines around those indented that make up the code holding them are read
\(CODE-BLOCK-WINDOW), from the column it gives. :NONE when CODE-MODE has no
rules for indenting; none while the program parsing BUFFER's text is
starting, for a language whose rules need a syntax tree. Complexity: O(the
lines read), and one parse of them where the language's rules need a syntax
tree."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (width (tab-columns))
         (first (tuatara.text:rope-line-start rope start))
         (stop (tuatara.text:rope-line-start rope end)))
    (multiple-value-bind (low high base) (code-block-window rope from to first stop width)
      (let* ((octets (tuatara.text:rope-octets rope :start low :end high))
             ;; each line's start in OCTETS and where it ends there, after its newline
             (lines (loop for line = 0 then until
                          while (< line (length octets))
                          for until = (let ((newline (position 10 octets :start line)))
                                        (if newline (1+ newline) (length octets)))
                          collect (cons line until)))
             ;; where each line's text begins in OCTETS, the block's own indentation taken away
             (kept (mapcar (lambda (line)
                             (blanks-reach octets (car line) (cdr line) width base))
                           lines))
             (code (let ((made (make-array (loop for (nil . until) in lines
                                                 for keep in kept
                                                 sum (- until keep))
                                           :element-type '(unsigned-byte 8)))
                         (at 0))
                     (loop for (nil . until) in lines
                           for keep in kept
                           do (replace made octets :start1 at :start2 keep :end2 until)
                              (incf at (- until keep)))
                     (tuatara.text:make-rope made)))
             (code-starts (let ((at 0))
                            (map 'vector (lambda (line keep) (prog1 at (incf at (- (cdr line) keep)))) lines kept)))
             (starts (map 'vector (lambda (line) (+ low (car line))) lines))
             (mode (make-instance code-mode))
             (language (mode-language mode))
             (grammar (and language (not (tuatara.io:safe-visit-p buffer)) (grammar-on-p language)
                           (tuatara.syntax:find-grammar (language-grammar language)))))
        (flet ((indents (syntax)
                 (mode-indent-lines mode code syntax
                                    (svref code-starts (position first starts))
                                    (svref code-starts (position stop starts))
                                    blank-lines)))
          (let ((changes (if (and grammar (plusp (length code-starts)))
                             ;; no syntax tree while the parsing program starts: the lines stay as they are
                             (tuatara.syntax:with-text-syntax (syntax grammar code buffer)
                               (if syntax (indents syntax) '()))
                             (indents nil))))
            (if (eq changes :none)
                :none
                (loop with i = 0
                      for (line . column) in changes
                      do (loop until (= (svref code-starts i) line) do (incf i))
                      collect (cons (svref starts i) (+ base column))))))))))

(defun mode-line-indents (buffer start end blank-lines)
  "How BUFFER's major mode indents its lines from the one holding START to the
one holding END, as MODE-INDENT-LINES gives it; the lines of a block of code
in a language of its own (MODE-CODE-BLOCKS, a note's source blocks) are
indented as that language's mode indents them (CODE-BLOCK-INDENTS). :NONE
when there are no rules for indenting any of the lines."
  (let* ((mode (buffer-major-mode buffer))
         (rope (tuatara.buffer:buffer-text buffer))
         ;; a line just begun is not waited on: it is indented by the parse there is
         (blocks (mode-code-blocks mode buffer start end (not *typed-line*))))
    (flet ((own (from to) (mode-indent-lines mode rope (ready-syntax buffer) from to blank-lines)))
      (if (null blocks)
          (own start end)
          (let ((line (tuatara.text:rope-line-start rope start))
                (stop (tuatara.text:rope-line-start rope end))
                (changes '())
                (ruled nil))
            (flet ((take (found)
                     (unless (eq found :none)
                       (setf ruled t changes (revappend found changes)))))
              (loop for (from to code-mode) in blocks
                    for inside = (max line from)
                    do (when (< line from)
                         (take (own line (min stop (1- from)))))
                       (when (and (< inside to) (<= inside stop))
                         (take (code-block-indents buffer from to code-mode inside (min stop (1- to)) blank-lines)))
                       (setf line (max line to)))
              (when (<= line stop)
                (take (own line stop))))
            (if ruled (nreverse changes) :none))))))

(defun indent-lines (buffer start end &key blank-lines group later)
  "Indent the lines of BUFFER from the one holding START to the one ending the
range below END, each to the column its mode gives: each line as if those
before it were already indented. Blank lines are left alone unless
BLANK-LINES, and a line already at its column keeps its spaces and tabs; the
others are indented with spaces, or tabs and spaces where BUFFER wants tabs
(INDENTATION-TEXT). One undoable change, joining the one before when GROUP.
The lines of a block of code in a language of its own, a note's source
block, are indented as that language's mode indents them, from the block's
own indentation (MODE-LINE-INDENTS). With LATER, more lines than
*INDENT-LATER-LINES* indented by a syntax tree are worked out in the
background (INDENT-LINES-LATER). Returns how many lines changed, :LATER when
they are being worked out in the background, :NONE when the mode has no
rules for indenting, or :TOO-LARGE, having said so, for more text than is
indented at once (TOO-LARGE-HERE-P)."
  (when (too-large-here-p start end "Indenting")
    (return-from indent-lines :too-large))
  (let ((last (range-last-place buffer start end)))
    (if (and later (indent-lines-later buffer start last blank-lines))
        :later
        (let ((changes (let ((*tab-columns* (buffer-tab-width buffer)))
                         (mode-line-indents buffer start last blank-lines))))
          (if (eq changes :none)
              :none
              (apply-line-indents buffer changes blank-lines group))))))

(defun apply-line-indents (buffer changes blank-lines group)
  "Put each line of BUFFER that CHANGES, a list of (LINE . COLUMN) as
MODE-INDENT-LINES gives it, names at its column, as INDENT-LINES does, in one
undoable change, joining the one before when GROUP: blank lines left alone
unless BLANK-LINES, a line at its column already kept as it is. Returns how
many lines changed."
  (let ((edits (loop for (line . column) in changes
                     for (width blank current) = (multiple-value-list (line-indentation buffer line))
                     unless (or (and blank (not blank-lines)) (= current column))
                       collect (tuatara.text:make-edit line (+ line width)
                                                       (and (plusp column)
                                                            (tuatara.text:string-octets
                                                             (indentation-text buffer column)))))))
    (when edits
      (tuatara.buffer:buffer-edit buffer (coerce edits 'vector) :group group))
    (length edits)))

(defparameter *indent-later-lines* 1000
  "The most lines indented by a syntax tree on the editor's thread at once:
more are worked out in the background (INDENT-LINES-LATER).")

(defun indent-lines-later (buffer start last blank-lines)
  "Work out in the background how BUFFER's mode indents the lines from the one
holding START to the one holding LAST, when they are more than
*INDENT-LATER-LINES*, the mode indents by its syntax tree, which is ready, and
no block of code in another language is among them; then indent them as
INDENT-LINES does, in one undoable change, when BUFFER's text is still as it
was, else say it was not done. Never while recorded keys play or BUFFER has
cursors: the lines are indented at once then. Asked again while such work
for BUFFER is under way, it waits for that to be done, and is then asked of
the same lines (counted from the first) as they are. True when that is under
way. Complexity: O(lines) to see; the work itself in the background."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (mode (buffer-major-mode buffer))
         (language (mode-language mode))
         (first (tuatara.text:byte->line rope start))
         (final (tuatara.text:byte->line rope last))
         (syntax (and language (> (- final first) *indent-later-lines*)
                      (not (keys-playing-p)) (not (split-here-p buffer))
                      (language-compiled-query language :indent)
                      (null (mode-code-blocks mode buffer start last nil))
                      (ready-syntax buffer)))
         (waiting (tuatara.buffer:buffer-local buffer 'indent-later)))
    (cond ((null syntax) nil)
          (waiting
           ;; after the work under way, whose own change it must not take for another's
           (setf (cdr waiting) (append (cdr waiting) (list (list first final blank-lines))))
           (echo "Indenting the lines once those under way are done")
           t)
          (t (let ((copy (tuatara.syntax:copy-tree-pointer (tuatara.syntax:syntax-tree syntax))))
               (when copy
                 (indent-later-job buffer mode rope (tuatara.syntax:syntax-grammar syntax) copy start last blank-lines)
                 t))))))

(defun indent-later-job (buffer mode rope grammar copy start last blank-lines)
  "Start the work INDENT-LINES-LATER does for BUFFER of MODE, whose text is
ROPE, its tree COPY in GRAMMAR, let go once done with, for the lines from the
one holding START to the one holding LAST; the requests that came meanwhile
are taken up after it, or dropped with it when the text changed."
  (let ((version (tuatara.buffer:buffer-version buffer))
        (width (buffer-tab-width buffer))
        (cell (list :running))
        (applied nil))
    (setf (tuatara.buffer:buffer-local buffer 'indent-later) cell)
    (work-later buffer "indenting the lines"
                (lambda ()
                  (let ((*tab-columns* width))
                    (mode-indent-lines mode rope (tuatara.syntax:text-syntax grammar rope copy) start last
                                       blank-lines)))
                (lambda (changes)
                  (if (eq version (tuatara.buffer:buffer-version buffer))
                      (progn (setf applied t)
                             (message "Indented ~d line~:p" (apply-line-indents buffer changes blank-lines nil)))
                      (message "Indenting the lines was not done: the text changed meanwhile")))
                :finally (lambda ()
                           (tuatara.syntax:free-tree copy)
                           (when (eq cell (tuatara.buffer:buffer-local buffer 'indent-later))
                             (setf (tuatara.buffer:buffer-local buffer 'indent-later) nil))
                           (when (and applied (live-buffer-p buffer))
                             (loop for (first final blanks) in (cdr cell)
                                   for text = (tuatara.buffer:buffer-text buffer)
                                   for last = (tuatara.text:line->byte text final)
                                   ;; to the last line's end: a range ending at a line's start leaves it out
                                   do (indent-lines buffer (tuatara.text:line->byte text first)
                                                    (tuatara.buffer:buffer-line-end buffer last)
                                                    :blank-lines blanks :later t))))
                :between-commands t)
    (echo "Indenting the lines in the background")))

(define-setting *indent-new-lines* t
  "Whether a line is indented as it is begun. That is after \\`RET', and on a
line opened with NORMAL state's \\<normal>\\[tuatara-open-below] or
\\[tuatara-open-above]: the new line goes to its column as the language's mode
indents it (Lisp, Rust and shell scripts among them).
- t: indent new lines (the standard).
- nil: keep new lines at column 0."
  :values boolean)

(defun indent-typed-line (buffer &key group fresh)
  "Indent the line of BUFFER holding point, blank or not, as its mode indents
it, and put point where its text begins; nothing when the mode has no rules
for indenting or *INDENT-NEW-LINES* is NIL. The change joins the undoable one
before when GROUP. A blank line so indented is remembered, for
FORGET-TYPED-INDENTATION. A line just begun is indented by the syntax tree
there is, unless FRESH, as INDENT-TYPED-LINE-NOW says. When the code around
is not read in the editor's moment for it, the line takes the indentation of
the line before it, and its own is worked out in the background
\(MATCHES-LATER) and applied, joining the same undoable change, when nothing
has changed meanwhile."
  (when *indent-new-lines*
    (let ((copy nil))
      (flet ((now ()
               (handler-bind ((tuatara.syntax:matches-given-up
                                (lambda (condition)
                                  ;; copied before the tree read is let go: a block's own lasts only as long
                                  (let ((request (tuatara.syntax:matches-given-up-request condition)))
                                    (setf copy (and request (tuatara.syntax:copy-tree-pointer (second request))))))))
                 (indent-typed-line-now buffer :group group :fresh fresh))))
        (handler-case (now)
          (tuatara.syntax:matches-given-up (condition)
            (indent-as-line-before buffer)
            (unless (and (tuatara.syntax:matches-given-up-request condition)
                         (matches-later condition "indenting the new line"
                                        ;; others given up then: another round
                                        (lambda () (indent-typed-line buffer :group t :fresh t))
                                        :buffer buffer :copy copy))
              (when copy (tuatara.syntax:free-tree copy)))))))))

(defun indent-typed-line-now (buffer &key group fresh)
  "INDENT-TYPED-LINE's work, the line indented as its mode indents it,
MATCHES-GIVEN-UP signalled when the code is not read in time; by the syntax
tree there is, or with FRESH by one of the text as it is, waited for a
moment."
  (let ((line (tuatara.buffer:buffer-line-start buffer (point))))
    (unless (eq (let ((*typed-line* (not fresh))) (indent-lines buffer line line :blank-lines t :group group)) :none)
      (let ((line (tuatara.buffer:buffer-line-start buffer (point))))
        (multiple-value-bind (width blank) (line-indentation buffer line)
          (goto (+ line width))
          (when (and blank (plusp width))
            (setf (tuatara.buffer:buffer-local buffer 'typed-indentation)
                  (cons (tuatara.buffer:buffer-text buffer) line))))))))

(defun indent-as-line-before (buffer)
  "Give the line of BUFFER holding point the indentation of the line before
it, joining the undoable change before, and put point where its text begins."
  (let* ((line (tuatara.buffer:buffer-line-start buffer (point)))
         (before (and (plusp line) (tuatara.buffer:buffer-line-start buffer (1- line)))))
    (when before
      (multiple-value-bind (width) (line-indentation buffer line)
        (multiple-value-bind (blanks blank column) (line-indentation buffer before)
          (declare (ignore blanks blank))
          (let* ((text (indentation-text buffer column))
                 (octets (and (plusp (length text)) (tuatara.text:string-octets text))))
            (unless (string= text (tuatara.buffer:buffer-string buffer :start line :end (+ line width)))
              (tuatara.buffer:buffer-edit buffer (vector (tuatara.text:make-edit line (+ line width) octets))
                                          :group t))))))
    (multiple-value-bind (width) (line-indentation buffer (tuatara.buffer:buffer-line-start buffer (point)))
      (goto (+ (tuatara.buffer:buffer-line-start buffer (point)) width)))))

(defun forget-typed-indentation (buffer)
  "Take away the blanks INDENT-TYPED-LINE gave a blank line of BUFFER, as the
line is left with nothing typed on it: it stays empty, with no blanks at its
end, and undoing the change that began it undoes this too. True when it did."
  (let ((kept (shiftf (tuatara.buffer:buffer-local buffer 'typed-indentation) nil)))
    (when (and kept (eq (car kept) (tuatara.buffer:buffer-text buffer)))
      (let ((line (cdr kept)))
        (multiple-value-bind (width blank) (line-indentation buffer line)
          (when (and blank (plusp width))
            (tuatara.buffer:buffer-edit buffer (vector (tuatara.text:make-edit line (+ line width))) :group t)
            (goto line)
            t))))))

(defun in-string-or-comment-p (buffer position)
  "True when POSITION of BUFFER is inside a string or a comment, as its syntax
tree says when one is ready; NIL without one."
  (let ((syntax (ready-syntax buffer)))
    (and syntax (member (tuatara.syntax:text-kind-around syntax position) '(:string :comment)) t)))

(defgeneric mode-keeps-line-end-blanks-p (mode buffer start end)
  (:documentation "True when the blanks of BUFFER, in major mode MODE, from START below END
say something at the end of a line, so that \\[newline] leaves them there (in
Markdown two spaces break the line; in a patch every blank is the text's).")
  (:method (mode buffer start end)
    (declare (ignore mode buffer start end))
    nil))

(defmethod mode-keeps-line-end-blanks-p ((mode diff-mode) buffer start end)
  "A patch's blanks are those of the file it changes."
  (declare (ignore buffer start end))
  t)

(define-command newline ()
  "Insert a line end at point: a newline, or in a buffer whose lines end with a
carriage return and a newline (a Windows file), both; with a count, that many,
and none for 0. The new line is then indented as the language's mode indents
it, and the spaces left at the end of the line before go, outside strings and
comments (see *INDENT-NEW-LINES*). Two spaces or more after the words of a
Markdown line, which break the line there, stay, and so do a patch's."
  (let* ((b (current-buffer)) (n (insert-count)) (trimmed nil))
    (when (zerop n) (return-from newline))
    ;; a line just begun and left blank loses its blanks
    (forget-typed-indentation b)
    (when (and *indent-new-lines* (not (in-string-or-comment-p b (point))))
      (let ((start (space-bounds b (point))) (p (point)))
        (when (and (< start p) (not (mode-keeps-line-end-blanks-p (buffer-major-mode b) b start p)))
          (tuatara.buffer:buffer-delete b start p)
          (goto start)
          (setf trimmed t))))
    (goto (insert-blank-lines b (point) n :group trimmed))
    (indent-typed-line b :group t)))

(define-command insert-tab ()
  "Insert a tab character at point, whatever the tab settings say, or with a
count, that many; \\[tab-to-tab-stop] (tab-to-tab-stop) goes on to the next tab
stop as they say."
  (goto (tuatara.buffer:buffer-insert (current-buffer) (point) (repeated-text (string #\Tab) (insert-count)))))

(defparameter *typing-commands* '(self-insert-command delete-backward-char delete-forward-char delete-char)
  "The commands of typing: characters typed and deleted one after another undo
together, as one step, a whole stretch of typing in INSERT state with its
corrections taken back by one \\[undo].")

(defun typing-goes-on-p ()
  "True when the command before this one was typing too (*TYPING-COMMANDS*),
so that this one's change joins its undo step."
  (and (member (editor-last-command *editor*) *typing-commands*) t))

(defun show-fold-and-refuse (buffer fold message)
  "Show what FOLD of BUFFER, (START . END), hides, and refuse the command
with MESSAGE."
  (tuatara.display:unfold-region buffer (car fold) (cdr fold))
  (refuse "~a" message))

(defun refuse-hidden-deletion (buffer start end)
  "Refuse to delete the text of BUFFER from START below END when that would
take part of the text a fold hides, but not all of it: the fold is shown, so
that the same key, pressed again, deletes what can then be seen. A deletion
that takes a fold whole, such as a folded headline's line with all it hides,
goes ahead. Only the folds in that stretch are looked at."
  (refuse-hidden-deletions buffer (list (cons start end))))

(defgeneric mode-kill-follow-up (mode buffer start end)
  (:documentation "What MODE does once the text of BUFFER from START below END
is killed, asked before it is: a function of no arguments, called right after
the kill in the same command, or NIL for nothing more.")
  (:method (mode buffer start end)
    (declare (ignore mode buffer start end))
    nil))

(defun kill-span (buffer start end &key prepend split-at)
  "Kill the text of BUFFER from START below END (kill-text, PREPEND as it
takes it) and delete it, unless that would take part of the text a fold
hides (REFUSE-HIDDEN-DELETION); a carriage return and the newline after it
that an edge would part go together (TUATARA.BUFFER:WHOLE-LINE-ENDS). With
SPLIT-AT, a position between them, the text before it goes at the front of
the kill and the rest after it, so that kills made on both sides of point
read in order. Refused, nothing put on the kill ring, when the text reaches
outside the part of BUFFER shown. What the buffer's mode does after a kill
follows it (MODE-KILL-FOLLOW-UP). Returns where the text killed was, START
moved by what the mode changed."
  (multiple-value-setq (start end) (tuatara.buffer:whole-line-ends buffer start end))
  (tuatara.buffer:check-within-narrowing buffer start end)
  (refuse-hidden-deletion buffer start end)
  (let ((follow-up (mode-kill-follow-up (buffer-major-mode buffer) buffer start end)))
    (if (and split-at (< start split-at end))
        (kill-text (region-text buffer split-at end) :before (region-text buffer start split-at))
        (kill-text (region-text buffer start end) :prepend (or prepend (eql split-at end))))
    (tuatara.buffer:buffer-delete buffer start end)
    (if follow-up
        (let ((before (tuatara.buffer:buffer-version buffer)))
          (funcall follow-up)
          (tuatara.text:map-forward start before (tuatara.buffer:buffer-version buffer) :after))
        start)))

(defun span-end (span)
  "Where SPAN ends, a stretch written (START . END) or (START END ...)."
  (if (consp (cdr span)) (cadr span) (cdr span)))

(defun refuse-hidden-deletions (buffer spans)
  "Refuse a command that would delete the stretches SPANS of BUFFER (a list
or vector, each (START . END) or (START END), in any order) when any of them
would take part of the text a fold hides, but not all of it: nothing is
deleted anywhere, every such fold is shown, and the same key, pressed again,
deletes what can then be seen. Stretches that meet are taken as one, so that
together they may take a fold whole, as a folded headline's line with all it
hides. Only the folds in those stretches are looked at, and nothing at all
when BUFFER has no folds. A deletion that would change the lines search
filters hide is refused outright, whole or not (REFUSE-HIDDEN-LINES)."
  (let ((folds (tuatara.display:folds-now buffer)))
    (when folds
      (let ((merged (tuatara.text:merge-ranges
                     (map 'list (lambda (span)
                                  (let ((s (car span)) (e (span-end span)))
                                    (cons (min s e) (max s e))))
                          spans)))
            (cut '()))
        (dolist (span merged)
          ;; every fold the stretch cuts, each found from where the one before ends
          (loop with start = (car span)
                for (fold kind) = (multiple-value-list (tuatara.display:folds-cut folds start (cdr span)))
                while fold
                do (when (eq kind :hidden) (refuse-hidden-lines))
                   (push fold cut) (setf start (cdr fold))))
        (when cut
          (tuatara.display:unfold-ranges buffer (coerce (nreverse cut) 'simple-vector))
          (refuse "That would delete hidden text, shown now: the same key again deletes it"))))))

(defun refuse-hidden-lines ()
  "Refuse a command that would change the lines search filters hide: they
are never changed by an edit of the lines shown."
  (refuse "~a" (substitute-command-keys
               "That would change lines the search filters hide: \\[search-filter-remove-all] shows them")))

(defun check-hidden-lines (buffer start end)
  "Refuse a command that would rewrite the text of BUFFER from START below
END as a whole (sorting it, keeping or deleting lines, replacing all over it)
when search filters hide any of its lines there (REFUSE-HIDDEN-LINES,
TUATARA.DISPLAY:HIDDEN-LINES)."
  (let ((bounds (tuatara.display:hidden-bounds buffer))
        (leading (tuatara.display:hidden-leading-p buffer))
        (rope (tuatara.buffer:buffer-text buffer)))
    (when (and bounds (< start end)
               (loop for i from (* 2 (tuatara.runtime:bisect (k 0 (ash (length bounds) -1))
                                       (< (+ 2 (aref bounds (1+ (* 2 k)))) start)))
                       below (length bounds) by 2
                     while (< (aref bounds i) end)
                     thereis (multiple-value-bind (from to)
                                 (tuatara.display:hidden-lines rope (aref bounds i) (aref bounds (1+ i)) leading)
                               (and (< from end) (> to start)))))
      (refuse-hidden-lines))))

(defun check-writable (buffer)
  "Refuse, saying so, when BUFFER is read-only, as an edit to it would be
\(TUATARA.BUFFER:CHECK-NOT-READ-ONLY): for a command to say so before it
starts work that would end in that edit."
  (tuatara.buffer:check-not-read-only buffer))

(defun places-after-spans (spans first-length)
  "Where each of SPANS, a list of (START . END) in order and apart, is once
they are all taken away and FIRST-LENGTH octets put in at the first: a
vector, the position just after the first's new text, then each other's
start less the octets the spans before it lost. O(spans)."
  (let ((lost 0))
    (map 'vector (lambda (span)
                   (prog1 (+ (- (car span) lost) first-length)
                     (incf lost (- (cdr span) (car span)))))
         spans)))

(defparameter *rope-splice-octets* (* 1024 1024)
  "The octets from which a rope put in by DELETE-SPANS, made on a job's thread
\(MAKE-ROPE), is spliced in as it is rather than copied into an edit.")

(defun delete-spans (buffer spans &key replacements folds-checked before group)
  "Delete SPANS of BUFFER, each (START . END) or (START END ...), in order and
apart, as one change for undo: how text is taken away or replaced at many
places at once, at banked lines, the places of a split, cursors, a
rectangle's rows and a selection pasted over. With REPLACEMENTS, a list as
long as SPANS, each (a string, octets, a rope or NIL) goes in its span's
place. Refused, nothing changed, when BUFFER may not be written
\(CHECK-WRITABLE) and, unless FOLDS-CHECKED (every span that would was let go
of first), when that would take part of the text a fold hides, but not all of
it \(REFUSE-HIDDEN-DELETIONS). BEFORE, when given, is called once the change is
known to go ahead and before it is made. More octets than
*LARGE-EDIT-OCTETS* going, or as many coming (a string or octets, or a rope
of more than *ROPE-SPLICE-OCTETS*), with nothing put in but at the first
span, make one splice that copies nothing for undo
\(TUATARA.BUFFER:BUFFER-SPLICE-SPANS). GROUP joins the newest undo group.
Returns the positions just after each span's new text, a vector; NIL when
nothing changed. O(spans + octets put in), the folds looked at only in the
spans."
  (let* ((spans (map 'list (lambda (span) (cons (car span) (span-end span))) spans))
         (first (first replacements)))
    (check-writable buffer)
    (unless folds-checked (refuse-hidden-deletions buffer spans))
    (when before (funcall before))
    (if (and (every #'null (rest replacements))
             (or (> (tuatara.text:ranges-octets spans) tuatara.buffer:*large-edit-octets*)
                 ;; a rope made aside is spliced from a smaller size; a string's length counts its
                 ;; characters, each one octet at least
                 (if (tuatara.text:rope-p first)
                     (> (tuatara.text:rope-octet-length first) *rope-splice-octets*)
                     (> (length first) tuatara.buffer:*large-edit-octets*))))
        (let ((rope (and first (tuatara.text:make-rope first))))
          (and (tuatara.buffer:buffer-splice-spans
                buffer spans (and rope (plusp (tuatara.text:rope-octet-length rope)) rope))
               (places-after-spans spans (if rope (tuatara.text:rope-octet-length rope) 0))))
        (let ((edits (loop for (s . e) in spans
                           for rest = replacements then (rest rest)
                           for octets = (let ((text (first rest)))
                                          (etypecase text
                                            (null nil)
                                            (string (tuatara.text:string-octets text))
                                            ((array (unsigned-byte 8) (*)) (coerce text 'tuatara.text:octets))
                                            (tuatara.text:rope (tuatara.text:rope-octets text))))
                           collect (tuatara.text:make-edit s e (and octets (plusp (length octets)) octets)))))
          (when (some (lambda (edit) (or (< (tuatara.text:edit-start edit) (tuatara.text:edit-end edit))
                                         (plusp (tuatara.text:edit-insert-length edit))))
                      edits)
            (if replacements
                (tuatara.buffer:buffer-edit buffer (coerce edits 'simple-vector) :group group)
                (and (tuatara.buffer:buffer-edit buffer (coerce (remove-if (lambda (edit)
                                                                             (= (tuatara.text:edit-start edit)
                                                                                (tuatara.text:edit-end edit)))
                                                                           edits)
                                                                'simple-vector)
                                                 :group group)
                     (places-after-spans spans 0))))))))

(defun delete-characters (buffer count)
  "Delete COUNT characters of BUFFER after point (a negative COUNT, before
point), as \\[delete-char] does: a letter with its accents or an emoji with its
skin tone whole (CLUSTER-FORWARD), a carriage return and a newline both
\(TUATARA.BUFFER:WHOLE-LINE-ENDS). Text a fold hides is not deleted unseen:
the fold is shown instead."
  (let* ((p (point)) (other (cluster-forward buffer p count)))
    (multiple-value-bind (start end) (tuatara.buffer:whole-line-ends buffer (min p other) (max p other))
      (when (< start end)
        (refuse-hidden-deletion buffer start end)
        (tuatara.buffer:buffer-delete buffer start end :group (typing-goes-on-p))))))

(defun deletes-selection-p (command buffer)
  "True when COMMAND, run now in BUFFER, deletes the selection rather than a
character: \\[delete-backward-char] or \\[delete-forward-char] with some text
selected and no count, or one of 1."
  (and (member command '(delete-backward-char delete-forward-char))
       (= 1 (prefix))
       (selected-region buffer)
       t))

(defun delete-selection (buffer)
  "Delete BUFFER's selection, a rectangle as a block, keeping it nowhere: the
kill ring and the rectangle store stay as they were. A step to undo of its
own. A selection that takes part of the text a fold hides, but not all of it,
is not deleted: the fold is shown instead."
  (if (rectangle-live-p buffer)
      (funcall 'delete-selected-rectangle :store nil)
      (destructuring-bind (start end) (selected-region buffer)
        (multiple-value-bind (start end) (tuatara.buffer:whole-line-ends buffer start end)
          (delete-spans buffer (list (cons start end)))
          (goto start)
          (setf (tuatara.buffer:buffer-mark-active-p buffer) nil))))
  ;; so that what is typed next is a step to undo apart
  (setf (editor-this-command *editor*) 'delete-selection))

(define-command delete-char ()
  "Delete the character after point (with a count, that many; a negative one,
before point), a letter with its accents or an emoji with its skin tone whole
\(CLUSTER-FORWARD), a carriage return and a newline both
\(TUATARA.BUFFER:WHOLE-LINE-ENDS). A selection stays as it is;
\\[delete-forward-char] deletes it. Typing and deleting one after another undo
together. Text a fold hides is not deleted unseen: the fold is shown instead,
and the key pressed again deletes."
  (delete-characters (current-buffer) (prefix)))

(define-command delete-forward-char ()
  "Delete the selection when some text is selected, keeping it nowhere; else,
or with a count, the character after point, as \\[delete-char] does."
  (let ((b (current-buffer)))
    (if (deletes-selection-p 'delete-forward-char b)
        (delete-selection b)
        (delete-char))))

(define-command delete-backward-char ()
  "Delete the selection when some text is selected, keeping it nowhere; else,
or with a count, the character before point (with a count, that many; a
negative one, after point, as \\[delete-char] does): of a letter with accents,
the last accent alone, of an emoji with a skin tone, the tone; of a carriage
return and a newline, both, which end one line. Typing and deleting one after another
undo together. Text a fold hides is not deleted unseen: the fold is shown
instead, and the key pressed again deletes."
  (let ((b (current-buffer)) (n (prefix)))
    (cond ((deletes-selection-p 'delete-backward-char b) (delete-selection b))
          ((minusp n) (delete-characters b (- n)))
          ((and (null (prefix-argument)) (run-hook-until-done *delete-backward-functions* b)))
          (t (let* ((p (point))
                    (start (tuatara.buffer:whole-line-ends b (tuatara.buffer:buffer-forward-char b p (- n)) p)))
               (when (< start p)
                 (refuse-hidden-deletion b start p)
                 (tuatara.buffer:buffer-delete b start p :group (typing-goes-on-p)) (goto start)))))))

;;; The kill ring

(defvar *kill-commands* '(kill-line kill-region)
  "The commands that add to the kill ring, so that kills one right after
another join into one. A file that defines a kill command adds it here.")

(defun kill-command-p (command)
  "True for commands that add to the kill ring, so consecutive kills append."
  (member command *kill-commands*))

(define-setting *clipboard-size-limit* (* 8 1024 1024)
  "The most characters a kill may have and still go on the system clipboard.
A longer one stays on the kill ring only. Raise it to paste a larger kill in
other programs, at the cost of the memory the clipboard holds; lower it to
keep a large kill from being copied there at all, where a clipboard history
would keep it.
- a whole number, 0 or more: the most characters of a kill sent to the
  clipboard. 8 million as standard."
  :values (integer 0 *))

(define-setting *kill-ring-length* 120
  "The most kills the kill ring keeps; older ones are forgotten. Raise it to
yank text cut long ago; each kill kept holds its text in memory, up to
*KILL-RING-OCTETS* all together. Lower it to forget sooner.
- a whole number, 1 or more: how many kills are kept. 120 as standard."
  :values (integer 1 *))

(define-setting *kill-ring-octets* (* 64 1024 1024)
  "The most characters (octets, for a kill kept where it is) the kills on the
kill ring may hold together: past it the oldest are forgotten, the latest
always kept, however large. Lower it to hold less memory with kills.
- a whole number, 1 or more: the characters. 64 M (67,108,864) as standard.
- nil: no limit but *KILL-RING-LENGTH*."
  :values (or (member nil) (integer 1 *)))

(defun push-kill (text &key under)
  "Put TEXT first on the kill ring, or with UNDER second, under the newest
kill, forgetting the kills past *KILL-RING-LENGTH*, and the oldest past
*KILL-RING-OCTETS* together; the first is always kept."
  (if (and under (editor-kill-ring *editor*))
      (push text (rest (editor-kill-ring *editor*)))
      (push text (editor-kill-ring *editor*)))
  (let ((tail (nthcdr (1- (max 1 *kill-ring-length*)) (editor-kill-ring *editor*))))
    (when tail (setf (cdr tail) nil)))
  (when *kill-ring-octets*
    (let ((total 0))
      (loop for cell on (editor-kill-ring *editor*)
            do (incf total (kill-size (car cell)))
               (when (and (cdr cell) (> (+ total (kill-size (cadr cell))) *kill-ring-octets*))
                 (setf (cdr cell) nil)
                 (return))))))

(defvar *clipboard-sent* nil
  "The text last put on the system clipboard or taken from it, to tell what
another program copied from what is there already.")

(defun clipboard-allowed-p (buffer size)
  "True when text of BUFFER, SIZE long (in characters, or in octets for text
not read yet), may go to the system clipboard or the desktop's primary
selection: as *USE-SYSTEM-CLIPBOARD* says, SIZE no more than
*CLIPBOARD-SIZE-LIMIT*, and none of an encrypted file's text, which
\\[gpg-copy-to-clipboard] puts there on request."
  (and *use-system-clipboard* (<= size *clipboard-size-limit*) (not (tuatara.io:buffer-plaintext-p buffer))))

(defun send-to-clipboard (text)
  "Put TEXT on the system clipboard when CLIPBOARD-ALLOWED-P says it may go: a
kill kept as a rope (too large for it) does not."
  (when (and *editor* (stringp text) (clipboard-allowed-p (current-buffer) (length text))
             (tuatara.frontend:frontend-set-clipboard (editor-frontend *editor*) text))
    (setf *clipboard-sent* text)))

(defun take-in-clipboard (&key under)
  "Before a paste: when another program has copied text to the system
clipboard since, put it first on the kill ring. With UNDER, after a kill that
did not go to the clipboard, put it second, under that kill, which is newer."
  (when (and *use-system-clipboard* *editor*)
    (let ((text (tuatara.frontend:frontend-clipboard (editor-frontend *editor*))))
      (when (and text (plusp (length text))
                 (not (equal text *clipboard-sent*))
                 (not (equal text (first (editor-kill-ring *editor*)))))
        (push-kill text :under under)
        (setf *clipboard-sent* text)))))

(defun span-texts (buffer spans &key string)
  "The text of SPANS of BUFFER, each (START . END), one after another, as a
kill: a string, or when more octets than *CLIPBOARD-SIZE-LIMIT* and STRING is
false, a rope sharing the buffer's own (TUATARA.BUFFER:BUFFER-SLICE), made at
once and copying nothing whatever its size. Such a kill stays good after its
buffer is killed."
  (if (and (not string) (> (tuatara.text:ranges-octets spans) *clipboard-size-limit*))
      (reduce #'kill-join (mapcar (lambda (span) (tuatara.buffer:buffer-slice buffer (car span) (cdr span))) spans))
      (with-output-to-string (out)
        (loop for (start . end) in spans
              do (write-string (tuatara.buffer:buffer-string buffer :start start :end end) out)))))

(defun region-text (buffer start end &key string)
  "The text of BUFFER from START below END as its windows show it, to copy,
kill or hand on: the lines search filters hide there are left out whole
\(TUATARA.DISPLAY:SHOWN-PARTS), everything else taken as it is, the text of
folds included. A string, or a rope when it is more octets than
*CLIPBOARD-SIZE-LIMIT* and STRING is false (SPAN-TEXTS). The second value is
how many lines were left out, 0 when none were."
  (let* ((low (min start end)) (high (max start end))
         (parts (tuatara.display:shown-parts buffer low high)))
    (values (if parts (span-texts buffer parts :string string) "")
            (if (equal parts (list (cons low high)))
                0
                (tuatara.display:lines-left-out buffer low high parts)))))

(defun left-out-note (lines)
  "Words to add to what a command that took text says when LINES lines the
search filters hide were left out of it; empty when none were."
  (if (plusp lines)
      (format nil ", ~:d line~:p hidden by the search filters left out" lines)
      ""))

(defun kill-size (kill)
  "The characters of KILL, a string, or the octets of a kill kept as a rope."
  (if (stringp kill) (length kill) (tuatara.text:rope-octet-length kill)))

(defun kill-join (a b)
  "The kills A and B as one: a string when both are strings, else a rope."
  (if (and (stringp a) (stringp b))
      (concatenate 'string a b)
      (flet ((as-rope (kill) (if (stringp kill) (tuatara.text:string->rope kill) kill)))
        (let ((head (as-rope a)))
          (tuatara.text:splice-rope head
                                    (tuatara.text:rope-octet-length head)
                                    (tuatara.text:rope-octet-length head)
                                    (as-rope b))))))

(defun kill-copies (kill n)
  "KILL N times over, as one kill, N one or more. A rope is doubled, not joined
N times over, and so is a text that would come to more than
*CLIPBOARD-SIZE-LIMIT* octets made a string."
  (cond ((and (stringp kill) (> (* n (length kill)) *clipboard-size-limit*))
         (kill-copies (tuatara.text:string->rope kill) n))
        ((stringp kill) (repeated-text kill n))
        ((<= n 1) kill)
        (t (let* ((half (kill-copies kill (floor n 2)))
                  (twice (kill-join half half)))
             (if (oddp n) (kill-join twice kill) twice)))))

(defun kill-ends-line-p (kill)
  "True when KILL ends with a line end: a newline, or a carriage return."
  (if (stringp kill)
      (and (plusp (length kill)) (member (char kill (1- (length kill))) '(#\Newline #\Return)))
      (and (plusp (tuatara.text:rope-octet-length kill))
           (member (tuatara.text:rope-octet kill (1- (tuatara.text:rope-octet-length kill))) '(10 13)))))

(defvar *plaintext-kills* (make-hash-table :test 'eq :weakness :key)
  "The kills taken from a decrypted file's text (TUATARA.IO:BUFFER-PLAINTEXT-P),
each with the buffers it came from: they leave the kill ring with any of
those buffers (FORGET-PLAINTEXT-COPIES).")

(defvar *kills-gathered* nil
  "While one command runs at every cursor in turn, a list of one: what the
cursor at hand has killed so far, or NIL. KILL-TEXT puts a kill there rather
than on the kill ring, so that once every cursor has run their kills are one
kill of a part a cursor (KILL-IN-PARTS).")

(defun kill-text (text &key (append (kill-command-p (editor-last-command *editor*))) (prepend nil) (before nil))
  "Put TEXT on the kill ring, a string, or a rope for a kill too large for the
system clipboard (REGION-TEXT); appending or prepending to the last kill when
the previous command was a kill too, and on the system clipboard
\(SEND-TO-CLIPBOARD); what another program copied before a kill kept from the
clipboard goes on the ring under it. BEFORE, a text too, goes in front: of the
last kill when TEXT is appended to it, else of TEXT, so that a kill made on both
sides of point changes the ring once. A kill from a decrypted file's text is
noted with its buffer, to leave the ring with it (*PLAINTEXT-KILLS*). While a
command runs at every cursor, the kill is kept for the cursor at hand instead
\(*KILLS-GATHERED*); its value is then what that cursor has killed."
  (when *kills-gathered*
    (let ((had (car *kills-gathered*)))
      (return-from kill-text
        (setf (car *kills-gathered*)
              (cond ((and append had)
                     (let ((joined (if prepend (kill-join text had) (kill-join had text))))
                       (if before (kill-join before joined) joined)))
                    (before (kill-join before text))
                    (t text))))))
  (let* ((ring (editor-kill-ring *editor*))
         (sources (and append ring (gethash (first ring) *plaintext-kills*))))
    (flet ((in-front (kill) (if before (kill-join before kill) kill)))
      (cond ((and append ring)
             (setf (first ring) (in-front (if prepend (kill-join text (first ring)) (kill-join (first ring) text)))))
            (t (push-kill (in-front text)))))
    (when (tuatara.io:buffer-plaintext-p (current-buffer))
      (pushnew (current-buffer) sources))
    (when sources
      (setf (gethash (first (editor-kill-ring *editor*)) *plaintext-kills*) sources))
    ;; a kill kept from the clipboard leaves there what another program copied: older than the kill
    (unless (send-to-clipboard (first (editor-kill-ring *editor*)))
      (take-in-clipboard :under t))))

(define-command kill-line ()
  "Kill the rest of the current line; at the end of a line, or with only
spaces and tabs after point, kill the newline too. With a count N, kill from
point to the start of the line N lines on; with 0, back to the start of the
line; with a negative count, back to the start of the line -N lines up. On a
line whose end a fold hides (a folded headline), nothing is killed: the fold
is shown instead, and the key pressed again kills what can then be seen. In a
narrowed buffer, no further than the end of the part shown."
  (let* ((b (current-buffer))
         (p (point))
         (n (and (prefix-argument) (prefix))))
    (if n
        (let ((other (tuatara.buffer:buffer-forward-line b p n)))
          (when (/= other p) (goto (kill-span b (min p other) (max p other) :prepend (< other p)))))
        (let ((end (tuatara.buffer:within-narrowing b (tuatara.buffer:buffer-line-end b p))))
          (let ((fold (tuatara.display:fold-hiding b end nil)))
            (when fold
              (show-fold-and-refuse
               b fold "The rest of this line is hidden, shown now: the same key again kills to its end")))
          (when (= end (skip-blanks b p :octets '(32 9)))
            (setf end (tuatara.buffer:within-narrowing b (tuatara.buffer:next-line-start b p))))
          (when (> end p) (kill-span b p end))))))

(defvar *kill-parts* nil
  "The last kill made of parts, and its parts, as (KILL SHAPE . PARTS): SHAPE
:BLOCK for a rectangle cut or copied with \\[kill-region] or
\\[kill-ring-save], its rows the parts, or :PIECES for a kill made at several
places or cursors, the text each gave it the parts, top to bottom. While that
kill is first on the kill ring, \\[yank] and \\<normal>\\[yank-over-selection]
paste a block as a block, and pasting at as many cursors gives each its own
part back (KILL-PARTS).")

(defun parts-kill-text (texts)
  "The one kill TEXTS, taken one from each of several places or cursors, top
to bottom, make: whole lines one after another, one copy of texts that agree,
else every text one a line; NIL when every one is empty."
  (cond ((every (lambda (text) (zerop (length text))) texts) nil)
        ((every (lambda (text) (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline))) texts)
         (with-output-to-string (out) (dolist (text texts) (write-string text out))))
        ((null (rest (remove-duplicates texts :test #'string=))) (first texts))
        (t (format nil "~{~a~^~%~}" texts))))

(defun kill-in-parts (parts &key (shape :pieces) (kill (parts-kill-text parts)))
  "Put KILL, made of PARTS (top to bottom), on the kill ring as one kill and
remember its parts and their SHAPE (*KILL-PARTS*): :PIECES, one from each place
or cursor, by default made into one text as PARTS-KILL-TEXT says, or :BLOCK, a
rectangle's rows."
  (when kill
    (kill-text kill :append nil)
    (setf *kill-parts* (list* (first (editor-kill-ring *editor*)) shape parts))))

(defun kill-parts (kill &optional n)
  "The parts KILL was made of (*KILL-PARTS*), and as a second value their
shape, :PIECES or :BLOCK; NIL when it was not made of parts, or with N of
other than N parts."
  (when (and kill (eq kill (car *kill-parts*)) (or (null n) (= n (length (cddr *kill-parts*)))))
    (values (cddr *kill-parts*) (cadr *kill-parts*))))

(define-command kill-region ()
  "Kill the text between point and mark; a rectangle (\\[rectangle-mark-mode])
is killed as a block, which \\[yank] pastes back as one. A region that takes
part of the text a fold hides, but not all of it, is not killed: the fold is
shown instead, and the key pressed again kills."
  (multiple-value-bind (start end) (tuatara.buffer:buffer-region (current-buffer))
    (cond ((rectangle-live-p (current-buffer)) (funcall 'kill-live-rectangle t))
          ((and start (< start end))
           (let ((b (current-buffer)))
             (goto (kill-span b start end :prepend (< (point) end)))
             (setf (tuatara.buffer:buffer-mark-active-p b) nil)))
          (t (say-not-run 'kill-region)))))

(define-command kill-ring-save ()
  "Copy the text between point and mark to the kill ring without deleting it;
a rectangle (\\[rectangle-mark-mode]) is copied as a block, which \\[yank]
pastes as one. The lines search filters hide (\\[search-filter-regex]) are
left out, the copy holding only the lines shown."
  (multiple-value-bind (start end) (tuatara.buffer:buffer-region (current-buffer))
    (cond ((rectangle-live-p (current-buffer)) (funcall 'kill-live-rectangle nil))
          ((and start (< start end))
           (copy-region-text (current-buffer) start end)
           (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) nil))
          (t (say-not-run 'kill-ring-save)))))

(defun copy-region-text (buffer start end)
  "Copy the text of BUFFER from START below END to the kill ring and the
system clipboard as its windows show it (REGION-TEXT), and say so: with its
size when it is kept as a rope, and with how many lines the search filters
hide were left out of it (LEFT-OUT-NOTE)."
  (multiple-value-bind (text left-out) (region-text buffer start end)
    (kill-text text :append nil)
    (if (stringp text)
        (message "Copied~a" (left-out-note left-out))
        (message "Copied ~a, kept where it is (too large for the system clipboard)~a"
                 (octets-words (kill-size text)) (left-out-note left-out)))))

(defun insert-with-mark-before (text)
  "Put TEXT, ready for the buffer (TEXT-FOR-BUFFER), in at point, point after
it and the mark at its start, the mark before on the mark ring; mark and point
left as they were when the buffer refuses it."
  (let* ((p (point))
         (end (tuatara.buffer:buffer-insert (current-buffer) p text)))
    (push-mark :position p)
    (goto end)))

(defun kill-asked-for (count)
  "The place in the kill ring, 0 the newest, of the kill \\[yank] inserts with
COUNT, a number typed or NIL: the COUNTth newest, counted round the ring."
  (mod (1- (or count 1)) (max 1 (length (editor-kill-ring *editor*)))))

(define-command yank ()
  "Insert the most recently killed text at point, or what another program
copied to the system clipboard since, its lines ending as the buffer's do. A
rectangle killed or copied with \\[kill-region] or \\[kill-ring-save] goes in
as a block. The mark is left at its start, the mark before on the mark ring;
with \\[universal-argument] alone, point is left there and the mark after the
text. With a count N, the Nth newest kill is inserted, counted round the kill
ring, which stays as it is."
  (take-in-clipboard)
  (let ((kill (nth (kill-asked-for (prefix-count)) (editor-kill-ring *editor*))))
    (multiple-value-bind (parts shape) (kill-parts kill)
      (cond ((eq shape :block) (funcall 'paste-rows-at-point parts))
            (kill (insert-with-mark-before (text-for-buffer kill (current-buffer) (point))))
            (t (message "The kill ring is empty")))
      (when (and kill (prefix-argument) (not (prefix-count)))
        (let ((mark (tuatara.buffer:buffer-mark (current-buffer))))
          (setf (tuatara.buffer:buffer-mark (current-buffer)) (point))
          (goto mark))))))

;;; Mark

(define-command mark-whole-buffer ()
  "Select the whole buffer: mark at the end, point at the start; where point
was goes on the mark ring, with the mark before."
  (push-mark :quiet t)
  (push-mark :position (tuatara.buffer:buffer-size (current-buffer)) :activate t)
  (goto 0))

(defvar *repeat-selection* nil
  "The last command that acted on a selection and how to make that selection
again, as (ENTRY . FUNCTION): ENTRY the command as EDITOR-REPEATABLE kept it,
FUNCTION one of no arguments making the same selection from point.")

(defvar *repeated* nil
  "While \\[repeat] runs a command again, a function of no arguments that makes
the selection it acted on again and runs it: what several cursors each call in
place of the command (REPLAY-AT). NIL otherwise.")

(define-command repeat (:cursors :once)
  "Run the last command again, other than repeat itself, with the prefix
argument it had, a count typed still a count (one given to repeat is used
instead), and as the key that ran it (C-x C-- shrinks again, it does not
grow); repeat again, and it runs that command once more, as often as you like.
A command that acted on a selection has that selection made again first, as
large, from point: the same number of whole lines, of characters, the same
text object, or a rectangle as many rows by as many columns. Only that
selection and that command: a longer run of keys is a keyboard macro's work.
At several cursors it runs at each, going on from what it did there."
  (let ((entry (editor-repeatable *editor*)))
    (if (or (null entry) (eq (car entry) 'repeat))
        (message "There is no command to repeat")
        (destructuring-bind (command given . key) entry
          (unless (prefix-argument)
            (set-prefix *editor* (car given) (cdr given)))
          (let* ((typed (editor-this-key *editor*)) (this (editor-this-command *editor*))
                 (selecting (and (eq (car *repeat-selection*) entry) (cdr *repeat-selection*)))
                 (*repeated* (lambda ()
                               ;; not for the commands this one runs, as recorded keys do
                               (let ((*repeated* nil))
                                 (when selecting
                                   ;; a selection of its own, not the last one grown by the same command
                                   (setf (editor-this-command *editor*) this)
                                   (call-without-prefix selecting)
                                   (setf (editor-this-command *editor*) command))
                                 (funcall (find-command command))))))
            (setf (editor-this-key *editor*) (or key typed)
                  (editor-this-command *editor*) command)
            (unwind-protect (host-run-command tuatara.runtime:*host* command *repeated*)
              (setf (editor-this-key *editor*) typed
                    (editor-this-command *editor*) this)))))))

(pushnew 'repeat *not-repeatable*)

;;; The mark ring

(define-setting *mark-ring-length* 16
  "How many marks each buffer's mark ring keeps, and the global mark ring
across buffers; past that the oldest goes.
- a whole number, 0 or more: how many marks are kept; 16 as standard."
  :values (integer 0 *))

(define-setting *set-mark-command-repeat-pop* nil
  "Whether \\[set-mark-command] pressed again right after
\\[universal-argument] \\[set-mark-command] (or \\[pop-global-mark]) goes on
back to the mark before.
- t: it goes back to the mark before.
- nil: it sets the mark (the standard)."
  :values boolean)

(defvar *global-mark-ring* '()
  "The marks set in one buffer after another, the newest first, each (BUFFER
. ANCHOR): where \\[pop-global-mark] goes back to.")

(defun forget-global-marks (buffer)
  "Take the killed BUFFER's marks off the global mark ring, so that neither it
nor its text is held there (a function of *KILL-BUFFER-FUNCTIONS*)."
  (setf *global-mark-ring* (remove buffer *global-mark-ring* :key #'car)))

(pushnew 'forget-global-marks tuatara.buffer:*kill-buffer-functions*)

(defun mark-ring (&optional (buffer (current-buffer)))
  "BUFFER's mark ring: its marks before the mark, the newest first, as anchors."
  (tuatara.buffer:buffer-local buffer 'mark-ring '()))

(defun anchor-in (buffer anchor)
  "Where ANCHOR, made in BUFFER, stands in it now; NIL when it no longer can."
  (let ((position (ignoring-errors-reported ("finding a mark in ~a" (tuatara.buffer:buffer-name buffer))
                    (tuatara.text:anchor-position anchor (tuatara.buffer:buffer-version buffer)))))
    (and position (<= 0 position (tuatara.buffer:buffer-size buffer)) position)))

(defun push-mark (&key (position (point)) quiet activate (buffer (current-buffer)))
  "Set BUFFER's mark at POSITION (point by default), the mark it had put on
its mark ring; when the newest mark of the global mark ring is another
buffer's, this one goes there too (*MARK-RING-LENGTH* kept in each). Says Mark
set unless QUIET; ACTIVATE makes the region active."
  (let ((old (tuatara.buffer:buffer-mark buffer))
        (version (tuatara.buffer:buffer-version buffer)))
    (when old
      (let ((ring (cons (tuatara.text:make-anchor version old) (mark-ring buffer))))
        (setf (tuatara.buffer:buffer-local buffer 'mark-ring)
              (if (> (length ring) *mark-ring-length*) (subseq ring 0 *mark-ring-length*) ring))))
    (setf (tuatara.buffer:buffer-mark buffer) position)
    (unless (and *global-mark-ring* (eq (car (first *global-mark-ring*)) buffer))
      (push (cons buffer (tuatara.text:make-anchor version position)) *global-mark-ring*)
      (when (> (length *global-mark-ring*) *mark-ring-length*)
        (setf *global-mark-ring* (subseq *global-mark-ring* 0 *mark-ring-length*))))
    (unless quiet (message "Mark set"))
    (when activate (setf (tuatara.buffer:buffer-mark-active-p buffer) t))
    nil))

(defun pop-mark (&optional (buffer (current-buffer)))
  "Take the newest mark off BUFFER's mark ring as its mark, the mark it had
going to the ring's far end, and make the region inactive. Point stays."
  (let ((ring (mark-ring buffer)))
    (when ring
      (let ((mark (tuatara.buffer:buffer-mark buffer))
            (next (anchor-in buffer (first ring))))
        (setf (tuatara.buffer:buffer-local buffer 'mark-ring)
              (append (rest ring)
                      (and mark (list (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) mark)))))
        (when next (setf (tuatara.buffer:buffer-mark buffer) next)))))
  (setf (tuatara.buffer:buffer-mark-active-p buffer) nil))

(defun region-active-p (&optional (buffer (current-buffer)))
  "True while BUFFER has a mark and the region is active."
  (and (tuatara.buffer:buffer-mark buffer) (tuatara.buffer:buffer-mark-active-p buffer)))

(define-command push-mark-command ()
  "Set the mark at point and activate the region, the mark before going on the
mark ring; when the mark is at point already, only activate it. With a
count, set it whatever."
  (push-mark-at-point (prefix-argument) nil))

(defun push-mark-at-point (always quiet)
  "What \\[push-mark-command] does: set the mark at point, active, unless
ALWAYS is false and it is there already, then only activate it; QUIET says
nothing."
  (let* ((b (current-buffer)) (mark (tuatara.buffer:buffer-mark b)))
    (if (or always (null mark) (/= mark (point)))
        (push-mark :quiet quiet :activate t)
        (progn (setf (tuatara.buffer:buffer-mark-active-p b) t)
               (unless quiet (message "Mark activated"))))))

(define-command pop-to-mark-command ()
  "Go to the mark, and take the mark before it off the mark ring as the mark.
\\[universal-argument] \\[set-mark-command] again and again goes back through
the marks set in this buffer, and round."
  (let* ((b (current-buffer)) (mark (tuatara.buffer:buffer-mark b)))
    (if (null mark)
        (message "No mark set in this buffer")
        (progn (when (= (point) mark) (message "Mark popped"))
               (goto mark)
               (pop-mark b)))))

(define-command set-mark-command ()
  "Set the mark at point and activate the region. The mark before goes on the
buffer's mark ring, and the new one on the global mark ring when the last one
there is another buffer's. Pressed again at once, it makes the region
inactive, and once more active. With \\[universal-argument], go to the mark
and take the one before it off the ring (pop-to-mark-command), back through
the marks set here; \\[universal-argument] \\[universal-argument] sets it at
point even just after going back so, a mark already at point only made
active. \\[pop-global-mark] goes back through the
buffers where marks were set."
  (let ((arg (prefix-argument))
        (last (editor-last-command *editor*))
        (b (current-buffer)))
    (cond ((and arg (>= arg 16) (not (prefix-count)))
           (push-mark-at-point nil nil))
          ((and *set-mark-command-repeat-pop* (eq last 'pop-global-mark) (null arg))
           (setf (editor-this-command *editor*) 'pop-global-mark)
           (pop-global-mark))
          ((or arg (and *set-mark-command-repeat-pop* (eq last 'pop-to-mark-command)))
           (setf (editor-this-command *editor*) 'pop-to-mark-command)
           (pop-to-mark-command))
          ((eq last 'set-mark-command)
           (if (region-active-p b)
               (progn (setf (tuatara.buffer:buffer-mark-active-p b) nil)
                      (message "Mark deactivated"))
               (progn (setf (tuatara.buffer:buffer-mark-active-p b) t)
                      (message "Mark activated"))))
          (t (push-mark-at-point nil nil)))))

(define-command pop-global-mark (:cursors :once)
  "Go to the newest mark of the global mark ring, in its buffer, that mark going
to the ring's far end. Pressed again and again (\\[pop-global-mark]), it goes
back through the buffers where marks were set, and round."
  (if (null *global-mark-ring*)
      (message "No global mark set")
      (destructuring-bind (buffer . anchor) (first *global-mark-ring*)
        (setf *global-mark-ring* (append (rest *global-mark-ring*) (list (first *global-mark-ring*))))
        (let ((position (anchor-in buffer anchor)))
          (unless (eq buffer (current-buffer))
            (show-buffer buffer))
          (when position
            (goto-shown buffer position))))))

(define-command exchange-point-and-mark ()
  "Swap point and mark, the text between them selected; with
\\[universal-argument], not selected."
  (let* ((b (current-buffer)) (mark (tuatara.buffer:buffer-mark b)))
    (cond (mark (setf (tuatara.buffer:buffer-mark b) (point)
                      (tuatara.buffer:buffer-mark-active-p b) (null (prefix-argument)))
                (goto mark))
          (t (message "No mark set")))))

(defvar *keyboard-quit-functions* '()
  "Functions of no arguments \\[keyboard-quit] calls before it quits: what is
shown until then lets go (a search's matches lit after it ended).")

(define-command keyboard-quit (:cursors :once)
  "Abandon the current operation and deactivate the region; what stays shown
until then goes, such as the matches of the last search. In the view of a
picture or a PDF, its decoding under way stops."
  (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) nil)
  (run-hook *keyboard-quit-functions*)
  (keyboard-quit-signal))

(defun quit-key-text ()
  "The key that gives up what is going on, as messages name it, between the
marks of a key (MARK-KEY): the one bound to keyboard-quit, else the one bound
to tuatara-quit, which gives up so outside INSERT state; M-x keyboard-quit
when neither has a key."
  (let ((keymaps (keymaps-for-keys)))
    (mark-key (or (command-key 'keyboard-quit keymaps)
                  (command-key 'tuatara-quit keymaps)
                  "M-x keyboard-quit"))))

;;; Undo

(defun fill-windows-to-end (buffer)
  "Have each window showing BUFFER leave no rows empty below the end of its
text while text is hidden above (TUATARA.DISPLAY:WINDOW-FILL-TO-END)."
  (dolist (window (buffer-windows buffer))
    (tuatara.display:window-fill-to-end window)))

(defun step-through-history (step what)
  "Call STEP, which undoes or redoes one change and returns true, as many times
as the number typed first, once for \\[universal-argument] or a minus alone, or
until nothing is left to WHAT (undo or redo), which is said. True when every
one was done."
  (let* ((wanted (max 0 (or (prefix-count 1) 1)))
         (done (loop repeat wanted while (funcall step) count t)))
    (when (plusp done) (fill-windows-to-end (current-buffer)))
    (cond ((= done wanted) t)
          (t (message "Nothing ~:[more ~;~]to ~a" (zerop done) what) nil))))

(define-command undo ()
  "Undo the last change; with a number typed first, that many. In a narrowed buffer a
change outside the part shown is undone too, and that is said. A window left
showing the end of a shorter text with rows empty below it shows as much of
the text as fits."
  (let* ((b (current-buffer)) (outside nil)
         (done (step-through-history (lambda ()
                                       (multiple-value-bind (group out) (tuatara.buffer:buffer-undo b)
                                         (when out (setf outside t))
                                         group))
                                     "undo")))
    (when (and done outside) (message "Undid a change outside the part shown"))))

(define-command redo ()
  "Redo the last undone change, or as many as a number typed first: the cursor goes after
what it makes again, but for a change made in the background (a large
replacement, a sort), after which it stays where it is. A window left showing
the end of a shorter text with rows empty below it shows as much of the text
as fits."
  (step-through-history (lambda () (tuatara.buffer:buffer-redo (current-buffer))) "redo"))

(defun say-undo-let-go (buffer)
  "Say that the oldest changes of BUFFER can no longer be undone, its undo
history having reached *UNDO-LIMIT*."
  (message "~a: its oldest changes can no longer be undone (*undo-limit* reached)"
           (tuatara.buffer:buffer-name buffer)))

(pushnew 'say-undo-let-go tuatara.buffer:*undo-let-go-functions*)

;;; The name around a place

(defun text-word-bounds (text point part-p)
  "The start and end, as two values, of the word around index POINT of TEXT:
the characters either side of POINT that PART-P, a function of a character,
is true of."
  (let ((start (position-if-not part-p text :end point :from-end t))
        (end (position-if-not part-p text :start point)))
    (values (if start (1+ start) 0) (or end (length text)))))

(defun word-bounds-at (buffer position part-p &optional (reach 256))
  "The start and end, as two values, of the word around byte POSITION of
BUFFER, a character boundary: the characters either side of it that PART-P,
a function of a character, is true of (TEXT-WORD-BOUNDS), looked for no
further than about REACH octets either way; both POSITION when there are
none. Whole characters are taken, however many octets each is."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (from (tuatara.text:rope-char-start rope (max 0 (- position reach))))
         (to (tuatara.text:rope-char-start rope (min (tuatara.text:rope-octet-length rope) (+ position reach))))
         (text (tuatara.buffer:buffer-string buffer :start from :end (max to position)))
         (here (tuatara.text:string-octet-char-index text (- position from))))
    (multiple-value-bind (start end) (text-word-bounds text here part-p)
      (let ((start-byte (- position (tuatara.text:string-octet-length text :start start :end here))))
        (values start-byte (+ position (tuatara.text:string-octet-length text :start here :end end)))))))
