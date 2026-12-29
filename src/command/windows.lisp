;;;; src/command/windows.lisp --- The windows of the editor, and where buffers are shown.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The windows are the areas of one layout (tuatara.display's splits); the
;;;; editor holds the selected one. Its point is its buffer's point, so that
;;;; commands move and edit through the buffer alone; every other window keeps
;;;; its point in an anchor, and SELECT-WINDOW trades the two.

(in-package #:tuatara.command)

(defun editor-windows (&optional (editor *editor*))
  "The windows of EDITOR from the top left, the order \\[other-window] goes through them."
  (let ((window (editor-window editor)))
    (and window (tuatara.display:area-windows (tuatara.display:area-root window)))))

(defun buffer-windows (buffer &optional (editor *editor*))
  "The windows showing BUFFER in every frame of EDITOR (FRAMES-WINDOWS), those
of the frame worked in first, each frame's from the top left: the windows
whose point and start keep their place as BUFFER changes."
  (remove-if-not (lambda (window) (eq (tuatara.display:window-buffer window) buffer)) (frames-windows editor)))

(defun buffer-window (buffer &optional (editor *editor*))
  "The first window of the frame EDITOR works in, from the top left, showing
BUFFER, or NIL."
  (find buffer (editor-windows editor) :key #'tuatara.display:window-buffer))

(defun one-window-p (&optional (editor *editor*))
  "True when EDITOR has one window only."
  (null (tuatara.display:area-parent (editor-window editor))))

(defun fit-windows (editor &optional (panel (panel-height editor)))
  "Lay the windows out on the rows above the panel, PANEL rows: made for a
panel of one row, the windows along the bottom then give up what a taller
panel takes, so that the others stay as they are. Returns the rows the windows
cover."
  (let ((window (editor-window editor)))
    (if (null window)
        0
        (let* ((root (tuatara.display:area-root window))
               (width (editor-width editor))
               (base (max 1 (1- (editor-height editor))))
               (rows (max 1 (min base (- (editor-height editor) panel)))))
          (tuatara.display:layout-area root 0 0 width base width)
          (tuatara.display:trim-area-bottom root (- base rows))
          rows))))

(defun keep-window-point (window)
  "Have WINDOW, which commands no longer act on, keep its point of its own,
where its buffer's point is now."
  (let ((buffer (tuatara.display:window-buffer window)))
    (setf (tuatara.display:window-point-anchor window)
          (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer)
                                    (tuatara.buffer:buffer-point buffer) :bias :after))))

(defun give-window-buffer-point (window)
  "Have WINDOW, which commands act on now, move its buffer's point: to where
WINDOW's own point was kept, which it gives up."
  (let ((anchor (tuatara.display:window-point-anchor window))
        (buffer (tuatara.display:window-buffer window)))
    (when anchor
      (setf (tuatara.buffer:buffer-point buffer)
            (tuatara.text:anchor-position anchor (tuatara.buffer:buffer-version buffer))
            (tuatara.display:window-point-anchor window) nil))))

(defun select-window (window &optional (editor *editor*))
  "Make WINDOW the selected window, the one commands act on. The window left
keeps its point; WINDOW's point becomes its buffer's point. Returns WINDOW."
  (let ((old (editor-window editor)))
    (unless (eq old window)
      (when old (keep-window-point old))
      (give-window-buffer-point window)
      (setf (editor-window editor) window))
    (setf (tuatara.display:window-use-time window) (incf (editor-selections editor)))
    window))

(defun follow-selected-state (editor)
  "After windows traded what they show, select the one that took the selected
window's point (the one whose point is its buffer's)."
  (let ((selected (find-if-not #'tuatara.display:window-point-anchor (editor-windows editor))))
    (when (and selected (not (eq selected (editor-window editor))))
      (setf (editor-window editor) selected
            (tuatara.display:window-use-time selected) (incf (editor-selections editor))))))

(defun split-window (area side &key size buffer)
  "Make a new window on SIDE of AREA (:above, :below, :left or :right; AREA is
a window or the whole layout) taking SIZE rows or columns of it, half when
SIZE is NIL. It shows BUFFER from its start, or when BUFFER is NIL, what the
window AREA shows, from the same line with the same point; for the whole
layout, what the selected window shows. Returns the new window; refuses when
there is not enough room."
  (let ((editor *editor*))
    (fit-windows editor)
    (let* ((like (and (null buffer) (typep area 'tuatara.display:window) area))
           (buffer (or buffer (tuatara.display:window-buffer (or like (editor-window editor)))))
           (new (tuatara.display:make-window buffer))
           (version (tuatara.buffer:buffer-version buffer)))
      (tuatara.display:split-area area side new size)
      (setf (tuatara.display:window-point-anchor new)
            (tuatara.text:make-anchor version
                                      (if like (tuatara.display:window-point like) (tuatara.buffer:buffer-point buffer))
                                      :bias :after))
      (when like
        (setf (tuatara.display:window-start new) (tuatara.display:window-start like)
              (tuatara.display:window-hscroll new) (tuatara.display:window-hscroll like)
              (tuatara.display:window-wrap new) (tuatara.display:window-wrap like)))
      (fit-windows editor)
      new)))

(defun window-best (windows key predicate)
  "Of WINDOWS, the one whose KEY comes first by PREDICATE, the earliest of those
that tie."
  (reduce (lambda (a b) (if (funcall predicate (funcall key b) (funcall key a)) b a)) windows))

(defun most-recent-window (windows)
  "Of WINDOWS, the one selected last."
  (window-best windows #'tuatara.display:window-use-time #'>))

(defun least-recent-window (windows)
  "Of WINDOWS, the one selected longest ago."
  (window-best windows #'tuatara.display:window-use-time #'<))

(defun window-kept-elsewhere-p (window buffer &optional (editor *editor*))
  "True when WINDOW is kept for buffers other than BUFFER (PLACE-BUFFERS with
:keep) and is not EDITOR's only window, so that BUFFER goes in another."
  (let ((rule (tuatara.display:window-kept window)))
    (and rule (not (one-window-p editor)) (not (buffer-place-fits-p rule buffer)))))

(defun remove-window (&optional (window (editor-window *editor*)))
  "Delete WINDOW, the selected window by default: its room goes to the window
beside it, and when it was selected, the window used before it is selected.
Refuses the only window."
  (let* ((editor *editor*)
         (selected (eq window (editor-window editor)))
         (root (tuatara.display:delete-area window)))
    (when selected
      (select-window (most-recent-window (tuatara.display:area-windows root)) editor))
    (when (null (tuatara.display:area-parent (editor-window editor)))
      (setf (tuatara.display:window-kept (editor-window editor)) nil))
    (fit-windows editor)
    root))

(defun only-window (&optional (window (editor-window *editor*)))
  "Make WINDOW, the selected window by default, fill the screen, deleting the
others, and select it."
  (let ((editor *editor*)
        (root (tuatara.display:area-root window)))
    (unless (eq root window)
      (tuatara.display:replace-area root window))
    (select-window window editor)
    (setf (tuatara.display:window-kept window) nil)
    (fit-windows editor)
    window))

(defun swap-windows (a b)
  "Make windows A and B trade what they show: buffer, start, point and the
rest. The selection goes with the selected window's buffer."
  (let ((state-a (tuatara.display:window-state a))
        (state-b (tuatara.display:window-state b)))
    (tuatara.display:set-window-state a state-b)
    (tuatara.display:set-window-state b state-a)
    (follow-selected-state *editor*)))

(defun rotate-window-states (windows)
  "Move what each of WINDOWS shows to the next of them, the last's to the first.
The selection goes with the selected window's buffer."
  (when (rest windows)
    (let ((states (mapcar #'tuatara.display:window-state windows)))
      (loop for window in windows
            for state in (cons (car (last states)) (butlast states))
            do (tuatara.display:set-window-state window state))
      (follow-selected-state *editor*))))

(defun window-cursor-cell (window)
  "The screen row and column of WINDOW's point, or of its top left corner when
point was not in its last layout."
  (multiple-value-bind (row column) (tuatara.display:window-point-position window)
    (values (+ (tuatara.display:window-text-top window) (if row (frontend-row window row) 0))
            (+ (tuatara.display:area-left window) (tuatara.display:window-margin window) (or column 0)))))

(defun window-at-cell (column row &optional (editor *editor*))
  "The window of EDITOR whose text is shown at screen cell COLUMN, ROW; NIL on
a mode line, a header line, a divider or the echo row."
  (find-if (lambda (window)
             (let ((top (tuatara.display:window-text-top window)) (left (tuatara.display:area-left window)))
               (and (<= top row (+ top (tuatara.display:window-height window) -1))
                    (<= left column (+ left (tuatara.display:window-width window) -1)))))
           (editor-windows editor)))

(defun window-text-cell (window column row)
  "The cell of WINDOW's text at screen cell COLUMN, ROW, as two values, its
column and row from 0 counted from the first cell of text (after the line
numbers' margin and any header line): either less than 0 when the screen
cell is before the text."
  (values (- column (tuatara.display:area-left window) (tuatara.display:window-margin window))
          (- row (tuatara.display:window-text-top window))))

(defun window-cell-position (window column row)
  "The position of WINDOW's buffer shown at screen cell COLUMN, ROW, as its last
layout had it. It is the character there (in the hex view, the octet), the end
of the line when the cell is past its text, the last character of a row a long
line goes on from, or the end of what the window shows when the cell is below
it."
  (multiple-value-bind (text-column text-row) (window-text-cell window column row)
    (let* ((rows (tuatara.display:window-rows window))
           (r (max 0 (layout-row window text-row)))
           (c (max 0 text-column))
           ;; on a row drawn large, as many times fewer columns
           (c (if (< r (length rows))
                  (floor c (tuatara.display:text-scale (tuatara.display:row-scale (aref rows r))))
                  c)))
      (if (zerop (length rows))
          (tuatara.display:window-start window)
          (let ((shown (aref rows (min r (1- (length rows))))))
            (if (>= r (length rows))
                (tuatara.display:row-shown-end shown)
                (tuatara.display:row-position-at shown c)))))))

(defun window-towards (direction &optional (window (editor-window *editor*)))
  "The window next to WINDOW in DIRECTION (:left, :right, :above or :below),
seen from WINDOW's point, or NIL."
  (fit-windows *editor*)
  (multiple-value-bind (row column) (window-cursor-cell window)
    (tuatara.display:window-in-direction window direction :row row :column column)))

;;; Where buffers are shown

(define-record (buffer-place (:constructor make-buffer-place (which place size keep select)) (:copier nil))
  "A rule of PLACE-BUFFERS: the buffers WHICH names are shown in PLACE, SIZE
big, in a window kept for them when KEEP, and selected when SELECT."
  (which '() :read-only t :documentation "The buffers a rule is for: names, kinds and major modes.")
  (place :other :read-only t :documentation "Where a rule shows its buffers.")
  (size nil :read-only t :documentation "How big a rule makes a new window, or NIL for half.")
  (keep nil :read-only t :documentation "True when a rule's window is kept for its buffers.")
  (select nil :read-only t :documentation "True when a rule's window is selected."))

(setf (documentation 'make-buffer-place 'function) "Return a rule of where buffers are shown (see PLACE-BUFFERS)."
      (documentation 'buffer-place-p 'function) "True when OBJECT is a rule of where buffers are shown.")

(defvar *buffer-places* '()
  "The rules of where buffers are shown, the rule made last first: PLACE-BUFFERS
makes them, DESCRIBE-BUFFER-PLACES lists them.")

(defparameter *places* '(:here :other :below :beside :bottom :top :left :right :right-or-alone :nowhere)
  "The places PLACE-BUFFERS knows.")

(define-setting *split-height-threshold* 80
  "The fewest rows a window must have for a buffer shown in another window to
split it into one above the other.
A lone window is split so whenever it has room.
- a whole number, 0 or more: the rows; 80 as standard."
  :values (integer 0 *))

(define-setting *split-width-threshold* 160
  "The fewest columns a window must have for a buffer shown in another window
to split it into two side by side.
- a whole number, 0 or more: the columns; 160 as standard."
  :values (integer 0 *))

(defun place-buffers (which place &key size keep select)
  "Show the buffers WHICH names in PLACE when a command shows one of them in
another window, as help and *Messages* are shown. One call is one rule. A rule
for the same WHICH replaces the one before, and of the rules that fit a
buffer, the one made last counts.

WHICH is a buffer's name (\"*Messages*\"), a kind of buffer (:help for help,
:messages for *Messages*), a major mode ('help-mode, the modes made from it
too), or a list of those.

PLACE is one of these. :here is the selected window. :other is a window
already showing the buffer, else a new one split off a big window: below it
when it has *SPLIT-HEIGHT-THRESHOLD* rows, beside it when it has
*SPLIT-WIDTH-THRESHOLD* columns, below a lone window; else the window used
least lately. :below or :beside is a new window below or right of the selected one.
:bottom, :top, :left or :right is a new window across the whole bottom or top,
or down the whole left or right side. :right-or-alone is down the whole right
side when the screen has *SPLIT-WIDTH-THRESHOLD* columns, else the only window
on it, the others closed; their buffers stay. :nowhere is not shown at all.

SIZE is how big a new window is: a fraction of the screen's height, or width
for :beside, :left and :right, above 0 and below 1 (0.3), a whole number of
rows of text or of columns (12), or :fit, as many rows as the buffer has
lines, up to half the screen. Half of what is split when not given.

KEEP true keeps the window for these buffers: the next of them is shown there,
no other buffer is, and quitting it (q) closes it. SELECT true moves the focus
to the window.

  (place-buffers :messages :bottom :size 0.3 :keep t :select t)
  (place-buffers :help :right :size 0.4)
  (place-buffers \"*Buffers*\" :here)"
  (let ((which (if (listp which) which (list which))))
    (dolist (item which)
      (unless (or (stringp item) (symbolp item))
        (refuse "~s names no buffers: use a name, a kind such as :help, or a major mode" item)))
    (unless (member place *places*)
      (refuse "~s is no place; use one of ~{~(~s~)~^ ~}" place *places*))
    (unless (typep size '(or null (eql :fit) (integer 1) (real (0) (1))))
      (refuse "~s is no size; use a fraction such as 0.3, a number of rows or columns, or :fit" size))
    (let ((rule (make-buffer-place which place size keep select)))
      (setf *buffer-places* (cons rule (remove which *buffer-places* :key #'buffer-place-which :test #'equal)))
      rule)))

(defun buffer-mode-named-p (buffer name)
  "True when BUFFER's major mode is the mode called NAME (a symbol from any
package) or one made from it."
  (let ((mode (tuatara.buffer:buffer-local buffer :major-mode)))
    (and mode
         (some (lambda (class) (string= (symbol-name (class-name class)) (symbol-name name)))
               (sb-mop:class-precedence-list (class-of mode))))))

(defun buffer-kind (buffer)
  "The kind of buffer BUFFER is, a keyword a rule of where buffers are shown
may name (:MESSAGES, :HELP, :BACKTRACE), or NIL."
  (tuatara.buffer:buffer-local buffer :kind))

(defun (setf buffer-kind) (kind buffer)
  "Make BUFFER a buffer of KIND, a keyword (BUFFER-KIND)."
  (setf (tuatara.buffer:buffer-local buffer :kind) kind))

(defun buffer-place-fits-p (rule buffer)
  "True when RULE is for BUFFER."
  (some (lambda (item)
          (cond ((stringp item) (string= item (tuatara.buffer:buffer-name buffer)))
                ((keywordp item) (eq item (buffer-kind buffer)))
                (t (buffer-mode-named-p buffer item))))
        (buffer-place-which rule)))

(defun buffer-place-for (buffer)
  "The rule of where BUFFER is shown, or NIL when none is made for it."
  (find-if (lambda (rule) (buffer-place-fits-p rule buffer)) *buffer-places*))

(defvar *buffer-order* '()
  "The buffers in the order they were last in the selected window, the latest
first: what OTHER-BUFFER goes by.")

(defun note-selected-buffer (buffer)
  "Put BUFFER first in *BUFFER-ORDER*, the buffer in use now, and make it the
buffer of the client who works in the frame worked in too (JOIN-CLIENT)."
  (join-client buffer (current-client))
  (unless (eq buffer (first *buffer-order*))
    (setf *buffer-order* (cons buffer (delete buffer *buffer-order*)))))

(defgeneric host-new-buffer (host dying)
  (:documentation "The buffer made to show when there is no other, DYING the one being killed or
NIL: a scratch buffer as the editor starts with (the one being killed may have
its name). NIL, as on the core's own host, for an empty *scratch*.")
  (:method ((host tuatara.runtime:host) dying)
    (declare (ignore dying))
    nil))

(defun new-buffer (&optional dying)
  "The buffer made to show when there is no other (HOST-NEW-BUFFER), DYING the
one being killed, if any."
  (or (host-new-buffer tuatara.runtime:*host* dying)
      (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*scratch*"))))

(defun buffers-in-use-order ()
  "Every live buffer, those used lately first, the latest first
\(*BUFFER-ORDER*), then the others, the one made last first.
Complexity: O(buffers)."
  (let ((live (make-hash-table :test 'eq)) (seen (make-hash-table :test 'eq)))
    (dolist (b tuatara.buffer:*buffers*) (setf (gethash b live) t))
    (append (loop for b in *buffer-order*
                  when (and (gethash b live) (not (gethash b seen)))
                    do (setf (gethash b seen) t)
                    and collect b)
            (loop for b in tuatara.buffer:*buffers*
                  unless (gethash b seen) collect b))))

(defun buffer-used-last (usable &key shown-too)
  "The buffer used last (BUFFERS-IN-USE-ORDER) of those for which USABLE, a
function of one, is true: one no window shows before one that some window
shows, unless SHOWN-TOO; never one whose name begins with a space. NIL when
there is none."
  (let ((shown (mapcar #'tuatara.display:window-buffer (editor-windows)))
        (order (remove-if-not (lambda (b)
                                (and (not (uiop:string-prefix-p " " (tuatara.buffer:buffer-name b)))
                                     (funcall usable b)))
                              (buffers-in-use-order))))
    (or (and (not shown-too) (find-if-not (lambda (b) (member b shown)) order))
        (first order))))

(defun other-buffer (&optional (buffer (current-buffer)) visible-ok)
  "The buffer used most recently other than BUFFER, of those offered to the
client working in the frame (CLIENT-SEES-BUFFER-P): one no window shows before
one that some window shows, unless VISIBLE-OK; never one whose name begins
with a space; a new one (NEW-BUFFER) when there is none."
  (let ((client (current-client)))
    (or (buffer-used-last (lambda (b) (and (not (eq b buffer)) (client-sees-buffer-p client b)))
                          :shown-too visible-ok)
        (new-buffer))))

(defun replacement-buffer (window &optional except)
  "The buffer to show in WINDOW instead of its own: the one it showed before,
else the one used last (BUFFER-USED-LAST), one no window shows first; never
EXCEPT, the buffer being killed. In a client of an editor running in the
background, only one of the client's own that was shown to it
\(CLIENT-SHOWN-BUFFER-P). A new one (NEW-BUFFER) when there is none."
  (let ((own (tuatara.display:window-buffer window))
        (client (current-client)))
    (flet ((usable (b) (and (not (eq b own)) (not (eq b except))
                          (or (client-sees-all-p client) (client-shown-buffer-p client b)))))
      (or (find-if (lambda (b) (and (usable b) (live-buffer-p b)))
                   (mapcar #'first (tuatara.display:window-history window)))
          (buffer-used-last #'usable)
          (new-buffer except)))))

(defun place-size (size area arrangement buffer)
  "The rows or columns SIZE, a size of PLACE-BUFFERS, gives a new window
beside AREA, laid out as ARRANGEMENT, to show BUFFER; NIL for half of AREA."
  (let ((screen (tuatara.display:area-extent (tuatara.display:area-root area) arrangement))
        (stacked (eq arrangement :stacked)))
    (cond ((null size) nil)
          ((eq size :fit)
           (and stacked (min (floor screen 2) (max tuatara.display:*window-min-height*
                                                   ;; lines still being counted: a large text
                                                   (if (tuatara.buffer:buffer-indexed-p buffer)
                                                       (1+ (tuatara.buffer:buffer-line-count buffer))
                                                       screen)))))
          ((integerp size) (if stacked (1+ size) size))
          (t (max 1 (round (* size screen)))))))

(defun window-area-size (window)
  "WINDOW's area in cells, to find the largest."
  (* (tuatara.display:area-width window) (tuatara.display:area-height window)))

(defun split-sensibly (buffer)
  "A new window for BUFFER split off the largest window, or the one used least
lately: below it when it has *SPLIT-HEIGHT-THRESHOLD* rows, beside it when it
has *SPLIT-WIDTH-THRESHOLD* columns, below a lone window when it has room.
NIL when no window may be split."
  (let* ((windows (remove-if #'tuatara.display:window-kept (editor-windows)))
         (largest (and windows (window-best windows #'window-area-size #'>)))
         (least (and windows (least-recent-window windows))))
    (dolist (window (remove-duplicates (remove nil (list largest least))))
      (let ((height (tuatara.display:area-height window))
            (width (tuatara.display:area-width window))
            (twice-height (* 2 tuatara.display:*window-min-height*))
            (twice-width (* 2 tuatara.display:*window-min-width*)))
        (let ((new (or (and (>= height (max *split-height-threshold* twice-height))
                            (tuatara.runtime:ignoring-errors-reported ("splitting a window below")
                              (split-window window :below :buffer buffer)))
                       (and (>= width (max *split-width-threshold* twice-width))
                            (tuatara.runtime:ignoring-errors-reported ("splitting a window beside")
                              (split-window window :right :buffer buffer)))
                       (and (null (tuatara.display:area-parent window)) (>= height twice-height)
                            (tuatara.runtime:ignoring-errors-reported ("splitting a lone window below")
                              (split-window window :below :buffer buffer))))))
          (when new (return new)))))))

(defun new-window-for (buffer place rule)
  "A new window made for BUFFER in PLACE, as RULE sizes it, or NIL when there
is no room; for :RIGHT-OR-ALONE on a screen too narrow to split, the selected
window, made the only one and showing BUFFER. The second value is true when
the window is a new one."
  (let* ((selected (editor-window *editor*))
         (root (tuatara.display:area-root selected))
         (size (and rule (buffer-place-size rule))))
    (flet ((make (area side)
             (let ((new (tuatara.runtime:ignoring-errors-reported ("splitting a window ~(~a~)" side)
                          (split-window area side :buffer buffer
                                                  :size (place-size size area (tuatara.display:arrangement-of side)
                                                                    buffer)))))
               (values new (and new t)))))
      (case place
        (:below (make selected :below))
        (:beside (make selected :right))
        (:bottom (make root :below))
        (:top (make root :above))
        (:left (make root :left))
        (:right (make root :right))
        (:right-or-alone (if (>= (tuatara.display:area-width root) *split-width-threshold*)
                             (make root :right)
                             (progn (only-window selected) (show-in-window selected buffer rule))))
        (t (let ((new (split-sensibly buffer))) (values new (and new t))))))))

(defun show-in-window (window buffer rule)
  "Show BUFFER in WINDOW for RULE (or none): the window notes what quitting it
brings back, and is kept for RULE's buffers when RULE says so. Returns WINDOW."
  (let ((old (tuatara.display:window-buffer window)))
    (unless (or (eq old buffer) (eq (tuatara.display:window-quit-restore window) :delete))
      (setf (tuatara.display:window-quit-restore window) old))
    (tuatara.display:set-window-buffer window buffer)
    (when (and rule (buffer-place-keep rule))
      (setf (tuatara.display:window-kept window) rule))
    window))

(defun window-for-place (buffer place rule other)
  "The window DISPLAY-BUFFER shows BUFFER in for PLACE, neither :here nor
:nowhere, and RULE, its rule of where it goes or NIL: one showing it already
\(but the selected one with OTHER), else one kept for RULE's buffers, else a
new one, else the other window used least lately that is kept for nothing,
else the selected window, kept for nothing from then on."
  (let* ((editor *editor*)
         (selected (editor-window editor))
         (windows (editor-windows editor))
         (keep (and rule (buffer-place-keep rule))))
    (or (let ((showing (buffer-window buffer)))
          (and showing (not (and other (eq showing selected))) showing))
        (let ((kept (and keep (find rule windows :key #'tuatara.display:window-kept))))
          (and kept (show-in-window kept buffer rule)))
        (multiple-value-bind (window new) (new-window-for buffer place rule)
          (when new
            (setf (tuatara.display:window-quit-restore window) :delete)
            (when keep (setf (tuatara.display:window-kept window) rule)))
          window)
        (let ((spare (remove-if (lambda (w) (or (eq w selected) (tuatara.display:window-kept w))) windows)))
          (and spare (show-in-window (least-recent-window spare) buffer rule)))
        (progn (setf (tuatara.display:window-kept selected) nil)
               (show-in-window selected buffer rule)))))

(defun display-buffer (buffer &key other at)
  "Show BUFFER in a window as the rules of PLACE-BUFFERS say, in another window
when no rule is for it (as the place :other), and return the window; NIL when
its place is :nowhere. With OTHER true, never in the selected window if another
will do. AT :START shows it from its start, point there; AT :END with point at
its end. The window is selected only when the rule says so. A buffer that has
been killed is not shown: that is an error."
  (unless (live-buffer-p buffer)
    (refuse "~a has been killed" (tuatara.buffer:buffer-name buffer)))
  (let* ((editor *editor*)
         (rule (buffer-place-for buffer))
         (place (if rule (buffer-place-place rule) :other))
         (selected (editor-window editor)))
    (fit-windows editor)
    (when (and (eq place :here) (or other (window-kept-elsewhere-p selected buffer editor)))
      (setf place :other))
    (let ((window (case place
                    (:nowhere nil)
                    (:here (show-in-window selected buffer rule))
                    (t (window-for-place buffer place rule other)))))
      (when (and window rule (buffer-place-select rule))
        (select-window window editor))
      (when window
        ;; asked for now, where a list's cursor may have shown it already
        (setf (tuatara.display:window-previewing window) nil)
        (case at
          (:start (setf (tuatara.display:window-point window) 0
                        (tuatara.display:window-start window) 0))
          (:end (setf (tuatara.display:window-point window) (tuatara.buffer:buffer-size buffer)))))
      (fit-windows editor)
      window)))

(defun display-buffer-at (buffer place &key size)
  "Show BUFFER in PLACE whatever the rules of PLACE-BUFFERS say. :here is the
selected window. :bottom, :top, :left or :right is a new window across the
whole bottom or top, or down the whole left or right side, SIZE big as those
rules take it (half of what is split when not given), which quitting closes.
A buffer shown already in a window stays in that one. Returns the window, or
NIL when there is no room for a new one."
  (unless (live-buffer-p buffer)
    (refuse "~a has been killed" (tuatara.buffer:buffer-name buffer)))
  (unless (member place '(:here :bottom :top :left :right))
    (refuse "~s is no place for it; use :here, :bottom, :top, :left or :right" place))
  (let ((editor *editor*))
    (fit-windows editor)
    (let ((window (cond ((eq place :here) (show-in-window (editor-window editor) buffer nil))
                        ((buffer-window buffer editor))
                        (t (multiple-value-bind (window new)
                               (new-window-for buffer place (make-buffer-place '() place size nil nil))
                             (when new (setf (tuatara.display:window-quit-restore window) :delete))
                             window)))))
      (when window (setf (tuatara.display:window-previewing window) nil))
      (fit-windows editor)
      window)))

(defun pop-to-buffer (buffer &key other)
  "Show BUFFER as DISPLAY-BUFFER does (never in the selected window if another
will do, with OTHER true) and select its window. Returns the window."
  (let ((window (display-buffer buffer :other other)))
    (when window (select-window window))
    window))

(defun retire-window (window replacement &key (remember t))
  "Take WINDOW off the buffer it shows: close it when it was made for that
buffer or is kept for buffers like it and is not the only window; else show
in it the buffer REPLACEMENT, a function of no arguments, gives, the window
no longer kept for anything and quitting it bringing nothing back. REMEMBER
is as SET-WINDOW-BUFFER takes it."
  (if (and (tuatara.display:area-parent window)
           (or (eq (tuatara.display:window-quit-restore window) :delete) (tuatara.display:window-kept window)))
      (remove-window window)
      (progn
        (setf (tuatara.display:window-quit-restore window) nil
              (tuatara.display:window-kept window) nil)
        (tuatara.display:set-window-buffer window (funcall replacement) :remember remember))))

(defun leave-window (&optional (window (editor-window *editor*)))
  "Put WINDOW back as it was before its buffer was shown in it: close it when
it was made for the buffer or is kept for buffers like it, else show the
buffer it showed before (RETIRE-WINDOW)."
  (let ((restore (tuatara.display:window-quit-restore window)))
    (retire-window window (lambda ()
                            (if (and (typep restore 'tuatara.buffer:buffer) (live-buffer-p restore)
                                     (not (eq restore (tuatara.display:window-buffer window))))
                                restore
                                (replacement-buffer window))))
    (fit-windows *editor*)))

(defun replace-buffer-in-windows (buffer &optional client)
  "BUFFER is being killed: close the windows made or kept for it (all but the
last), show another buffer in the other windows showing it, and forget it in
every window's history, in every frame. Runs from the kill-buffer functions.
With CLIENT, BUFFER stays and only CLIENT's frames give it up, as when CLIENT
leaves a buffer other clients have too."
  (unless client
    (setf *buffer-order* (delete buffer *buffer-order*)))
  (let ((editor *editor*))
    (when (and editor (editor-window editor))
      (dolist (frame (if client (client-frames editor client) (editor-frames editor)))
        (call-in-frame
         editor frame
         (lambda ()
           (dolist (window (editor-windows editor))
             (tuatara.display:forget-window-buffer window buffer)
             (when (eq (tuatara.display:window-quit-restore window) buffer)
               (setf (tuatara.display:window-quit-restore window) nil)))
           (dolist (window (editor-windows editor))
             (when (eq (tuatara.display:window-buffer window) buffer)
               (retire-window window (lambda () (replacement-buffer window buffer)) :remember nil)))))))))

(pushnew 'replace-buffer-in-windows tuatara.buffer:*kill-buffer-functions*)
