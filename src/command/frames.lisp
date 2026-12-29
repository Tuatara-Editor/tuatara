;;;; src/command/frames.lisp --- The editor's frames: the one worked in, and frames added and taken away.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A frame is one screen of the editor (editor.lisp). Commands never name
;;;; one: they work in the editor's current frame, and the command loop makes
;;;; current the frame each event happened in (TAKE-TO-ITS-FRAME, dispatch.lisp).
;;;; Every frame shares the buffers; each has its own windows, and so its own
;;;; point in a buffer it shows. The list of frames is read from other threads
;;;; (KEY-WAITING-P, HOST-BUFFER-SHOWN-P), so it is replaced, never changed in place.
;;;; Frames on a display that shows one at a time, a terminal, share its
;;;; frontend and take turns on it: the one worked in is shown, the others
;;;; wait unpainted (FRAME-TAKING-TURNS-P).

(in-package #:tuatara.command)

(defun %map-frame-windows (function frame)
  "Call FUNCTION with each window of FRAME from the top left, making nothing
to go through them."
  (declare (function function))
  (labels ((walk (area)
             (if (typep area 'tuatara.display:window)
                 (funcall function area)
                 (dolist (child (tuatara.display:split-children area))
                   (walk child)))))
    (let ((window (frame-window frame)))
      (when window (walk (tuatara.display:area-root window))))))

(defun %map-frames-windows (function editor)
  "Call FUNCTION with each window of every frame of EDITOR, those of the frame
worked in first, each frame's from the top left, making nothing to go
through them (DO-FRAMES-WINDOWS)."
  (let ((current (editor-frame editor)))
    (%map-frame-windows function current)
    (dolist (frame (editor-frames editor))
      (unless (eq frame current) (%map-frame-windows function frame)))))

(defun frame-shows-buffer-p (frame buffer &optional ranges)
  "True when a window of FRAME shows BUFFER: with RANGES, a list of (START .
END), some of those octets of it in the rows it was last laid out in. Makes
nothing without RANGES."
  (flet ((look (window)
           (when (and (eq (tuatara.display:window-buffer window) buffer)
                      (or (null ranges)
                          (loop for (start . end) in (tuatara.display:shown-ranges (tuatara.display:window-rows window))
                                  thereis (tuatara.text:ranges-overlap-p ranges start end))))
             (return-from frame-shows-buffer-p t))))
    (declare (dynamic-extent #'look))
    (%map-frame-windows #'look frame)
    nil))

(defmacro do-frames-windows ((window &optional (editor '*editor*)) &body body)
  "Run BODY with WINDOW bound to each window of every frame of EDITOR, those of
the frame worked in first, each frame's from the top left, making nothing to
go through them however many frames there are: for what holds wherever a
buffer is shown, as a list kept current while it is in sight."
  (let ((visit (gensym "VISIT")))
    `(flet ((,visit (,window) ,@body))
       (declare (dynamic-extent #',visit))
       (%map-frames-windows #',visit ,editor))))

(defun bring-window-histories-up (editor)
  "Move the places every window of EDITOR remembers in the buffers it showed
before on to those buffers' text as it is now (REFRESH-WINDOW-HISTORY), so
that a buffer changing while it is not shown, a log or a terminal, has its
edits since kept for none of them. For *TICK-FUNCTIONS*: called again in half
a minute."
  (do-frames-windows (window editor)
    (tuatara.display:refresh-window-history window))
  30)

(pushnew 'bring-window-histories-up *tick-functions*)

;;; The mode lines' alarm

(defvar *mode-line-alarm-since* nil
  "When the mode lines were set alight (MODE-LINE-ALARM-START), in internal
time units, or NIL: they flash, then stay lit until a key is pressed.")

(defvar *mode-line-alarm-flashes* 2
  "How many times the mode lines flash, a quarter of a second lit and a quarter
dark each, before they stay lit, unless MODE-LINE-ALARM-START is told
another count.")

(defvar *mode-line-alarm-flashing* 2
  "How many times the mode lines flash, lit as they are now, before they stay
lit (MODE-LINE-ALARM-START).")

(defun mode-line-alarm-start (&key (flashes *mode-line-alarm-flashes*))
  "Set every mode line alight in :mode-line-alarm: they flash FLASHES times, a
quarter of a second lit and a quarter dark, then stay lit until the next key is
pressed, so that what set them is seen on coming back to the screen. The
editor is woken to show it, in every frame; from any thread."
  (setf *mode-line-alarm-flashing* flashes
        *mode-line-alarm-since* (get-internal-real-time))
  (let ((running (running-editor)))
    (when running (wake-editor running))))

(defun mode-line-alarm-quarters ()
  "The quarter seconds since the mode lines were set alight, or NIL when they
are not alight: never set, or a key pressed since."
  (let ((since *mode-line-alarm-since*))
    (when (and since (> since *last-input-time*))
      (floor (- (get-internal-real-time) since) (/ internal-time-units-per-second 4)))))

(defun mode-line-alarm-lit-p ()
  "True when the mode lines are drawn in :mode-line-alarm now (MODE-LINE-ALARM-START)."
  (let ((quarters (mode-line-alarm-quarters)))
    (and quarters (or (>= quarters (* 2 *mode-line-alarm-flashing*)) (evenp quarters)))))

(defun mode-line-alarm-tick (editor)
  "For *TICK-FUNCTIONS*: while the mode lines flash, the seconds until they
turn lit or dark, so that the screen is drawn then; NIL otherwise."
  (declare (ignore editor))
  (let ((quarters (mode-line-alarm-quarters)))
    (when (and quarters (< quarters (* 2 *mode-line-alarm-flashing*)))
      (let ((next (* (1+ quarters) (/ internal-time-units-per-second 4))))
        (max 1/100 (/ (- (+ *mode-line-alarm-since* next) (get-internal-real-time)) internal-time-units-per-second))))))

(pushnew 'mode-line-alarm-tick *tick-functions*)

(defun ring-bell (editor)
  "Ring the bell of every screen EDITOR's frames show on (FRONTEND-BELL): a
terminal's bell, which it may show as a flash, or the desktop's."
  (dolist (frontend (editor-frontends editor))
    (tuatara.runtime:ignoring-errors-reported ("ringing the bell")
      (tuatara.frontend:frontend-bell frontend))))

(defun frames-windows (&optional (editor *editor*))
  "Every window of every frame of EDITOR, each frame's from the top left, those
of the frame worked in first, as a list (DO-FRAMES-WINDOWS goes through them
without one): for what holds wherever a buffer is shown, as a window keeping
its place while the buffer changes."
  (let ((windows '()))
    (do-frames-windows (window editor)
      (push window windows))
    (nreverse windows)))

(defun frame-taking-turns-p (editor frame)
  "True when FRAME shares its display with another of EDITOR's frames, as the
frames of one terminal do: one of them is shown at a time, the one worked in,
and the others wait unpainted until they are worked in again."
  (let ((frontend (frame-frontend frame)))
    (loop for other in (editor-frames editor)
          thereis (and (not (eq other frame)) (eq (frame-frontend other) frontend)))))

(defun frame-shown-p (frame)
  "True when FRAME is the one its display shows: the frame the display names in
its events (TUATARA.FRONTEND:FRONTEND-FRAME), or any of its frames when it
names none. The others taking turns on it (FRAME-TAKING-TURNS-P) wait."
  (let ((named (tuatara.frontend:frontend-frame (frame-frontend frame))))
    (or (null named) (eq named frame))))

(defun show-frame (editor frame)
  "Have the display of FRAME, one of EDITOR's frames, show FRAME, whichever
frame is worked in: the display names it in the events it delivers from now
\(TUATARA.FRONTEND:FRONTEND-FRAME), it is laid out at the display's size now,
which may have changed while it waited, and it is painted whole, its title
given again, when it is painted next, before anything more is read
\(PAINT-FRAMES-NAMED). Nothing else changes the frame a display names."
  (let* ((frontend (frame-frontend frame)) (before (tuatara.frontend:frontend-frame frontend))
         (worked-in (editor-frame editor)))
    (when before (setf (frame-on-screen before) nil))
    (setf (tuatara.frontend:frontend-frame frontend) frame
          (frame-title-shown frame) nil
          (frame-painted frame) nil)
    (multiple-value-bind (width height) (tuatara.frontend:frontend-size frontend)
      (unless (and (= (max 1 width) (frame-width frame)) (= (max 3 height) (frame-height frame)))
        (let ((tuatara.display:*row-scaling* (tuatara.frontend:frontend-scales-rows-p frontend)))
          (setf (editor-frame editor) frame)
          (unwind-protect (resize editor width height)
            (setf (editor-frame editor) worked-in)))))))

(defun select-frame (editor frame &key (show t))
  "Make FRAME, one of EDITOR's frames, the one worked in. The selected window
of the frame left keeps its point, and that of FRAME moves its buffer's point
to its own, as selecting a window does (SELECT-WINDOW); what follows the
buffer shown is brought in line with FRAME's (*AFTER-TICK-FUNCTIONS*). A
display showing another of the frames taking turns on it shows FRAME in its
place (SHOW-FRAME), but without SHOW only once FRAME is painted (REDISPLAY).
Rows are laid out as FRAME's display draws them, of more than one row's height
or not (TUATARA.FRONTEND:FRONTEND-SCALES-ROWS-P). Returns FRAME."
  (let ((old (editor-frame editor)))
    (unless (eq old frame)
      (let ((leaving (frame-window old)))
        (when leaving (keep-window-point leaving)))
      ;; painted last as the frame worked in: painted again as one of the others
      (setf (frame-painted old) nil)
      (let ((entering (frame-window frame)))
        (when entering (give-window-buffer-point entering)))
      (setf (editor-frame editor) frame
            tuatara.display:*row-scaling* (tuatara.frontend:frontend-scales-rows-p (frame-frontend frame)))
      (when (and show (not (eq (tuatara.frontend:frontend-frame (frame-frontend frame)) frame)))
        (show-frame editor frame))
      (tuatara.runtime:run-hook *after-tick-functions* editor))
    frame))

(defun call-in-frame (editor frame function)
  "Call FUNCTION with FRAME the frame EDITOR works in (SELECT-FRAME), and the
frame worked in before made so again after, or the first of the frames left
when FUNCTION took it away; returns what FUNCTION returns. A display FRAME
waits its turn on goes on showing the frame it shows, and naming it for the
keys typed there, unless FUNCTION paints FRAME, as a question it asks does.
What the displays of both frames showed before, they show again after."
  (let ((was (editor-frame editor)))
    (if (eq was frame)
        (funcall function)
        (let ((shown (tuatara.frontend:frontend-frame (frame-frontend frame)))
              (shown-here (tuatara.frontend:frontend-frame (frame-frontend was))))
          (select-frame editor frame :show nil)
          (unwind-protect (funcall function)
            (flet ((show-again (frame)
                     (when (and (member frame (editor-frames editor)) (not (frame-shown-p frame)))
                       (show-frame editor frame))))
              (show-again shown)
              (show-again shown-here))
            (if (frame-deleted was)
                (select-frame editor (first (editor-frames editor)))
                (select-frame editor was :show nil)))))))

(defun other-frames-deferred (editor)
  "The next of what waits to be done after a command in another frame of
EDITOR than the one worked in, which has nothing waiting (EDITOR-DEFERRED):
taken from that frame's, as a function doing it with that frame the one worked
in (CALL-IN-FRAME); NIL when nothing waits. Work handed on from the background
for a frame runs so without waiting for a key typed there."
  (let ((frames (editor-frames editor)))
    (when (rest frames)
      (let ((frame (find-if #'frame-deferred frames)))
        (when frame
          (let ((item (pop (frame-deferred frame))))
            (lambda () (call-in-frame editor frame (lambda () (handle-event editor item))))))))))

(defun free-frame-name (editor)
  "The name for a new frame of EDITOR: F and the smallest number from 1 that
no frame of EDITOR is named with."
  (loop for n from 1
        for name = (format nil "F~d" n)
        unless (find name (editor-frames editor) :key #'frame-name :test #'string=)
          return name))

(defun add-frame (editor frontend &optional (buffer (selected-window-buffer editor)))
  "Give EDITOR another frame, painted through FRONTEND, and return it: as large
as FRONTEND says, with one window showing BUFFER, by default the buffer of the
window worked in, at its point, named by FREE-FRAME-NAME. A FRONTEND new to
EDITOR is started, told to take in the settings it reads, and delivers its
events through the source EDITOR's frames share, each naming the frame
returned (TUATARA.FRONTEND:FRONTEND-FRAME); one that paints a frame of EDITOR
already is shared: the frames take turns on it (FRAME-TAKING-TURNS-P). The
frame is the client's who works in the frame worked in. The frame worked in
stays so."
  (let ((frame (make-frame frontend)))
    (setf (frame-name frame) (free-frame-name editor)
          (frame-client frame) (frame-client (editor-frame editor)))
    (let ((new (not (find frontend (editor-frames editor) :key #'frame-frontend))) (added nil))
      (when new
        (setf (tuatara.frontend:frontend-frame frontend) frame)
        (tuatara.frontend:frontend-start frontend))
      ;; a frontend started here and failing before its frame is added is stopped again
      (unwind-protect
           (progn
             (when new (tuatara.frontend:frontend-settings-changed frontend))
             (multiple-value-bind (width height) (tuatara.frontend:frontend-size frontend)
               (setf (frame-width frame) (max 1 width) (frame-height frame) (max 3 height)
                     (frame-window frame) (tuatara.display:make-window buffer :width (max 1 width)
                                                                              :height (max 1 (- height 2)))))
             (keep-window-point (frame-window frame))
             (publish (editor-frames editor) (append (editor-frames editor) (list frame)))
             (setf added t))
        (when (and new (not added))
          ;; what was typed for it is dropped with it
          (setf (frame-deleted frame) t)
          (tuatara.runtime:ignoring-errors-reported ("stopping a frontend whose frame could not be opened")
            (tuatara.frontend:frontend-stop frontend)))))
    (call-in-frame editor frame (lambda () (fit-windows editor)))
    frame))

(defparameter *most-frames* 16
  "The most frames the editor opens by itself as it starts: those --frames asks
for, and those of the session kept.")

(defun frame-opened (editor frame select then)
  "FRAME of EDITOR, just opened: with SELECT made the one worked in and brought
before the others, and given to THEN, a function, or NIL."
  (when select
    (select-frame editor frame)
    (tuatara.frontend:frontend-raise (frame-frontend frame)))
  (when then (funcall then frame))
  frame)

(defun open-frame (editor &key buffer (select t) then)
  "Open another frame of EDITOR beside the frame worked in, showing BUFFER,
else the buffer of the window worked in. With SELECT make it the one worked
in, brought before the others. Returns it.
Where the display shows one frame at a time, as a terminal does, the new frame
takes turns on it with the others (FRAME-TAKING-TURNS-P): with SELECT it is
shown in their place.
A client of an editor running in the background in a window of its own is
asked for another window, and NIL returned at once. The frame opens when the
window comes (OPEN-FRAME-ASKED-FOR), and the echo area says so meanwhile. One
that shows as many windows as it may, or has as many still to come, is asked
for none, and that is said.
THEN, a function of the frame, is called with it once it is open, at once or
when its window comes."
  (let* ((here (editor-frontend editor))
         (another (tuatara.frontend:frontend-another here))
         (window (editor-window editor))
         (shown (or buffer (tuatara.display:window-buffer window)))
         (client (current-client editor))
         (asked (and (not another)
                     (tuatara.frontend:frontend-ask-another
                      here (list client shown
                                 (and (eq shown (tuatara.display:window-buffer window))
                                      (tuatara.display:window-point window))
                                 select then)
                      (length (client-frames editor client))))))
    (cond ((stringp asked) (message "No other window was opened: ~a" asked) nil)
          (asked (message "Opening a window") nil)
          (t (let* ((frontend (or another here))
                    (frame (add-frame editor frontend shown)))
               (frame-opened editor frame select then))))))

(defun open-frame-asked-for (editor frontend what)
  "Open the frame of EDITOR on FRONTEND, the window a client opened as asked
\(OPEN-FRAME): WHAT, as it was asked, (CLIENT BUFFER POINT SELECT THEN), says
the client it is for, the buffer it shows and where, whether it is the one
worked in then, and what is done with the frame once open (a function of it,
or NIL). A buffer killed meanwhile gives way to the one the client
used before it (OTHER-BUFFER); a client that has ended meanwhile has the
window let go of instead."
  (destructuring-bind (client buffer point select &optional then) what
    (if (and client (client-ended client))
        (tuatara.runtime:ignoring-errors-reported ("letting a window go")
          (tuatara.frontend:frontend-stop frontend))
        (let* ((live (live-buffer-p buffer))
               (shown (if live
                          buffer
                          (let ((there (first (client-frames editor client))))
                            (if there
                                (call-in-frame editor there (lambda () (other-buffer nil t)))
                                (other-buffer nil t)))))
               (frame (add-frame editor frontend shown)))
          (setf (frame-client frame) client)
          (when (and live point)
            (setf (tuatara.display:window-point (frame-window frame)) (min point (tuatara.buffer:buffer-size buffer))))
          (frame-opened editor frame select then)))))

(defmethod tuatara.frontend:events-held ((frame frame))
  "How many events FRAME holds to be dealt with in its turn: those left unread
and those put off."
  (+ (length (frame-unread frame)) (count-if #'tuatara.frontend:event-p (frame-deferred frame))))

(defun remove-frame (editor frame)
  "Take FRAME out of EDITOR's frames and stop its frontend; when it was the
one worked in, the first of those left is made so, but for a frame closed
while it asks a question, which stays so until the question is given up, as
it is at once (READ-EVENT). The last frame is never taken: that is refused,
as an editor has a frame for as long as it runs. Its events still to come
are dropped (TAKE-TO-ITS-FRAME); what was still to be said in it is said in
the frame worked in, and work handed on to be done in it (DEFER-ACTION) waits
there, or in the first of those left while it stays the one worked in, and is
then done where it goes on (CARRYING-WORK).
Its frontend is stopped unless another frame takes turns on it, which is then
shown in its place (SHOW-FRAME)."
  (let ((left (remove frame (editor-frames editor))))
    (unless left
      (refuse "The editor's only frame stays while the editor runs"))
    ;; a frame closed while it asks stays the one worked in until its question is given up (READ-EVENT)
    (when (and (eq frame (editor-frame editor)) (not (frame-minibuffer-active frame)) (not *key-question*))
      (select-frame editor (first left)))
    (let ((heir (if (eq frame (editor-frame editor)) (first left) (editor-frame editor))))
      (publish (editor-frames editor) left)
      (setf (frame-deleted frame) t
            (frame-deferred heir) (append (frame-deferred heir)
                                          (loop for item in (shiftf (frame-deferred frame) '())
                                                when (functionp item)
                                                  collect (mark-unseen-action editor frame item)))))
    (let* ((frontend (frame-frontend frame))
           (sharing (find frontend left :key #'frame-frontend)))
      (cond ((null sharing)
             (tuatara.runtime:ignoring-errors-reported ("closing a frame's display")
               (tuatara.frontend:frontend-stop frontend)))
            ((eq (tuatara.frontend:frontend-frame frontend) frame) (show-frame editor sharing))))
    frame))

(defun close-screen-gone (editor frame)
  "Close FRAME, whose screen went away (its client left, or closed that
window), and every other frame of EDITOR taking turns on that screen; the
editor's last frame stays. A client whose last screen it was has ended
\(END-CLIENT); one with a window left goes on there."
  (let* ((frontend (frame-frontend frame))
         (client (frame-client frame))
         (left (and client (find-if (lambda (other)
                                      (and (eq (frame-client other) client) (not (eq (frame-frontend other) frontend))))
                                    (editor-frames editor)))))
    (if (and client (client-remote client) (eq (client-frontend client) frontend) (null left))
        (end-client editor client)
        (progn
          (when (and left (eq (client-frontend client) frontend))
            (setf (client-frontend client) (frame-frontend left)))
          (dolist (gone (remove-if-not (lambda (other) (eq (frame-frontend other) frontend)) (editor-frames editor)))
            (when (rest (editor-frames editor))
              (remove-frame editor gone)))))))

(defun note-frame-painted (frame)
  "Keep in FRAME what it shows as it is painted now (FRAME-PAINTED): the
display generation, the faces' generation, whether the mode lines' alarm is
lit (MODE-LINE-ALARM-LIT-P) and each window with its buffer and the buffer's
version."
  (setf (frame-painted frame)
        (list* *display-generation* tuatara.display:*face-generation* (mode-line-alarm-lit-p)
               (loop for window in (tuatara.display:area-windows (tuatara.display:area-root (frame-window frame)))
                     for buffer = (tuatara.display:window-buffer window)
                     collect (list* window buffer (tuatara.buffer:buffer-version buffer))))))

(defun frame-shown-changed-p (frame)
  "True when what FRAME shows may have changed since it was painted
\(NOTE-FRAME-PAINTED): it was never painted so, the display or the faces
moved on, the mode lines' alarm turned lit or dark, or one of its windows
shows another buffer or a buffer changed. Nothing is made to find out."
  (let ((painted (frame-painted frame)))
    (or (null painted)
        (not (eql (first painted) *display-generation*))
        (not (eql (second painted) tuatara.display:*face-generation*))
        (not (eq (third painted) (mode-line-alarm-lit-p)))
        (loop for (window buffer . version) in (cdddr painted)
              thereis (or (not (eq (tuatara.display:window-buffer window) buffer))
                          (not (eql (tuatara.buffer:buffer-version buffer) version)))))))

(defun show-work-in-buffer (editor buffer ranges)
  "Have each frame of EDITOR showing the octets RANGES of BUFFER (all of it for
NIL) painted again. When none does, as what was worked on has scrolled away,
one that shows BUFFER is: painting it takes the work in and starts what waits
for it."
  (let ((painted nil) (first nil))
    (dolist (frame (editor-frames editor))
      (when (frame-shows-buffer-p frame buffer)
        (let ((shown (frame-shown-p frame)))
          (cond ((frame-shows-buffer-p frame buffer ranges)
                 (setf (frame-painted frame) nil
                       painted (or painted shown)))
                ((and shown (null first)) (setf first frame))))))
    (when (and first (not painted))
      (setf (frame-painted first) nil))))

(defun show-work-done (editor)
  "Have each frame of EDITOR painted again that what other threads woke it to
show changes (**WORK-TO-SHOW**): those showing the buffers named, or the
octets worked on in them (SHOW-WORK-IN-BUFFER), and every frame for work that
may show in any (*DISPLAY-GENERATION*). True when another thread woke it."
  (loop for noted = (sb-ext:atomic-pop (symbol-value '**work-to-show**))
        while noted
        do (destructuring-bind (buffers . ranges) noted
             (if (eq buffers t)
                 (incf *display-generation*)
                 (dolist (buffer buffers) (show-work-in-buffer editor buffer ranges))))
        count t into works
        finally (return (plusp works))))

(defun follow-settings (editor)
  "Tell the frontend of each of EDITOR's frames to take in the settings it
reads (TUATARA.FRONTEND:FRONTEND-SETTINGS-CHANGED), and have the frames not
worked in painted again (*DISPLAY-GENERATION*), when a setting has another
value than when this last looked (TUATARA.RUNTIME:SETTINGS-MOVED-P), or it
never looked. Called on EDITOR's thread, after every command and once the
init file has run, it reads the settings as that thread has them. Nothing is
made while none moved."
  (when (tuatara.runtime:settings-moved-p (editor-settings-watch editor))
    (incf *display-generation*)
    (dolist (frame (editor-frames editor))
      (tuatara.frontend:frontend-settings-changed (frame-frontend frame)))))

(defun paint-other-frames (editor &key now)
  "Paint each frame of EDITOR shown on another display than that of the one
worked in (FRAME-SHOWN-P) whose text may have changed since it was painted
\(FRAME-SHOWN-CHANGED-P). It paints at most every *FRAME-AT-LEAST-EVERY*
milliseconds, or with NOW at once, and never while keys wait. Returns NIL, or
the seconds after which it wants to be asked again, a frame having waited for
its turn. With one frame, or only frames waiting their turn on a display
\(FRAME-TAKING-TURNS-P), nothing is done."
  (let ((frames (editor-frames editor)))
    (when (rest frames)
      (let* ((current (editor-frame editor))
             (frontend (frame-frontend current)))
        (flet ((elsewhere-p (frame)
                 (and (not (eq (frame-frontend frame) frontend)) (frame-shown-p frame))))
          (when (and (some #'elsewhere-p frames) (not (tuatara.frontend:frontend-input-pending-p frontend))
                     (some (lambda (frame) (and (elsewhere-p frame) (frame-shown-changed-p frame))) frames))
            (let ((since (tuatara.runtime:milliseconds-since (editor-others-painted editor))))
              (if (and (not now) (< since *frame-at-least-every*))
                  (/ (- *frame-at-least-every* since) 1000)
                  (progn
                    (dolist (frame frames)
                      (unless (or (not (elsewhere-p frame)) (frame-deleted frame)
                                  (not (frame-shown-changed-p frame)))
                        (paint-other-frame editor frame)))
                    (setf (editor-others-painted editor) (get-internal-real-time))
                    nil)))))))))

(defvar *buffers-asked-about* '()
  "While a question asks about buffers beside the one its command works in
\(which of them to save, say), those buffers. A command asking so binds it
around the question: while the question waits for another frame, those
buffers are kept as it asks about them (*BUFFERS-HELD-BY-QUESTIONS*), and the
question is given up when one of them is killed.")

(defvar *buffers-held-by-questions* '()
  "While questions wait for what is done in other frames to run inside them
\(RUN-INSIDE-QUESTION), each buffer one of them is about, with the frame it
asks in, as (BUFFER . FRAME): an edit of one is refused
\(GUARD-BUFFERS-HELD-BY-QUESTIONS), a job of one waits (HOST-JOB-WAITS-P),
and work in the background on one is put off, until its question is
answered.")

(define-condition buffer-held-by-question (tuatara.runtime:refusal) ()
  (:documentation "An edit refused because a question waiting in another frame is about the
buffer (GUARD-BUFFERS-HELD-BY-QUESTIONS)."))

(defun buffer-held-by-question-p (&optional (buffer nil given))
  "True when a question waiting in a frame is about BUFFER, or without BUFFER,
about any buffer (*BUFFERS-HELD-BY-QUESTIONS*). Work in the background that
would change such a buffer leaves what it would take in where it is, to be
taken in once the question is answered: an edit of it is refused meanwhile
\(GUARD-BUFFERS-HELD-BY-QUESTIONS), and what was taken for it would be lost.
Work that cannot tell beforehand which buffers it changes waits while any is
held. NIL while the editor is being ended (ENDING-P): its questions are given up
then, and what a save changes and begins must not wait for them."
  (and *buffers-held-by-questions*
       (not (ending-p))
       (or (not given) (assoc buffer *buffers-held-by-questions*))
       t))

(defun guard-buffers-held-by-questions (buffer edits)
  "Before-edit function (TUATARA.BUFFER:*BEFORE-EDIT-FUNCTIONS*): refuse EDITS
of BUFFER while a question waiting in another frame is about it, saying in
which frame (*BUFFERS-HELD-BY-QUESTIONS*); the question holds places in its
text, which the edits would move."
  (declare (ignore edits))
  (let ((held (and (buffer-held-by-question-p buffer) (assoc buffer *buffers-held-by-questions*))))
    (when held
      (error 'buffer-held-by-question :format-control "~a has a question open in ~a"
                                      :format-arguments (list (tuatara.buffer:buffer-name buffer)
                                                              (frame-name (cdr held)))))))

(pushnew 'guard-buffers-held-by-questions tuatara.buffer:*before-edit-functions*)

(defvar *question-variables*
  '(*key-question* *minibuffer-hidden* *minibuffer-question-keymap* *minibuffer-finish* *minibuffer-history*
    *minibuffer-initial-selected* *minibuffer-deletion-mark* *answer-replay* *keys-as-typed* *command-notes*
    *command-undo-since* *this-command-keys* *current-buffer* *dropped* *pasted* tuatara.buffer:*narrowing-in-force*
    tuatara.runtime:*secret-at-hand* *background-work* *buffers-asked-about* *work-of-no-one*
    *typed-ahead-answers* *question-details-refresh* *question-last-command*)
  "The variables a command binds that belong to the question it asks, and so
to the frame it asks in: what is done in another frame inside that question
\(RUN-INSIDE-QUESTION) runs with each as it is outside every command, and
the frame asking is painted meanwhile with its own (FRAME-HELD). A package
that binds a variable of its own while it asks, which its commands or its
drawing read, adds it here: (pushnew '*my-question-state* *question-variables*).")

(defun outside-question-values ()
  "The value each of *QUESTION-VARIABLES* has outside every command, in order."
  (mapcar #'sb-ext:symbol-global-value *question-variables*))

(defun call-with-question-of (frame function)
  "Call FUNCTION with *QUESTION-VARIABLES* as FRAME's question has them while
it waits (FRAME-HELD), else as they are outside every command; return what
it returns."
  (let ((held (frame-held frame)))
    (if held
        (progv (first held) (second held) (funcall function))
        (progv *question-variables* (outside-question-values) (funcall function)))))

(defun frame-key-question-p (frame)
  "True while a question of one key (READ-KEY) waits in FRAME's echo area,
held there as work is taken in inside it (FRAME-HELD)."
  (call-with-question-of frame (lambda () *key-question*)))

(defun paint-other-frame (editor frame)
  "Paint FRAME, one of EDITOR's frames other than the one worked in, a
question waiting in it shown as it asks (CALL-WITH-QUESTION-OF), and keep
what it shows (NOTE-FRAME-PAINTED)."
  (call-in-frame editor frame (lambda () (call-with-question-of frame (lambda () (redisplay-or-say editor)))))
  (note-frame-painted frame))

(defun paint-frames-named (editor)
  "Paint each display of EDITOR's frames that names another frame for its keys
than the one it painted last (FRAME-ON-SCREEN), so that what is typed goes to
the frame that is seen. Called before more is read, whatever ran since. Never
while keys wait there. Goes through the frames alone."
  (dolist (frame (editor-frames editor))
    (when (and (not (frame-on-screen frame)) (frame-shown-p frame)
               (not (tuatara.frontend:frontend-input-pending-p (frame-frontend frame))))
      (if (eq frame (editor-frame editor))
          (redisplay-or-say editor)
          (paint-other-frame editor frame)))))

(defvar *taking-in-inside-question* nil
  "True while work in the background is taken in inside an open question
\(RUN-INSIDE-QUESTION): a job begun in a frame whose question waits, or of
the buffer such a question is about, waits for that question then.")

(defmethod tuatara.runtime:host-job-waits-p ((host editor-host) job)
  "While work is taken in inside an open question (*TAKING-IN-INSIDE-QUESTION*),
true for JOB begun in a frame whose question waits, or of a buffer such a
question is about (BUFFER-HELD-BY-QUESTION-P): what it takes in could change
what that question asks about, so it is taken in once the question is
answered. True too while a command runs (*COMMAND-RUNNING*) for a job taken in
only between commands (TUATARA.RUNTIME:JOB-BETWEEN-COMMANDS-P). NIL for every job
while the editor is being ended (ENDING-P), as the question and the command are
given up: a save held back then would not be followed by the sending of its file."
  (let ((editor *editor*))
    (and (not (ending-p editor))
         (or (and *command-running* (tuatara.runtime:job-between-commands-p job))
             (and *taking-in-inside-question* editor
                  (or (buffer-held-by-question-p (tuatara.runtime:job-buffer job))
                      (let ((frame (and (tuatara.runtime:job-frame job)
                                         (frame-in-place-of editor (tuatara.runtime:job-frame job)))))
                        (and frame (frame-held frame) t))))))))

(defun run-free-frames-deferred (editor asking)
  "Do what waits to be done in the frames of EDITOR whose question does not
wait (FRAME-DEFERRED), each with its frame the one worked in, oldest first in
each frame, until none waits. This is not done in those taking turns on the
display of ASKING, the frame whose question is answered (FRAME-TAKING-TURNS-P).
Their work waits for it, so that the display goes over to another frame only
when you go there."
  (loop for frame = (find-if (lambda (frame)
                               (and (frame-deferred frame) (not (frame-held frame))
                                    (not (eq (frame-frontend frame) (frame-frontend asking)))))
                             (editor-frames editor))
        while frame
        do (let ((item (pop (frame-deferred frame))))
             (call-in-frame editor frame (lambda () (handle-event-guarded editor item))))))

(defun run-inside-question (editor frame event)
  "Handle EVENT, done in FRAME, one of EDITOR's frames, while the frame worked
in asks a question. With no EVENT, only take in work in the background.
With the variables of the question as they are outside every command
\(*QUESTION-VARIABLES*), EVENT runs in FRAME as the command loop runs it, a
question of its own asked in turn. Then, as between commands, what work in the
background has for the editor is taken in (TAKE-IN-BACKGROUND), but for the
jobs a waiting question holds back (HOST-JOB-WAITS-P). What waits to be done in
the frames whose question does not wait is done (RUN-FREE-FRAMES-DEFERRED).
The frame asking is the one worked in again after, its question going on, and
the frames whose text changed are painted.
Meanwhile the buffers the question is about, the one its command works in and
*BUFFERS-ASKED-ABOUT*, are held as it asks about them
\(*BUFFERS-HELD-BY-QUESTIONS*). That question is given up, as \\`C-g' gives it
up, when what ran stopped the editor or killed a buffer the question is about.
When what ran closed the frame asking, the question is given up once it reads
on (READ-EVENT)."
  (let ((asking (editor-frame editor))
        (about (adjoin (current-buffer) *buffers-asked-about*))
        (this-command (editor-this-command editor))
        (room (< (1+ (count-if #'frame-held (editor-frames editor))) *frames-question-depth*))
        (generation *display-generation*)
        (painted nil)
        (woken nil))
    (setf (frame-held asking) (list *question-variables* (mapcar #'symbol-value *question-variables*) about))
    (unwind-protect
         (progv (list* '*buffers-held-by-questions* *question-variables*)
             (list* (append (mapcar (lambda (buffer) (cons buffer asking)) about) *buffers-held-by-questions*)
                    (outside-question-values))
           (when event
             (select-frame editor frame)
             (handle-event-guarded editor event)
             ;; the frame the command ended in, drawn as the command loop draws it, but never one whose question waits
             (let ((ended (editor-frame editor)))
               (unless (or (frame-deleted ended) (frame-held ended)
                           (tuatara.frontend:frontend-input-pending-p (frame-frontend ended)))
                 (redisplay-or-say editor)
                 (setf painted ended))))
           (unless (frame-deleted asking)
             (select-frame editor asking))
           (let ((*taking-in-inside-question* t))
             (setf woken (nth-value 1 (take-in-background editor))))
           (when room
             (run-free-frames-deferred editor asking)))
      (setf (frame-held asking) nil
            (editor-this-command editor) this-command)
      (if (frame-deleted asking)
          (setf (editor-frame editor) asking)
          (select-frame editor asking)))
    (cond ((frame-deleted asking)) ; given up as its question reads on
          ((not (editor-running editor)) (keyboard-quit-signal))
          ((notevery #'live-buffer-p about)
           (keyboard-quit-signal (format nil "~a was killed in another frame: the question about it is given up"
                                         (tuatara.buffer:buffer-name (find-if-not #'live-buffer-p about)))))
          ((or event woken (/= generation *display-generation*))
           (when painted (note-frame-painted painted))
           (unless (tuatara.frontend:frontend-input-pending-p (frame-frontend asking))
             (redisplay-or-say editor))
           (paint-other-frames editor :now t)))))

(defun editor-job-waker ()
  "A function waking the editor, for the thread of work begun now to call when
it has something new to show; NIL without an editor."
  (let ((editor (or *editor* (running-editor))))
    (and editor (lambda () (wake-editor editor)))))

(defmethod tuatara.runtime:host-job-started ((host editor-host) job)
  "Tie JOB, starting now, to the editor running: its thread wakes the editor
\(EDITOR-JOB-WAKER), unless it has a way of its own, and what it says is shown
in the frame it is begun in (THREAD-FRAME). It is part of the work it is begun
in, on whatever thread that is done (TUATARA.RUNTIME:HOST-WORK-HERE), and marked
so when that is no client's."
  (unless (tuatara.runtime:job-wake job)
    (setf (tuatara.runtime:job-wake job) (editor-job-waker)))
  (destructuring-bind (&optional frame . of-no-one) (tuatara.runtime:host-work-here host)
    (setf (tuatara.runtime:job-frame job) frame
          (tuatara.runtime:job-of-no-one job) of-no-one)))

(defmethod tuatara.runtime:host-take-in-job ((host editor-host) job function)
  "Call FUNCTION, JOB's taking in, where the work of the frame JOB was begun in
goes on (CALL-FOR-FRAME), so that what the taking in says and shows is seen
there, and what it makes is that frame's client's. The frames showing
JOB's buffer are painted again; every frame is, for a job of no buffer."
  (let ((editor *editor*))
    (if editor
        (let ((buffer (tuatara.runtime:job-buffer job)))
          (if buffer
              ;; its text shows by the buffer's version, the rest (its sign on the mode line) so
              (dolist (frame (editor-frames editor))
                (when (frame-shows-buffer-p frame buffer)
                  (setf (frame-painted frame) nil)))
              (incf *display-generation*))
          (call-for-frame editor (tuatara.runtime:job-frame job) function
                          :of-no-one (tuatara.runtime:job-of-no-one job)))
        (funcall function))))
