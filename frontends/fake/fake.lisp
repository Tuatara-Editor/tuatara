;;;; frontends/fake/fake.lisp --- An in-memory frontend for tests.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.frontend.fake
  (:use #:cl)
  (:import-from #:tuatara.runtime #:define-record)
  (:documentation "A frontend that takes its events from a queue and paints into a vector of strings.")
  (:export #:fake-frontend #:make-fake-frontend #:fake-queue-keys #:fake-queue-event #:fake-screen #:fake-screen-line
           #:fake-cursor #:fake-cursor-shape #:fake-cursor-colour #:fake-frames #:fake-history #:fake-frame-showing
           #:fake-frame-showing-across-rows #:fake-screen-across-rows #:fake-spans
           #:fake-row-faces #:fake-row-scales #:fake-face-history #:fake-frame-with #:fake-pending #:fake-clipboard
           #:fake-primary #:fake-titles
           #:fake-font-steps #:fake-fonts #:fake-font #:fake-toggles #:fake-font-faces #:fake-desktop-style
           #:fake-desktop-style-words #:fake-images #:fake-image-history #:fake-raised #:fake-bells))

(in-package #:tuatara.frontend.fake)

(define-record (painting (:constructor make-painting (height)) (:copier nil))
  "A frame of HEIGHT rows a fake frontend is painting: a vector by row of each
thing kept of a row, and the pictures put so far."
  (height 0 :type fixnum :read-only t :documentation "How many rows PAINTING has.")
  (screen (make-array height :initial-element "") :type simple-vector :read-only t
   :documentation "The text of each row of PAINTING.")
  (spans (make-array height :initial-element nil) :type simple-vector :read-only t
   :documentation "The face spans of each row of PAINTING, lists of (START END FACE).")
  (row-faces (make-array height :initial-element nil) :type simple-vector :read-only t
   :documentation "The whole-row face of each row of PAINTING, or NIL.")
  (row-scales (make-array height :initial-element nil) :type simple-vector :read-only t
   :documentation "The parts of each row of PAINTING drawn large or moved down.")
  (images '() :type list :documentation "The pictures put in PAINTING so far, the last put first."))

(defclass fake-frontend ()
  ((width :initarg :width :initform 40 :accessor fake-width
          :documentation "Columns of the fake screen.")
   (height :initarg :height :initform 8 :accessor fake-height
           :documentation "Rows of the fake screen.")
   (colours :initarg :colours :initform 256 :accessor fake-colours
            :documentation "How many colours the fake screen claims to show; 0 for a monochrome terminal.")
   (source :initarg :source :initform (cons '() nil) :reader fake-source
           :documentation "A cons of the queued events, delivered in order, then :quit, and the last
cell of their list, where the next is added; shared by the fake frontends of one editor's frames, as
frames share one source of events.")
   (wake :initarg :wake :initform (sb-thread:make-semaphore :name "fake frontend woken") :reader fake-wake
         :documentation "Signalled by FRONTEND-WAKE, ending a wait for events; shared as the source is.")
   (pending :initform nil :accessor fake-pending
            :documentation "What FRONTEND-INPUT-PENDING-P answers: NIL, as though every key
arrived after the work before it finished; true, as though keys were typed
during it; or a function of the frontend asked each time.")
   (at-end :initarg :at-end :initform (constantly nil) :reader fake-at-end
           :documentation "A function of no arguments asked when no event is left: true, once it has
waited for work the question open is to take in, for the session to go on with a :tick, NIL to end it.")
   (frame :initform nil :accessor fake-frame
          :documentation "The editor's frame the fake frontend shows, of those that take turns on it.
Events queued name a frame only when they are given one.")
   (painting :initform nil :accessor fake-painting
             :documentation "The frame being painted, a PAINTING, or NIL between frames. What is read
of the last frame, from any thread, changes only when a frame ends.")
   (screen :initform nil :accessor fake-screen
           :documentation "The last painted frame as a vector of strings, one per row.")
   (spans :initform nil :accessor fake-spans
          :documentation "The face spans of each row of the last frame, a vector of lists of (START END FACE).")
   (row-faces :initform nil :accessor fake-row-faces
              :documentation "The whole-row face of each row of the last frame, or NIL.")
   (row-scales :initform nil :accessor fake-row-scales
               :documentation "The parts of each row of the last frame drawn large or moved down,
lists of (START END SCALE SHIFT HEIGHT).")
   (cursor :initform nil :accessor fake-cursor
           :documentation "The cursor position of the last frame as (ROW . COLUMN).")
   (cursor-shape :initform :block :accessor fake-cursor-shape
                 :documentation "The cursor shape of the last frame.")
   (cursor-colour :initform nil :accessor fake-cursor-colour
                  :documentation "The cursor colour of the last frame, NIL for the text's.")
   (frames :initform 0 :accessor fake-frames
           :documentation "Number of frames painted.")
   (history :initform '() :accessor fake-history
            :documentation "Every frame painted, newest first, each a vector of strings; only
the last when KEEP-HISTORY is false.")
   (keep-history :initarg :keep-history :initform t :reader fake-keep-history
                 :documentation "True when every frame painted is kept in the histories; false to
keep the last alone, so that a long run holds no more than one frame.")
   (face-history :initform '() :accessor fake-face-history
                 :documentation "The faces of every frame painted, newest first, each a cons (SPANS
. ROW-FACES) of vectors.")
   (primary :initform nil :accessor fake-primary
            :documentation "The text of the fake primary selection, or NIL: what the editor made it,
or what a test selected as another program would.")
   (clipboard :initform nil :accessor fake-clipboard
              :documentation "The text on the fake system clipboard, or NIL: what the editor put
there, or what a test did as another program would.")
   (titles :initform '() :accessor fake-titles
           :documentation "Every title the editor gave the fake window, newest first.")
   (font-steps :initarg :font-steps :initform nil :accessor fake-font-steps
               :documentation "The steps the fake window's font is scaled by, or NIL for a fake
terminal, whose font is not its own.")
   (fonts :initarg :fonts :initform '() :accessor fake-fonts
          :documentation "The font families the fake window offers; none for a fake terminal.")
   (font-faces :initarg :font-faces :initform '() :accessor fake-font-faces
               :documentation "What the fake window answers FRONTEND-FONT-FACES with.")
   (desktop-style :initarg :desktop-style :initform nil :accessor fake-desktop-style
                  :documentation "The desktop's style the fake frontend reports, :dark, :light or NIL.")
   (desktop-style-words :initarg :desktop-style-words :initform nil :accessor fake-desktop-style-words
                        :documentation "What the fake frontend says of how it knows the style, or NIL.")
   (font :initform nil :accessor fake-font
         :documentation "The font the editor last chose for the fake window, or NIL.")
   (cell-pixels :initarg :cell-pixels :initform nil :accessor fake-cell-pixels
                :documentation "The width and height in pixels of a cell of the fake screen, as a
list, when it shows pictures; NIL when it shows none.")
   (picture-cells :initarg :picture-cells :initform nil :accessor fake-picture-cells
                  :documentation "The most cells either way of a picture on the fake screen, as a terminal has them, or
NIL for a window.")
   (pictures-written :initarg :pictures-written :initform nil :accessor fake-pictures-written
                     :documentation "True when the fake screen's pictures are taken to be sent to another machine.")
   (images :initform '() :accessor fake-images
           :documentation "The pictures put in the last frame, each (IMAGE ROW COLUMN COLUMNS ROWS
OFFSET), in the order put.")
   (image-history :initform '() :accessor fake-image-history
                  :documentation "The pictures of every frame painted, newest first, as FAKE-IMAGES has them.")
   (raised :initform 0 :accessor fake-raised
           :documentation "How many times the editor brought the fake window before the others.")
   (bells :initform 0 :accessor fake-bells
          :documentation "How many times the editor rang the fake screen's bell.")
   (toggles :initform '() :accessor fake-toggles
            :documentation "The window states the editor turned the fake window to or from, newest
first; only for a fake window (FONT-STEPS set)."))
  (:documentation "A fake frontend for driving the editor from tests."))

(tuatara.runtime:document-accessors 'fake-frontend)

(defun make-fake-frontend (&key (width 40) (height 8) (colours 256) font-steps fonts font-faces desktop-style
                                desktop-style-words cell-pixels picture-cells pictures-written joining
                                (keep-history t)
                                (at-end (constantly nil)))
  "Return a fake frontend with a WIDTH by HEIGHT screen showing COLOURS colours.
FONT-STEPS, a number, makes it a window whose font can be scaled. FONTS is the
font families it offers, FONT-FACES what it lists of them with their variants,
and DESKTOP-STYLE the desktop's style it reports. CELL-PIXELS, a list of a
cell's width and height in pixels, makes it show pictures; PICTURE-CELLS, the
most cells of one, makes it show them in cells as a terminal does, and
PICTURES-WRITTEN as one on another machine. JOINING, another
fake frontend, makes it paint another frame of that one's editor: the two read
their events from one queue. KEEP-HISTORY false keeps only the last frame
painted, for a run of many keys whose memory is measured. AT-END, a function of
no arguments, is asked when no event is left whether the session goes on."
  (make-instance 'fake-frontend :width width :height height :colours colours :font-steps font-steps
                                :fonts fonts :font-faces font-faces :desktop-style desktop-style
                                :desktop-style-words desktop-style-words
                                :cell-pixels cell-pixels :picture-cells picture-cells
                                :pictures-written pictures-written :keep-history keep-history :at-end at-end
                                :source (if joining (fake-source joining) (cons '() nil))
                                :wake (if joining
                                          (fake-wake joining)
                                          (sb-thread:make-semaphore :name "fake frontend woken"))))

(defmethod tuatara.frontend:frontend-another ((f fake-frontend))
  ;; a fake window opens another beside it, alike, reading the same events; a fake terminal none
  (when (fake-font-steps f)
    (make-fake-frontend :width (fake-width f) :height (fake-height f) :colours (fake-colours f) :font-steps 0
                        :fonts (fake-fonts f) :font-faces (fake-font-faces f) :desktop-style (fake-desktop-style f)
                        :desktop-style-words (fake-desktop-style-words f)
                        :cell-pixels (fake-cell-pixels f) :picture-cells (fake-picture-cells f)
                        :pictures-written (fake-pictures-written f) :joining f :keep-history (fake-keep-history f))))

(defun fake-events (frontend)
  "The events queued on FRONTEND and not yet delivered, in order."
  (car (fake-source frontend)))

(defmethod tuatara.frontend:frontend-images-p ((f fake-frontend))
  (and (fake-cell-pixels f) t))

(defmethod tuatara.frontend:frontend-cell-pixels ((f fake-frontend))
  (values-list (fake-cell-pixels f)))

(defmethod tuatara.frontend:frontend-picture-cells ((f fake-frontend))
  (fake-picture-cells f))

(defmethod tuatara.frontend:frontend-picture-scale ((f fake-frontend) image columns rows)
  (if (fake-picture-cells f)
      (destructuring-bind (width height) (fake-cell-pixels f)
        (nth-value 2 (tuatara.frontend:image-cells image columns rows width height (fake-picture-cells f))))
      (call-next-method)))

(defmethod tuatara.frontend:frontend-pictures-written-p ((f fake-frontend))
  (fake-pictures-written f))

(defmethod tuatara.frontend:frontend-put-image ((f fake-frontend) image row column columns rows &optional offset)
  (push (list image row column columns rows offset) (painting-images (fake-painting f))))

(defmethod tuatara.frontend:frontend-colour-count ((f fake-frontend))
  (fake-colours f))

(defmethod tuatara.frontend:frontend-read-event-timeout ((f fake-frontend) seconds)
  ;; with nothing queued, wait SECONDS or until woken and tick instead of ending
  ;; the session while work runs in the background, so that it finishes first; a tick
  ;; function that only wants to look again later does not keep the session up
  (cond ((fake-events f) (tuatara.frontend:frontend-read-event f))
        (tuatara.command:*background-work*
         ;; the wakes until now all end this one wait
         (when (sb-thread:wait-on-semaphore (fake-wake f) :timeout seconds)
           (loop while (sb-thread:try-semaphore (fake-wake f))))
         (tuatara.frontend:make-event :tick))
        (t (tuatara.frontend:make-event :quit))))

(defmethod tuatara.frontend:frontend-wake ((f fake-frontend))
  (sb-thread:signal-semaphore (fake-wake f)))

(defmethod tuatara.frontend:frontend-set-clipboard ((f fake-frontend) text)
  (setf (fake-clipboard f) (copy-seq text))
  t)

(defmethod tuatara.frontend:frontend-set-primary-selection ((f fake-frontend) text)
  (setf (fake-primary f) (copy-seq text))
  t)

(defmethod tuatara.frontend:frontend-set-title ((f fake-frontend) title)
  (push title (fake-titles f)))

(defmethod tuatara.frontend:frontend-fonts ((f fake-frontend))
  (fake-fonts f))

(defmethod tuatara.frontend:frontend-font-faces ((f fake-frontend))
  (fake-font-faces f))

(defmethod tuatara.frontend:frontend-set-font ((f fake-frontend) name)
  ;; the family is the name without a size at its end; the size kept is 11
  (let* ((words (uiop:split-string name :separator " "))
         (sized (and (rest words) (tuatara.text:whole-number (car (last words)) :digits-only t)))
         (family-words (if sized (butlast words) words)))
    (when (some (lambda (family)
                  (let ((family-words-n (length (uiop:split-string family :separator " "))))
                    (and (<= family-words-n (length family-words))
                         (string-equal family (format nil "~{~a~^ ~}" (subseq family-words 0 family-words-n))))))
                (fake-fonts f))
      (setf (fake-font f) (if sized name (format nil "~a 11" name))))))

(defmethod tuatara.frontend:frontend-frame ((f fake-frontend))
  (fake-frame f))

(defmethod (setf tuatara.frontend:frontend-frame) (frame (f fake-frontend))
  (setf (fake-frame f) frame))

(defmethod tuatara.frontend:frontend-raise ((f fake-frontend))
  (incf (fake-raised f)))

(defmethod tuatara.frontend:frontend-bell ((f fake-frontend))
  (incf (fake-bells f)))

(defmethod tuatara.frontend:frontend-toggle-state ((f fake-frontend) state)
  (when (fake-font-steps f)
    (push state (fake-toggles f))
    t))

(defmethod tuatara.frontend:frontend-font-steps ((f fake-frontend))
  (fake-font-steps f))

(defmethod (setf tuatara.frontend:frontend-font-steps) (steps (f fake-frontend))
  (when (fake-font-steps f)
    (setf (fake-font-steps f) steps)))

(defmethod tuatara.frontend:frontend-clipboard ((f fake-frontend))
  (fake-clipboard f))

(defmethod tuatara.frontend:frontend-primary-selection ((f fake-frontend))
  (fake-primary f))

(defmethod tuatara.frontend:frontend-input-pending-p ((f fake-frontend))
  (let ((pending (fake-pending f)))
    (if (functionp pending) (and (funcall pending f) t) pending)))

(defun fake-queue-event (frontend event)
  "Append EVENT to FRONTEND's queue, at once however many wait. EVENT may be a
function of no arguments: called when its turn comes, which then wakes the
editor as FRONTEND-WAKE does, for what changes outside the editor, such as
the desktop's style."
  (let ((source (fake-source frontend)) (cell (list event)))
    (if (car source)
        (setf (cddr source) cell)
        (setf (car source) cell))
    (setf (cdr source) cell)))

(defun fake-queue-keys (frontend keys &key frame)
  "Queue key events for KEYS, a key sequence as a string (\"C-x C-f a b\"),
typed in FRAME, one of the editor's frames, when given."
  (dolist (spec (tuatara.frontend:parse-key-sequence keys))
    (fake-queue-event frontend (tuatara.frontend:make-event :key :key (tuatara.frontend:spec-key spec) :frame frame))))

(defun fake-screen-line (frontend row)
  "Row ROW of the last frame, right-trimmed."
  (string-right-trim " " (aref (fake-screen frontend) row)))

(defmethod tuatara.frontend:frontend-start ((f fake-frontend))
  (setf (fake-screen f) (make-array (fake-height f) :initial-element "")))

(defmethod tuatara.frontend:frontend-stop ((f fake-frontend)) nil)

(defmethod tuatara.frontend:frontend-size ((f fake-frontend))
  (values (fake-width f) (fake-height f)))

(defmethod tuatara.frontend:frontend-read-event ((f fake-frontend))
  (let ((event (pop (car (fake-source f)))))
    (cond ((functionp event)
           ;; a function queued in its turn (FAKE-QUEUE-EVENT): called, and the editor woken
           (funcall event)
           (tuatara.frontend:make-event :tick))
          (event)
          ((funcall (the function (fake-at-end f))) (tuatara.frontend:make-event :tick))
          (t (tuatara.frontend:make-event :quit)))))

(defmethod tuatara.frontend:frontend-desktop-style ((f fake-frontend))
  (values (fake-desktop-style f) (fake-desktop-style-words f)))

(defmethod tuatara.frontend:frontend-begin-frame ((f fake-frontend))
  (setf (fake-painting f) (make-painting (fake-height f))))

(defmethod tuatara.frontend:frontend-put-row ((f fake-frontend) row string &key face spans scales over parts)
  (declare (ignore parts))
  (when (< row (painting-height (fake-painting f)))
    ;; what is drawn over the row shown in its text, as a terminal would show it
    (dolist (part (reverse over))
      (destructuring-bind (left text spans) part
        (declare (ignore spans))
        (let ((padded (if (< (length string) (+ left (length text)))
                          (concatenate 'string string (tuatara.text:spaces (- (+ left (length text))
                                                                      (length string))))
                          (copy-seq string))))
          (setf string (replace padded text :start1 left)))))
    (let ((painting (fake-painting f)))
      (setf (aref (painting-screen painting) row) string
            (aref (painting-spans painting) row) spans
            (aref (painting-row-faces painting) row) face
            (aref (painting-row-scales painting) row) scales))))

(defmethod tuatara.frontend:frontend-set-cursor ((f fake-frontend) row column shape &optional colour)
  (setf (fake-cursor f) (cons row column) (fake-cursor-shape f) shape (fake-cursor-colour f) colour))

(defmethod tuatara.frontend:frontend-end-frame ((f fake-frontend))
  (unless (fake-keep-history f)
    (setf (fake-history f) '() (fake-image-history f) '() (fake-face-history f) '()))
  (let ((painting (shiftf (fake-painting f) nil)))
    ;; the screen last: a test waiting for its text finds the rest of the frame there
    (setf (fake-images f) (nreverse (painting-images painting))
          (fake-spans f) (painting-spans painting)
          (fake-row-faces f) (painting-row-faces painting)
          (fake-row-scales f) (painting-row-scales painting)
          (fake-screen f) (painting-screen painting)))
  (push (copy-seq (fake-screen f)) (fake-history f))
  (push (fake-images f) (fake-image-history f))
  (push (cons (copy-seq (fake-spans f)) (copy-seq (fake-row-faces f))) (fake-face-history f))
  (incf (fake-frames f)))

(defun fake-frame-with (frontend text)
  "The most recent frame with a row containing TEXT, as three values: its screen
(a vector of strings), its spans and its row faces (vectors by row); NIL when none."
  (loop for screen in (fake-history frontend)
        for faces in (fake-face-history frontend)
        when (some (lambda (row) (search text row)) screen)
          return (values screen (car faces) (cdr faces))))

(defun fake-frame-showing (frontend &rest texts)
  "True when some frame painted so far had a row containing every string in TEXTS."
  (some (lambda (screen)
          (some (lambda (row) (every (lambda (text) (search text row)) texts)) screen))
        (fake-history frontend)))

(defun fake-screen-across-rows (screen)
  "The rows of SCREEN, a frame painted, read as one line with a space where
each row ends: for text that may be wrapped onto the next row, as a long
question in the echo area is. A row that goes on from the one before, begun
with the standard soft wrap sign \"↪\", is read without the sign."
  (format nil "~{~a~^ ~}"
          (map 'list (lambda (row)
                       (let ((row (string-right-trim " " row)))
                         (if (and (plusp (length row)) (char= (char row 0) #\↪))
                             (string-left-trim " " (subseq row 1))
                             row)))
               screen)))

(defun fake-frame-showing-across-rows (frontend text)
  "True when some frame painted so far showed TEXT, its rows read as one line
\(FAKE-SCREEN-ACROSS-ROWS)."
  (some (lambda (screen) (search text (fake-screen-across-rows screen))) (fake-history frontend)))
