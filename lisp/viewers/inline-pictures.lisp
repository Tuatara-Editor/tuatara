;;;; lisp/viewers/inline-pictures.lisp --- Pictures shown among the lines of a buffer's text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A mode says which stretches of its text stand for pictures (an Org link to
;;;; diagram.png alone on its line, a formula), through the buffer's
;;;; :inline-pictures-function; while inline-pictures-mode is on, each is shown
;;;; as its picture on rows of its own, its line as tall as the picture, or
;;;; for a formula inside a line, in the columns it stands in, the text itself
;;;; unchanged. A picture's source says its size and draws its pixels
;;;; (PICTURE-SOURCE-SIZE, PICTURE-SOURCE-IMAGE): a file's size is read from
;;;; its header in the background first, its line shown as text until then,
;;;; so that the rows are held before its pixels come, which are drawn in the
;;;; background by the program the image view uses, shut in the sandbox, only
;;;; for the pictures in sight, and kept for each size they are shown at; a
;;;; formula is drawn by LaTeX (lisp/export/formulas.lisp).
;;;; Point on it shows the text instead. A terminal that shows no pictures
;;;; shows a line saying what a file's picture is, and a formula as written.

(in-package #:tuatara.defaults)

(define-display-toggle inline-pictures "Inline pictures"
  "Show the pictures the current buffer links to among its lines, and its
formulas as LaTeX sets them, or the text as written. A picture is shown on
rows of its own, as large as its width asks (in Org, :width on its
#+ATTR_ORG: line) or as *INLINE-PICTURE-WIDTH* says, never wider than the
text: the window's, or up to the fill column (\\[set-fill-column]) where that
is narrower. It stands to the left, the centre or the right of the text as
its :align says. A formula alone on its lines is centred on rows of its own,
one inside a line drawn in its columns (*FORMULA-PREAMBLE*). Point on one
shows the text again, to be edited. The text is not changed: saving,
searching, copying and undo see it. A terminal that shows no pictures shows
a line naming each linked picture and its size instead, and formulas as
written. Never in a file opened safely."
  :command inline-pictures-mode :lookup inline-pictures-p
  :global *global-inline-pictures-mode*
  :what "show the pictures a buffer links to and its formulas among its lines"
  :example "'((org-mode . t))"
  :unless (tuatara.io:safe-visit-p "in a file opened safely"))

(define-setting *inline-picture-width* t
  "How wide a picture shown among the lines of text (\\[inline-pictures-mode])
is drawn when nothing gives its width (in Org, :width on its #+ATTR_ORG:
line). It is never drawn wider than the window's text, nor past the fill
column.
- t: its own width (the standard).
- a whole number: that many pixels."
  :values (or (member t) (integer 1 *)))

(defparameter *inline-picture-memory* (* 256 1024 1024)
  "The most octets the pictures drawn for showing among lines of text are kept
in; past it, those shown least lately are let go of, and drawn again when
they come back into sight.")

(define-record (inline-picture (:constructor make-inline-picture (start end source &key width align float))
                              (:copier nil))
  "A picture a buffer shows among its lines. The text from START below END
\(octets) stands for it and is shown as the picture: whole lines, on rows of
their own, or a formula inside a line (FORMULA-INLINE), in its row. SOURCE,
what is drawn: the picture's file, a native path, or a FORMULA. WIDTH, how
wide it is asked to be: NIL as *INLINE-PICTURE-WIDTH* says, T its own width, a
whole number of pixels, or a fraction of the text's width (1/2,
INLINE-PICTURE-ROOM); ALIGN, :left, :center or :right. FLOAT, :left or :right,
has it stand on that side instead, the text from its own line down going
round it (INLINE-PICTURE-FLOATS); NIL, rows of its own."
  (start 0 :type fixnum :read-only t
         :documentation "Where the text standing for the picture begins: a line's start, or a formula's inside a line.")
  (end 0 :type fixnum :read-only t
       :documentation "Where the text standing for the picture ends: before
its last line's newline, or after a formula.")
  (source nil :read-only t :documentation "What the picture is drawn from: a native path, or a FORMULA.")
  (width nil :read-only t :documentation "How wide the picture is asked to be, or NIL.")
  (align :left :read-only t :documentation "Where the picture stands across the window: :left, :center or :right.")
  (float nil :read-only t
         :documentation "The side the picture stands on with the text going round it, :left or :right, or NIL."))

(define-record (formula (:constructor make-formula (text preamble &key inline)) (:copier nil))
  "A formula shown as a picture: TEXT, the LaTeX of it with its delimiters
\(dollar signs, an equation environment), as a document's body takes it;
PREAMBLE, the LaTeX before \\begin{document} it is drawn with; INLINE, true for
one inside a line of text, drawn in the columns it stands in, as tall as a
row at most. KEY, the key it was last looked up by in the formulas drawn
\(FORMULA-LOOKUP-KEY), kept with the row height and colour it was for."
  (text "" :type string :read-only t :documentation "The LaTeX of the formula, with its delimiters.")
  (preamble "" :type string :read-only t :documentation "The LaTeX before \\begin{document} the formula is drawn with.")
  (inline nil :read-only t :documentation "True for a formula inside a line of text.")
  (key nil :documentation "The key the formula was last looked up by, or NIL."))

(define-setting *formula-preamble* (format nil "\\usepackage{amsmath}~%\\usepackage{amssymb}")
  "The LaTeX put before \\begin{document} for every formula shown as a picture
\(\\[inline-pictures-mode]), before what the file adds (an Org note's
#+LATEX_HEADER: lines).
- a string of LaTeX lines; amsmath and amssymb as standard."
  :values string)

(defgeneric picture-source-size (buffer source)
  (:documentation "The kind, width and height in pixels of the picture SOURCE draws
for BUFFER, as three values, as it is drawn now: a file's from its header
\(INLINE-PICTURE-SIZE), a formula's once drawn. NIL while it is not known, or
there is none to draw; a formula is then begun in the background, in a job
of BUFFER's."))

(defgeneric picture-source-image (buffer source width height &optional place)
  (:documentation "The picture SOURCE draws for BUFFER, WIDTH by HEIGHT pixels as
INLINE-PICTURE-CELLS asks (a formula at its own size, the frontend fitting
it), or NIL while it is drawn in the background or could not be. PLACE is
where it is to show, (WINDOW . START) of its line: a place asking for another
size no longer wants the one it asked for before."))

(defgeneric picture-source-words (buffer source)
  (:documentation "The line a frontend that shows no pictures shows for SOURCE's
picture, BUFFER's, or NIL for its text as written."))

(defun inline-formula-p (picture)
  "True when PICTURE is a formula inside a line of text (FORMULA-INLINE)."
  (let ((source (inline-picture-source picture)))
    (and (formula-p source) (formula-inline source))))

(defun inline-picture-path-p (path)
  "True when PATH names a picture the image view draws, by its name's ending
\(diagram.png, photo.jpeg)."
  (some (lambda (kind) (assoc kind *image-formats*)) (tuatara.io:name-kinds path)))

;;; Which lines stand for pictures

(defparameter *inline-picture-block* 8192
  "How many octets of a buffer's text its mode is asked at a time which of
their lines stand for pictures; what it says is kept while the text is
unchanged.")

(defun inline-pictures-in-block (buffer block)
  "The pictures BUFFER's mode shows among its lines (its
:inline-pictures-function, a function of the buffer, START and END giving
those whose lines begin from START below END, in order, and true as a second
value when that is the text as it is now) whose lines begin in BLOCK, the
BLOCKth stretch of *INLINE-PICTURE-BLOCK* octets; kept while the text is
unchanged, unless the mode does not know yet (its parse behind the text)."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (kept (tuatara.buffer:buffer-local buffer 'inline-picture-blocks)))
    (unless (and kept (eq (car kept) version))
      (setf kept (setf (tuatara.buffer:buffer-local buffer 'inline-picture-blocks)
                       (cons version (make-hash-table)))))
    (multiple-value-bind (pictures known) (gethash block (cdr kept))
      (if known
          pictures
          (let ((function (tuatara.buffer:buffer-local buffer :inline-pictures-function))
                (start (* block *inline-picture-block*)))
            (multiple-value-bind (pictures current)
                (and function (< start (max 1 (tuatara.buffer:buffer-size buffer)))
                     (funcall function buffer start (+ start *inline-picture-block*)))
              (when current (setf (gethash block (cdr kept)) pictures))
              pictures))))))

(defun inline-pictures-found (buffer start end)
  "The pictures BUFFER's mode shows among its lines whose lines begin from
START below END, in order (INLINE-PICTURES-IN-BLOCK)."
  (loop for block from (floor start *inline-picture-block*) to (floor (max start (1- end)) *inline-picture-block*)
        nconc (loop for picture in (inline-pictures-in-block buffer block)
                    when (< (1- start) (inline-picture-start picture) end)
                      collect picture)))

(defun inline-picture-on-line (buffer line-start)
  "The picture BUFFER shows on rows of its own, or floated, from its line
beginning at LINE-START, or NIL."
  (find-if (lambda (picture) (and (= (inline-picture-start picture) line-start) (not (inline-formula-p picture))))
           (inline-pictures-in-block buffer (floor line-start *inline-picture-block*))))

(defun inline-picture-around (buffer line-start)
  "The picture BUFFER shows on rows of its own whose lines go on past the one
beginning at LINE-START (a formula of several lines), that line among them
but not its first; NIL when there is none."
  (let ((block (floor line-start *inline-picture-block*)))
    (loop for b from block downto (max 0 (1- block))
            thereis (find-if (lambda (picture)
                               (and (< (inline-picture-start picture) line-start (1+ (inline-picture-end picture)))
                                    (not (inline-formula-p picture))))
                             (inline-pictures-in-block buffer b)))))

(defvar *picture-showing-commands* '()
  "Commands after which a picture is shown though point is on its line: those
that change it as you look (\\[org-resize-picture]).")

(defun inline-picture-shown-p (buffer picture)
  "True when PICTURE, BUFFER's, is shown as a picture rather than as its text:
inline-pictures-mode is on there and point is not on its line, unless the
command just run was one of *PICTURE-SHOWING-COMMANDS*."
  (and (inline-pictures-p buffer)
       (or (not (<= (inline-picture-start picture)
                    (tuatara.buffer:buffer-point buffer)
                    (inline-picture-end picture)))
           (and *editor* (member (editor-last-command *editor*) *picture-showing-commands*)))))

;;; The size of a picture

(defvar *inline-picture-sizes* (make-hash-table :test 'equal)
  "For each picture file looked at, (DUE STAMP KIND WIDTH HEIGHT): when it is
to be looked at again (internal real time), its stamp when last looked at,
and its kind and size as its header gives them (NIL when it is no picture,
or gives none). STAMP is :FAILED, with no size, for one whose size could not
be read in the background (INLINE-PICTURE-SIZE).")

(defparameter *inline-picture-sizes-kept* 1024
  "The most picture files whose size is kept (*INLINE-PICTURE-SIZES*): past
them, those not looked at in the last minute are let go.")

(defparameter *inline-picture-local-wait* 5
  "How many seconds the size of a picture on a local file system is taken as
last read before it is looked at again, while its window is drawn
\(INLINE-PICTURE-SIZE).")

(defparameter *inline-picture-remote-wait* 30
  "How many seconds the size of a picture on a remote file system is taken as
last read, or a picture whose size could not be read as not to be read,
before it is read again (INLINE-PICTURE-SIZE).")

(defparameter *inline-picture-quiet-seconds* 1
  "How many seconds a job reading picture sizes runs before the mode line
lights its sign of work for it: a quick one, the most often, never shows,
one held up by a drive asleep or slow does.")

(defvar *inline-picture-size-jobs* (make-hash-table :test 'equal)
  "The picture files whose size is being read in the background, each the job
reading it (READ-PICTURE-SIZE-LATER), until that job is taken in.")

(defvar *inline-picture-size-readers* (make-hash-table :test 'equal)
  "The jobs reading picture sizes that may still be given more to read, each
by (BUFFER . PLACE): the buffer it is of, and the directory whose pictures it
reads for the first time, or the device (TUATARA.IO:STAMP-DEV) whose
pictures read before it looks at again (READ-PICTURE-SIZE-LATER); until it
is taken in.")

(defun picture-head-size (path)
  "The kind (TUATARA.IO:OCTETS-KIND's keyword), width and height in pixels of
the picture at PATH as its file's first octets give them, as a list, or NIL
when it is no picture the image view draws, cannot be read, or gives no size."
  (multiple-value-bind (width height kind) (tuatara.io:file-picture-size path)
    (and kind (assoc kind *image-formats*) (plusp width) (plusp height) (list kind width height))))

(defun keep-picture-size (path stamp size-of seconds)
  "Keep, for the picture file at PATH, that it was looked at now with STAMP
\(NIL when it is not there, :FAILED when it could not be read), to be looked
at again after between half and one and a half times SECONDS: at a tick of a
clock shared by every picture, so that those read at about the same time are
due together and looked at again by one job. The entry kept before stands
while its stamp is the same, so that what is kept by it stays; otherwise a
new one, its size what SIZE-OF, a function of none, gives. Those not looked
at in the last minute are let go first when *INLINE-PICTURE-SIZES-KEPT* are
kept. Returns the entry, as *INLINE-PICTURE-SIZES* has it."
  (let* ((kept (gethash path *inline-picture-sizes*))
         (now (get-internal-real-time))
         (unit (* seconds internal-time-units-per-second))
         (due (* unit (ceiling (+ now (floor unit 2)) unit))))
    (when (and (null kept) (>= (hash-table-count *inline-picture-sizes*) *inline-picture-sizes-kept*))
      (let ((old (- now (* 60 internal-time-units-per-second))))
        (loop for key being the hash-keys of *inline-picture-sizes* using (hash-value entry)
              when (< (first entry) old) do (remhash key *inline-picture-sizes*))))
    (if (and kept (tuatara.io:stamp-p stamp) (equalp stamp (second kept)))
        (progn (setf (first kept) due) kept)
        (setf (gethash path *inline-picture-sizes*)
              (list* due stamp (and (tuatara.io:stamp-p stamp) (funcall size-of)))))))

(defun inline-picture-size (path &optional buffer)
  "The kind (TUATARA.IO:OCTETS-KIND's keyword), width and height in pixels of
the picture at PATH, as three values, from its file's first octets; NIL when
there is none, it is no picture the image view draws, or its header gives no
size. The file is never looked at here: its size is read in the background,
in a job of BUFFER's (READ-PICTURE-SIZE-LATER), what was read before given
meanwhile, NIL at first; not asked for again for a while once
\\[keyboard-quit] stopped its reading (STOPPED-FOR-P). It is read
again when its file changes, looked at while it is drawn no more than once
in *INLINE-PICTURE-LOCAL-WAIT* seconds, or *INLINE-PICTURE-REMOTE-WAIT* on a
remote file system; one that could not be read gives NIL.
Complexity: constant, a look in a table."
  (let ((kept (gethash path *inline-picture-sizes*)))
    (unless (or (and kept (< (get-internal-real-time) (first kept)))
                (gethash path *inline-picture-size-jobs*)
                (stopped-for-p buffer :picture-sizes-stopped path))
      (read-picture-size-later path buffer (and kept (second kept))))
    (values-list (cddr kept))))

(define-record (inline-picture-size-job (:include decoding-job)
                                       (:constructor make-inline-picture-size-job (buffer place wanted))
                                       (:copier nil))
  "The sizes of picture files being read for BUFFER, one after another
\(READ-PICTURE-SIZE-LATER): those of the directory PLACE (a string) read for
the first time, or those of the device PLACE (an integer) looked at again.
WANTED, those left to read, each (PATH . KNOWN), KNOWN the stamp kept of it
before or NIL, to which more are added while OPEN; READING, the one being
read; FOUND, those read, each (PATH STAMP CLASS . SIZE), CLASS the file
system's (TUATARA.IO:FILE-SYSTEM-CLASS), SIZE as PICTURE-HEAD-SIZE gives it
or :SAME when the file is unchanged since KNOWN."
  (place nil :documentation "The directory or device whose pictures INLINE-PICTURE-SIZE-JOB reads the sizes of.")
  (wanted nil :documentation "The pictures INLINE-PICTURE-SIZE-JOB has still to read, each (PATH . KNOWN).")
  (open t :documentation "True while INLINE-PICTURE-SIZE-JOB takes more pictures to read.")
  (reading nil :documentation "The picture INLINE-PICTURE-SIZE-JOB is reading now, or NIL.")
  (lock (sb-thread:make-mutex :name "picture sizes")
   :documentation "The mutex that guards the WANTED, OPEN and READING of INLINE-PICTURE-SIZE-JOB.")
  (paths nil :documentation "Every picture INLINE-PICTURE-SIZE-JOB was given, on the editor's thread.")
  (found nil :documentation "What INLINE-PICTURE-SIZE-JOB has read, each (PATH STAMP CLASS . SIZE)."))

(tuatara.runtime:define-job-words inline-picture-size-job
  :doing "Measuring"
  :description (let ((place (inline-picture-size-job-place job)))
                 (if (stringp place)
                     (format nil "Reading the sizes of pictures in ~a" place)
                     "Looking again at the pictures shown"))
  :verb "read their sizes"
  :left-words "the pictures shown as their text")

(defmethod tuatara.runtime:job-holds-queue-p ((job inline-picture-size-job))
  "False: other work on the buffer need not wait while picture sizes are read."
  nil)

(defmethod tuatara.runtime:job-reads-text-p ((job inline-picture-size-job))
  "False: it reads picture files, never its buffer's text, so killing the
buffer does not wait for it."
  nil)

(defmethod tuatara.runtime:job-shows-processing-p ((job inline-picture-size-job))
  "True once JOB has run *INLINE-PICTURE-QUIET-SECONDS*: reading picture sizes
shows as work under way in the mode line only when a drive holds it up."
  (> (- (get-internal-real-time) (tuatara.runtime:job-started job))
     (* *inline-picture-quiet-seconds* internal-time-units-per-second)))

(defun read-picture-size-later (path buffer known)
  "Read the size of the picture file at PATH in a job of BUFFER's (NIL for
none), KNOWN the stamp kept of it before (or NIL), its header read again only
when the file changed; its windows are drawn again with the picture once it
is taken in. The pictures of one directory read for the first time are read
one after another by one job, those asked for while it runs given to it; so
are those of one device read before and looked at again, what was known of
them shown meanwhile. A drive that does not answer holds up only its own
pictures, and a frame asking for many starts a thread for each directory or
device. One job for PATH at a time (*INLINE-PICTURE-SIZE-JOBS*)."
  (let* ((key (cons buffer (if (tuatara.io:stamp-p known) (tuatara.io:stamp-dev known) (tuatara.io:parent-path path))))
         (entry (cons path (and (tuatara.io:stamp-p known) known)))
         (job (gethash key *inline-picture-size-readers*)))
    (unless (and job (sb-thread:with-mutex ((inline-picture-size-job-lock job))
                       (when (inline-picture-size-job-open job)
                         (push entry (inline-picture-size-job-wanted job))
                         t)))
      (setf job (make-inline-picture-size-job buffer (cdr key) (list entry))
            (gethash key *inline-picture-size-readers*) job)
      (tuatara.runtime:start-job-thread job #'read-wanted-picture-sizes :name "tuatara picture size"))
    (push path (inline-picture-size-job-paths job))
    (setf (gethash path *inline-picture-size-jobs*) job)))

(defun read-wanted-picture-sizes (job)
  "Read, on JOB's thread, the size of each picture JOB, an
INLINE-PICTURE-SIZE-JOB, is given, until none is left or it is stopped; it
then takes no more. A file that cannot be examined has the class of its
directory's file system, or, when that cannot be examined either (a server
gone), the class the drives mounted give it (MOUNT-PLACE-CLASSES), told
without looking at anything on a remote file system."
  (flet ((next ()
           (sb-thread:with-mutex ((inline-picture-size-job-lock job))
             (setf (inline-picture-size-job-reading job)
                   (or (pop (inline-picture-size-job-wanted job))
                       (setf (inline-picture-size-job-open job) nil))))))
    (unwind-protect
         (loop for (path . known) = (next)
               while path
               do (let ((stamp (tuatara.io:path-stamp path :failure nil)))
                    (push (list* path stamp
                                 (let ((magic (tuatara.io:path-file-system
                                               (if stamp path (tuatara.io:parent-path path)))))
                                   (if (or magic stamp)
                                       (tuatara.io:file-system-class magic)
                                       (tuatara.io:path-class-from-mounts path (mount-place-classes))))
                                 (cond ((null stamp) nil)
                                       ((equalp stamp known) :same)
                                       (t (picture-head-size path))))
                          (inline-picture-size-job-found job)))
                  (tuatara.runtime:job-check-stop))
      ;; stopped or failed part way: it takes no more, and says which it was reading
      (sb-thread:with-mutex ((inline-picture-size-job-lock job))
        (setf (inline-picture-size-job-open job) nil)))))

(defmethod tuatara.runtime:job-take-in ((job inline-picture-size-job))
  "Keep the sizes read, each to be looked at again after
*INLINE-PICTURE-LOCAL-WAIT* seconds, or *INLINE-PICTURE-REMOTE-WAIT* on a
remote file system (KEEP-PICTURE-SIZE); one found unchanged whose size was
let go meanwhile is read again at once. Those left unread keep what was known
of them. When the job was stopped (\\[keyboard-quit], its buffer killed), its
buffer does not ask for them again until its text changes or
*INLINE-PICTURE-REMOTE-WAIT* seconds have gone (STOPPED-FOR-P); any
other buffer may. When it failed, or belongs to no buffer, the one it was
reading is tried again after *INLINE-PICTURE-REMOTE-WAIT* seconds. The
windows show them at the next frame."
  (let* ((buffer (tuatara.runtime:job-buffer job))
         (key (cons buffer (inline-picture-size-job-place job)))
         (stopped (and buffer (eq (tuatara.runtime:job-status job) :stopped) (tuatara.buffer:live-buffer-p buffer)))
         (reading (car (inline-picture-size-job-reading job)))
         (left '()))
    (when (eq (gethash key *inline-picture-size-readers*) job)
      (remhash key *inline-picture-size-readers*))
    (flet ((mine-p (path)
             (when (eq (gethash path *inline-picture-size-jobs*) job)
               (remhash path *inline-picture-size-jobs*)
               t)))
      (dolist (found (inline-picture-size-job-found job))
        (destructuring-bind (path stamp class . size) found
          (when (and (mine-p path)
                     (not (and (eq size :same) (not (equalp stamp (second (gethash path *inline-picture-sizes*)))))))
            (keep-picture-size path stamp (lambda () (and (listp size) size))
                               (if (eq class :remote) *inline-picture-remote-wait* *inline-picture-local-wait*)))))
      (dolist (path (inline-picture-size-job-paths job))
        (when (mine-p path)
          (cond (stopped (push path left))
                ((equal path reading)
                 (let ((kept (second (gethash path *inline-picture-sizes*))))
                   (keep-picture-size path (if (tuatara.io:stamp-p kept) kept :failed) (constantly nil)
                                      *inline-picture-remote-wait*)))))))
    (when left
      (mark-stopped buffer :picture-sizes-stopped left *inline-picture-remote-wait*))))

(defun mark-stopped (buffer name keys &optional seconds)
  "Keep, as BUFFER's local value NAME, that the work on each of KEYS (told
apart by EQUAL) for BUFFER was stopped or failed: it is not begun again for
BUFFER while BUFFER's text is unchanged (STOPPED-FOR-P), nor, with SECONDS,
before they are gone. Keys marked before stay marked while their mark holds.
Nothing is kept for a buffer killed."
  (when (and keys (tuatara.buffer:live-buffer-p buffer))
    (let ((table (if (stopped-for-p buffer name nil)
                     (cddr (tuatara.buffer:buffer-local buffer name))
                     (make-hash-table :test 'equal))))
      (dolist (key keys)
        (setf (gethash key table) t))
      (setf (tuatara.buffer:buffer-local buffer name)
            (list* (tuatara.buffer:buffer-version buffer) (and seconds (tuatara.runtime:deadline-in seconds))
                   table)))))

(defun stopped-for-p (buffer name key)
  "True when the work on KEY for BUFFER is not to be begun again now: it was
stopped or failed, as BUFFER's local value NAME keeps (MARK-STOPPED), and
BUFFER's text has not changed since, nor the seconds given gone. With KEY
NIL, true while any such mark holds. A mark that no longer holds is let go
of. Complexity: constant, a look in a table."
  (let ((mark (and buffer (tuatara.buffer:buffer-local buffer name))))
    (when mark
      (destructuring-bind (version deadline . keys) mark
        (if (and (eql version (tuatara.buffer:buffer-version buffer))
                 (not (and deadline (tuatara.runtime:deadline-passed-p deadline))))
            (or (null key) (gethash key keys))
            (progn (setf (tuatara.buffer:buffer-local buffer name) nil)
                   nil))))))

(defun inline-picture-asked-width (picture own room)
  "How many pixels wide PICTURE is asked to be, OWN its own width and ROOM the
pixels of text the window has: as its width says, else as
*INLINE-PICTURE-WIDTH* says; a formula, its own width."
  (let ((asked (or (inline-picture-width picture)
                   (if (formula-p (inline-picture-source picture)) t *inline-picture-width*))))
    (cond ((integerp asked) asked)
          ((realp asked) (* asked room))
          (t own))))

(defparameter *inline-picture-float-share* 2/3
  "The most of the text's width (INLINE-PICTURE-ROOM) a picture the text goes
round (INLINE-PICTURE-FLOATS) is drawn as wide as, leaving the rest for the
text.")

(defun inline-picture-room (buffer picture window)
  "How many of WINDOW's columns PICTURE, BUFFER's, may take: those of the
window's text, or up to BUFFER's fill column when that is narrower, less the
prefix before its line. Its width, a share of the text and its :align are
measured in these."
  (max 1 (- (min (tuatara.display:window-text-width window) (buffer-fill-column buffer))
            (tuatara.display:line-prefix-columns buffer (inline-picture-start picture)))))

(defun inline-picture-cells (buffer picture window)
  "Where WINDOW shows PICTURE, BUFFER's, as five values: its width and height
in pixels, the columns and rows it takes and the column of the window's text
it begins at. In a window that draws rows large (*ROW-SCALING*) these are
exact, fractions of a cell; in a terminal, whole cells. It stays inside
INLINE-PICTURE-ROOM. A picture the text goes round stands on its side, no
wider than *INLINE-PICTURE-FLOAT-SHARE* of that and no taller than the
window. A formula inside a line is no taller than a row, at the column its
row shows its start at (0 here). NIL when it is not shown as a picture: the
frontend shows none, its cells' size is not known, or its source gives no
size (PICTURE-SOURCE-SIZE)."
  (let ((frontend (and *editor* (editor-frontend *editor*))))
    (when (and frontend (tuatara.frontend:frontend-images-p frontend))
      (multiple-value-bind (cell-width cell-height) (tuatara.frontend:frontend-cell-pixels frontend)
        (multiple-value-bind (kind own-width own-height) (picture-source-size buffer (inline-picture-source picture))
          (when (and cell-width kind)
            (if (inline-formula-p picture)
                (inline-formula-cells own-width own-height cell-width cell-height)
                (let* ((exact tuatara.display:*row-scaling*)
                       (prefix (tuatara.display:line-prefix-columns buffer (inline-picture-start picture)))
                       (room (inline-picture-room buffer picture window))
                       (float (inline-picture-float picture))
                       (width (max 1 (round (min (* room cell-width (if float *inline-picture-float-share* 1))
                                                 (inline-picture-asked-width picture own-width (* room cell-width))
                                                 ;; one floated no taller than the window
                                                 (if float
                                                     (/ (* own-width cell-height (tuatara.display:window-height window))
                                                        own-height)
                                                     most-positive-fixnum)))))
                       (height (max 1 (round (* width own-height) own-width)))
                       (columns (if exact (/ width cell-width) (ceiling width cell-width)))
                       (rows (max 1 (if exact (/ height cell-height) (ceiling height cell-height))))
                       (spare (max 0 (- room columns)))
                       (left (case (or float (inline-picture-align picture))
                               (:center (if exact (/ spare 2) (floor spare 2)))
                               (:right spare)
                               (t 0))))
                  (values width height columns rows (+ prefix left))))))))))

(defun inline-formula-cells (own-width own-height cell-width cell-height)
  "Where a formula inside a line, OWN-WIDTH by OWN-HEIGHT pixels, is shown in
cells CELL-WIDTH by CELL-HEIGHT pixels, as INLINE-PICTURE-CELLS gives it: no
taller than a row, as much narrower, its columns whole but where rows are
drawn large (*ROW-SCALING*), one row at most, at column 0."
  (let* ((exact tuatara.display:*row-scaling*)
         (scale (min 1 (/ cell-height own-height)))
         (width (max 1 (round (* own-width scale))))
         (height (max 1 (round (* own-height scale)))))
    (values width height (if exact (/ width cell-width) (ceiling width cell-width))
            (if exact (/ height cell-height) 1) 0)))

(defun inline-picture-rows (buffer line-start window)
  "How many rows tall WINDOW draws BUFFER's line beginning at LINE-START when
it shows a picture on rows of its own (INLINE-PICTURE-CELLS), as a line's
height is asked for \(a :line-scale-function), and true as a second value
when the picture begins below one the text goes round. 0 for a picture the text
goes round (INLINE-PICTURE-FLOATS) while point is elsewhere and a line
follows: its line takes no row, the text beside it beginning at its top; 0
too for a line after the first of a picture of several lines (a formula), all
of them shown on the first's rows. NIL when the line shows its text."
  (let ((picture (and (inline-pictures-p buffer) (inline-picture-on-line buffer line-start)))
        (around (and (inline-pictures-p buffer) (inline-picture-around buffer line-start))))
    (when (and around (inline-picture-shown-p buffer around) (inline-picture-cells buffer around window))
      (return-from inline-picture-rows 0))
    (when (and picture (inline-picture-shown-p buffer picture))
      (if (inline-picture-float picture)
          (and (not (<= line-start (tuatara.buffer:buffer-point buffer) (inline-picture-end picture)))
               (< (inline-picture-end picture) (tuatara.buffer:buffer-size buffer))
               (inline-picture-cells buffer picture window)
               0)
          (let ((rows (nth-value 3 (inline-picture-cells buffer picture window))))
            (and rows (values rows t)))))))

;;; Text going round a picture

(defparameter *inline-picture-float-gap* 1
  "How many columns are left blank between a picture the text goes round and
the text beside it.")

(defun inline-picture-floats (buffer line-start window)
  "What the text goes round when WINDOW shows the picture on BUFFER's line
beginning at LINE-START floated left or right, as a layout's float is given
\(a :line-float-function): its side, :left or :right; how many of the
window's columns it keeps from the text on that side, whole ones, the picture
and *INLINE-PICTURE-FLOAT-GAP*; and how many rows' height it takes, from its
own line down. NIL when there is no such picture there, or it is not shown
as one (where pictures cannot be drawn, the line naming it is a line as any
other)."
  (let ((picture (and (inline-pictures-p buffer) (inline-picture-on-line buffer line-start))))
    (when (and picture (inline-picture-float picture) (inline-picture-shown-p buffer picture))
      (multiple-value-bind (width height columns rows left) (inline-picture-cells buffer picture window)
        (declare (ignore height))
        (when width
          (values (inline-picture-float picture)
                  (if (eq (inline-picture-float picture) :left)
                      (+ (ceiling (+ left columns)) *inline-picture-float-gap*)
                      (+ (- (tuatara.display:window-text-width window) (floor left)) *inline-picture-float-gap*))
                  rows))))))

(defun inline-picture-float-before (buffer position window)
  "The start of the nearest line above POSITION in BUFFER with a picture the
text goes round (INLINE-PICTURE-FLOATS) whose rows may reach down to
POSITION: no more lines above it than WINDOW has rows, a floated picture
being no taller than the window, a line whose end a fold hides counting as
one with what the fold hides; NIL when there is none (a
:float-before-function). The text folds hide is not looked through."
  (when (and (inline-pictures-p buffer) (plusp position))
    (let ((reach (visible-line-start-away buffer position (- (1+ (tuatara.display:window-height window)))))
          (size *inline-picture-block*))
      (loop with block = (floor (1- position) size)
            while (>= block (floor reach size))
            do (let* ((from (* block size))
                      (fold (tuatara.display:fold-hiding buffer (min (1- position) (+ from size -1)))))
                 (if (and fold (<= (car fold) from))
                     ;; a stretch a fold hides whole: on from where the fold begins
                     (setf block (min (1- block) (floor (car fold) size)))
                     (let ((found (find-if (lambda (picture)
                                             (let ((start (inline-picture-start picture)))
                                               (and (inline-picture-float picture) (< start position)
                                                    (not (and (plusp start)
                                                              (tuatara.display:fold-hiding buffer (1- start)))))))
                                           (inline-pictures-in-block buffer block) :from-end t)))
                       (when found
                         (return (and (>= (inline-picture-start found) reach)
                                      (inline-picture-start found))))
                       (decf block))))))))

;;; What a line standing for a picture shows instead

(defmethod picture-source-size (buffer (source string))
  "A file's kind and size from its header (INLINE-PICTURE-SIZE), read in a
job of BUFFER's; NIL until then, and for a file whose picture could not be
drawn (INLINE-PICTURE-FAILED-P), so that its line is shown as written rather
than as blank rows."
  (unless (inline-picture-failed-p source)
    (inline-picture-size source buffer)))

(defmethod picture-source-words (buffer (source string))
  "A file's name and its size, [picture: diagram.png, 800×600], the size read
in a job of BUFFER's (INLINE-PICTURE-SIZE); NIL until then, and when its file
gives no size."
  (multiple-value-bind (kind width height) (inline-picture-size source buffer)
    (and kind (format nil "[picture: ~a, ~d×~d]" (escape-controls (tuatara.io:native-file-name source)) width height))))

(defun inline-picture-replacements (buffer start end)
  "What BUFFER shows in place of the lines from START below END that stand for
pictures shown (INLINE-PICTURE-SHOWN-P), as a buffer's display replacements
take them, (START END TEXT FACE): nothing where the frontend shows the
picture, the line held as tall as it; blanks as wide as a formula inside a
line, drawn over them; where the frontend shows none, a line naming a file's
picture (PICTURE-SOURCE-WORDS), a formula as written. A picture whose source
gives no size yet is shown as its text."
  (when (inline-pictures-p buffer)
    (let* ((frontend (and *editor* (editor-frontend *editor*)))
           (images (and frontend (tuatara.frontend:frontend-images-p frontend))))
      (loop for picture in (inline-pictures-found buffer start end)
            for source = (inline-picture-source picture)
            for text = (and (inline-picture-shown-p buffer picture)
                            (cond ((not images) (picture-source-words buffer source))
                                  ((inline-formula-p picture)
                                   (let ((columns (nth-value 2 (inline-picture-cells buffer picture nil))))
                                     (and columns (spaces (ceiling columns)))))
                                  ((picture-source-size buffer source) "")))
            when text
              collect (list (inline-picture-start picture) (inline-picture-end picture) text
                            (if (formula-p source) nil :link))))))

;;; The pictures' pixels, drawn in the background

(defvar *inline-picture-images* (make-hash-table :test 'equal)
  "The pictures drawn to be shown among lines of text, by (PATH STAMP WIDTH
HEIGHT): :PENDING while one is drawn, the count of *INLINE-PICTURE-USES* it
failed at when none could be, else (IMAGE . USED), USED the count it was
last shown at.")

(defvar *inline-pictures-failed* (make-hash-table :test 'equal)
  "The picture files whose picture could not be drawn, each by its path, the
stamp it had then (as *INLINE-PICTURE-SIZES* keeps it).")

(defparameter *inline-pictures-failed-kept* 256
  "The most pictures that could not be drawn kept as such in
*INLINE-PICTURE-IMAGES* (and in *INLINE-PICTURES-FAILED*): past it the half
that failed longest ago is forgotten, to be tried again when next in sight.")

(defun inline-picture-failed-p (path)
  "True when the picture of the file at PATH could not be drawn, and the file
is unchanged since (*INLINE-PICTURES-FAILED*)."
  (multiple-value-bind (stamp known) (gethash path *inline-pictures-failed*)
    (and known (eq stamp (second (gethash path *inline-picture-sizes*))))))

(defvar *inline-picture-uses* 0
  "How many times a picture kept in *INLINE-PICTURE-IMAGES* has been asked for:
the order they were last shown in.")

(define-record (inline-picture-job (:include drawing-job)
                                  (:constructor make-inline-picture-job (buffer key path width height))
                                  (:copier nil))
  "A picture being drawn for BUFFER to show among its lines, a drawing job:
the file PATH, drawn WIDTH by HEIGHT pixels, to be kept under KEY in
*INLINE-PICTURE-IMAGES*; RESULT, once done, the picture or NIL."
  (key nil :documentation "The key INLINE-PICTURE-JOB's picture is kept under in *INLINE-PICTURE-IMAGES*.")
  (width nil :documentation "The width in pixels INLINE-PICTURE-JOB draws its picture.")
  (height nil :documentation "The height in pixels INLINE-PICTURE-JOB draws its picture.")
  (places '() :documentation "The places INLINE-PICTURE-JOB's picture is wanted at, (WINDOW . START) each.")
  (superseded nil
              :documentation "True when INLINE-PICTURE-JOB was stopped, every place its picture was wanted at
wanting another size."))

(defmethod tuatara.runtime:job-take-in ((job inline-picture-job))
  "Keep the picture drawn, or that none could be, and let go of those shown
least lately past *INLINE-PICTURE-MEMORY*; the windows show it at the next
frame. Past *INLINE-PICTURES-FAILED-KEPT* files that failed, those failures
are forgotten, to be tried again. One stopped is forgotten: a size no longer
wanted, or its buffer killed, to be drawn again when it is next in sight; one
stopped by \\[keyboard-quit] not drawn again for its buffer until the
buffer's text changes (STOPPED-FOR-P), or its file or the size wanted does."
  (let ((key (inline-picture-job-key job))
        (image (drawing-job-result job)))
    (case (tuatara.runtime:job-status job)
      (:stopped (when (eq (gethash key *inline-picture-images*) :pending)
                  (remhash key *inline-picture-images*))
                (unless (inline-picture-job-superseded job)
                  (mark-stopped (tuatara.runtime:job-buffer job) :drawings-stopped (list key))))
      (t (if (and image (eq (tuatara.runtime:job-status job) :done))
             (setf (gethash key *inline-picture-images*) (cons image (incf *inline-picture-uses*)))
             (progn (when (>= (hash-table-count *inline-pictures-failed*) *inline-pictures-failed-kept*)
                      ;; the failures forgotten in both tables, each picture tried again when next in sight
                      (clrhash *inline-pictures-failed*)
                      (dolist (failed (loop for failed being the hash-keys of *inline-picture-images*
                                              using (hash-value entry)
                                            when (integerp entry) collect failed))
                        (remhash failed *inline-picture-images*)))
                    (setf (gethash key *inline-picture-images*) (incf *inline-picture-uses*)
                          (gethash (first key) *inline-pictures-failed*) (second key))))))
    (forget-pictures-past *inline-picture-memory*)))

(defun forget-pictures-past (memory &optional (table *inline-picture-images*))
  "Let go of the pictures of TABLE (*INLINE-PICTURE-IMAGES* unless given, each
entry (IMAGE . USED) as kept there) shown least lately until those kept take
no more than MEMORY octets; and of those that could not be drawn, once more
than *INLINE-PICTURES-FAILED-KEPT* are, those that failed longest ago, down
to half of that."
  (let ((kept '()) (failed '()))
    (loop for key being the hash-keys of table using (hash-value entry)
          do (cond ((consp entry)
                    (push (list (cdr entry) key (length (tuatara.frontend:image-pixels (car entry)))) kept))
                   ((integerp entry) (push (cons entry key) failed))))
    (when (> (length failed) *inline-pictures-failed-kept*)
      (let ((forgotten (- (length failed) (floor *inline-pictures-failed-kept* 2))))
        (loop for (nil . key) in (subseq (sort failed #'< :key #'car) 0 forgotten)
              do (remhash key table))))
    (loop with total = (reduce #'+ kept :key #'third)
          for (nil key octets) in (sort kept #'< :key #'first)
          while (> total memory)
          do (remhash key table)
             (decf total octets))))

(defun inline-picture-image (window picture width height)
  "PICTURE, of WINDOW's buffer, drawn WIDTH by HEIGHT pixels to show in
WINDOW, or NIL while it is drawn in the background (begun now when it is not
yet) or could not be (PICTURE-SOURCE-IMAGE)."
  (picture-source-image (tuatara.display:window-buffer window) (inline-picture-source picture) width height
                        (cons window (inline-picture-start picture))))

(defun want-picture-size (buffer path key place)
  "Note that PLACE, (WINDOW . START), wants the picture of the file at PATH for
BUFFER at the size KEY is kept by and at no other: a drawing of it at another
size that no place wants any more is stopped, as when a window is made wider
and narrower. One picture shown at several sizes, by several links or in
several windows, has each of them drawn."
  (dolist (job (tuatara.runtime:jobs-of buffer :running t))
    (when (and (inline-picture-job-p job) (equal (drawing-job-path job) path))
      (if (equal (inline-picture-job-key job) key)
          (pushnew place (inline-picture-job-places job) :test #'equal)
          (let ((places (remove place (inline-picture-job-places job) :test #'equal)))
            (setf (inline-picture-job-places job) places)
            (unless places
              (setf (inline-picture-job-superseded job) t)
              (tuatara.runtime:job-stop job)))))))

(defmethod picture-source-image (buffer (path string) width height &optional place)
  "The picture of the file at PATH drawn WIDTH by HEIGHT pixels by the image
view's program, shut in, in a job of BUFFER's; kept by its file's stamp and
size in *INLINE-PICTURE-IMAGES*. The same picture being drawn for BUFFER at a
size no PLACE wants any more is stopped (WANT-PICTURE-SIZE). One whose drawing
for BUFFER was stopped is not begun again while it stays so (STOPPED-FOR-P)."
  (let* (;; the stamp kept with its size: the same object while the file is unchanged
         (key (list path (second (gethash path *inline-picture-sizes*)) width height))
         (entry (gethash key *inline-picture-images*)))
    (cond ((consp entry)
           (setf (cdr entry) (incf *inline-picture-uses*))
           (car entry))
          ((stopped-for-p buffer :drawings-stopped key) nil)
          (t
           (unless entry
             (setf (gethash key *inline-picture-images*) :pending)
             (let ((kind (inline-picture-size path buffer)))
               (start-drawing-job (make-inline-picture-job buffer key path width height)
                                  (lambda (fd cancel)
                                    (decode-image fd kind width height :enlarge t :cancel cancel))
                                  :name "tuatara inline picture")))
           (unless (integerp entry)
             (want-picture-size buffer path key place))
           nil))))

(defun inline-pictures-in-rows (window rows)
  "The pictures WINDOW shows among ROWS, those it draws, each (IMAGE ROW
COLUMN COLUMNS ROWS SKIPPED) for row ROW of them, a column of its text: as a
:row-pictures-function gives them. A picture the text goes round has
SKIPPED, the rows of it above ROW not shown (one begun above the window's
start), and is cut at the window's foot rather than made smaller; one on rows
of its own has none; a formula inside a line stands at the column its row
shows its start at. Those not drawn yet are begun in the background
\(INLINE-PICTURE-IMAGE), only those in sight."
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (inline-pictures-p buffer)
      (flet ((place (picture row skipped)
               (multiple-value-bind (width height columns tall left) (inline-picture-cells buffer picture window)
                 (let ((image (and width (inline-picture-image window picture width height))))
                   (and image (list (if (inline-picture-float picture)
                                        (list image row left columns (- tall skipped) skipped)
                                        (list image row left columns tall))))))))
        (nconc
         ;; a picture the text goes round, begun above the window's start
         (multiple-value-bind (floating line)
             (tuatara.display:window-float-in-force window (tuatara.display:window-start window))
           (when floating
             ;; the picture may be gone since the float was laid out (its file, the mode's blocks): then none
             (let* ((picture (inline-picture-on-line buffer line))
                    (tall (and picture (nth-value 3 (inline-picture-cells buffer picture window)))))
               (when tall
                 (place picture 0 (- tall (third floating)))))))
         (loop for r from 0 below (min (length rows) (tuatara.display:window-rows-drawn window))
               for row = (aref rows r)
               for picture = (and (not (tuatara.display:row-continuation-p row))
                                  (inline-picture-on-line buffer (tuatara.display:row-start row)))
               for floated = (and (tuatara.display:row-float-start row)
                                  (inline-picture-on-line buffer (tuatara.display:row-float-start row)))
               when (and picture (inline-picture-shown-p buffer picture))
                 nconc (place picture r 0)
               ;; one begun beside this row, its own line taking none
               when floated
                 nconc (place floated r 0)
               ;; formulas inside the row's text, where it shows them
               nconc (loop for formula in (inline-pictures-found buffer (tuatara.display:row-start row)
                                                                 (tuatara.display:row-end row))
                           for column = (and (inline-formula-p formula) (inline-picture-shown-p buffer formula)
                                             (tuatara.display:row-column-of row (inline-picture-start formula)))
                           when column
                             nconc (let ((placed (place formula r 0)))
                                     (when placed (setf (third (first placed)) column))
                                     placed))))))))

(defun show-inline-pictures (buffer function)
  "Have BUFFER show among its lines the pictures FUNCTION finds, while
\\[inline-pictures-mode] is on there: FUNCTION, of BUFFER, START and END,
gives the INLINE-PICTUREs whose lines begin from START below END, in order,
and true as a second value when that is of the text as it is now. BUFFER's
:line-scale-function asks INLINE-PICTURE-ROWS how tall such a line is, asked
in a terminal too while the pictures are shown (:tall-lines-function), and
its display replacements take INLINE-PICTURE-REPLACEMENTS in. The rows
beside a picture floated left or right are narrower, the text going round it
\(:line-float-function and :float-before-function). A buffer whose mode gives
it no :line-scale-function or display replacements is given
INLINE-PICTURE-ROWS and INLINE-PICTURE-REPLACEMENTS as them
\(FORGET-INLINE-PICTURES takes them away again)."
  (setf (tuatara.buffer:buffer-local buffer :inline-pictures-function) function
        (tuatara.buffer:buffer-local buffer :tall-lines-function) 'inline-pictures-p
        (tuatara.buffer:buffer-local buffer :row-pictures-function) 'inline-pictures-in-rows
        (tuatara.buffer:buffer-local buffer :line-float-function) 'inline-picture-floats
        (tuatara.buffer:buffer-local buffer :float-before-function) 'inline-picture-float-before)
  (unless (tuatara.buffer:buffer-local buffer :line-scale-function)
    (setf (tuatara.buffer:buffer-local buffer :line-scale-function) 'inline-picture-rows))
  ;; a mode showing replacements of its own takes the pictures into them (Org's)
  (unless (tuatara.display:buffer-replacements-p buffer :mode)
    (tuatara.display:add-replacements buffer :pictures 'inline-picture-replacements)))

(defun forget-inline-pictures (buffer)
  "Have BUFFER show no pictures among its lines any more: what
SHOW-INLINE-PICTURES gave it taken away, as its mode is left."
  (dolist (local '(:inline-pictures-function :tall-lines-function :row-pictures-function :line-float-function
                   :float-before-function inline-picture-blocks))
    (setf (tuatara.buffer:buffer-local buffer local) nil))
  (when (eq (tuatara.buffer:buffer-local buffer :line-scale-function) 'inline-picture-rows)
    (setf (tuatara.buffer:buffer-local buffer :line-scale-function) nil))
  (tuatara.display:remove-replacements buffer :pictures))
