;;;; src/buffer/buffer.lisp --- Buffers: a version chain, point and mark, undo, a file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.buffer)

(defclass buffer ()
  ((name :initarg :name :accessor buffer-name
         :documentation "The buffer's name, unique among live buffers.")
   (killed :initform nil :accessor buffer-killed-p
           :documentation "True once the buffer has been killed (KILL-BUFFER).")
   (version :initarg :version :accessor buffer-version
            :documentation "The current text version (tuatara.text:version).")
   (point :accessor buffer-point-anchor
          :documentation "An anchor (bias :after) holding point.")
   (mark :initform nil :accessor buffer-mark-anchor
         :documentation "An anchor holding the mark, or NIL when no mark is set.")
   (mark-active :initform nil :accessor buffer-mark-active-p
                :documentation "True while the region between point and mark is active.")
   (narrowing :initform nil :accessor buffer-narrowing
              :documentation "While the buffer is narrowed (NARROW-BUFFER), the anchors its part
shown starts and ends at, (START . END); NIL while all of it is.")
   (file :initform nil :initarg :file :accessor buffer-file
         :documentation "The pathname the buffer visits, or NIL.")
   (mapping :initform nil :accessor buffer-mapping
            :documentation "The tuatara.text:mapping of the visited file while it is memory-mapped, or NIL.")
   (lent :initform nil :accessor buffer-lent-p
         :documentation "True once text of the buffer is kept elsewhere sharing its octets
\(BUFFER-SLICE), so that its file must stay readable after the buffer is
killed.")
   (saved-number :initform 0 :accessor buffer-saved-number
                 :documentation "The content number last saved or loaded; the buffer is modified
when its content number differs.")
   (content-number :initform 0 :accessor buffer-content-number
                   :documentation "A number for what the text holds now: a new one with every edit,
and the one it had before (or after) when undo (or redo) brings a text back, so
that undoing back to the text last saved leaves the buffer unmodified.")
   (batch-contents :initform (make-hash-table :test 'eq :weakness :key) :accessor buffer-batch-contents
                   :documentation "For each batch on the undo and redo stacks, the content numbers
before and after it, as a cons.")
   (undo :initform '() :accessor buffer-undo-stack
         :documentation "Undo groups, newest first; each group is a list of batches, newest first, undone together.")
   (redo :initform '() :accessor buffer-redo-stack
         :documentation "Groups undone and available for redo, newest first.")
   (undo-held :initform 0 :accessor buffer-undo-held
              :documentation "The octets of memory the undo stack holds (BATCH-HELD-OCTETS of each batch on it),
or NIL while they are not counted (BUFFER-UNDO-OCTETS counts them).")
   (redo-held :initform 0 :accessor buffer-redo-held
              :documentation "The octets of memory the redo stack holds, counted as for the undo stack, or NIL.")
   (swap-held :initform (make-hash-table :test 'eq :weakness :key) :accessor buffer-swap-held
              :documentation "For each batch on the undo and redo stacks that swapped the whole
text, the octets it holds, worked out once.")
   (line-ending :initform :lf :reader buffer-line-ending
                :documentation "How the buffer's lines end, :LF, :CRLF or :CR: a slot and no buffer-local, as it
is read for every line the display and line commands look at.")
   (locals :initform (make-hash-table :test 'eq :synchronized t) :accessor buffer-locals
           :documentation "Buffer-local variable values, keyed by symbol; safe to read and write from
several threads at once (redisplay reads them while an evaluation may write them).")
   (change-functions :initform '() :accessor buffer-change-functions
                     :documentation "Functions called with (BUFFER BATCH) after every edit batch."))
  (:documentation "A buffer: an editable text with a history, point and mark, and optionally a file.
Every edit commits a new version; snapshots are versions and stay valid."))

(setf (documentation 'buffer-name 'function) "The name of BUFFER, unique among live buffers."
      (documentation 'buffer-version 'function) "The current text version of BUFFER; setting it is
for the buffer's own editing functions."
      (documentation 'buffer-file 'function) "The pathname BUFFER visits, or NIL."
      (documentation 'buffer-mark-active-p 'function) "True while BUFFER's region between point and mark is active."
      (documentation 'buffer-narrowing 'function) "While BUFFER is narrowed, the anchors its part
shown starts and ends at, (START . END); else NIL."
      (documentation 'buffer-undo-stack 'function) "Undo groups of BUFFER, newest first; each a list
of batches undone together."
      (documentation 'buffer-redo-stack 'function) "Groups of BUFFER undone and available for redo, newest first."
      (documentation 'buffer-undo-held 'function) "The octets of memory BUFFER's undo stack holds, or NIL while
they are not counted."
      (documentation 'buffer-redo-held 'function) "The octets of memory BUFFER's redo stack holds, or NIL while
they are not counted."
      (documentation 'buffer-swap-held 'function) "BUFFER's table of the octets each swap of its
whole text on its undo and redo stacks holds."
      (documentation 'buffer-change-functions 'function) "Functions called with (BUFFER BATCH) after
every edit batch of BUFFER."
      (documentation 'buffer-content-number 'function) "The number for what BUFFER's text holds now (see the slot)."
      (documentation 'buffer-batch-contents 'function) "BUFFER's table of the content numbers before
and after each batch."
      (documentation 'buffer-mapping 'function) "The mapping of the file BUFFER's text reads, while
it reads one, or NIL."
      (documentation 'buffer-lent-p 'function) "True once text of BUFFER is kept elsewhere sharing
its octets (BUFFER-SLICE)."
      (documentation 'buffer-saved-number 'function) "The content number of BUFFER last saved or
read; it is modified when its content number differs.")

;; the jobs in the background name their buffers in their reports
(setf tuatara.runtime:*job-buffer-name* (lambda (buffer) (if buffer (buffer-name buffer) "no buffer")))

(defvar *buffers* '()
  "All live buffers, most recently created first: a list replaced whole as
buffers come and go, never changed in place, so that any thread may read it.")

(defvar *find-file-functions* '()
  "Functions called with a buffer just made for a file it visits: this is
where the defaults choose its major mode.")

(defvar *make-buffer-functions* '()
  "Functions called with a buffer just made (MAKE-BUFFER), before any list has
it, on the thread making it: whose it is, say.")

(defvar *kill-buffer-functions* '()
  "Functions called with a buffer just before KILL-BUFFER removes it, to release
what was attached to it (parsers, processes).")

(defvar *before-edit-functions* '()
  "Functions called with (BUFFER EDITS) before EDITS change BUFFER's text: a
vector of TUATARA.TEXT:EDIT in the text as it is now, sorted, a whole text
swapped given as one edit from 0 to its end. A text too large to copy put in
by a splice (BUFFER-SPLICE-SPANS) is given by a stand-in, its first and last
octets with a newline between them when it may hold one (SPLICED-STAND-IN).
One may signal an error to refuse them: nothing is changed then. The edits are
read during the call and not kept: those of an undo or a redo are filled in
again by the next one. The defaults ask here before an edit spoils the work of
a job running over the text it touches.")

(defvar *whole-text-swapped* nil
  "True while *BEFORE-EDIT-FUNCTIONS* are told of a buffer's whole text
swapped at once, as reading its file again does, rather than edited: the
one edit from 0 to its end is then no deletion.")

(defun run-before-edit (buffer edits)
  "Call *BEFORE-EDIT-FUNCTIONS* with BUFFER and EDITS, a vector of
TUATARA.TEXT:EDIT about to change its text, or :ALL for the whole text
swapped (*WHOLE-TEXT-SWAPPED* true meanwhile). O(functions) when they have
nothing to say of EDITS."
  (when *before-edit-functions*
    (let ((*whole-text-swapped* (eq edits :all))
          (edits (if (eq edits :all) (vector (tuatara.text:make-edit 0 (buffer-size buffer))) edits)))
      (dolist (f *before-edit-functions*) (funcall f buffer edits)))))

(defvar *spliced-octets-shown* 4096
  "Octets of a text put in by a splice up to which *BEFORE-EDIT-FUNCTIONS* are
given the text itself; past it, a stand-in (SPLICED-STAND-IN).")

(defun spliced-stand-in (rope)
  "What *BEFORE-EDIT-FUNCTIONS* are given as the text ROPE that a splice puts
in: its octets, up to *SPLICED-OCTETS-SHOWN* of them, else its first and last
octets with a newline between them when it may hold a line break (its line
ends not counted yet, or some), which say whether it begins or ends a line
and whether it puts a line break in; NIL for no text. Complexity: O(log n)
past the limit."
  (let ((length (if rope (tuatara.text:rope-octet-length rope) 0)))
    (cond ((zerop length) nil)
          ((<= length *spliced-octets-shown*) (tuatara.text:rope-octets rope))
          (t (let ((breaks (or (not (tuatara.text:rope-indexed-p rope)) (tuatara.text:rope-holds-return-p rope)
                               (plusp (tuatara.text:rope-lines rope)))))
               (coerce (list* (tuatara.text:rope-octet rope 0)
                              (append (and breaks (list 10)) (list (tuatara.text:rope-octet rope (1- length)))))
                       'tuatara.text:octets))))))

(defun text-octets (text)
  "TEXT, a string, an octet vector or a rope, as octets in UTF-8."
  (etypecase text
    (string (tuatara.text:string-octets text))
    ((array (unsigned-byte 8) (*)) (coerce text 'tuatara.text:octets))
    (tuatara.text:rope (tuatara.text:rope-octets text))))

(defun make-buffer (name &key (text "") file)
  "Create and return a buffer called NAME holding TEXT (a string, an octet vector or
a rope), visiting FILE if given. NAME must not be in use. Whoever wants to know
of each buffer made is told (*MAKE-BUFFER-FUNCTIONS*)."
  (when (find-buffer name)
    (refuse "A buffer named ~s already exists" name))
  (let* ((rope (tuatara.text:make-rope text))
         (version (tuatara.text:make-version rope))
         (buffer (make-instance 'buffer :name name :version version :file file)))
    (setf (buffer-point-anchor buffer) (tuatara.text:make-anchor version 0 :bias :after)
          (buffer-content-number buffer) (tuatara.text:version-number version)
          (buffer-saved-number buffer) (tuatara.text:version-number version))
    (tuatara.runtime:run-hook *make-buffer-functions* buffer)
    (publish *buffers* (cons buffer *buffers*))
    buffer))

(defun find-buffer (name)
  "Return the live buffer called NAME, or NIL."
  (find name *buffers* :key #'buffer-name :test #'string=))

(defun live-buffer-p (buffer)
  "True when BUFFER is a buffer that has not been killed."
  (and (typep buffer 'buffer) (not (buffer-killed-p buffer))))

(defun kill-buffer (buffer)
  "Remove BUFFER from the live buffers and release its file mapping, after
running *KILL-BUFFER-FUNCTIONS*. The mapping of a buffer whose text is kept
elsewhere (BUFFER-LENT-P) is released once nothing reads it any more. A
function that fails does not stop the others or the removal
\(TUATARA.RUNTIME:RUN-HOOK): the first failure is signalled once the buffer
is gone, for the command killing it to say. \\`C-g' in one of them stops the
rest, the buffer still removed."
  (let ((failure nil))
    (unwind-protect
         (setf failure (let ((tuatara.runtime:*hook-failures-said* nil))
                         (tuatara.runtime:run-hook *kill-buffer-functions* buffer)))
      (publish *buffers* (remove buffer *buffers*))
      (setf (buffer-killed-p buffer) t)
      (when (buffer-mapping buffer)
        (unless (buffer-lent-p buffer)
          (tuatara.text:close-mapping (buffer-mapping buffer)))
        (setf (buffer-mapping buffer) nil)))
    (when failure (error failure)))
  nil)

;;; Text access

(declaim (inline buffer-text))
(defun buffer-text (buffer)
  "BUFFER's text as it is now, a rope. A change to BUFFER makes a new rope
and leaves this one as it is, so work in the background may read it
\(ROPE-OCTET, ROPE-COPY-INTO and the rest) while BUFFER is edited, the text
it reads being the text as it was when it was taken."
  (tuatara.text:version-rope (buffer-version buffer)))

(defun buffer-size (buffer)
  "Number of octets in BUFFER."
  (tuatara.text:rope-octet-length (buffer-text buffer)))

(defun buffer-string (buffer &key (start 0) (end (buffer-size buffer)))
  "BUFFER's text from byte START below END as a string. The whole text by
default, whether or not BUFFER is narrowed (BUFFER-START and BUFFER-END give
the part shown)."
  (tuatara.text:rope-string (buffer-text buffer) :start start :end end))

(defun buffer-slice (buffer start end)
  "BUFFER's text from byte START below END as a rope sharing the buffer's
octets rather than copying them (TUATARA.TEXT:ROPE-SLICE). It is made at once
whatever its size, for text kept elsewhere, such as a large kill. While the
buffer's lines are still being counted, the slice holds text not yet counted,
which a buffer it goes into counts in the background as it does a large file
just opened. The buffer is then lent (BUFFER-LENT-P): once killed, its file
stays mapped, and guarded against other programs, until nothing holds text
read from it."
  (check-position buffer start) (check-position buffer end)
  (when (< end start) (rotatef start end))
  (setf (buffer-lent-p buffer) t)
  (tuatara.text:rope-slice (buffer-text buffer) start end))

(defun buffer-char-at (buffer byte)
  "The character starting at byte offset BYTE of BUFFER, or NIL at the end."
  (tuatara.text:rope-char-at (buffer-text buffer) byte))

(defun buffer-modified-p (buffer)
  "True when BUFFER's text differs from what was last saved or loaded: its
content number is not the saved one."
  (/= (buffer-content-number buffer) (buffer-saved-number buffer)))

(defun buffer-mark-saved (buffer &optional (content (buffer-content-number buffer)))
  "Take CONTENT, a content number of BUFFER (its present one by default), as the
text saved: BUFFER is unmodified when it holds that text. For buffers whose text
the editor makes (help, lists, logs), and for saving."
  (setf (buffer-saved-number buffer) content))

;;; Point and mark

(defmethod (setf buffer-mark-active-p) :after ((value null) (buffer buffer))
  "Letting go of the region ends a rectangle made of it: the next is plain."
  (let ((locals (buffer-locals buffer)))
    (remhash :rectangle locals)
    (remhash :rectangle-point locals)))

(defun buffer-point (buffer)
  "Point of BUFFER as a byte offset in its current version."
  (tuatara.text:anchor-position (buffer-point-anchor buffer) (buffer-version buffer)))

(defun (setf buffer-point) (byte buffer)
  "Move point of BUFFER to byte offset BYTE, which must be a character
boundary; while BUFFER is narrowed, no further than the edges of the part
shown (BUFFER-START, BUFFER-END)."
  (check-position buffer byte)
  (let ((byte (within-narrowing buffer byte)))
    (tuatara.text:anchor-move (buffer-point-anchor buffer) (buffer-version buffer) byte)
    byte))

(defun buffer-mark (buffer)
  "The mark of BUFFER as a byte offset, or NIL when no mark is set."
  (let ((anchor (buffer-mark-anchor buffer)))
    (and anchor (tuatara.text:anchor-position anchor (buffer-version buffer)))))

(defun (setf buffer-mark) (byte buffer)
  "Set the mark of BUFFER to byte offset BYTE, or remove it with NIL; while
BUFFER is narrowed, no further than the edges of the part shown."
  (if (null byte)
      (setf (buffer-mark-anchor buffer) nil (buffer-mark-active-p buffer) nil)
      (progn (check-position buffer byte)
             (setf byte (within-narrowing buffer byte))
             (if (buffer-mark-anchor buffer)
                 (tuatara.text:anchor-move (buffer-mark-anchor buffer) (buffer-version buffer) byte)
                 (setf (buffer-mark-anchor buffer)
                       (tuatara.text:make-anchor (buffer-version buffer) byte :bias :before)))))
  byte)

(defun buffer-region (buffer)
  "Two values: the start and end byte offsets of the region between point and
mark, ordered, or NIL when no mark is set."
  (let ((mark (buffer-mark buffer)))
    (when mark
      (let ((point (buffer-point buffer)))
        (values (min point mark) (max point mark))))))

(defun check-position (buffer byte)
  "Signal an error unless BYTE is a character boundary inside BUFFER."
  (let ((rope (buffer-text buffer)))
    (unless (and (typep byte 'fixnum) (<= 0 byte (tuatara.text:rope-octet-length rope)))
      (refuse "Position ~a is outside buffer ~s (0..~a)" byte (buffer-name buffer)
              (tuatara.text:rope-octet-length rope)))
    (unless (tuatara.text:char-boundary-p rope byte)
      (refuse "Position ~a in buffer ~s is inside a character" byte (buffer-name buffer)))))

;;; Narrowing

(defvar *narrowing-in-force* nil
  "The buffer a command runs in, while it runs: an edit of that buffer
reaching outside the part it is narrowed to is refused then. Edits of other
buffers, the editor's own writing (WITH-READ-ONLY-LIFTED), and work in the
background, taken in at once or later, are not held to it.")

(defun buffer-start (buffer)
  "Where the part of BUFFER that commands reach starts: the start of the part
it is narrowed to (NARROW-BUFFER), else 0, the start of its text. O(1)."
  (let ((narrowing (buffer-narrowing buffer)))
    (if narrowing
        (tuatara.text:anchor-position (car narrowing) (buffer-version buffer))
        0)))

(defun buffer-end (buffer)
  "Where the part of BUFFER that commands reach ends: the end of the part it
is narrowed to (NARROW-BUFFER), else BUFFER-SIZE, the end of its text. O(1)."
  (let ((narrowing (buffer-narrowing buffer)))
    (if narrowing
        (let ((version (buffer-version buffer)))
          (max (tuatara.text:anchor-position (car narrowing) version)
               (tuatara.text:anchor-position (cdr narrowing) version)))
        (buffer-size buffer))))

(defun buffer-bounds (buffer)
  "Two values: the start and end of the part of BUFFER that commands reach,
BUFFER-START and BUFFER-END; all of its text while it is not narrowed."
  (values (buffer-start buffer) (buffer-end buffer)))

(defun buffer-narrowed-p (buffer)
  "True while BUFFER is narrowed to a part of its text (NARROW-BUFFER)."
  (and (buffer-narrowing buffer) t))

(defun within-narrowing (buffer byte)
  "BYTE, an offset of BUFFER's text, moved to the nearer edge of the part
BUFFER is narrowed to when it is outside it; BYTE itself while BUFFER is not
narrowed."
  (if (buffer-narrowing buffer)
      (max (buffer-start buffer) (min byte (buffer-end buffer)))
      byte))

(defun keep-within-narrowing (buffer)
  "Move BUFFER's point and mark into the part it is narrowed to, where a
change made outside it (undone, or taken in from work in the background)
left them outside."
  (when (buffer-narrowing buffer)
    (let ((point (buffer-point buffer)) (mark (buffer-mark buffer)))
      (unless (= point (within-narrowing buffer point))
        (setf (buffer-point buffer) point))
      (when (and mark (/= mark (within-narrowing buffer mark)))
        (setf (buffer-mark buffer) mark)))))

(defun narrow-buffer (buffer start end)
  "Narrow BUFFER to its text from octet START below END: commands then reach
only that part of it (BUFFER-START, BUFFER-END), and windows show only that.
Its edges move with the text as it is edited, what is typed at either going
inside. Point and the mark are moved inside. Saving, and work in the
background begun before, still reach the whole text."
  (check-position buffer start) (check-position buffer end)
  (when (< end start) (rotatef start end))
  (let ((version (buffer-version buffer)))
    (setf (buffer-narrowing buffer)
          (cons (tuatara.text:make-anchor version start :bias :before)
                (tuatara.text:make-anchor version end :bias :after))))
  (keep-within-narrowing buffer)
  buffer)

(defun widen-buffer (buffer)
  "Make all of BUFFER's text reachable and shown again (NARROW-BUFFER)."
  (setf (buffer-narrowing buffer) nil)
  buffer)

(defvar *narrowings-lifted* '()
  "The buffers whose narrowing WITH-NARROWING-LIFTED lifts now, each (BUFFER
. NARROWING), NARROWING the anchors it puts back, or NIL once a jump outside
them (LET-GO-OF-LIFTED-NARROWING) has the buffer stay widened.")

(defun lifted-narrowing-outside-p (buffer byte)
  "True when BUFFER's narrowing is lifted now (WITH-NARROWING-LIFTED) and BYTE
is outside the part it is to be narrowed to again."
  (let ((narrowing (cdr (assoc buffer *narrowings-lifted*))))
    (and narrowing
         (let* ((version (buffer-version buffer))
                (start (tuatara.text:anchor-position (car narrowing) version))
                (end (max start (tuatara.text:anchor-position (cdr narrowing) version))))
           (not (<= start byte end))))))

(defun let-go-of-lifted-narrowing (buffer)
  "Have BUFFER, whose narrowing is lifted now, stay widened once the change
lifting it is done, point where that leaves it: a jump went outside it."
  (let ((entry (assoc buffer *narrowings-lifted*)))
    (when entry (setf (cdr entry) nil))))

(defun call-with-narrowing-lifted (buffer function)
  "Call FUNCTION with all of BUFFER's text reachable, as WITH-NARROWING-LIFTED
says, and return what it returns."
  (let ((narrowing (buffer-narrowing buffer)))
    (if (null narrowing)
        (funcall function)
        ;; where point is, held before what goes in at it, as it stood
        (let* ((here (tuatara.text:make-anchor (buffer-version buffer) (buffer-point buffer) :bias :before))
               (entry (cons buffer narrowing))
               (*narrowings-lifted* (cons entry *narrowings-lifted*)))
          (setf (buffer-narrowing buffer) nil)
          (unwind-protect (let ((*narrowing-in-force* nil)) (funcall function))
            (when (and (cdr entry) (live-buffer-p buffer))
              (setf (buffer-narrowing buffer) narrowing
                    (buffer-point buffer) (tuatara.text:anchor-position here (buffer-version buffer)))
              (keep-within-narrowing buffer)))))))

(defmacro with-narrowing-lifted ((buffer) &body body)
  "Run BODY with all of BUFFER's text reachable though it is narrowed, for a
change asked for on something outside the part shown (a task clocked out,
an entry of the agenda, a name renamed in every file). Then narrow it again
as it was, its edges moved by the changes, point back where it was, before
what went in there. A jump BODY makes outside the part (to a subtree just
refiled) leaves the buffer widened instead, point where the jump took it."
  `(call-with-narrowing-lifted ,buffer (lambda () ,@body)))

(defun call-with-narrowing-kept (buffer function)
  "Call FUNCTION, then narrow BUFFER again as WITH-NARROWING-KEPT says, and
return what FUNCTION returns."
  (let ((narrowing (buffer-narrowing buffer)))
    (unwind-protect (funcall function)
      (when (live-buffer-p buffer)
        (setf (buffer-narrowing buffer) narrowing)
        (keep-within-narrowing buffer)))))

(defmacro with-narrowing-kept ((buffer) &body body)
  "Run BODY, then narrow BUFFER as it was before (or widen it, if it was not
narrowed), however BODY ends, by an error too, and return the value of BODY's
last form. BODY may widen BUFFER (WIDEN-BUFFER) or narrow it elsewhere
\(NARROW-BUFFER); the part put back has moved with the text inserted or
deleted meanwhile. O(1) besides BODY."
  `(call-with-narrowing-kept ,buffer (lambda () ,@body)))

(defun call-with-point-kept (buffer function)
  "Call FUNCTION, then put BUFFER's point back as WITH-POINT-KEPT says, and
return what FUNCTION returns."
  (let ((anchor (tuatara.text:make-anchor (buffer-version buffer) (buffer-point buffer))))
    (unwind-protect (funcall function)
      (when (live-buffer-p buffer)
        (setf (buffer-point buffer) (tuatara.text:anchor-position anchor (buffer-version buffer)))))))

(defmacro with-point-kept ((buffer) &body body)
  "Run BODY, then put BUFFER's point back where it was, moved along by the
text inserted or deleted before it meanwhile, however BODY ends, by an error
too; return the value of BODY's last form. O(1) besides BODY."
  `(call-with-point-kept ,buffer (lambda () ,@body)))

(defgeneric host-widen-key (host)
  (:documentation "The key that widens a buffer as messages name it (C-x x w), for
OUTSIDE-NARROWING-WORDS; on the core's own host, the command's name, widen.")
  (:method ((host tuatara.runtime:host))
    "widen"))

(defun outside-narrowing-words (buffer)
  "The words saying a change would reach outside the part of BUFFER shown,
and that widening (the key HOST-WIDEN-KEY gives) shows the rest."
  (format nil "That would change text outside the part of ~a shown: ~a shows all of it again"
          (buffer-name buffer) (host-widen-key tuatara.runtime:*host*)))

(defun refuse-outside-narrowing (buffer)
  "Signal the error that says a change would reach outside the part of
BUFFER shown (OUTSIDE-NARROWING-WORDS)."
  (refuse "~a" (outside-narrowing-words buffer)))

(defun check-within-narrowing (buffer start end)
  "Signal an error when an edit of BUFFER from octet START to END reaches
outside the part it is narrowed to (BUFFER-START, BUFFER-END) while a command
runs in BUFFER, unless inside WITH-NARROWING-LIFTED. The offsets of an edit
are of the whole text, narrowed or not. A job taken in is not refused,
whenever it is taken in: one begun while BUFFER was narrowed works within the
bounds it was given."
  (when (and (eq *narrowing-in-force* buffer) (null tuatara.runtime:*job-taken-in*) (buffer-narrowing buffer)
             (or (< start (buffer-start buffer)) (> end (buffer-end buffer))))
    (refuse-outside-narrowing buffer)))

;;; How much the undo history holds

(define-setting *undo-limit* nil
  "The most memory, in octets, the undo history of one buffer may hold.
- nil: no limit (the default).
- a size, 1 octet or more: a whole number of octets, or words such as \"512M\".

With nil every change is kept, so that each can be undone, back to the text
as it was when the buffer was opened, but for the texts between when a file
rewritten over and over is read again by itself (*RELOAD-CHANGED-FILES*).
Nothing else is let go unless you ask for it: in forensic work, a change
silently made impossible to take back would be evidence lost.

With a number, a buffer's undo and redo together keep at most that many
octets: the text each change took away and put in, one to two hundred
octets more for each change and 24 to 32 more for each further place of a
change made at many places at once, and, for a large change made in one
piece (cutting or replacing across a whole file), the part of the old text
no longer in the new. Text still read from the file on disk costs nothing
and is not counted, so cutting a gigabyte out of a file just opened holds
little.

When a change takes a buffer past the limit, its oldest changes are let go
until about three quarters of the limit is held, so that this does not
happen at every key. Those oldest changes can no longer be undone; every
newer one still can, and redo works as before. The change just made is
always kept, however large, and a command's changes are let go only once it
has ended. While work in the background (a large
replacement, a sort) runs on a buffer, nothing of its history is let go
until the work is done. The first time a buffer lets changes go, the editor
says so once, naming the buffer."
  :values (or (member nil) (octets 1 *)))

(defvar *undo-let-go-functions* '()
  "Functions called with a buffer the first time its oldest changes are let go
because its undo history reached *UNDO-LIMIT*: this is where the editor says
so.")

(defmethod (setf buffer-undo-stack) :after ((value null) (buffer buffer))
  "An emptied undo stack holds nothing."
  (setf (buffer-undo-held buffer) 0))

(defmethod (setf buffer-redo-stack) :after ((value null) (buffer buffer))
  "An emptied redo stack holds nothing."
  (setf (buffer-redo-held buffer) 0))

(defun forget-history (buffer)
  "Let go of BUFFER's undo and redo history: nothing done to it so far can be
undone or redone, and the memory the history held is free."
  (setf (buffer-undo-stack buffer) '() (buffer-redo-stack buffer) '()))

(defun swap-held-octets (swap)
  "The octets of memory SWAP, a swap of a whole text, keeps for undo: those of
the old text held in memory that the new text does not share. Text read from
a mapped file costs nothing."
  (let ((only-before nil))
    (tuatara.text:map-rope-sources
     (lambda (kind source start end)
       (declare (ignore start end))
       (when (eq kind :memory)
         (setf (gethash source (or only-before (setf only-before (make-hash-table :test 'eq)))) t)))
     (tuatara.text:swap-before swap))
    (if (null only-before)
        0
        (progn
          (tuatara.text:map-rope-sources
           (lambda (kind source start end)
             (declare (ignore start end))
             (when (eq kind :memory) (remhash source only-before)))
           (tuatara.text:swap-after swap))
          (loop for octets being the hash-keys of only-before sum (length octets))))))

(defun batch-held-octets (buffer batch)
  "The octets of memory BATCH, a change on BUFFER's undo or redo stack, holds:
for edits TUATARA.TEXT:BATCH-OCTETS; for a swap of the whole text
SWAP-HELD-OCTETS, worked out once."
  (let ((swap (tuatara.text:batch-swap batch)))
    (if swap
        (let ((table (buffer-swap-held buffer)))
          (or (gethash batch table) (setf (gethash batch table) (swap-held-octets swap))))
        (tuatara.text:batch-octets batch))))

(defun group-held-octets (buffer group)
  "The octets of memory GROUP, an undo group of BUFFER, holds."
  (loop for batch in group sum (batch-held-octets buffer batch)))

(defun buffer-undo-octets (buffer)
  "The octets of memory BUFFER's undo and redo history holds, as *UNDO-LIMIT*
counts them. O(1) once counted; what a swap of a whole text made while no
limit was set holds is counted here, the first time it is asked for."
  (flet ((counted (stack) (loop for group in stack sum (group-held-octets buffer group))))
    (+ (or (buffer-undo-held buffer) (setf (buffer-undo-held buffer) (counted (buffer-undo-stack buffer))))
       (or (buffer-redo-held buffer) (setf (buffer-redo-held buffer) (counted (buffer-redo-stack buffer)))))))

(defun held-if-counted (buffer batch)
  "BATCH-HELD-OCTETS of BATCH, or NIL when that would have to go through all
the pieces of a text and no limit is set that would need it."
  (when (or *undo-limit* (null (tuatara.text:batch-swap batch)) (gethash batch (buffer-swap-held buffer)))
    (batch-held-octets buffer batch)))

(defun held-with (stack held change)
  "What STACK, an undo or redo stack, holds after a change of CHANGE octets to
the HELD octets it held: none when it is empty, NIL when either is not known."
  (cond ((null stack) 0)
        ((and held change) (+ held change))))

(defvar *histories-kept* :none
  "While a command runs (WITH-HISTORIES-KEPT), the buffers whose undo history
went past *UNDO-LIMIT* meanwhile, a list; :NONE outside one.")

(defmacro with-histories-kept (() &body body)
  "Run BODY, a command, letting nothing of any buffer's undo history go
meanwhile, so that the changes it makes can be made one step to undo however
much they hold; the histories past *UNDO-LIMIT* are cut to it afterwards,
however BODY ends, or once the command this one runs inside has ended. Returns
the value of BODY's last form."
  (let ((kept (gensym "KEPT")) (buffer (gensym "BUFFER")))
    `(let ((,kept '()))
       (unwind-protect
            (let ((*histories-kept* '()))
              (unwind-protect (progn ,@body)
                (setf ,kept *histories-kept*)))
         (dolist (,buffer ,kept) (let-go-of-oldest-changes ,buffer))))))

(defun let-go-of-oldest-changes (buffer)
  "When BUFFER's undo history holds more than *UNDO-LIMIT*, let go of its
oldest undo groups, whole, until about three quarters of the limit is held:
never its newest group, never one a place in its history (MAKE-UNDO-PLACE)
stands on or above, unless it is one to be let go of, and nothing while a job
of BUFFER is running or waiting to be taken in, or a command runs, at whose end
it is done (WITH-HISTORIES-KEPT). The first time, *UNDO-LET-GO-FUNCTIONS* are
told."
  (let ((limit *undo-limit*))
    (when (and limit (listp *histories-kept*))
      (pushnew buffer *histories-kept*)
      (return-from let-go-of-oldest-changes nil))
    (when (and limit (> (buffer-undo-octets buffer) limit) (null (tuatara.runtime:jobs-of buffer)))
      (let* ((stack (buffer-undo-stack buffer))
             (standing (remove-if-not (lambda (place) (tailp (car place) stack)) (buffer-local buffer 'undo-places)))
             (places (mapcar #'car (remove-if #'cdr standing))))
        ;; a place at the very start of the history stands on every group
        (unless (member nil places)
          (let ((aim (- (floor (* 3 limit) 4) (buffer-redo-held buffer)))
                (kept (group-held-octets buffer (first stack))))
            (loop for cell on stack
                  for older = (cdr cell)
                  do (setf places (delete cell places))
                  while older
                  do (let ((held (group-held-octets buffer (car older))))
                       (when (and (null places) (> (+ kept held) aim))
                         (setf (cdr cell) nil
                               (buffer-undo-held buffer) kept)
                         (dolist (place standing)
                           (unless (and (car place) (tailp (car place) stack)) (setf (car place) :let-go)))
                         (unless (buffer-local buffer 'undo-let-go)
                           (setf (buffer-local buffer 'undo-let-go) t)
                           (tuatara.runtime:run-hook *undo-let-go-functions* buffer))
                         (return))
                       (incf kept held)))))))))

(defun commit-change (buffer from rope batch undo redo content undo-change redo-change &optional joined)
  "Make ROPE, which BATCH made of the text of FROM, BUFFER's text, and at the
same moment UNDO and REDO its undo and redo stacks and CONTENT its content
number: the one place a buffer's text changes, so that its text and its
history always say the same, wherever a command, an evaluation or a change
function is stopped. UNDO-CHANGE and REDO-CHANGE are how many octets more the
stacks hold, or NIL when that is not counted (HELD-WITH). JOINED, when given,
takes the place of UNDO's newest group. An error, nothing done, when FROM is
no longer BUFFER's version. The change functions are called afterwards, by the
caller (TELL-OF-CHANGE)."
  (unless (eq from (buffer-version buffer))
    (error "The text of ~a changed while a change of it was being made" (buffer-name buffer)))
  (let ((undo-held (held-with undo (buffer-undo-held buffer) undo-change))
        (redo-held (held-with redo (buffer-redo-held buffer) redo-change)))
    (sb-sys:without-interrupts
      ;; what makes anything new comes first: when memory runs out there, nothing has changed
      (setf (buffer-version buffer) (values (tuatara.text:advance-version from rope batch "a change")))
      (when joined (setf (first undo) joined))
      (setf (buffer-undo-stack buffer) undo
            (buffer-redo-stack buffer) redo
            (buffer-undo-held buffer) undo-held
            (buffer-redo-held buffer) redo-held
            (buffer-content-number buffer) content)))
  nil)

(defun tell-of-change (buffer batch)
  "Call BUFFER's change functions with BATCH, a change just made of its text,
every one of them even when \\`C-g' stops one (TUATARA.RUNTIME:RUN-HOOK-TO-THE-END):
they follow the text, and each must be told of each change."
  (tuatara.runtime:run-hook-to-the-end (buffer-change-functions buffer) buffer batch))

(defun next-content-number (buffer)
  "The content number of a new text about to take the place of BUFFER's: the
number its version will have."
  (1+ (tuatara.text:version-number (buffer-version buffer))))

(defun record-change (buffer from rope batch &optional join)
  "Make ROPE, which BATCH made of the text of FROM, BUFFER's version, its text,
with BATCH on the undo stack as a group of its own, or with JOIN in the newest
group; forget what there was to redo, let go of the oldest changes past
*UNDO-LIMIT*, and tell the change functions."
  (let* ((stack (buffer-undo-stack buffer))
         (join (and join stack))
         (content (next-content-number buffer)))
    (setf (gethash batch (buffer-batch-contents buffer)) (cons (buffer-content-number buffer) content))
    (commit-change buffer from rope batch (if join stack (cons (list batch) stack)) '() content
                   (held-if-counted buffer batch) 0 (and join (cons batch (first stack))))
    (unwind-protect (let-go-of-oldest-changes buffer)
      (tell-of-change buffer batch))))

;;; Editing

(defvar *hex-view-resizing* nil
  "True while an edit may change the size of a buffer shown in the hex view:
typing there past the end of its text, or reading its file again.")

(defun hex-view-refuses-p (buffer change)
  "True when BUFFER is shown in the hex view and an edit would change its size
by CHANGE octets (not zero): there octets are typed over, never inserted or
deleted, unless *HEX-VIEW-RESIZING* is true."
  (and (/= change 0) (hex-view-p buffer) (not *hex-view-resizing*)))

(defun check-not-read-only (buffer)
  "Refuse, saying so, when BUFFER is read-only (BUFFER-READ-ONLY-P): the one
refusal of an edit to a buffer that may not be changed, whatever asks."
  (when (buffer-read-only-p buffer)
    (refuse "Buffer is read-only: ~a" (buffer-name buffer))))

(defun check-hex-view-size (buffer change)
  "Signal an error when an edit changing BUFFER's size by CHANGE octets is
refused there because it is shown in the hex view (HEX-VIEW-REFUSES-P)."
  (when (hex-view-refuses-p buffer change)
    (refuse "The hex view types over octets: nothing is inserted or deleted here (M-x hex-mode leaves it)")))

(defun buffer-edit (buffer edits &key group)
  "Apply EDITS (a sequence of TUATARA.TEXT:EDIT, sorted, not overlapping, at
byte offsets on character boundaries) to BUFFER as one undoable batch, and
return the positions vector (where each insertion ends). With GROUP true, the
batch joins the newest undo group instead of starting one, so that characters
typed one after another undo together. *BEFORE-EDIT-FUNCTIONS* see EDITS
first, and may refuse them; the change functions run after, once the text and
its history are as they will be: \\`C-g' in one leaves the change made, with
its undo step. An error when the
buffer is read-only (BUFFER-READ-ONLY-P), in the hex view (HEX-VIEW-P) for
edits that would change the buffer's size (CHECK-HEX-VIEW-SIZE), and outside
a narrowing as CHECK-WITHIN-NARROWING says. A text whose lines are still being
counted is edited at once: the count is made again around the edits once it
ends (TUATARA.IO:FINISH-INDEXING). No edits change nothing: no new version, no
undo step, the buffer not marked modified, and no positions returned."
  (check-not-read-only buffer)
  (when (zerop (length edits))
    (return-from buffer-edit (make-array 0 :element-type 'fixnum)))
  (when (hex-view-p buffer)
    (check-hex-view-size buffer (reduce #'+ edits :key (lambda (e) (- (tuatara.text:edit-insert-length e)
                                                                      (tuatara.text:edit-delete-length e))))))
  (when (buffer-narrowing buffer)
    (check-within-narrowing buffer
                            (tuatara.text:edit-start (elt edits 0))
                            (tuatara.text:edit-end (elt edits (1- (length edits))))))
  (run-before-edit buffer edits)
  (let ((from (buffer-version buffer)))
    (multiple-value-bind (rope batch positions) (tuatara.text:edits-batch (tuatara.text:version-rope from) edits)
      (record-change buffer from rope batch group)
      positions)))

(defvar *large-edit-octets* (* 64 1024 1024)
  "Octets from which a deletion, or an insertion of a rope, is made as one
splice of the text (BUFFER-SPLICE) rather than as an edit: undo keeps the old
text instead of a copy of what went, so that cutting or pasting gigabytes
copies none of them.")

(defun buffer-insert (buffer byte text &key group)
  "Insert TEXT (a string, an octet vector or a rope) at byte offset BYTE of
BUFFER and return the byte offset just after it. GROUP is passed to
BUFFER-EDIT. A rope of more than *LARGE-EDIT-OCTETS* goes in as one splice
\(BUFFER-SPLICE), sharing its leaves. Refused outside a narrowing as
CHECK-WITHIN-NARROWING says."
  (buffer-replace buffer byte byte text :group group))

(defun buffer-splice (buffer start end rope)
  "Put ROPE's text (NIL for none) in place of the octets from START below END
of BUFFER, either way round, as one undoable step that copies nothing: the
text is spliced (TUATARA.TEXT:SPLICE-ROPE), and undo swaps the old one back.
Positions before START stay, those after END move with the text, those
between go to START (after ROPE when their bias is :AFTER). Refused as
BUFFER-SPLICE-SPANS says. Returns the offset just after the text put in."
  (buffer-splice-spans buffer (list (if (< end start) (cons end start) (cons start end))) rope))

(defun buffer-splice-spans (buffer spans rope)
  "Put ROPE's text (NIL for none) in place of the first of SPANS of BUFFER,
each (START . END), in order and apart, and take the others away, as one
undoable step that copies nothing: the text is spliced
\(TUATARA.TEXT:SPLICE-ROPE), and undo swaps the old one back. Positions in a
span go to its start (in the first, after ROPE when their bias is :AFTER),
those after it move with the text. Refused at once when BUFFER is read-only,
in the hex view when it would change the size (CHECK-HEX-VIEW-SIZE), outside a
narrowing as CHECK-WITHIN-NARROWING says, and when a span's edge is not a
character's (CHECK-POSITION) or the spans are out of order.
*BEFORE-EDIT-FUNCTIONS* see the spans first, each as an edit taking it away,
the first putting in ROPE (SPLICED-STAND-IN), and may refuse them before the
new text is made. Returns the offset just after ROPE; NIL, nothing done, for
no SPANS."
  (when (null spans) (return-from buffer-splice-spans nil))
  (check-not-read-only buffer)
  (let ((before 0))
    (map nil (lambda (span)
               (check-position buffer (car span)) (check-position buffer (cdr span))
               (unless (<= before (car span) (cdr span))
                 (refuse "The spans of a splice must be in order and apart: ~a" span))
               (setf before (cdr span)))
         spans))
  (check-hex-view-size buffer (- (if rope (tuatara.text:rope-octet-length rope) 0)
                                 (reduce #'+ spans :key (lambda (span) (- (cdr span) (car span))))))
  (check-within-narrowing buffer (car (elt spans 0)) (cdr (elt spans (1- (length spans)))))
  (ensure-indexed buffer)
  (run-before-edit buffer (let ((first t))
                            (map 'simple-vector (lambda (span)
                                                  (tuatara.text:make-edit (car span) (cdr span)
                                                                          (when first
                                                                            (setf first nil)
                                                                            (spliced-stand-in rope))))
                                 spans)))
  (let* ((spans (coerce spans 'simple-vector))
         (length (if rope (tuatara.text:rope-octet-length rope) 0))
         (from (buffer-version buffer))
         (old (tuatara.text:version-rope from))
         (new old))
    ;; from the last back, so that the offsets of those before stay good
    (loop for i from (1- (length spans)) downto 0
          for (start . end) = (svref spans i)
          do (setf new (if (and (zerop i) rope)
                           (tuatara.text:splice-rope new start end rope)
                           (tuatara.text:splice-rope new start end))))
    (record-change buffer from new (tuatara.text:splice-batch old new spans length))
    (+ (car (svref spans 0)) length)))

(defun buffer-delete (buffer start end &key group)
  "Delete the octets from START below END of BUFFER. Returns START. More than
*LARGE-EDIT-OCTETS* go as one splice (BUFFER-SPLICE). With GROUP true, the
deletion joins the newest undo group, as BUFFER-EDIT says. Refused outside a
narrowing as CHECK-WITHIN-NARROWING says."
  (buffer-replace buffer start end "" :group group)
  (min start end))

(defun buffer-replace (buffer start end text &key group)
  "Replace the octets from START below END of BUFFER with TEXT (a string, an
octet vector or a rope) and return the byte offset just after the new text.
With GROUP true, the change joins the newest undo group (BUFFER-EDIT). More
than *LARGE-EDIT-OCTETS* going or coming as a rope make one splice
\(BUFFER-SPLICE), an undo step of its own. Refused outside a narrowing as
CHECK-WITHIN-NARROWING says. Nothing put in place of nothing changes
nothing: no new version, no undo step, the buffer not marked modified."
  (check-position buffer start) (check-position buffer end)
  (when (< end start) (rotatef start end))
  (let ((empty (if (tuatara.text:rope-p text) (zerop (tuatara.text:rope-octet-length text)) (zerop (length text)))))
    (cond ((and empty (= start end)) start)
          ((or (> (- end start) *large-edit-octets*)
               (and (not empty) (tuatara.text:rope-p text)
                    (> (tuatara.text:rope-octet-length text) *large-edit-octets*)))
           (buffer-splice buffer start end (and (not empty) (tuatara.text:make-rope text))))
          (t (let ((octets (text-octets text)))
               (aref (buffer-edit buffer
                                  (vector (tuatara.text:make-edit start end (if empty nil octets)))
                                  :group group)
                     0))))))

(defun buffer-swap-text (buffer rope forward backward &key asked join)
  "Make ROPE the whole text of BUFFER as one undoable step, for a change too
large to make edit by edit (a replacement across a file of many gigabytes).
FORWARD maps a byte position and a bias from the old text to ROPE, BACKWARD
from ROPE back; point, the mark and every other anchor follow through them,
and undo swaps the old text back. With JOIN, the step joins the newest undo
group. Signals an error when the buffer is read-only, and in the hex view when
ROPE is not the size of the text it takes the place of (CHECK-HEX-VIEW-SIZE).
*BEFORE-EDIT-FUNCTIONS* see the whole text changed first, and may refuse it,
unless ASKED says the caller asked them already (RUN-BEFORE-EDIT, with :ALL or
the edits the change makes), before the new text was made. Returns the batch."
  (let* ((from (buffer-version buffer))
         (batch (tuatara.text:swap-batch (tuatara.text:version-rope from) rope forward backward)))
    (check-swap buffer rope asked)
    (record-change buffer from rope batch join)
    batch))

(defun check-swap (buffer rope asked)
  "Refuse ROPE as the whole text of BUFFER as BUFFER-SWAP-TEXT says, asking
*BEFORE-EDIT-FUNCTIONS* unless ASKED."
  (check-not-read-only buffer)
  (check-hex-view-size buffer (- (tuatara.text:rope-octet-length rope) (buffer-size buffer)))
  (unless asked (run-before-edit buffer :all)))

(defun changed-outside-p (buffer before start end)
  "True when the changes BUFFER's text went through since its version BEFORE
reached outside the stretch from START to END of the text of BEFORE
\(TUATARA.TEXT:CHANGED-STRETCHES). A swap of the whole text counts as
reaching outside, for what it changed is not known. O(edits since)."
  (let ((stretches (tuatara.text:changed-stretches before (buffer-version buffer))))
    (or (eq stretches :whole)
        (some (lambda (stretch) (or (< (first stretch) start) (> (second stretch) end))) stretches))))

(defvar *undoing* nil
  "True while BUFFER-UNDO or BUFFER-REDO takes back or makes again a change,
so that a check on edits (*BEFORE-EDIT-FUNCTIONS*) can let undo and redo
through whatever command asks for them.")

(defun batch-moved (buffer from batch back check)
  "The text BATCH, a change in BUFFER's history, leads to from the text of the
version FROM, taken back with BACK and made again without, and the batch that
leads there, as two values. With CHECK, *BEFORE-EDIT-FUNCTIONS* see that change
first, and may refuse it. BUFFER is left as it is."
  (let ((rope (tuatara.text:version-rope from)) (swap (tuatara.text:batch-swap batch)))
    (if swap
        (progn (when check (run-before-edit buffer :all))
               (if back
                   (values (tuatara.text:swap-before swap) (tuatara.text:batch-taken-back batch rope))
                   (values (tuatara.text:swap-after swap) batch)))
        (let ((asked (and check (lambda (edits) (run-before-edit buffer edits)))))
          (if back
              (tuatara.text:text-before-batch rope batch asked)
              (tuatara.text:text-after-batch rope batch :before asked))))))

(defun place-known-p (batch)
  "True unless BATCH swapped a whole text and what it changed is not known, as
a job's change is."
  (let ((swap (tuatara.text:batch-swap batch)))
    (or (null swap) (tuatara.text:swap-shape swap))))

(defun go-to-change (buffer batch back group)
  "Point in BUFFER to the change BATCH, the last made of the undo GROUP taken
back with BACK or made again without, where its place is known, and in either
case within the part shown."
  (let ((place (cond (back (tuatara.text:batch-first-place batch))
                     ;; a job's change leaves point where it is, as the text moved it
                     ((every #'place-known-p group) (tuatara.text:batch-last-place batch)))))
    (when place (setf (buffer-point buffer) place))
    (keep-within-narrowing buffer)))

(defun content-with-taken-back (buffer tails k)
  "The content number of BUFFER's text with the newest K changes of an undo
group taken back, TAILS a vector of the group from each of its changes on."
  (let ((contents (gethash (first (svref tails (max 0 (1- k)))) (buffer-batch-contents buffer))))
    (cond ((null contents) (next-content-number buffer))
          ((zerop k) (cdr contents))
          (t (car contents)))))

(defun move-undo-places (buffer from stack)
  "Have the places in BUFFER's undo history (MAKE-UNDO-PLACE) that stood on a group
stand on STACK, the part of it that is done now. FROM is the undo stack they stood
on, or, for a group wholly undone, a vector of its tails, one of which each stood
on. O(the places), times the group's batches for a vector."
  (dolist (place (buffer-local buffer 'undo-places))
    (when (if (vectorp from)
              (and (consp (car place)) (find (caar place) from :test #'eq))
              (eq (car place) from))
      (setf (car place) stack))))

(defun move-through-history (buffer back)
  "Take back, with BACK, the newest undo group of BUFFER, else make again the
group undone last, one batch after another. After each the text, both stacks
and the content number say the same (COMMIT-CHANGE), the group parted between
the stacks where the text stands, and only then are the change functions told:
what they do, and \\`C-g' in one, finds a history that is right.
*BEFORE-EDIT-FUNCTIONS* see each batch first. When one refuses, or the work is
stopped with batches left, those done are done the other way again, and
point, the mark, the part shown and the positions kept in the text are where
they were; stopped after the last, all of it stands. A change function that
edits BUFFER with batches left ends the work there, the rest of the group left
on its stack. Point goes to the change, where its place is known. Returns the
batches moved, newest first. O(edits log n)."
  (let* ((undo (buffer-undo-stack buffer)) (redo (buffer-redo-stack buffer))
         (whole (if back undo redo))
         (group (first whole))
         (count (length group))
         (older (if back (rest undo) undo))
         (newer (if back redo (rest redo)))
         ;; the group from its batch K on, and a copy of it, parted before batch K for the redo stack
         (tails (coerce (loop for tail on group collect tail) 'simple-vector))
         (cells (coerce (loop for cell on (copy-list group) collect cell) 'simple-vector))
         ;; AT, how many batches are taken back now, the newest first
         (begin (if back 0 count)) (goal (- count begin)) (at begin)
         (start (buffer-version buffer))
         ;; the newest group itself: one joined to it takes its place in the same cons (COMMIT-CHANGE)
         (newest (first undo)))
    (labels ((undo-at (k)
               (cond ((= k count) older)
                     ((plusp k) (cons (svref tails k) older))
                     (back whole)
                     (t (cons group older))))
             (redo-at (k)
               (cond ((zerop k) newer)
                     ((< k count) (cons (svref cells 0) newer))
                     (back (cons group newer))
                     (t whole)))
             (settled-p ()
               ;; false once a change function changed the history itself
               (and (eq (buffer-undo-stack buffer) undo) (eq (first undo) newest)
                    (eq (buffer-redo-stack buffer) redo)))
             (move (to check)
               (let* ((backward (> to at))
                      (from (buffer-version buffer))
                      (batch (first (svref tails (min at to))))
                      (held (held-if-counted buffer batch))
                      (less (and held (- held)))
                      (new-undo (undo-at to)) (new-redo (redo-at to)))
                 (multiple-value-bind (rope made) (batch-moved buffer from batch backward check)
                   (let ((content (content-with-taken-back buffer tails to)))
                     (sb-sys:without-interrupts
                       (commit-change buffer from rope made new-undo new-redo content
                                      (if backward less held) (if backward held less))
                       (when (< 0 to count)
                         (when (> to 1) (setf (cdr (svref cells (- to 2))) (svref cells (1- to))))
                         (setf (cdr (svref cells (1- to))) '()))
                       (when (< to count) (move-undo-places buffer (if (< at count) undo tails) new-undo))
                       (setf at to undo new-undo redo new-redo newest (first new-undo))))
                   (unwind-protect (when (= at goal) (go-to-change buffer made back group))
                     (tell-of-change buffer made)))))
             (move-towards (end check)
               (loop until (or (= at end) (not (settled-p)))
                     do (move (if (< at end) (1+ at) (1- at)) check)))
             (go-back ()
               (let ((before at))
                 (unwind-protect (move-towards begin nil)
                   ;; a change function left once more: the rest all the same
                   (when (and (/= at begin) (/= at before) (settled-p)) (go-back))))))
      (flet ((move-all ()
               (unwind-protect (move-towards goal t)
                 (when (and (/= at goal) (/= at begin) (settled-p))
                   (unwind-protect (go-back)
                     ;; the text of START again, and every position in it where it was
                     (when (and (= at begin) (settled-p))
                       (buffer-adopt-text buffer (buffer-text buffer) start)))))))
        ;; nothing is ever done the other way again in a group of one
        (if (> count 1) (tuatara.text:call-with-anchors-noted #'move-all) (move-all)))
      (cond ((= at goal) group)
            (back (ldiff group (svref tails at)))
            (t (svref tails at))))))

(defun buffer-undo (buffer)
  "Undo the newest undo group of BUFFER. Returns the group undone (a list of
batches), or NIL when there is nothing to undo, and as a second value true
when, BUFFER being narrowed, what was taken back reached outside the part
shown: undo reaches every change, wherever it is. Point moves to the start of the
undone change, or, when the change taken back last swapped the whole text (a
job's change), stays where that moves it. Signals an error when the buffer is
read-only.
*BEFORE-EDIT-FUNCTIONS* see each change taken back first; when one refuses,
the text is left as it was and the group stays to undo. \\`C-g' in a change
function leaves the group undone whole, or, with changes of it still to take
back, not undone at all. *UNDOING* is true meanwhile."
  (check-not-read-only buffer)
  (when (buffer-undo-stack buffer)
    (let* ((*undoing* t)
           (part (and (buffer-narrowing buffer) (multiple-value-list (buffer-bounds buffer))))
           (before (buffer-version buffer))
           (group (move-through-history buffer t)))
      (values group (and part (changed-outside-p buffer before (first part) (second part)))))))

(defun merge-undo-groups (buffer since)
  "Make the undo groups BUFFER gained since its undo stack was SINCE one group,
so that one undo takes them all back. Nothing changes when SINCE is no longer
under the stack (something was undone past it). A place in the history among
them (MAKE-UNDO-PLACE) goes on top of the one group."
  (let ((stack (buffer-undo-stack buffer)))
    (when (and (not (eq stack since)) (tailp since stack))
      (let ((groups (ldiff stack since)))
        (when (rest groups)
          (put-merged-group buffer since (loop for group in groups append group)))))))

(defun put-merged-group (buffer since group)
  "Put GROUP in BUFFER's undo stack in place of what is on it above SINCE,
which GROUP takes back all of; a place in the history there goes on top of it."
  (let ((stack (buffer-undo-stack buffer)) (merged (cons group since)))
    (dolist (place (buffer-local buffer 'undo-places))
      (when (and (tailp (car place) stack) (not (tailp (car place) since)))
        (setf (car place) merged)))
    (setf (buffer-undo-stack buffer) merged)))

(defun forget-texts-between (buffer since)
  "Make what was done in BUFFER since its undo stack was SINCE (BUFFER-UNDO-STACK,
taken then) one change of the whole text, the texts between let go of: undo then
goes from the text now to the one there was then, and a position goes through it
where it is, cut to the other text's size. Returns true, or NIL with nothing done
when that is not two undo groups or more, when SINCE is no longer under what is on
the stack (undone, or let go of), or when a place in the history (MAKE-UNDO-PLACE)
stands between. Complexity: O(what the edits among them changed)."
  (let* ((stack (buffer-undo-stack buffer)) (now (buffer-text buffer)))
    (when (and (tailp since stack) (not (eq stack since)) (not (eq (rest stack) since))
               (notany (lambda (place) (loop for cell on (rest stack) until (eq cell since)
                                               thereis (eq cell (car place))))
                       (buffer-local buffer 'undo-places)))
      (let* ((made (loop for group in (ldiff stack since) append group))
             (before (let ((text now))
                       (dolist (batch made text) (let ((swap (tuatara.text:batch-swap batch)))
                                             (setf text (if swap
                                                            (tuatara.text:swap-before swap)
                                                            (values (tuatara.text:text-before-batch text batch))))))))
             (contents (buffer-batch-contents buffer))
             (batch (flet ((cut (rope)
                             (let ((size (tuatara.text:rope-octet-length rope)))
                               (lambda (position bias) (declare (ignore bias)) (min position size)))))
                      (tuatara.text:swap-batch before now (cut now) (cut before)))))
        (setf (gethash batch contents)
              (cons (car (gethash (first (last made)) contents)) (cdr (gethash (first made) contents))))
        (put-merged-group buffer since (list batch))
        ;; counted again when it is asked for
        (setf (buffer-undo-held buffer) nil)
        t))))

(defun make-undo-place (buffer &key let-go)
  "A place in BUFFER's undo history: where it stands now, for work given now
that begins later to stand there (BUFFER-TEXT-AT). A list of one, whose car is
the undo stack there, kept where it is as the history is laid out anew under
it (BUFFER-TAKE-IN-JOB-RESULT, MERGE-UNDO-GROUPS) and as what was undone past it
is made again (BUFFER-REDO). With LET-GO it does not keep the history from being
let go of past *UNDO-LIMIT*: its car is then :LET-GO, and what is under it cannot
be undone. Let go of it with FORGET-UNDO-PLACE."
  (let ((place (cons (buffer-undo-stack buffer) let-go)))
    (push place (buffer-local buffer 'undo-places))
    place))

(defun forget-undo-place (buffer place)
  "Stop keeping PLACE, made by MAKE-UNDO-PLACE, in BUFFER's undo history."
  (setf (buffer-local buffer 'undo-places) (remove place (buffer-local buffer 'undo-places))))

(defun span-after-batch (span batch)
  "SPAN, a stretch (FROM . TO) of a text, where it stands after BATCH, a change
of that text, as a new cons; NIL when BATCH swapped the whole text or one of
its edits touches SPAN (TUATARA.RUNTIME:SPAN-TOUCHED-P)."
  (unless (or (tuatara.text:batch-swap batch)
              (dotimes (k (tuatara.text:batch-edit-count batch))
                (when (tuatara.runtime:span-touched-p span (tuatara.text:batch-edit-start batch k)
                                                      (tuatara.text:batch-edit-end batch k))
                  (return t))))
    (cons (tuatara.text:map-position (car span) batch :after)
          (tuatara.text:map-position (cdr span) batch :before))))

(defun buffer-text-at (buffer since)
  "BUFFER's text as it stood when its undo stack was SINCE, made without
touching the buffer: the changes made after it taken back from the text now.
Second value, those changes, the batches as made, the oldest first; third, a
function of (POSITION BIAS) taking a position in the text now back to that
text. NIL when the history no longer passes through SINCE, or one of those
changes swapped the whole text."
  (let ((stack (buffer-undo-stack buffer)))
    (when (tailp since stack)
      (let ((made (loop for group in (ldiff stack since) append group)))
        (unless (some #'tuatara.text:batch-swap made)
          (let ((text (buffer-text buffer)) (back '()))
            ;; taken back the newest first, each batch's inverse on the text it made
            (dolist (batch made)
              (multiple-value-bind (before batch) (tuatara.text:text-before-batch text batch)
                (setf text before)
                (push batch back)))
            (setf back (nreverse back))
            (values text (reverse made)
                    (lambda (position bias)
                      (dolist (batch back position)
                        (setf position (tuatara.text:map-position position batch bias)))))))))))

(defun undo-back-to (buffer since)
  "Take back every undo group BUFFER gained since its undo stack was SINCE, and
forget them: undone, with nothing left to redo."
  (when (tailp since (buffer-undo-stack buffer))
    (loop until (eq (buffer-undo-stack buffer) since)
          do (buffer-undo buffer)
             (pop (buffer-redo-stack buffer))
             ;; counted again when it is asked for; an empty stack holds nothing
             (when (buffer-redo-stack buffer) (setf (buffer-redo-held buffer) nil)))))

(defun undo-back-to-group (buffer stack group)
  "Take back and forget what BUFFER gained since its undo stack was STACK, whose
newest group was GROUP, even when that joined GROUP (typing goes on in one
group): the group is split there first. NIL, and nothing done, when the history
no longer has the shape one edit makes of STACK."
  (let ((now (buffer-undo-stack buffer)))
    (cond ((and now (eq (cdr now) stack)) (undo-back-to buffer stack) t)
          ((and group (eq (cdr now) (cdr stack)) (tailp group (car now)) (not (eq group (car now))))
           (setf (buffer-undo-stack buffer) (list* (ldiff (car now) group) group (cdr now)))
           (undo-back-to buffer (cdr (buffer-undo-stack buffer)))
           t))))

(defun buffer-redo (buffer)
  "Redo the most recently undone group of BUFFER, point after the last change it
makes again, or, when it swaps the whole text (a job's change), where it is,
moved as the text is. Returns the group, or NIL when there is nothing to
redo. Signals an error when the buffer is read-only.
*BEFORE-EDIT-FUNCTIONS* see each change made again first; when one refuses,
the text is left as it was and the group stays to redo. \\`C-g' in a change
function leaves the group redone whole, or, with changes of it still to make,
not redone at all. *UNDOING* is true meanwhile."
  (check-not-read-only buffer)
  (when (buffer-redo-stack buffer)
    (let ((*undoing* t))
      (move-through-history buffer nil))))

;;; Navigation helpers (byte offsets, character aware)

(setf (documentation 'buffer-line-ending 'function)
      "How BUFFER's lines end: :LF; :CRLF for text whose lines end with a carriage
return and a newline (Windows files), which is then shown and edited as
though each pair were one line end, the octets staying as they are; or :CR
for text whose lines end with a carriage return alone (old Macintosh files).
What a new line is made with (BUFFER-NEWLINE); in any buffer a carriage
return that no newline follows ends a line too (TUATARA.TEXT:LINE-END-OCTET-P).
Visiting a file sets it from the file (DETECT-LINE-ENDING).")

(defun (setf buffer-line-ending) (ending buffer)
  "Have BUFFER's lines end as ENDING says, :LF, :CRLF or :CR
\(BUFFER-LINE-ENDING); its text is left as it is."
  (setf (slot-value buffer 'line-ending) ending))

(defun buffer-crlf-p (buffer)
  "True when BUFFER's lines end with a carriage return and a newline."
  (eq (buffer-line-ending buffer) :crlf))

(defun whole-line-ends (buffer start end)
  "START and END, a stretch of BUFFER to delete, as two values, never parting
a carriage return from the newline after it, which end one line: START
between them is taken back over the carriage return, so that the line end
goes whole rather than leave the return to end a line alone. END between
them stays, the newline left to end the line, but in a :CRLF buffer, where
the two are one character, it is taken back before the carriage return.
Complexity: O(log n)."
  (let* ((rope (buffer-text buffer))
         (start (if (and (< 0 start end) (tuatara.text:rope-crlf-p rope (1- start))) (1- start) start)))
    (values start
            (if (and (< start end) (buffer-crlf-p buffer) (tuatara.text:rope-crlf-p rope (1- end)))
                (max start (1- end))
                end))))

(defun unjoined-line-ends (buffer at text)
  "TEXT, a string to put in BUFFER at AT, its line ends made never to join a
line end there into one: a newline it begins with, after a carriage return
that ends a line alone, would make the two one line end, and so would a
carriage return it ends with, before a newline that ends a line alone. The
newlines it begins with are then carriage returns, as the line end before
them, and the carriage returns it ends with newlines, as the one after:
TEXT ends as many lines as it has line ends. TEXT itself when nothing
joins."
  (let* ((rope (buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (before (and (plusp at) (tuatara.text:rope-octet rope (1- at))))
         (after (and (< at size) (tuatara.text:rope-octet rope at)))
         (n (length text)))
    (cond ((zerop n) text)
          ((and (eql before 13) (not (eql after 10)) (char= (char text 0) #\Newline))
           (let ((out (copy-seq text)))
             (loop for i from 0 below n while (char= (char out i) #\Newline) do (setf (char out i) #\Return))
             out))
          ((and (eql after 10) (not (eql before 13)) (char= (char text (1- n)) #\Return))
           (let ((out (copy-seq text)))
             (loop for i from (1- n) downto 0 while (char= (char out i) #\Return) do (setf (char out i) #\Newline))
             out))
          (t text))))

(defun detect-line-ending (rope &key (start 0) (end (tuatara.text:rope-octet-length rope)))
  "How the lines of ROPE's text from START below END end, judged by its first
line end in its first 64 KB: :CRLF when it is a newline a carriage return
comes before, :CR when it is a carriage return alone, else :LF."
  (let ((line-end (tuatara.text:rope-find-line-end rope :start start :end (min end (+ start 65536)))))
    (cond ((null line-end) :lf)
          ((= 13 (tuatara.text:rope-octet rope line-end)) :cr)
          ((/= line-end (tuatara.text:rope-line-text-end rope start line-end t)) :crlf)
          (t :lf))))

(defun buffer-forward-char (buffer byte &optional (n 1))
  "Byte offset N characters after BYTE in BUFFER (before, for negative N),
clamped to the text, stopping at once at its end. In a :CRLF buffer a
carriage return and the newline after it are one step."
  (let ((rope (buffer-text buffer)) (crlf (buffer-crlf-p buffer)))
    ;; at an end of the text it stops at once, whatever is left of N
    (if (>= n 0)
        (loop repeat n
              for next = (if (and crlf (tuatara.text:rope-crlf-p rope byte))
                             (+ byte 2)
                             (tuatara.text:rope-next-boundary rope byte))
              until (= next byte)
              do (setf byte next))
        (loop repeat (- n)
              for next = (if (and crlf (tuatara.text:rope-crlf-p rope (- byte 2)))
                             (- byte 2)
                             (tuatara.text:rope-previous-boundary rope byte))
              until (= next byte)
              do (setf byte next)))
    byte))

(defun buffer-char-before (buffer position)
  "The character before POSITION in BUFFER, or NIL at its start."
  (and (plusp position) (buffer-char-at buffer (buffer-forward-char buffer position -1))))

(defun next-line-start (buffer position)
  "The start of the line after the one POSITION of BUFFER is on, or the end of
the text when that is the last; in a :CRLF buffer past the carriage return and
the newline both."
  (let ((end (buffer-line-end buffer position)))
    (if (< end (buffer-size buffer)) (buffer-forward-char buffer end) end)))

(defun buffer-forward-line (buffer byte &optional (n 1))
  "The octet where the line N lines after the one holding BYTE of BUFFER
starts (before it, for negative N). A second value says how many of those N
lines there were not, the text ending first, and is 0 when all were. While
BUFFER is narrowed, the lines of the part commands reach (BUFFER-START,
BUFFER-END), its first starting where the part does. Going on past the last
line ends at the end of the text, which counts as a line gone to when that
line has no line end and BYTE was not at the end already. Linear in N."
  (multiple-value-bind (low high) (buffer-bounds buffer)
    (let* ((rope (buffer-text buffer))
           (byte (within-narrowing buffer byte))
           (p (max low (tuatara.text:rope-line-start rope byte)))
           (left (abs n)))
      (if (minusp n)
          (loop while (and (plusp left) (> p low))
                do (setf p (max low (tuatara.text:rope-line-start rope (1- p))))
                   (decf left))
          (loop while (plusp left)
                do (let ((end (tuatara.text:rope-line-end rope p)))
                     (if (< end high)
                         (setf p (1+ end) left (1- left))
                         (return)))))
      (when (and (plusp n) (plusp left))
        (setf p high)
        (when (and (/= p byte) (not (tuatara.text:rope-line-start-p rope p)))
          (decf left)))
      (values p left))))

(defun buffer-line-start (buffer byte)
  "Byte offset of the start of the line containing BYTE."
  (tuatara.text:rope-line-start (buffer-text buffer) byte))

(defun buffer-line-end (buffer byte)
  "Byte offset of the end of the line containing BYTE: the octet that ends it
\(a newline, in a :CRLF buffer the carriage return before one, or a carriage
return alone), or the text end."
  (let* ((rope (buffer-text buffer))
         (end (tuatara.text:rope-line-end rope byte)))
    (if (and (buffer-crlf-p buffer) (tuatara.text:rope-crlf-p rope (1- end)))
        (1- end)
        end)))

(defun buffer-line-text (buffer start)
  "The text of BUFFER's line from START, a line start, to its end
\(BUFFER-LINE-END), its line end left out."
  (buffer-string buffer :start start :end (buffer-line-end buffer start)))

(defun buffer-line-head (buffer position &optional (octets 512))
  "The start of the line of BUFFER that octet POSITION is on, at most OCTETS
of it (512 unless given) as a string, cut before a character the limit
falls in: enough to tell what kind of line it is without reading a line of
a million characters whole."
  (let* ((start (buffer-line-start buffer position))
         (end (buffer-line-end buffer position)))
    (buffer-string buffer :start start
                          :end (if (<= (- end start) octets)
                                   end
                                   (tuatara.text:rope-char-start (buffer-text buffer) (+ start octets))))))

(defun buffer-indexed-p (buffer)
  "True when the line and character counts of BUFFER's text are known: a large
file's are made in the background after it opens."
  (tuatara.text:rope-indexed-p (buffer-text buffer)))

(defun buffer-adopt-text (buffer rope &optional again)
  "Make ROPE, BUFFER's own text with its counts known, the text BUFFER holds: a
version of its own that changes nothing, so point, the mark and undo stay as
they are and the buffer is no more modified than it was. AGAIN, an earlier
version whose text it is once more, has the positions kept in it stand where
they stood there (TUATARA.TEXT:REJOIN-VERSION). Returns the batch."
  (let ((made nil))
    (sb-sys:without-interrupts
      (multiple-value-bind (version batch) (tuatara.text:version-adopt (buffer-version buffer) rope)
        (setf (buffer-version buffer) version made batch)
        (when again (tuatara.text:rejoin-version again version))))
    (tell-of-change buffer made)
    made))

(defgeneric host-wait-for-index (host buffer)
  (:documentation "Have the line counts of BUFFER's text, needed while they are still being made
in the background, known: return once the text is indexed (the editor waits,
showing how far the counting has got), or signal to give up what needed them.
The core's own host counts them there and then.")
  (:method ((host tuatara.runtime:host) buffer)
    (buffer-adopt-text buffer (tuatara.text:index-rope (buffer-text buffer)))))

(defun ensure-indexed (buffer)
  "Make sure the line and character counts of BUFFER's text are known: wait for
the background counting, or count them now (HOST-WAIT-FOR-INDEX)."
  (unless (buffer-indexed-p buffer)
    (host-wait-for-index tuatara.runtime:*host* buffer)
    (unless (buffer-indexed-p buffer)
      (refuse "The lines of ~a are not counted yet" (buffer-name buffer)))))

(defvar *line-scan-limit* (* 64 1024 1024)
  "Octets from its start that a text whose lines are still being counted is
read through for a line (BUFFER-SCAN-LINE), rather than waiting for the count.")

(defun buffer-scan-line (buffer line &key (limit *line-scan-limit*))
  "The start of line LINE (from 0) of BUFFER, the last line when there are
fewer, found by reading the text from its start and counting its lines, the
line numbers not needed; NIL when LINE starts more than LIMIT octets in. For a
text whose lines are still being counted: a line near the start is found at
once. The text is read a block of a megabyte at a time."
  (let* ((rope (buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (last 0) (n 0))
    (block found
      (tuatara.text:map-line-slices (lambda (start &rest others)
                                      (declare (ignore others))
                                      (when (= n line) (return-from found start))
                                      (setf last start)
                                      (incf n))
                                    rope 0 (1+ (min size limit)) 0 0
                                    :crlf (buffer-crlf-p buffer))
      ;; fewer lines than LINE: the last one, when the whole text was read
      (and (<= size limit) last))))

(defun buffer-line-number (buffer byte)
  "0-based line number of byte offset BYTE. While the text's lines are still
being counted in the background, this waits for them (ENSURE-INDEXED)."
  (ensure-indexed buffer)
  (tuatara.text:byte->line (buffer-text buffer) byte))

(defun buffer-line-count (buffer)
  "Number of lines in BUFFER (line ends plus one), waiting as BUFFER-LINE-NUMBER does."
  (ensure-indexed buffer)
  (1+ (tuatara.text:rope-lines (buffer-text buffer))))

(defun buffer-goto-line (buffer line)
  "Byte offset where 0-based LINE starts, clamped to the last line; waits as
BUFFER-LINE-NUMBER does."
  (ensure-indexed buffer)
  (let ((rope (buffer-text buffer)))
    (tuatara.text:line->byte rope (max 0 (min line (tuatara.text:rope-lines rope))))))

(defun buffer-column (buffer byte &key most)
  "Number of characters between the start of BYTE's line and BYTE: from the
counts, or, while they are being made, by reading the line. With MOST, NIL
when the counts are not made and the line starts more than MOST octets
before BYTE, so that no more than that is read."
  (let ((rope (buffer-text buffer)))
    (cond ((tuatara.text:rope-indexed-p rope)
           (- (tuatara.text:byte->char rope byte) (tuatara.text:byte->char rope (buffer-line-start buffer byte))))
          ((null most) (tuatara.text:rope-count-chars rope (buffer-line-start buffer byte) byte))
          ;; a line end just below NEAR still starts the line at NEAR, within MOST
          (t (let* ((near (max 0 (- byte most)))
                    (newline (tuatara.text:rope-find-line-end-backward rope :start (max 0 (1- near)) :end byte)))
               (cond (newline (tuatara.text:rope-count-chars rope (1+ newline) byte))
                     ((zerop near) (tuatara.text:rope-count-chars rope 0 byte))))))))

(defun buffer-column-position (buffer line-start column)
  "The octet COLUMN characters into the line of BUFFER that starts at
LINE-START, counting as BUFFER-COLUMN does (a tab one character, an octet
that is not UTF-8 one), or the line's end (BUFFER-LINE-END) when the line is
shorter; the inverse of BUFFER-COLUMN on that line. Complexity: O(log n) from
the counts, or, while they are being made, O(COLUMN log n) by reading the
line."
  (let ((rope (buffer-text buffer)) (end (buffer-line-end buffer line-start)))
    (if (tuatara.text:rope-indexed-p rope)
        (let ((char (+ (tuatara.text:byte->char rope line-start) column)))
          (if (>= char (tuatara.text:byte->char rope end))
              end
              (tuatara.text:char->byte rope char)))
        (let ((at line-start))
          (loop repeat column
                while (< at end)
                do (setf at (tuatara.text:rope-next-boundary rope at)))
          (min at end)))))

;;; Following edits by lines and columns

(defun rope-line-column (rope byte)
  "The line of ROPE (from 0) BYTE is on and how many characters into it BYTE
is, as two values, counted as BUFFER-COLUMN counts them. ROPE's counts must
be known (ROPE-INDEXED-P). Complexity: O(log n)."
  (values (tuatara.text:byte->line rope byte)
          (- (tuatara.text:byte->char rope byte)
             (tuatara.text:byte->char rope (tuatara.text:rope-line-start rope byte)))))

(defparameter *inserted-octets-read* 4096
  "The most octets an edit puts in that FOLLOW-EDITS reads to count the lines
and columns of; past that they are counted from the text made, as a paste of
a large text is.")

(defun inserted-lines-columns (octets from to next &optional return-before)
  "How many line ends OCTETS from FROM below TO hold, and how many characters
follow the last of them (all of them when there is none), as two values,
counted as the text counts them: a newline ends a line, and so does a
carriage return no newline follows, NEXT being the octet after TO (NIL at
the text's end); characters counted as BUFFER-COLUMN counts them. With
RETURN-BEFORE, a carriage return before FROM is counted first. Complexity:
O(TO - FROM)."
  (declare (type tuatara.text:octets octets) (type fixnum from to))
  (let ((lines 0) (columns 0))
    (declare (type fixnum lines columns))
    (when return-before
      (if (tuatara.text:line-end-octet-p 13 (if (< from to) (aref octets from) next))
          (setf lines 1)
          (setf columns 1)))
    (loop for i of-type fixnum from from below to
          do (cond ((tuatara.text:line-end-octet-p (aref octets i) (if (< (1+ i) to) (aref octets (1+ i)) next))
                    (incf lines) (setf columns 0))
                   ((tuatara.text:octets-char-start-p octets i from to) (incf columns))))
    (values lines columns)))

(defun character-starts-p (rope byte)
  "True when octet BYTE of ROPE starts a character, or is its end: told from
the octet alone unless it may go on one. Complexity: O(log n)."
  (or (= byte (tuatara.text:rope-octet-length rope))
      (not (tuatara.text:continuation-byte-p (tuatara.text:rope-octet rope byte)))
      (tuatara.text:char-boundary-p rope byte)))

(defun whole-character-edit (before after start end new-start new-end back ahead)
  "How far an edit of BEFORE from START below END, which put in what stands in
AFTER from NEW-START below NEW-END, is to be widened for both its ends to lie
between characters in both texts, as two values: octets more before it and
after it. Other than 0 and 0 only where octets that are no whole UTF-8 stand
beside it and join with what it put in, or part. It is widened at most BACK
octets back and AHEAD on, as far as the edit before it and the next or the
ends of the text, where both texts stand alike; NIL when that is not far
enough, as where two edits reach into one character. Complexity: O(log n)."
  (declare (type fixnum start end new-start new-end back ahead))
  (let ((less (loop for k of-type fixnum from 0 to back
                    when (and (character-starts-p before (- start k)) (character-starts-p after (- new-start k)))
                      return k))
        (more (loop for k of-type fixnum from 0 to ahead
                    when (and (character-starts-p before (+ end k)) (character-starts-p after (+ new-end k)))
                      return k)))
    (if (and less more) (values less more) nil)))

(defun edit-between-characters-p (before batch k start end next)
  "True when edit K of BATCH, from START below END of BEFORE, is told without
looking further: the octet after it, NEXT (NIL at the end of the text), and
the first it took away and the first it put in, each begin a character or
are no octet at all. Reads at most one octet of BEFORE, none for an
insertion. Complexity: O(1), or O(log n) for a deletion whose octets the
batch does not keep."
  (flet ((starts-p (octet) (or (null octet) (not (tuatara.text:continuation-byte-p octet)))))
    (and (starts-p next)
         (multiple-value-bind (octets from) (tuatara.text:batch-edit-insert batch k)
           (starts-p (and octets (aref octets from))))
         (or (= start end)
             (multiple-value-bind (octets from) (tuatara.text:batch-edit-deleted batch k)
               (starts-p (if octets (aref octets from) (tuatara.text:rope-octet before start))))))))

(defun lines-columns-between (rope from to)
  "How many line ends ROPE holds from FROM below TO, and how many characters
follow the last of them (all of them when there is none), as two values,
from its counts. Complexity: O(log n)."
  (multiple-value-bind (from-line from-column) (rope-line-column rope from)
    (multiple-value-bind (to-line to-column) (rope-line-column rope to)
      (values (- to-line from-line) (if (> to-line from-line) to-column (- to-column from-column))))))

(defun batch-line-edits (before after batch)
  "The edits of BATCH, which made the rope AFTER from BEFORE, by lines and
columns (FOLLOW-EDITS), as a vector of six fixnums for each edit in the order
of their places; :ALL for a change of the whole text, or when the line counts
of either text are not known. Line ends are the text's own: a newline, or a
carriage return no newline follows. An edit just after a carriage return is
told as taking it away and putting it back first, since what follows it
decides whether it ends its line; one beside octets that make a character
with what it put in, or no longer do, as taking in that character, two such
in one character being told as :ALL. What an edit put in is counted from its
octets when they are few (*INSERTED-OCTETS-READ*), else from AFTER.
Complexity: O(edits log n), and O(k) in the octets put in, k at most
*INSERTED-OCTETS-READ* an edit."
  (if (or (tuatara.text:batch-swap batch)
          (not (tuatara.text:rope-indexed-p before)) (not (tuatara.text:rope-indexed-p after)))
      :all
      (let* ((count (tuatara.text:batch-edit-count batch))
             (edits (make-array (* 6 count) :element-type 'fixnum))
             (before-size (tuatara.text:rope-octet-length before))
             (after-size (tuatara.text:rope-octet-length after))
             ;; the end in BEFORE of the edit before this one, as told
             (told 0))
        (declare (type fixnum told))
        (dotimes (k count edits)
          (let* ((start (tuatara.text:batch-edit-start batch k))
                 (end (tuatara.text:batch-edit-end batch k))
                 (size (tuatara.text:batch-edit-insert-length batch k))
                 (new-start (+ start (tuatara.text:batch-growth-before batch k))))
            (declare (type fixnum start end size new-start))
            (multiple-value-bind (less more)
                (if (edit-between-characters-p before batch k start end
                                               (and (< (+ new-start size) after-size)
                                                    (tuatara.text:rope-octet after (+ new-start size))))
                    (values 0 0)
                    (whole-character-edit before after start end new-start (+ new-start size) (- start told)
                                          (- (if (< (1+ k) count)
                                                 (tuatara.text:batch-edit-start batch (1+ k))
                                                 before-size)
                                             end)))
              ;; one character that two edits both reach into: the whole text
              (unless less (return :all))
              (let* ((widened (or (plusp less) (plusp more)))
                     (start (- start less)) (end (+ end more))
                     (new-start (- new-start less)) (new-end (+ new-start less size more))
                     ;; a carriage return just before, outside the edit before this one, is taken in
                     (return-before (and (plusp start)
                                         (or (zerop k) (< told start))
                                         (= 13 (tuatara.text:rope-octet before (1- start)))))
                     (next (and (< new-end after-size) (tuatara.text:rope-octet after new-end)))
                     (at (* 6 k)))
                (setf told end)
                (multiple-value-bind (first-line first-column)
                    (rope-line-column before (if return-before (1- start) start))
                  (multiple-value-bind (last-line last-column)
                      (if (and (= start end) (not return-before))
                          (values first-line first-column)
                          (rope-line-column before end))
                    (multiple-value-bind (lines columns)
                        (multiple-value-bind (octets from to) (tuatara.text:batch-edit-insert batch k)
                          (cond ((= new-start new-end)
                                 ;; the carriage return taken in alone: a line end, or a character before a newline
                                 (cond ((not return-before) (values 0 0))
                                       ((tuatara.text:line-end-octet-p 13 next) (values 1 0))
                                       (t (values 0 1))))
                                ((and octets (not widened) (<= size *inserted-octets-read*))
                                 (inserted-lines-columns octets from to next return-before))
                                (t (lines-columns-between after (if return-before (1- new-start) new-start) new-end))))
                      (setf (aref edits at) first-line (aref edits (+ at 1)) first-column
                            (aref edits (+ at 2)) last-line (aref edits (+ at 3)) last-column
                            (aref edits (+ at 4)) lines (aref edits (+ at 5)) columns)))))))))))

(defun follow-edits (buffer function)
  "Have FUNCTION called on the editor's thread after each change of BUFFER's
text, typed, undone, redone or made by a command, with BUFFER and the change
by lines and columns: a vector of six fixnums for each edit, in the order of
their places, FIRST-LINE FIRST-COLUMN LAST-LINE LAST-COLUMN, where the text
the edit took away began and ended (just after its last character) in the
text before the change, and LINES COLUMNS, how many line ends the text it put
in holds and how many characters follow the last of them (all of them when it
holds none); lines and columns from 0, a column counted as BUFFER-COLUMN
counts it. In place of the vector, :ALL for the whole text swapped at once,
as reading its file again does, or a splice of more than *LARGE-EDIT-OCTETS*
octets (BUFFER-SPLICE), or a change made while its lines are still being
counted. Edits taken last first leave the places of those before them as
they were. The changes come in the order they were made, each measured
against the text just before it, each once, even when a function called on
a change, FUNCTION too, changes BUFFER again: that change is told after the
ones made before it. When the lines and columns of a change cannot be worked
out, it is told as :ALL and the error said after. When FUNCTION fails, the
change after is told as :ALL, as those after the failure were not told.
Returns what
STOP-FOLLOWING-EDITS takes. Complexity: O(edits log n) a change, and what an
edit puts in read up to *INSERTED-OCTETS-READ* octets (BATCH-LINE-EDITS);
one vector and a few conses made a change."
  (let* ((version (buffer-version buffer))
         (before (buffer-text buffer))
         (telling nil)
         ;; true when telling ended by an error before every change was told: the next is told as :ALL
         (owed nil)
         (follower (lambda (buffer batch)
                     (declare (ignore batch))
                     ;; every change since the last one told, from the text then: a change made inside a change
                     ;; function of an earlier one runs this first, and one made while this tells is told after
                     ;; the others, by the loop
                     (unless telling
                       (setf telling t)
                       (let ((done nil) (failure nil))
                         (unwind-protect
                              (progn
                                (loop
                                  (let ((now (buffer-version buffer)) (after (buffer-text buffer)) (old before))
                                    (when (eq now version) (return))
                                    (let ((batches (tuatara.text:version-batches version now)))
                                      (setf version now before after)
                                      (if (or owed (eq batches :whole))
                                          (progn (setf owed nil) (funcall function buffer :all))
                                          ;; the text before each batch, from the last back, the first's kept
                                          (let ((ropes (list after)))
                                            (loop for batch in (reverse (rest batches))
                                                  do (push (tuatara.text:batch-rope-before batch (first ropes)) ropes))
                                            (push old ropes)
                                            (loop for batch in batches
                                                  for (from to) on ropes
                                                  do (let ((edits (handler-case (batch-line-edits from to batch)
                                                                    ;; told as the whole text, the error said after
                                                                    (error (condition) (setf failure condition) :all))))
                                                       (when (or (eq edits :all) (plusp (length edits)))
                                                         (funcall function buffer edits)))))))))
                                (setf done t))
                           (setf telling nil)
                           (unless done (setf owed t)))
                         (when failure (error failure)))))))
    (push follower (buffer-change-functions buffer))
    follower))

(defun stop-following-edits (buffer follower)
  "Stop calling the function FOLLOW-EDITS gave FOLLOWER for, on BUFFER's
changes."
  (setf (buffer-change-functions buffer) (remove follower (buffer-change-functions buffer))))

;;; Buffer-local variables

(defun buffer-local (buffer name &optional default)
  "The value of buffer-local variable NAME in BUFFER, or DEFAULT when unset.
Tuatara's own states of a buffer are read and set by functions of their own
\(BUFFER-READ-ONLY-P, BUFFER-DIRECTORY); a package keeps its own under symbols
of its own package."
  (multiple-value-bind (value found) (gethash name (buffer-locals buffer))
    (if found value default)))

(defun (setf buffer-local) (value buffer name)
  "Set buffer-local variable NAME in BUFFER to VALUE."
  (setf (gethash name (buffer-locals buffer)) value))

(defun buffer-read-only-p (buffer)
  "True when BUFFER may not be changed by typing or by commands that edit."
  (buffer-local buffer :read-only))

(defun (setf buffer-read-only-p) (value buffer)
  "Make BUFFER read-only when VALUE is true, changeable again when it is NIL."
  (setf (buffer-local buffer :read-only) value))

(defun hex-view-p (buffer)
  "True when BUFFER is shown as a hex dump, where octets are typed over and
never inserted or deleted (HEX-VIEW-REFUSES-P)."
  (and (buffer-local buffer :hex-view) t))

(defun (setf hex-view-p) (value buffer)
  "Show BUFFER as a hex dump when VALUE is true, as text when it is NIL."
  (setf (buffer-local buffer :hex-view) value))

(defmacro with-read-only-lifted ((buffer &key (after nil after-given)) &body body)
  "Run BODY with BUFFER writable for the change it makes, then make BUFFER read
only again as it was before; or, with AFTER, as AFTER (evaluated once BODY is
done or left) says. BUFFER is evaluated once. The change may reach outside
the part of BUFFER shown when it is narrowed, as the editor's own writing
does."
  (let ((place (gensym "BUFFER")) (before (gensym "BEFORE")))
    `(let* ((,place ,buffer) (,before (buffer-read-only-p ,place)) (*narrowing-in-force* nil))
       (declare (ignorable ,before))
       (setf (buffer-read-only-p ,place) nil)
       (unwind-protect (progn ,@body)
         (setf (buffer-read-only-p ,place) ,(if after-given after before))))))

;;; Files

(defun unique-buffer-name (base)
  "BASE, or BASE<2>, BASE<3>... whichever is not in use."
  (tuatara.text:free-numbered-name base #'find-buffer))
