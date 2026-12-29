;;;; lisp/editing/rewrites.lisp --- Text rewritten in the background, piece by piece.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A change across a file of many gigabytes cannot be made edit by edit in
;;;; memory, and should not keep anyone waiting. It runs as a background job
;;;; (REWRITE): the scope is cut into pieces that begin at line starts, and
;;;; workers rewrite each piece into an unnamed file on the same filesystem as
;;;; the buffer's file, one file a worker however many pieces it takes
;;;; (PIECE-FILES). The buffer stays usable meanwhile, edits included. The
;;;; command loop's ticks show the progress and, once every piece is done, swap
;;;; in the new text as one undoable step (BUFFER-SWAP-TEXT). Edits made during
;;;; the job are carried onto its result and win over the change where they
;;;; meet. It is a job like any other (jobs.lisp): killing the buffer or leaving
;;;; the editor while it runs asks first, and C-x J (stop-job) stops it.
;;;;
;;;; A change to each line (START-LINE-JOB) is made here, for the case and
;;;; comment commands, flush-lines, keep-lines and packages; replacements and
;;;; counts by a pattern are made in lisp/search/rewrite.lisp. Where a change
;;;; may run from one piece into the next, the next is done again from where it
;;;; ends once all are done (MEND-SEAMS), as one scan would.

(in-package #:tuatara.defaults)

(defvar *rewrite-threshold* (* 32 1024 1024)
  "Octets of scope from which a replacement or count runs in the background
instead of in memory, so that it never holds the editor up.")

(defun large-for-here-p (start end)
  "True when the text from START below END is more octets than
*REWRITE-THRESHOLD*: work on it goes to the background."
  (> (abs (- end start)) *rewrite-threshold*))

(defun too-large-here-p (start end what &optional (limit *rewrite-threshold*))
  "True, saying so, when the text from START below END is more octets than
LIMIT (*REWRITE-THRESHOLD* unless given): more than WHAT (a phrase such as
\"Indenting\") is done on at once, on the editor's thread, without holding
it up."
  (when (> (abs (- end start)) limit)
    (message "~a works on at most ~a at once, and this is ~a: it was not done"
             what (octets-words limit) (octets-words (abs (- end start))))
    t))

(defvar *rewrite-piece* (* 64 1024 1024)
  "Octets of the scope a worker rewrites at a time; each piece ends at a line start.")

(defvar *rewrite-checkpoint* (* 256 1024)
  "Octets between the places a piece notes how far its input and output have
got, so that a position is mapped onto the result by rescanning at most this
much.")

(defvar *rewrite-piece-hook* nil
  "A function each worker calls before its piece, or NIL. Tests use it to keep a
job running long enough to act while it runs.")

;;; Pieces and jobs

(define-record (rewrite-piece (:constructor make-rewrite-piece (start end &aux (done start)))
                              (:copier nil))
  "A stretch of a job's scope from START below END, beginning at a line start,
or where a match of the pieces before ends (MEND-SEAMS). DONE is how far its
worker has got. REACH is where the last match its worker passed over ends, -1
before one. TALLIES is what it counted (TALLY).
MATCHES and LINES are how many matches it replaced and on how many lines. LENGTH
is the octets it wrote. WRITER is the writer of its worker's unnamed file
\(PIECE-WRITER), and FROM is where in that file its output begins, until the job
maps it as ROPE. CHECKPOINTS are pairs of the input offset and the output
offset within the piece, noted along the way."
  (start 0 :type fixnum
         :documentation "Where PIECE starts in the scope of its job, a line start or where a match of the pieces
before ends.")
  (end 0 :type fixnum :documentation "Where PIECE ends in the scope of its job, the start of the piece after.")
  (done 0 :type fixnum :documentation "How far the worker of PIECE has got.")
  (reach -1 :type fixnum :documentation "Where the last match the worker of PIECE passed over ends, -1 before one.")
  (tallies '() :documentation "What PIECE counted, as TALLY records.")
  (counted '() :documentation "What TALLY-WITH-PIECE counted in PIECE while it is being done, as TALLIES.")
  (matches 0 :type fixnum :documentation "How many matches PIECE replaced.")
  (lines 0 :type fixnum :documentation "On how many lines PIECE replaced matches.")
  (length 0 :type fixnum :documentation "How many octets PIECE wrote.")
  (writer nil :documentation "The writer of the worker of PIECE for its unnamed file, NIL when it has none.")
  (from 0 :type fixnum :documentation "Where in that file the output of PIECE begins.")
  (untold nil :documentation "Where a record that could not be told begins in the scope of the job of PIECE, one
for a job given whole records: the output of PIECE ends there. NIL when all were.")
  (rope nil :documentation "The rope of the output of PIECE once the job maps it, NIL before.")
  (checkpoints (make-array 48 :element-type 'fixnum :adjustable t :fill-pointer 0)
               :documentation "Pairs of the input offset and the output offset within PIECE, noted along the
way."))

(define-record (rewrite (:include tuatara.runtime:job) (:constructor nil) (:copier nil))
  "Work running in the background over BUFFER, a job (TUATARA.RUNTIME:JOB), that
writes the text of its scope again piece by piece, or only reads it. Each kind
of work is a type of its own, which does a piece its own way (WRITE-PIECE): a
replacement or count (MATCH-REWRITE), a change to each line (LINE-REWRITE), a
rectangle's rows, a split's search. BASE is the version it reads and ROPE its
text; LOW and HIGH bound the scope and WORDS name it. MAPPER finds the changes
in a piece (a match left as it is told as passed over, PASS-OVER), and EXPAND
gives a change's octets from what MAPPER gives as its text and groups.
COUNT-ONLY is true for work that writes nothing (the n flag, a search). PIECES
are rewritten by the pool's workers under the job's thread. TRACKER holds the
edits made to the buffer since BASE (DIRTY records, or :ALL), noted by
TRACKER-FUNCTION; RESULT is the text rewritten, once done; DIRECTORY is where
the unnamed files go, FILES those files, one a worker (PIECE-FILES). CHECKPOINT
and HOOK are *REWRITE-CHECKPOINT* and *REWRITE-PIECE-HOOK* as the job began,
since the workers run on other threads. COUNTING, once every piece is written,
is the cons INDEX-ROPE reports on as it counts the lines of the text written:
the octets counted and the octets to count.

DOING, for work other than a replacement, names it in the list of jobs and in
questions (Cutting); WHAT, when not NIL, says in full what the job does, for the
list of jobs; VERB, what it does as a verb, for when it fails (Could not VERB),
and LEAVES what stopping it leaves (Stopped: LEAVES), when not the
replacement's. REPORT, a function of the job, how it ended (:DONE, :NONE,
:STOPPED or :FAILED), the changes made, the seconds taken and the changes kept
as edited meanwhile, says so. For a count, done, it says what to say in place of
the count, or NIL.

STANDING, for a job that does the rest of a change begun in sight or by
answering, says what of it stands whatever becomes of the job: 3 replaced in
sight. Stopped, failed or not taken in, the job says it, and why the rest was
left (STOPPED-HALFWAY-WORDS).

JOINS, when not NIL, is the buffer's undo stack as a change made before the job
left it (the typing at a split's places in sight): the job's change joins that
one for undo. SINCE is the buffer's undo stack as the job began (JOINS when
given): its change stands there in the undo history, before the changes made
meanwhile (TUATARA.BUFFER:BUFFER-TAKE-IN-JOB-RESULT). With ENDS, for a job
over records that may hold line breaks, a record edited meanwhile stays whole
\(EDITED-RECORDS). With GOES-ON too, the job is given each record whole
\(MAP-PIECE-RECORDS). Unless SESSION, for a job
that writes out of sight what typing at places in sight still goes on writing (a
split's, a block's rows), its change joins that typing on top, one change for
undo with it. GOAL, when not NIL, a function of the buffer with the job's text
taken in, gives where point goes then, as the same work done at once leaves it;
only when point is still at POINT, where it was when the job began, and nothing
was edited meanwhile."
  (base nil :documentation "The version of the text JOB reads.")
  (rope nil :documentation "The text of the version JOB reads.")
  (low 0 :documentation "Where the scope of JOB starts.")
  (high 0 :documentation "Where the scope of JOB ends.")
  (words nil :documentation "The words naming the scope of JOB.")
  (what nil :documentation "What JOB does said in full for the list of jobs, NIL for a replacement.")
  (verb nil :documentation "What JOB does as a verb, for when it fails, NIL for a replacement.")
  (leaves nil :documentation "What stopping JOB leaves, NIL for a replacement.")
  (doing nil
         :documentation "What JOB does when it is not a replacement, named in the list of jobs and in questions, NIL
otherwise.")
  (report nil
          :documentation "A function of JOB saying how it ended (:DONE, :NONE, :STOPPED or :FAILED), the changes made,
the seconds taken and the changes kept as edited meanwhile; NIL when none.")
  (standing nil
            :documentation "What of the change JOB does the rest of stands already, in words, NIL when nothing does.")
  (mapper nil :documentation "The function of JOB that finds the changes in a piece, NIL for work that writes nothing.")
  (expand #'given-octets :documentation "The function of JOB that gives the octets of a change.")
  (count-only nil :documentation "True when JOB writes nothing: it only counts matches (the n flag), or finds them.")
  (cut-short (list nil)
             :documentation "A cons whose car turns true when a match longer than JOB looks for may be missed
\(TUATARA.SYNTAX:*SCAN-CUT-SHORT*).")
  (joins nil
         :documentation "The undo stack of the buffer as a change made before JOB left it, which the change of JOB
joins for undo; NIL when none.")
  (since nil :documentation "The undo stack of the buffer as JOB began, where its change stands in the undo history.")
  (session nil
           :documentation "True for a job that writes out of sight what typing at places in sight still goes on
writing, so that its change joins that typing.")
  (goal nil
        :documentation "A function of the buffer with the text of JOB taken in, giving where point goes then, NIL when
none.")
  (point nil :documentation "Where point was in the buffer when JOB began.")
  (pieces #() :documentation "The pieces of the scope of JOB, a vector, rewritten by the workers of the pool.")
  (counting nil
            :documentation "Once every piece of JOB is written, the cons of octets counted and octets to count of the
lines of the text written.")
  (tracker '() :documentation "The edits made to the buffer since JOB read it, as DIRTY records, or :ALL.")
  (tracker-function nil :documentation "The function that notes the edits made to the buffer for JOB.")
  (ends nil
        :documentation "For a job over records that may hold line breaks, how they end (RECORD-ENDS): a record edited
meanwhile stays whole; NIL otherwise.")
  (goes-on nil
           :documentation "With ENDS, for a job given whole records and not their lines, how it tells a record that
goes on past a line (RECORD-GOES-ON); NIL otherwise.")
  (edited nil
          :documentation "With ENDS, the edits in TRACKER and the text of the buffer after them, a cons put there as
one, for the job's thread to read.")
  (told-to nil
           :documentation "With ENDS, where the first record begins that is not told, the scope of JOB ending before
it (RECORDS-TOLD); NIL when it holds none.")
  (record-starts (make-hash-table)
                 :documentation "With ENDS, where the record holding an edit begins in the text the job read, by where
the edit's line does.")
  (result nil :documentation "The text rewritten by JOB once it is done, NIL before.")
  (directory nil :documentation "The directory JOB puts its unnamed files in.")
  (files nil :documentation "The PIECE-FILES of the unnamed files JOB writes its pieces to, NIL when it has none.")
  (out-starts-cache nil
                    :documentation "The vector of where the output of each piece of JOB starts in the rewritten text,
NIL until worked out.")
  (regions-memo nil
                :documentation "What REWRITE-REGIONS has worked out for JOB, NIL before: a cons of two EQUAL hash
tables, the stretches edited meanwhile widened, by stretch, and the offsets
mapped, by offset and bias.")
  (stretches nil
             :documentation "The replaced matches of JOB between two of its checkpoints, each walked once and kept
for REWRITE-MAP and REWRITE-UNMAP (MATCHES-BETWEEN-CHECKPOINTS), NIL until one
is asked for.")
  (checkpoint (* 256 1024) :documentation "The value of *REWRITE-CHECKPOINT* as JOB began.")
  (hook nil :documentation "The value of *REWRITE-PIECE-HOOK* as JOB began."))

(define-record (line-rewrite (:include rewrite) (:constructor %make-line-rewrite) (:copier nil))
  "A REWRITE that changes its scope a line at a time (START-LINE-JOB): PER-LINE
says what each line becomes, its lines ending in carriage return and line feed
when CRLF. PREPARE, when not NIL, a function of the job, runs on the job's
thread before the pieces are rewritten, to learn what their rewriting needs to
know of the whole scope. ASK, when not NIL, is called once the job has ended and
before anything is changed (CHANGE-LINES-FITTING); such a job is taken in only
between commands, but while the command that began it waits for it (AWAITED)."
  (per-line nil :documentation "The function of JOB saying what a line becomes, as START-LINE-JOB takes it.")
  (crlf nil :documentation "True when the lines JOB changes end in a carriage return and a line feed.")
  (prepare nil :documentation "A function of JOB run on its thread before the pieces are rewritten, NIL when none.")
  (ask nil :documentation "The function asked whether the change JOB worked out is to be made, as
CHANGE-LINES-FITTING takes it, or NIL.")
  (awaited nil :documentation "True while the command that began JOB waits for it to end."))

(defun given-octets (text groups)
  "Return GROUPS, TEXT ignored: the octets of a change made by a job whose
mapper gives them in place of a match's groups (REWRITE-EXPAND)."
  (declare (ignore text))
  groups)

(defgeneric write-piece (job piece)
  (:documentation "Do PIECE of JOB, a REWRITE, on this thread: write its text
again into this worker's unnamed file (START-PIECE), or for work that writes
nothing only look at it, noting how far it has got and, once done, what it did
\(FINISH-PIECE). By standard the changes MAPPER finds are made as the text is
copied; a kind of work may do the same faster in its own way."))

(defgeneric prepare-pieces (job)
  (:documentation "What JOB, a REWRITE, does on its own thread before its
pieces are written: by standard nothing.")
  (:method ((job rewrite))
    "A replacement or count does nothing before its pieces are written."
    nil)
  (:method ((job line-rewrite))
    "A job over lines runs its PREPARE function first, when it has one."
    (when (line-rewrite-prepare job) (funcall (line-rewrite-prepare job) job))))

(setf (documentation 'make-rewrite-piece 'function) "Return a piece of a rewrite from START below END.")

(defun rewrite-totals (job)
  "How many matches JOB's pieces found and on how many lines, two values."
  (loop for p across (rewrite-pieces job)
        sum (rewrite-piece-matches p) into matches
        sum (rewrite-piece-lines p) into lines
        finally (return (values matches lines))))

(defun rewrite-progress (job)
  "How much of JOB's scope, its pieces, is done, from 0 to 100."
  (let ((size (loop for p across (rewrite-pieces job) sum (- (rewrite-piece-end p) (rewrite-piece-start p)))))
    (if (<= size 0)
        100
        (min 100 (floor (* 100 (loop for p across (rewrite-pieces job)
                                     sum (- (rewrite-piece-done p) (rewrite-piece-start p))))
                        size)))))

(defvar *piece* nil
  "The piece of a job (REWRITE-PIECE) the worker on this thread is doing, or NIL.")

(defun tally (counter)
  "Add one to the car of COUNTER, a count a job's pieces keep together, and
return it: noted in the piece this thread is doing, so that the piece done
again (MEND-SEAMS) takes its count back first."
  (when *piece*
    (let ((cell (assoc counter (rewrite-piece-tallies *piece*) :test #'eq)))
      (if cell (incf (cdr cell)) (push (cons counter 1) (rewrite-piece-tallies *piece*)))))
  (sb-ext:atomic-incf (car counter) 1)
  (car counter))

(defun begin-at-record (job piece)
  "Have PIECE of JOB, a job given whole records (GOES-ON), begin where a record
most likely does: after the one its first line is of, unless that begins there
\(RECORD-AROUND). MEND-SEAMS does the piece again where the records before it end
elsewhere."
  (let ((start (rewrite-piece-start piece)))
    (when (> start (rewrite-low job))
      (multiple-value-bind (record after) (record-around (rewrite-rope job) start (rewrite-goes-on job))
        (when (< record start)
          (setf (rewrite-piece-start piece) (min (rewrite-high job) after)
                (rewrite-piece-done piece) (rewrite-piece-start piece)))))))

(defun tally-with-piece (counter)
  "Add one to the car of COUNTER as TALLY does, but only once the piece this
thread is doing is done (RUN-PIECE), in one go: for a count made at every line,
which threads adding to one place at each would hold up. At once outside a
piece."
  (if *piece*
      (let ((cell (assoc counter (rewrite-piece-counted *piece*) :test #'eq)))
        (if cell
            (setf (cdr cell) (the fixnum (1+ (the fixnum (cdr cell)))))
            (push (cons counter 1) (rewrite-piece-counted *piece*))))
      (sb-ext:atomic-incf (car counter))))

(defun counting-once-done (work)
  "Call WORK, a function of none doing at once what a job would do in pieces, and
return what it gives: what it counts (TALLY-WITH-PIECE) is counted once it is
done, and not at all when it gives NIL, as stopped or to be begun anew."
  (let* ((*piece* (make-rewrite-piece 0 0)) (result (funcall work)))
    (when result
      (loop for (counter . n) in (rewrite-piece-counted *piece*) do (sb-ext:atomic-incf (car counter) n)))
    result))

(defun run-piece (job piece)
  "Do PIECE of JOB on this thread (WRITE-PIECE), what it counted noted in it
\(TALLY, TALLY-WITH-PIECE)."
  (let ((*piece* piece))
    (setf (rewrite-piece-counted piece) '())
    (write-piece job piece)
    (loop for cell in (shiftf (rewrite-piece-counted piece) '())
          do (sb-ext:atomic-incf (car (car cell)) (cdr cell))
             (push cell (rewrite-piece-tallies piece)))))

(defun pass-over (function s e)
  "Tell FUNCTION, called by a job's mapper (REWRITE), that a match from S below
E was passed over and left as it is: a scan goes on past it all the same."
  (funcall function s e :passed nil))

(defun replacement-length (replacement)
  "The octets REPLACEMENT, as an expander gives it, takes: a vector's length,
or the length a (LENGTH . WRITER) replacement says it writes."
  (if (consp replacement) (car replacement) (length replacement)))

(define-record (piece-files (:constructor make-piece-files (directory &optional (held 1048576))) (:copier nil))
  "The unnamed files in DIRECTORY that the pieces of a job on disk are written
to: one to each thread that writes a piece, opened as it first does
\(PIECE-WRITER), WRITERS pairing each thread with its writer, each holding HELD
octets before it writes them. A job holds as
many open files as it has workers, however many pieces it has: a file of
gigabytes cut into pieces of a few megabytes would soon pass the thousand or
so files a process may have open."
  (writers (list '()) :documentation "A cons whose car pairs each thread that writes a piece with its writer
\(THREAD-OWN).")
  (directory nil :documentation "The directory the unnamed files of FILES are in.")
  (held 1048576 :documentation "How many octets each writer of FILES holds before it writes them."))

(defun octets-at-a-time (size)
  "How many octets a job reads or holds at a time for a stretch of SIZE octets:
a megabyte, or as many as the stretch has when that is less (4 KB at least),
so that a small job makes no megabytes of garbage."
  (max 4096 (min 1048576 size)))

(defun piece-writer (files)
  "The writer of this thread's file among FILES', the file opened the first time."
  (thread-own (piece-files-writers files)
              (lambda () (tuatara.io:make-writer (tuatara.io:open-scratch-file (piece-files-directory files))
                                                 (piece-files-held files)))))

(defun discard-piece-files (files)
  "Close every file of FILES, what was written to them let go."
  (loop for (nil . writer) in (shiftf (car (piece-files-writers files)) '())
        do (ignoring-errors-reported ("closing a file of rewritten text")
             (sb-posix:close (tuatara.io:writer-fd writer)))))

(defun piece-files-ropes (files outputs)
  "A rope for each of OUTPUTS, lists beginning (WRITER START END): the octets
from START below END of the file WRITER, one of FILES', wrote. Each file is
written out and mapped once, the mapping holding it open from then on, and
leaves FILES."
  (let ((mappings '()))
    (loop while (car (piece-files-writers files))
          do (let* ((writer (cdr (first (car (piece-files-writers files)))))
                    (fd (progn (tuatara.io:writer-flush writer) (tuatara.io:writer-fd writer)))
                    (length (tuatara.io:writer-length writer)))
               (push (cons writer (unless (zerop length) (tuatara.text:map-fd fd length "rewritten text"))) mappings)
               (when (zerop length) (sb-posix:close fd))
               (pop (car (piece-files-writers files)))))
    (loop for (writer start end) in outputs
          collect (if (< start end)
                      (tuatara.text:mapping-rope (cdr (assoc writer mappings)) start end)
                      (tuatara.text:make-rope)))))

(defun rewrite-pieces-for (rope low high)
  "The pieces of [LOW, HIGH) in ROPE, each about *REWRITE-PIECE* octets and
ending at a line start, as a simple-vector. A match running past a piece's end
is mended once they are done (MEND-SEAMS)."
  (map 'simple-vector (lambda (piece) (apply #'make-rewrite-piece piece))
       (tuatara.text:rope-line-pieces rope low high *rewrite-piece*)))

;;; The workers

(defun start-piece (job piece &optional (output t))
  "Begin PIECE of JOB on a worker: call the job's hook, then, unless OUTPUT is
NIL, return the writer of this worker's file (PIECE-WRITER), noting in PIECE
where its output begins there."
  (when (rewrite-hook job) (funcall (rewrite-hook job)))
  (when output
    (let ((writer (piece-writer (rewrite-files job))))
      (setf (rewrite-piece-writer piece) writer
            (rewrite-piece-from piece) (tuatara.io:writer-length writer))
      writer)))

(defun piece-written (piece writer)
  "How many octets PIECE has written through WRITER so far."
  (- (tuatara.io:writer-length writer) (rewrite-piece-from piece)))

(defun piece-checkpoint (piece in out)
  "Note in PIECE that its input up to IN came out as OUT octets of its output."
  (let ((checkpoints (rewrite-piece-checkpoints piece)))
    (vector-push-extend in checkpoints)
    (vector-push-extend out checkpoints)))

(defun finish-piece (piece writer changes lines)
  "End PIECE, CHANGES made on LINES lines: note the octets it wrote through
WRITER (none for a count) and that the whole piece is done."
  (setf (rewrite-piece-matches piece) changes
        (rewrite-piece-lines piece) lines
        (rewrite-piece-length piece) (if writer (piece-written piece writer) 0)
        (rewrite-piece-done piece) (rewrite-piece-end piece)))

(defun write-text (writer rope from to block block-start block-end)
  "Write ROPE's text from FROM below TO through WRITER: from BLOCK, which holds
ROPE's text from BLOCK-START below BLOCK-END, when all of it is there."
  (declare (type fixnum from to block-start block-end))
  (if (and (>= from block-start) (<= to block-end))
      (tuatara.io:writer-octets writer block (- from block-start) (- to block-start))
      (tuatara.io:writer-rope writer rope from to)))

(defmethod write-piece ((job rewrite) piece)
  "Rewrite PIECE of JOB into an unnamed file: the text as it is, with the
matches that count replaced; or, for a count, only count them. The text
between matches is copied from a megabyte of it read at a time, and the
output written a megabyte at a time, or the piece's size when that is less
\(OCTETS-AT-A-TIME)."
  (let* ((rope (rewrite-rope job))
         (total (tuatara.text:rope-octet-length rope))
         (start (rewrite-piece-start piece)) (end (rewrite-piece-end piece))
         (count-only (rewrite-count-only job))
         (expand (rewrite-expand job))
         (cancel (rewrite-cancel job))
         (writer (start-piece job piece (not count-only)))
         ;; the text read, a megabyte at a time, or the piece when it is less
         (window (tuatara.text:make-octets (octets-at-a-time (- end start)))) (window-start 0) (window-end 0)
         (pos start) (reach -1) (line-end -1)
         (interval (rewrite-checkpoint job))
         (next-checkpoint (+ start interval))
         (matches 0) (lines 0))
    (declare (type fixnum total pos reach line-end next-checkpoint matches lines window-start window-end)
             (type (simple-array (unsigned-byte 8) (*)) window))
    (flet ((copy-to (to)
             (declare (type fixnum to))
             (loop while (< pos to)
                   do (unless (and (<= window-start pos) (< pos window-end))
                        (setf window-start pos
                              window-end (min total (+ pos (length window))))
                        (tuatara.text:rope-copy-into rope window-start window-end window))
                      (let ((stop (min to window-end)))
                        (tuatara.io:writer-octets writer window (- pos window-start) (- stop window-start))
                        (setf pos stop)))))
      (funcall (rewrite-mapper job)
               (lambda (s e m g)
                 (declare (type fixnum s e))
                 (setf reach (max reach e))
                 (when (and (not count-only) (>= s next-checkpoint))
                   ;; before the match: every match after a checkpoint then starts within INTERVAL of it, so
                   ;; that a walk from one reads no further (MATCHES-BETWEEN-CHECKPOINTS), however far apart
                   ;; the matches are; and a walk from a checkpoint finds again an empty match starting there
                   (piece-checkpoint piece s (+ (piece-written piece writer) (- s pos)))
                   (setf next-checkpoint (+ s interval)))
                 (unless (eq m :passed)
                   (unless count-only
                     (copy-to s)
                     (let ((r (funcall expand m g)))
                       (if (consp r)
                           (funcall (the function (cdr r)) writer)
                           (tuatara.io:writer-octets writer r)))
                     (setf pos e))
                   (incf matches)
                   (when (> s line-end)
                     (incf lines)
                     ;; the line's end from the text read when it holds it, else looked up
                     (setf line-end (let ((hit (and (<= window-start s) (< s window-end)
                                                    (tuatara.text:octets-line-end-position
                                                     window (- s window-start) (- window-end window-start) nil))))
                                      (if hit (+ window-start hit) (tuatara.text:rope-line-end rope s))))))
                 (setf (rewrite-piece-done piece) e)
                 (when (and (not count-only) (>= e next-checkpoint))
                   ;; the chain goes on from E; what lies between POS and E is copied as it is
                   (piece-checkpoint piece e (+ (piece-written piece writer) (- e pos)))
                   (setf next-checkpoint (+ e interval)))
                 nil)
               start end (lambda () (car cancel)))
      (unless (car cancel)
        ;; up to where the last match passed over ends, when it runs past the piece's end
        (unless count-only (copy-to (max end reach)))
        (setf (rewrite-piece-reach piece) reach)
        (finish-piece piece writer matches lines)))))

(defun mend-seams (job)
  "Join JOB's pieces, done in parallel, so that what they found and wrote is
what one scan of its scope would make (TUATARA.SYNTAX:JOIN-PIECES). A piece
that a match of the pieces before runs into is done again, on this thread,
from where that match ends, what it counted taken back first (TALLY), and
each piece then ends where the next begins. A pattern whose matches keep
within a line never needs it, the pieces beginning at line starts. For a job
given whole records (GOES-ON) a piece is done again when it did not begin where
the last record before it ends; after a record that is not told, none is done."
  (let ((pieces (rewrite-pieces job)) (records (rewrite-goes-on job)))
    (tuatara.syntax:join-pieces
     ;; where the records before a piece end is told for every piece after the first
     (length pieces) (if records (constantly -1) (lambda (k) (rewrite-piece-start (aref pieces k))))
     (lambda (k from)
       (let ((piece (aref pieces k)))
         (when (and from (not (and records (= from (rewrite-piece-start piece)))) (not (car (rewrite-cancel job))))
           (setf (rewrite-piece-start piece) from (rewrite-piece-end piece) (max from (rewrite-piece-end piece))
                 (rewrite-piece-done piece) from
                 (rewrite-piece-reach piece) -1 (rewrite-piece-writer piece) nil
                 (rewrite-piece-untold piece) nil
                 (fill-pointer (rewrite-piece-checkpoints piece)) 0)
           (loop for (counter . n) in (shiftf (rewrite-piece-tallies piece) '())
                 do (sb-ext:atomic-decf (car counter) n))
           (run-piece job piece))
         (and (>= (rewrite-piece-reach piece) 0) (rewrite-piece-reach piece)))))
    (loop for k from 1 below (length pieces)
          do (setf (rewrite-piece-end (aref pieces (1- k))) (rewrite-piece-start (aref pieces k))))))

(defun rewrite-run (job)
  "What JOB's thread does (TUATARA.RUNTIME:START-JOB-THREAD): rewrite the
pieces on the pool, then build the text rewritten over their files and count
its lines, on all but two cores at once, the count's progress in COUNTING, and
where the stretches edited so far, and all from a record that is not told on,
stand in it (REWRITE-REGIONS); or note that it stopped. The editor is woken as
the count begins. However it ends, the files not mapped by then are closed."
  (unwind-protect
       (let ((tuatara.syntax:*scan-cut-short* (rewrite-cut-short job)) (pieces #()))
         (prepare-pieces job)
         (setf pieces (rewrite-pieces job)
               (rewrite-files job) (make-piece-files (rewrite-directory job)
                                                     (octets-at-a-time (- (rewrite-high job) (rewrite-low job)))))
         (when (and (plusp (length pieces)) (not (car (rewrite-cancel job))))
           (tuatara.runtime:run-tasks
            (map 'simple-vector
                 (lambda (piece)
                   (lambda ()
                     (when (rewrite-goes-on job) (begin-at-record job piece))
                     (run-piece job piece)))
                 pieces)
            :parallelism (max 1 (- (tuatara.runtime:cpu-count) 2)))
           (mend-seams job))
         (cond ((car (rewrite-cancel job)) (tuatara.runtime:publish (rewrite-status job) :stopped))
               ((rewrite-count-only job) (tuatara.runtime:publish (rewrite-status job) :done))
               (t (let* ((ropes (piece-files-ropes (rewrite-files job)
                                                   (loop for piece across pieces
                                                         collect (list (rewrite-piece-writer piece)
                                                                       (rewrite-piece-from piece)
                                                                       (+ (rewrite-piece-from piece)
                                                                          (rewrite-piece-length piece))))))
                         (written (apply #'tuatara.text:splice-rope (rewrite-rope job) (rewrite-low job)
                                         (rewrite-high job) ropes))
                         (counting (cons 0 0)))
                    (loop for piece across pieces for rope in ropes do (setf (rewrite-piece-rope piece) rope))
                    (setf (rewrite-counting job) counting)
                    (when (rewrite-wake job) (funcall (rewrite-wake job)))
                    (let ((counted (tuatara.text:index-rope written :progress counting :cancel (rewrite-cancel job)))
                          (dirties (rewrite-tracker job)))
                      (cond (counted
                             ;; where the stretches edited so far stand, worked out here: the editor works out only
                             ;; those edited from now on
                             (cond ((rewrite-ends job)
                                    (let ((edited (rewrite-edited job)))
                                      (when (or (consp (car edited))
                                                (and (null (car edited)) (rewrite-untold job)))
                                        (rewrite-regions job (edited-records job (car edited)
                                                                             (or (cdr edited) (rewrite-rope job)))))))
                                   ((consp dirties) (rewrite-regions job dirties)))
                             (setf (rewrite-result job) counted)
                             (tuatara.runtime:publish (rewrite-status job) :done))
                            (t (tuatara.runtime:publish (rewrite-status job) :stopped))))))))
    (when (rewrite-files job) (discard-piece-files (rewrite-files job)))))

(defun rewrite-untold (job)
  "Where a record that JOB could not tell begins in the text it read, nothing
from there on changed (RECORDS-TOLD, MAP-PIECE-RECORDS), or NIL: known once its
pieces are done (MEND-SEAMS)."
  (or (some #'rewrite-piece-untold (rewrite-pieces job)) (rewrite-told-to job)))

(defun tell-records (job from to goes-on known)
  "Have the scope of JOB, given the lines from FROM below TO of the text it
reads, be the whole records those lines are of (RECORDS-TOLD), its pieces cut
anew, on its own thread before they are done. GOES-ON is as MAP-PIECE-RECORDS
takes it. The car of KNOWN becomes what tells its ENDS a record's start before a
line; for a job given whole records, where a piece noted one too, once its
pieces are done."
  (let ((whole (rewrite-goes-on job)))
    (multiple-value-bind (low high untold starts)
        (records-told (rewrite-rope job) from to (line-rewrite-crlf job) goes-on
                      :marked (null whole) :halt (lambda () (car (rewrite-cancel job))))
      (when low
        (setf (rewrite-pieces job) (rewrite-pieces-for (rewrite-rope job) low high)
              (rewrite-low job) low
              (rewrite-high job) high
              (rewrite-told-to job) untold
              (car known) (if whole
                              (lambda (line)
                                (if (and (> line low) (plusp (length (rewrite-pieces job))))
                                    (max low (values (checkpoint-before
                                                      (aref (rewrite-pieces job) (piece-index-at job line)) line)))
                                    (funcall starts line)))
                              starts))))))

;;; Mapping offsets between the text read and the text written

(defun rewrite-delta (job)
  "How much longer the rewritten scope is than the scope read."
  (- (loop for p across (rewrite-pieces job) sum (rewrite-piece-length p))
     (- (rewrite-high job) (rewrite-low job))))

(defun rewrite-out-starts (job)
  "For each piece, where its output starts in the rewritten text (cached)."
  (or (rewrite-out-starts-cache job)
      (setf (rewrite-out-starts-cache job)
            (let ((at (rewrite-low job)))
              (map 'simple-vector (lambda (p) (prog1 at (incf at (rewrite-piece-length p)))) (rewrite-pieces job))))))

(defun piece-index-at (job base)
  "The index of the piece of JOB holding base offset BASE (its start at or before it)."
  (let ((pieces (rewrite-pieces job)))
    (max 0 (1- (tuatara.runtime:bisect (mid 0 (length pieces)) (<= (rewrite-piece-start (aref pieces mid)) base))))))

(defun piece-index-at-output (job out)
  "The index of the piece of JOB whose output holds rewritten offset OUT, its
start before OUT: an offset where one piece's output ends and the next's
begins is the first's, which may end with an empty replacement there, as a
checkpoint at an offset is not taken (CHECKPOINT-BEFORE)."
  (let ((starts (rewrite-out-starts job)))
    (max 0 (1- (tuatara.runtime:bisect (mid 0 (length (rewrite-pieces job))) (< (aref starts mid) out))))))

(defun checkpoint-before (piece offset &key output)
  "Three values from PIECE's checkpoints: the input offset and the output
offset within the piece of the last checkpoint before OFFSET, an input
offset, or with OUTPUT true an output offset, and that checkpoint's index;
the piece's own start and -1 when there is none. A
checkpoint at OFFSET itself is not taken: one may lie just after an empty match
or replacement there, which a walk from it would not see."
  (let* ((cps (rewrite-piece-checkpoints piece))
         (n (floor (length cps) 2))
         (key (if output 1 0))
         (lo (1- (tuatara.runtime:bisect (mid 0 n) (< (aref cps (+ key (* 2 mid))) offset)))))
    (if (< lo 0)
        (values (rewrite-piece-start piece) 0 -1)
        (values (aref cps (* 2 lo)) (aref cps (+ 1 (* 2 lo))) lo))))

(defun rewrite-walk (job index in out function &optional below)
  "Call FUNCTION with (S E OS OE) for each match JOB replaced, in order, from
base offset IN in piece INDEX, whose output is at rewritten offset OUT there,
through the later pieces: S and E in the text read, OS and OE in the text
written. Stops when FUNCTION returns true.
With BELOW, the job's mapper is asked only for what it finds from IN below
that offset, in piece INDEX alone, so that the walk reads no further. What the
mapper counts is not counted again (*READING-AGAIN*)."
  (let ((pieces (rewrite-pieces job)) (starts (rewrite-out-starts job))
        (expand (rewrite-expand job))
        (*reading-again* t))
    (loop for i from index below (if below (1+ index) (length pieces))
          do (let* ((piece (aref pieces i))
                    (in (if (= i index) in (rewrite-piece-start piece)))
                    (out (if (= i index) out (aref starts i))))
               (funcall (rewrite-mapper job)
                        (lambda (s e m g)
                          (unless (eq m :passed)
                            (let* ((os (+ out (- s in)))
                                   (oe (+ os (replacement-length (funcall expand m g)))))
                              (when (funcall function s e os oe) (return-from rewrite-walk t))
                              (setf in e out oe)))
                          nil)
                        in (if below (min below (rewrite-piece-end piece)) (rewrite-piece-end piece)) nil)))
    nil))

(defun rewrite-sweep (job count start-at visit)
  "Walk JOB's replaced matches once for COUNT items in the order of their
offsets in the text read, START-AT a function giving item K's, each within
the scope: from the checkpoint before the first item still open, on
until VISIT has closed every one. VISIT is called with (K S E OS OE IN OUT)
for each match from S below E in the text read, OS below OE in the text
written, IN and OUT where the last match passed over ends in either text; it
returns true when the match closes item K, the next item then being shown the
same match, or NIL to pass the match over. Past the last match S is NIL. A
walk begins again at a later checkpoint when the next item open lies past
one, so items close together share one walk and each costs at most the text
between two checkpoints."
  (let ((k 0) (pieces (rewrite-pieces job)) (starts (rewrite-out-starts job)))
    (flet ((checkpoint-at (offset)
             (values (checkpoint-before (aref pieces (piece-index-at job offset)) offset))))
      (loop while (< k count)
            do (let* ((from (funcall start-at k))
                      (index (piece-index-at job from)))
                 (multiple-value-bind (in local) (checkpoint-before (aref pieces index) from)
                   (let ((last-in in) (last-out (+ (aref starts index) local)))
                     (unless (rewrite-walk
                              job index in last-out
                              (lambda (s e os oe)
                                (let ((open k))
                                  (loop while (and (< k count) (funcall visit k s e os oe last-in last-out))
                                        do (incf k))
                                  (cond ((>= k count) t)
                                        ((and (> k open) (> (checkpoint-at (funcall start-at k)) e)) t)
                                        (t (setf last-in e last-out oe) nil)))))
                       (loop while (< k count)
                             do (funcall visit k nil nil nil nil last-in last-out)
                                (incf k))))))))))

(defun rewrite-map-all (job offsets)
  "Where OFFSETS, in the text JOB read, are in its rewritten text, as
REWRITE-MAP gives them, found in one walk over the matches (REWRITE-SWEEP).
OFFSETS is a list of (BASE . BIAS) in the order of BASE, and the result a
list in the same order."
  (let* ((low (rewrite-low job)) (high (rewrite-high job)) (delta (rewrite-delta job))
         (items (coerce offsets 'simple-vector))
         (mapped (make-array (length items)))
         (inside (loop for k from 0 below (length items)
                       for base = (car (aref items k))
                       if (<= base low) do (setf (aref mapped k) base)
                       else if (>= base high) do (setf (aref mapped k) (+ base delta))
                       else collect k)))
    (when inside
      (let ((inside (coerce inside 'simple-vector)))
        (rewrite-sweep job (length inside) (lambda (k) (car (aref items (aref inside k))))
                       (lambda (k s e os oe in out)
                         (destructuring-bind (base . bias) (aref items (aref inside k))
                           (let ((at (cond ((or (null s) (>= s base)) (+ out (- base in)))
                                           ((< base e) (if (eq bias :after) oe os)))))
                             (when at (setf (aref mapped (aref inside k)) at))
                             at))))))
    (coerce mapped 'list)))

(defparameter *rewrite-stretches-kept* 64
  "How many stretches between checkpoints a job keeps the matches of
\(MATCHES-BETWEEN-CHECKPOINTS) before it lets them all go and starts again.")

(defun matches-between-checkpoints (job index offset &key output)
  "The replaced matches of JOB from the last checkpoint of its piece INDEX
before OFFSET (CHECKPOINT-BEFORE), an offset in the text read or with OUTPUT
in the text written, up to the next checkpoint or the piece's end, the empty
match at the scope's end with the last: three values, a vector of fixnums
holding S E OS OE for each in turn, S and E in the text read and OS and OE in
the text written, and the offsets in either text where the stretch begins.
Each stretch is walked once (REWRITE-WALK) and kept, so that offsets mapped
one at a time, as anchors are, cost a walk a stretch and not a walk each. A
walk asks the job's mapper for no more than the job's checkpoint interval of
text from the checkpoint, where every match of the stretch starts, or the line
it is on does (WRITE-PIECE), so it costs the same however far apart the
matches are."
  (let ((piece (aref (rewrite-pieces job) index))
        (piece-out (aref (rewrite-out-starts job) index)))
    (multiple-value-bind (in local lo)
        (checkpoint-before piece (if output (- offset piece-out) offset) :output output)
      (let* ((table (or (rewrite-stretches job)
                        (setf (rewrite-stretches job) (make-hash-table :test 'equal :synchronized t))))
             (key (cons index lo))
             (out (+ piece-out local))
             (matches (or (gethash key table)
                          (let* ((cps (rewrite-piece-checkpoints piece))
                                 (end (cond ((< (* 2 (1+ lo)) (length cps)) (aref cps (* 2 (1+ lo))))
                                            ;; the last piece holds the empty match at the scope's end
                                            ((= index (1- (length (rewrite-pieces job)))) most-positive-fixnum)
                                            (t (rewrite-piece-end piece))))
                                 (found (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0)))
                            (rewrite-walk job index in out
                                          (lambda (s e os oe)
                                            (or (>= s end)
                                                (progn (vector-push-extend s found) (vector-push-extend e found)
                                                       (vector-push-extend os found) (vector-push-extend oe found)
                                                       nil)))
                                          (+ in (rewrite-checkpoint job)))
                            (when (>= (hash-table-count table) *rewrite-stretches-kept*) (clrhash table))
                            (setf (gethash key table)
                                  (make-array (length found) :element-type 'fixnum :initial-contents found))))))
        (values matches in out)))))

(defun rewrite-offset (job offset bias written)
  "Where OFFSET of one text of JOB is in the other: an offset in the text it
read mapped into the text it wrote, or with WRITTEN true an offset in the
text it wrote mapped back into the text it read. An offset inside a replaced
match, or inside what replaced it, goes to the start of the other with BIAS
:BEFORE and to its end with :AFTER; one where an empty replacement stands goes
to the start of the match it replaced, at a piece's end and at the end of
what was written too. Complexity: O(log matches) once the stretch holding
OFFSET has been walked (MATCHES-BETWEEN-CHECKPOINTS)."
  (let* ((low (rewrite-low job)) (delta (rewrite-delta job))
         (high (+ (rewrite-high job) (if written delta 0)))
         ;; where a match's start stands in its four numbers, in the text OFFSET is in and in the other
         (here (if written 2 0)) (there (if written 0 2)))
    (cond ((<= offset low) offset)
          ;; the end of what was written may be where an empty replacement stands
          ((if written (> offset high) (>= offset high)) (if written (- offset delta) (+ offset delta)))
          (t (multiple-value-bind (matches in out)
                 (matches-between-checkpoints
                  job (if written (piece-index-at-output job offset) (piece-index-at job offset)) offset
                  :output written)
               ;; the first match that starts at or after OFFSET or holds it
               (let* ((n (floor (length matches) 4))
                      (k (tuatara.runtime:bisect (mid 0 n)
                           (and (< (aref matches (+ here (* 4 mid))) offset)
                                (<= (aref matches (+ here 1 (* 4 mid))) offset))))
                      (m (and (< k n) (* 4 k)))
                      ;; where the match before it ends, in the text read and in the text written
                      (in (if (plusp k) (aref matches (- (* 4 k) 3)) in))
                      (out (if (plusp k) (aref matches (- (* 4 k) 1)) out)))
                 (cond ((and m (< (aref matches (+ m here)) offset))
                        (aref matches (+ m there (if (eq bias :after) 1 0))))
                       (written (+ in (- offset out)))
                       (t (+ out (- offset in))))))))))

(defun rewrite-map (job base &optional (bias :before))
  "The offset in JOB's rewritten text of BASE, an offset in the text it read
\(REWRITE-OFFSET)."
  (rewrite-offset job base bias nil))

(defun rewrite-unmap (job out &optional (bias :before))
  "The offset in the text JOB read of OUT, an offset in the text it wrote
\(REWRITE-OFFSET)."
  (rewrite-offset job out bias t))

(defun rewrite-widen-all (job stretches)
  "Each of STRETCHES, in the text JOB read, widened to take in whole every
replaced match it overlaps (for an empty one, every match it falls strictly
inside), found in one walk over the matches (REWRITE-SWEEP). STRETCHES is a
list of (START . END) in order, none overlapping; the result is a list of
\(START END COUNT) for them, COUNT how many matches each took in."
  (let* ((low (rewrite-low job)) (high (rewrite-high job))
         (items (coerce stretches 'simple-vector))
         (widened (map 'simple-vector (lambda (stretch) (list (car stretch) (cdr stretch) 0)) items))
         (inside (and (plusp (length (rewrite-pieces job)))
                      (coerce (loop for k from 0 below (length items)
                                    for (start . end) = (aref items k)
                                    when (and (< start high) (> end low)) collect k)
                              'simple-vector))))
    (when (plusp (length inside))
      (rewrite-sweep job (length inside) (lambda (k) (max low (car (aref items (aref inside k)))))
                     (lambda (k s e os oe in out)
                       (declare (ignore os oe in out))
                       (destructuring-bind (start . end) (aref items (aref inside k))
                         (let ((w (aref widened (aref inside k))))
                           (cond ((null s) t)
                                 ((if (= start end) (>= s start) (>= s end)) t)
                                 ;; an empty match at the stretch's start is taken in with it
                                 ((if (= start end) (< s start e) (and (< s end) (or (> e start) (= s start))))
                                  (setf (first w) (min (first w) s) (second w) (max (second w) e))
                                  (incf (third w))
                                  ;; a match reaching the stretch's end leaves no other one to meet it
                                  (or (= start end) (>= e end)))
                                 (t nil)))))))
    (coerce widened 'list)))

;;; Edits made while the job runs

(define-record (dirty (:constructor make-dirty (base-start base-end start end)) (:copier nil))
  "A stretch edited while a job ran: BASE-START below BASE-END in the text the
job read, START below END in the buffer's text now."
  (base-start 0 :type fixnum :documentation "Where the edited stretch of DIRTY starts in the text the job read.")
  (base-end 0 :type fixnum :documentation "Where the edited stretch of DIRTY ends in the text the job read.")
  (start 0 :type fixnum :documentation "Where the edited stretch of DIRTY starts in the buffer's text now.")
  (end 0 :type fixnum :documentation "Where the edited stretch of DIRTY ends in the buffer's text now."))

(setf (documentation 'make-dirty 'function) "Return a record of a stretch edited while a job ran."
      (documentation 'dirty-p 'function) "True when OBJECT is a DIRTY record.")

(defun dirty-growth (dirty)
  "How many octets longer the stretch DIRTY is now than in the text the job read."
  (- (- (dirty-end dirty) (dirty-start dirty)) (- (dirty-base-end dirty) (dirty-base-start dirty))))

(defun track-edits (dirties batch)
  "DIRTIES, sorted DIRTY records in the coordinates before BATCH, after BATCH's
edits: stretches that the edits touch or join are merged into one, which
knows its extent in the text the job read and in the text now."
  (let ((items (sort (nconc (mapcar (lambda (d) (list (dirty-start d) (dirty-end d) d)) dirties)
                            ;; an edit stands as how much longer it made the text
                            (loop for k from 0 below (tuatara.text:batch-edit-count batch)
                                  for start = (tuatara.text:batch-edit-start batch k)
                                  for end = (tuatara.text:batch-edit-end batch k)
                                  collect (list start end (- (tuatara.text:batch-edit-insert-length batch k)
                                                             (- end start)))))
                     #'< :key #'first))
        (result '()) (before 0) (shift 0))
    ;; BEFORE: how much longer the stretches passed are now than in the text read;
    ;; SHIFT: how much the edits passed moved what follows them
    (loop while items
          do (let* ((head (pop items)) (start (first head)) (end (second head)) (members (list (third head))))
               (loop while (and items (<= (first (first items)) end))
                     do (let ((item (pop items)))
                          (setf end (max end (second item)))
                          (push (third item) members)))
               (let ((grown 0) (moved 0))
                 (dolist (m members)
                   (if (dirty-p m)
                       (incf grown (dirty-growth m))
                       (incf moved m)))
                 (push (make-dirty (- start before) (- end before grown) (+ start shift) (+ end shift moved)) result)
                 (incf before grown)
                 (incf shift moved))))
    (nreverse result)))

(defun rewrite-note-batch (job batch)
  "Change function while JOB runs: note the stretches BATCH edited."
  (let ((tracker (rewrite-tracker job)))
    (unless (eq tracker :all)
      (setf (rewrite-tracker job)
            (if (tuatara.text:batch-swap batch)
                :all
                (track-edits tracker batch)))
      (when (rewrite-ends job)
        (setf (rewrite-edited job)
              (cons (rewrite-tracker job) (tuatara.buffer:buffer-text (rewrite-buffer job))))))))

;;; Records edited while the job runs

(defparameter *records-told-within* (* 1024 1024)
  "How many octets past an edit made to a file of records while a job runs are
read to find where its records end again as they did. When they do not within
that, the job leaves all from there on as it was.")

(defun with-untold (job stretches text)
  "STRETCHES, DIRTY records in order that JOB leaves as they are in TEXT, the
buffer's now, with all from the record that JOB could not tell on
\(REWRITE-UNTOLD) made one stretch, the last, with one that reaches into it."
  (let ((untold (rewrite-untold job)))
    (if (null untold)
        stretches
        (let* ((k (or (position-if (lambda (d) (> (dirty-base-end d) untold)) stretches) (length stretches)))
               (before (subseq stretches 0 k)) (reaching (nth k stretches))
               (joined (and reaching (< (dirty-base-start reaching) untold))))
          (append before
                  (list (make-dirty (if joined (dirty-base-start reaching) untold)
                                    (tuatara.text:rope-octet-length (rewrite-rope job))
                                    (if joined
                                        (dirty-start reaching)
                                        (+ untold (reduce #'+ before :key #'dirty-growth)))
                                    (tuatara.text:rope-octet-length text))))))))

(defun edited-records (job dirties text)
  "DIRTIES, the stretches of JOB's text edited meanwhile (DIRTY records), each
widened to whole records (ENDS in JOB) in the text JOB read and in TEXT, the
buffer's after those edits: from the start of the record edited to the first
place after the edit where a record ends in both. So a record edited is left as
it is with all its lines, and so are those the edit joined to it. As a second
value, true when there is no such place within *RECORDS-TOLD-WITHIN*, or a
quoted field is left open, there or in a record JOB could not tell
\(REWRITE-UNTOLD): the last stretch then goes on to the end of the
text. An edit past JOB's scope meets none of its records, and is given as it is.
Complexity: O(the records edited), and what is read before each to find where it
starts, kept in JOB."
  (let* ((ends (rewrite-ends job)) (rope (rewrite-rope job))
         (size (tuatara.text:rope-octet-length rope)) (total (tuatara.text:rope-octet-length text))
         (past (if (< (rewrite-high job) size) (rewrite-high job) most-positive-fixnum))
         (out '()) (last nil))
    (flet ((record-start (at)
             ;; looked for from the record of the stretch before, DIRTIES being in order
             (let ((line (tuatara.text:rope-line-start rope at)) (starts (rewrite-record-starts job)))
               (setf last (or (gethash line starts)
                              (setf (gethash line starts) (funcall ends rope line (or last t))))))))
      (loop while (and dirties (< (dirty-base-start (first dirties)) past))
            do (let* ((dirty (pop dirties))
                      (base-start (record-start (dirty-base-start dirty)))
                      (start (- (dirty-start dirty) (- (dirty-base-start dirty) base-start)))
                      (base-end (dirty-base-end dirty)) (end (dirty-end dirty))
                      ;; where a record ends in the text read and in the text now
                      (base-at base-start) (at start))
                 (loop
                   ;; the next stretch edited, once a record reaches into it, is part of this one; and so is each
                   ;; left once the text read is at its end: all it had is in this one
                   (loop while (and dirties (or (> base-at (dirty-base-start (first dirties)))
                                                (> at (dirty-start (first dirties)))
                                                (= base-at size)))
                         do (let ((next (pop dirties)))
                              (setf base-end (dirty-base-end next) end (dirty-end next))))
                   (let ((base-past (- base-at base-end)) (past (- at end)))
                     (when (and (= base-past past) (>= past 0))
                       (push (make-dirty base-start base-at start at) out)
                       (return))
                     (if (<= base-past past)
                         (setf base-at (nth-value 1 (funcall ends rope base-at)))
                         (multiple-value-bind (text-end after open) (funcall ends text at)
                           (declare (ignore text-end))
                           (when (or open (> past *records-told-within*))
                             (push (make-dirty base-start size start total) out)
                             (return-from edited-records (values (with-untold job (nreverse out) text) t)))
                           (setf at after))))))))
    (values (with-untold job (nreconc out dirties) text) (and (rewrite-untold job) t))))

(defun untold-records-words (rope at)
  "What is said first once a job over records is done that left ROPE, the text
now, as it was from AT on, where it could not tell the records
\(EDITED-RECORDS)."
  (format nil "From line ~:d on nothing changed, a quoted field is open there. "
          (user-count-number (tuatara.text:byte->line rope at) :line)))

;;; Taking the result in

(defun memo-misses (table keys work)
  "Put in TABLE, an EQUAL hash table, what WORK, a function of a list of keys
giving a list of values in their order, gives for those of KEYS not in it yet."
  (let ((misses (remove-if (lambda (key) (nth-value 1 (gethash key table))) keys)))
    (when misses
      (loop for key in misses for value in (funcall work misses) do (setf (gethash key table) value)))))

(defun rewrite-regions (job &optional (dirties (rewrite-tracker job)))
  "The stretches edited while JOB ran, DIRTIES, widened over the replaced
matches they meet and merged, as a simple-vector of plists (:base-start
:base-end :start :end :taken :out-start :out-end), TAKEN how many replaced
matches it took back; and, second, how many they all did. What is worked out is kept in JOB (REGIONS-MEMO): JOB's
thread works out the stretches edited before it ends, and the editor then
only those edited since, each kind in one walk over the matches."
  (let* ((memo (or (rewrite-regions-memo job)
                   (setf (rewrite-regions-memo job)
                         (cons (make-hash-table :test 'equal) (make-hash-table :test 'equal)))))
         (stretches (mapcar (lambda (d) (cons (dirty-base-start d) (dirty-base-end d))) dirties))
         (merged '()))
    (memo-misses (car memo) stretches (lambda (misses) (rewrite-widen-all job misses)))
    (loop for d in dirties
          for stretch in stretches
          do (destructuring-bind (b1 b2 count) (gethash stretch (car memo))
               ;; the widened parts are text nobody edited, so they move with the stretch
               (let ((c1 (- (dirty-start d) (- (dirty-base-start d) b1)))
                     (c2 (+ (dirty-end d) (- b2 (dirty-base-end d))))
                     (previous (first merged)))
                 (if (and previous (<= b1 (getf previous :base-end)))
                     ;; the end now is where the later of the two ends is now
                     (let ((pb2 (getf previous :base-end)))
                       (setf (getf previous :end) (if (>= b2 pb2) c2 (+ c2 (- pb2 b2)))
                             (getf previous :base-end) (max b2 pb2)
                             (getf previous :taken) nil))
                     (push (list :base-start b1 :base-end b2 :start c1 :end c2 :taken count) merged)))))
    (setf merged (nreverse merged))
    ;; a stretch several edits made: its matches counted once, however many of the edits met each
    (flet ((ends (r) (cons (getf r :base-start) (getf r :base-end))))
      (memo-misses (car memo) (loop for r in merged unless (getf r :taken) collect (ends r))
                   (lambda (misses) (rewrite-widen-all job misses)))
      (dolist (r merged)
        (unless (getf r :taken) (setf (getf r :taken) (third (gethash (ends r) (car memo)))))))
    (memo-misses (cdr memo)
                 (loop for r in merged
                       collect (cons (getf r :base-start) :before)
                       collect (cons (getf r :base-end) :after))
                 (lambda (misses) (rewrite-map-all job misses)))
    (values (map 'simple-vector
                 (lambda (r)
                   (list* :out-start (gethash (cons (getf r :base-start) :before) (cdr memo))
                          :out-end (gethash (cons (getf r :base-end) :after) (cdr memo))
                          r))
                 merged)
            (loop for r in merged sum (getf r :taken)))))

(defun last-region-at-or-before (regions key value)
  "The index of the last of REGIONS whose KEY is at or before VALUE, or -1."
  (1- (tuatara.runtime:bisect (mid 0 (length regions)) (<= (getf (aref regions mid) key) value))))

(defun regions-as-begun (regions)
  "REGIONS (REWRITE-REGIONS) as they were when the job began: each stretch's
text now taken to be its text then, so that REWRITE-MAPS maps the text the job
began on to its result with those stretches left as they were."
  (map 'simple-vector
       (lambda (r) (list* :start (getf r :base-start) :end (getf r :base-end) r))
       regions))

(defun result-as-begun (job regions)
  "JOB's result with the stretches of REGIONS (REWRITE-REGIONS), those edited
while it ran, left as they were when it began, for the edits made meanwhile
to be made again on (TUATARA.BUFFER:BUFFER-TAKE-IN-JOB-RESULT)."
  (with-regions-of job regions (rewrite-rope job) :base-start :base-end))

(defun with-regions-of (job regions rope start-key end-key)
  "JOB's result with the slice of ROPE from START-KEY to END-KEY (:BASE-START
and :BASE-END, or :START and :END) of each of REGIONS in place of what the job
wrote there (its :OUT-START to :OUT-END). A last region reaching the end of
JOB's scope is taken with all of ROPE after it, which is the same text, nothing
copied however long it is."
  (let* ((result (rewrite-result job)) (n (length regions))
         (last (and (plusp n) (aref regions (1- n))))
         (tail (and last (>= (getf last :base-end) (rewrite-high job)))))
    (when tail
      (setf result (tuatara.text:splice-rope
                    rope 0 (getf last start-key)
                    (tuatara.text:splice-rope result (getf last :out-start) (tuatara.text:rope-octet-length result)))))
    (let ((edits (loop for r across (subseq regions 0 (if tail (1- n) n))
                       for text = (and (< (getf r start-key) (getf r end-key))
                                       (tuatara.text:rope-octets rope :start (getf r start-key) :end (getf r end-key)))
                       unless (and (= (getf r :out-start) (getf r :out-end)) (null text))
                         collect (tuatara.text:make-edit (getf r :out-start) (getf r :out-end) text))))
      (if edits (tuatara.text:apply-edits result edits) result))))

(defun rewrite-maps (job regions)
  "Two functions of (POSITION BIAS): from the buffer's text now to the text
taken in (JOB's result with REGIONS' stretches as edited), and back."
  (let* ((n (length regions))
         (grown (make-array (1+ n) :element-type 'fixnum :initial-element 0)) ; now vs read, through region k-1
         (shifted (make-array (1+ n) :element-type 'fixnum :initial-element 0)) ; taken in vs written
         (final-starts (make-array n :element-type 'fixnum :initial-element 0)))
    (dotimes (k n)
      (let* ((r (aref regions k))
             (now (- (getf r :end) (getf r :start))))
        (setf (aref final-starts k) (+ (getf r :out-start) (aref shifted k))
              (aref grown (1+ k)) (+ (aref grown k) (- now (- (getf r :base-end) (getf r :base-start))))
              (aref shifted (1+ k)) (+ (aref shifted k) (- now (- (getf r :out-end) (getf r :out-start)))))))
    (values
     (lambda (position bias)
       (let ((k (last-region-at-or-before regions :start position)))
         (if (and (>= k 0) (<= position (getf (aref regions k) :end)))
             (+ (aref final-starts k) (- position (getf (aref regions k) :start)))
             (+ (rewrite-map job (- position (aref grown (1+ k))) bias) (aref shifted (1+ k))))))
     (lambda (position bias)
       (let ((k (1- (tuatara.runtime:bisect (mid 0 n) (<= (aref final-starts mid) position)))))
         (if (and (>= k 0) (<= position (+ (aref final-starts k)
                                          (- (getf (aref regions k) :end) (getf (aref regions k) :start)))))
             (+ (getf (aref regions k) :start) (- position (aref final-starts k)))
             (+ (rewrite-unmap job (- position (aref shifted (1+ k))) bias) (aref grown (1+ k)))))))))

(defun stopped-halfway-words (standing &optional why)
  "What is said of a change that did not come to its end, STANDING what of it
stands (3 replaced in sight): that the rest was left, and WHY unless it was
stopped by hand."
  (format nil "Stopped: ~a, the rest left as it was~@[: ~a~]" standing why))

(defun rewrite-take-in (job)
  "Swap JOB's result into its buffer as one undoable step, with the stretches
edited meanwhile as they are now, unless the buffer may no longer take it
\(RESULT-REFUSED-P). Returns the number of matches replaced."
  (multiple-value-bind (matches lines) (rewrite-totals job)
    (let ((buffer (rewrite-buffer job))
          (seconds (tuatara.runtime:seconds-since (rewrite-started job))))
      (cond
        ((eq (rewrite-tracker job) :all)
         (message "~a" (if (rewrite-standing job)
                           (stopped-halfway-words (rewrite-standing job) "the text was replaced meanwhile")
                           (format nil "The text was replaced meanwhile; ~
~:[the replacement ~a was~;~:*~(~a~) ~a was~] not applied"
                                   (rewrite-doing job) (rewrite-words job))))
         0)
        ((zerop matches)
         (if (rewrite-report job)
             (message "~@[~a~]~a"
                      (and (rewrite-untold job)
                           (untold-records-words (tuatara.buffer:buffer-text buffer)
                                                 (job-position-now job (rewrite-untold job) :before)))
                      (funcall (rewrite-report job) job :none 0 seconds 0))
             (message "No match ~a~a" (rewrite-words job) (cut-short-words (rewrite-cut-short job))))
         0)
        (t
         (multiple-value-bind (dirties untold)
             (if (rewrite-ends job)
                 (edited-records job (rewrite-tracker job) (tuatara.buffer:buffer-text buffer))
                 (rewrite-tracker job))
           (multiple-value-bind (regions taken) (rewrite-regions job dirties)
             (let ((final (with-regions-of job regions (tuatara.buffer:buffer-text buffer) :start :end)))
               ;; made read-only, or turned to the hex view, while it ran: the change is not forced on it
               (when (result-refused-p buffer
                                       (format nil
                                               "~:[the replacement ~a~;~:*~(~a~) ~a~]~@[ after the ~a~]"
                                               (rewrite-doing job)
                                               (rewrite-words job)
                                               (rewrite-standing job))
                                       (- (tuatara.text:rope-octet-length final) (tuatara.buffer:buffer-size buffer)))
                 (return-from rewrite-take-in 0))
               (multiple-value-bind (forward backward) (rewrite-maps job regions)
                 (let ((unmoved (and (rewrite-goal job)
                                     (zerop (length regions))
                                     (eql (rewrite-point job) (tuatara.buffer:buffer-point buffer)))))
                   (tuatara.display:call-keeping-window-starts
                    (buffer-windows buffer)
                    (lambda ()
                      ;; the change stands where the job began, before the edits made meanwhile, which
                      ;; are made again on the result with the stretches they touched as they are now;
                      ;; a session's change goes on top, joining its typing
                      (tuatara.buffer:buffer-take-in-job-result
                       buffer final forward backward
                       :since (rewrite-since job) :join (rewrite-joins job)
                       :begun (unless (rewrite-session job)
                                (multiple-value-bind (begun-forward begun-backward)
                                    (rewrite-maps job (regions-as-begun regions))
                                  (tuatara.text:make-swap (rewrite-rope job) (result-as-begun job regions)
                                                          begun-forward begun-backward))))
                      forward))
                   (when unmoved
                     (setf (tuatara.buffer:buffer-point buffer)
                           (min (funcall (rewrite-goal job) buffer) (tuatara.text:rope-octet-length final))))))
               (message "~@[~a~]~a"
                        ;; the last stretch goes on to the end of the text
                        (and untold
                             (let ((left (aref regions (1- (length regions)))))
                               (untold-records-words final (- (tuatara.text:rope-octet-length final)
                                                              (- (getf left :end) (getf left :start))))))
                        (if (rewrite-report job)
                            (funcall (rewrite-report job) job :done (- matches taken) seconds taken)
                            (format nil "~a ~a ~a~a"
                                    (replaced-words (- matches taken) lines) (rewrite-words job)
                                    (job-done-words seconds taken) (cut-short-words (rewrite-cut-short job)))))
               (- matches taken)))))))))

(defmethod tuatara.runtime:job-kind ((job rewrite))
  "Every rewrite, whatever it changes: a replacement, the lines, a rectangle's rows."
  'rewrite)

(defun stop-noting-edits (job)
  "Follow the edits made to JOB's buffer no longer."
  (let ((buffer (rewrite-buffer job)))
    (when (rewrite-tracker-function job)
      (setf (tuatara.buffer:buffer-change-functions buffer)
            (remove (rewrite-tracker-function job) (tuatara.buffer:buffer-change-functions buffer))))))

(defmethod tuatara.runtime:job-take-in ((job rewrite))
  "Take in a replacement or count that has ended, on the editor's thread: its
result, its count, or why it stopped. One asked to stop before it is taken in
is taken in as stopped, though its work had ended by then: its result is left
out."
  (let ((buffer (rewrite-buffer job)))
    (when (and (eq (rewrite-status job) :done) (car (rewrite-cancel job)))
      (tuatara.runtime:publish (rewrite-status job) :stopped))
    (stop-noting-edits job)
    (when (live-buffer-p buffer)
      (ecase (rewrite-status job)
        (:done (cond ((and (rewrite-count-only job) (rewrite-report job))
                      (let ((said (funcall (rewrite-report job) job :done 0 0 0)))
                        (when said (message "~a" said))))
                     ((rewrite-count-only job)
                      (multiple-value-bind (matches lines) (rewrite-totals job)
                        (message "~a ~a~a" (matches-on-lines-words matches lines) (rewrite-words job)
                                 (cut-short-words (rewrite-cut-short job)))))
                     (t (rewrite-take-in job))))
        ;; a job of its own kind may say more of how it stopped (a split's search past its limit)
        (:stopped (message "~a" (cond ((rewrite-standing job) (stopped-halfway-words (rewrite-standing job)))
                                      ((and (rewrite-report job) (funcall (rewrite-report job) job :stopped 0 0 0)))
                                      (t (tuatara.runtime:job-ending-words job)))))
        (:failed (message "~a" (if (rewrite-standing job)
                                   (stopped-halfway-words (rewrite-standing job)
                                                          (or (tuatara.runtime:job-error job) "it ended unexpectedly"))
                                   (tuatara.runtime:job-ending-words job))))))))

(defmethod tuatara.runtime:job-between-commands-p ((job line-rewrite))
  "True for JOB when it may ask a question as it is taken in."
  (and (line-rewrite-ask job) (not (line-rewrite-awaited job))))

(defmethod tuatara.runtime:job-take-in ((job line-rewrite))
  "Take JOB in as any rewrite, once what it asks, when it asks anything
\(LINE-REWRITE-ASK), lets it go on: else nothing is changed, and why is said."
  (let* ((buffer (rewrite-buffer job))
         (ask (and (line-rewrite-ask job)
                   (live-buffer-p buffer)
                   (eq (rewrite-status job) :done)
                   (not (car (rewrite-cancel job)))
                   (not (eq (rewrite-tracker job) :all))
                   (plusp (rewrite-totals job))
                   (line-rewrite-ask job)))
         (why (and ask
                   (handler-case (funcall ask (lambda ()
                                                (or (rewrite-tracker job)
                                                    (not (text-unchanged-since (rewrite-base job) buffer)))))
                     (quit () "Quit: nothing was changed")))))
    (cond (why (stop-noting-edits job)
               (message "~a" why))
          (t (call-next-method)))))

(defun job-edited-p (job)
  "True when JOB's buffer's text is no longer the text JOB reads: edited since
it began, or since the text it began on, where it was given
\(JOB-BEGINS-WHERE-GIVEN)."
  (or (not (eq (rewrite-base job) (tuatara.buffer:buffer-version (rewrite-buffer job))))
      (and (rewrite-tracker job) t)))

(defun job-pieces-shown (job from to)
  "The pieces of JOB over the text from FROM below TO as it is now, in order,
each (START END) there, followed from the text the job reads through the
edits made since (JOB-POSITION-NOW). The first is found by halving, so that
only the pieces shown are looked at."
  (let* ((pieces (rewrite-pieces job))
         (edited (job-edited-p job))
         (n (length pieces)))
    (flet ((here (position bias)
             (if edited (job-position-now job position bias) position)))
      (let ((lo (tuatara.runtime:bisect (mid 0 n) (<= (here (rewrite-piece-end (aref pieces mid)) :before) from))))
        (loop for i from lo below n
              for piece = (aref pieces i)
              for start = (here (rewrite-piece-start piece) :after)
              while (< start to)
              collect (list start (here (rewrite-piece-end piece) :before)))))))

(defgeneric job-shading (job from to)
  (:documentation "What JOB, a REWRITE, changes in the text from FROM below
TO, as ranges (START END FACE) to shade while it runs.")
  (:method ((job rewrite) from to)
    "A rewrite shades the pieces it has still to change there."
    (pieces-shading job from to)))

(defun pieces-shading (job from to)
  "JOB's pieces over the text from FROM below TO, as ranges to shade
:JOB-QUEUED: the matches it will change there (JOB-MATCH-SHADING), or the
whole stretch when those cannot be told quickly; all of them until its result
is taken in, where its workers have been too, as the text shown is the text
before the change till then."
  (let ((stretches (loop for (start end) in (job-pieces-shown job from to)
                         when (< (max start from) (min end to))
                           collect (cons (max start from) (min end to)))))
    (multiple-value-bind (ranges told) (and stretches (job-match-shading job stretches))
      (if told
          ranges
          (loop for (start . end) in stretches collect (list start end :job-queued))))))

(defgeneric job-match-shading (job stretches)
  (:documentation "What JOB, a REWRITE, will change within STRETCHES, (START .
END) of the text shown, as ranges in :JOB-QUEUED, and as a second value true
when that could be told: by standard it cannot.")
  (:method ((job rewrite) stretches)
    "A rewrite with no pattern cannot tell which parts of the text it will change."
    (declare (ignore stretches))
    nil))

(defun job-position-now (job position bias)
  "Where POSITION in the text JOB reads is in its buffer's text now, through
the stretches edited since it began (its tracker, REWRITE-NOTE-BATCH): moved
by what those before it grew or shrank, one it lies within going to that
stretch's start, or with BIAS :AFTER its end. A few stretches walked however
much was typed; after a change of the whole text, or for a job that does not
follow the edits (a count), through every version since
\(TUATARA.TEXT:MAP-FORWARD)."
  (let ((tracker (rewrite-tracker job)))
    (if (or (eq tracker :all) (null (rewrite-tracker-function job)))
        (tuatara.text:map-forward position (rewrite-base job) (tuatara.buffer:buffer-version (rewrite-buffer job)) bias)
        (let ((delta 0))
          (dolist (d tracker (+ position delta))
            (cond ((< position (dirty-base-start d)) (return (+ position delta)))
                  ((or (< position (dirty-base-end d)) (and (= position (dirty-base-end d)) (eq bias :before)
                                                             (< (dirty-base-start d) position)))
                   (return (if (eq bias :after) (dirty-end d) (dirty-start d))))
                  (t (incf delta (dirty-growth d)))))))))

(defun job-position-read (job position bias)
  "Where POSITION in JOB's buffer's text now is in the text JOB reads, from
before the stretches edited since it began, as JOB-POSITION-NOW goes the
other way: one it lies within going to that stretch's start there, or with
BIAS :AFTER its end. After a change of the whole text, or for a job that does
not follow the edits, the first place there that every version since carries
to POSITION or past it, found by halves."
  (let ((tracker (rewrite-tracker job)))
    (if (or (eq tracker :all) (null (rewrite-tracker-function job)))
        (let ((base (rewrite-base job)) (now (tuatara.buffer:buffer-version (rewrite-buffer job))))
          (tuatara.runtime:bisect (mid 0 (tuatara.text:rope-octet-length (rewrite-rope job)))
            (< (tuatara.text:map-forward mid base now :after) position)))
        (let ((delta 0))
          (dolist (d tracker (- position delta))
            (cond ((< position (dirty-start d)) (return (- position delta)))
                  ((< position (dirty-end d))
                   (return (if (eq bias :after) (dirty-base-end d) (dirty-base-start d))))
                  (t (incf delta (dirty-growth d)))))))))

(defun rewrite-highlights (editor window rows)
  "Job highlight function: the text a job running in WINDOW's buffer is
changing, in ROWS only, :JOB-QUEUED, only what the rows show looked at
\(SHOWN-RANGES: not the lines search filters hide between them, which may be
gigabytes). A count changes nothing, and is not shown."
  (declare (ignore editor))
  (let* ((buffer (tuatara.display:window-buffer window))
         (job (tuatara.runtime:running-job buffer 'rewrite)))
    (when (and job (not (rewrite-count-only job)) (plusp (length rows)))
      (loop for (from . to) in (tuatara.display:shown-ranges rows :buffer buffer)
            nconc (job-shading job from to)))))

(tuatara.runtime:define-job-words rewrite
  :doing (rewrite-doing-word job)
  :description (or (rewrite-what job) (format nil "~a ~a" (rewrite-doing-word job) (rewrite-words job)))
  :verb (or (rewrite-verb job) (if (rewrite-count-only job) "count" "replace"))
  :left-words (or (rewrite-leaves job) (if (rewrite-count-only job) "nothing counted" "nothing replaced")))

(defmethod tuatara.runtime:job-percent ((job rewrite))
  "How far a replacement has gone, counting first and then replacing, as a percentage."
  (tuatara.runtime:two-phase-percent (rewrite-progress job)
                                     (rewrite-counting job)
                                     :halves (not (rewrite-count-only job))))

(defmethod tuatara.runtime:job-state-words ((job rewrite))
  "What a replacement is doing now, and how far it has gone, in words."
  (tuatara.runtime:two-phase-words (rewrite-doing-word job) (rewrite-progress job) (rewrite-counting job)))

;;; Starting and stopping

(defun launch-rewrite (job name details &key since made)
  "Start JOB, a REWRITE, on a thread called NAME (TUATARA.RUNTIME:START-JOB-THREAD),
DETAILS reported with its start: the edits made to its buffer meanwhile are
followed when it writes a result. SINCE, when given, is the undo stack where
JOB's text stood, MADE the batches made since, the oldest first, followed as
edits made meanwhile (JOB-BEGINS-WHERE-GIVEN). Returns JOB."
  (unless (rewrite-count-only job)
    (setf (rewrite-since job) (or (rewrite-joins job) since (tuatara.buffer:buffer-undo-stack (rewrite-buffer job))))
    (dolist (batch made) (rewrite-note-batch job batch))
    (let ((function (lambda (b batch) (declare (ignore b)) (rewrite-note-batch job batch))))
      (setf (rewrite-tracker-function job) function)
      (push function (tuatara.buffer:buffer-change-functions (rewrite-buffer job)))))
  (tuatara.runtime:start-job-thread job #'rewrite-run :name name :details details))

(defmethod write-piece ((job line-rewrite) piece)
  "Rewrite PIECE of JOB into an unnamed file: the text the job's PER-LINE makes
of each line, or with GOES-ON each record, read a block at a time and written a
megabyte at a time, so that no line looks anything up in the text. A record is
done to its end, past the piece's too; the text written stops at one that is not
told, which the job leaves with all after it (EDITED-RECORDS)."
  (let* ((rope (rewrite-rope job))
         (start (rewrite-piece-start piece))
         (end (rewrite-piece-end piece))
         (per-line (line-rewrite-per-line job))
         (goes-on (rewrite-goes-on job))
         (cancel (rewrite-cancel job))
         (writer (start-piece job piece))
         (interval (rewrite-checkpoint job))
         (next-checkpoint (+ start interval))
         (changes 0) (lines 0)
         ;; the line under way, and how far its text is written
         (slice nil) (pos 0))
    (declare (type fixnum start end next-checkpoint changes lines pos))
    (labels ((copy-to (to)
               (write-text writer rope pos to (line-slice-block slice)
                           (line-slice-block-start slice) (line-slice-block-end slice)))
             (edit (a z octets)
               ;; what PER-LINE changes: the text before it as it is, then the change
               (declare (type fixnum a z))
               (copy-to a)
               (tuatara.io:writer-octets writer octets)
               (setf pos z)
               (incf changes))
             (rewrite-line (line)
               (let ((next (line-slice-next line)))
                 (setf slice line pos (line-slice-start line))
                 (funcall per-line #'edit line)
                 (copy-to next)
                 (incf lines)
                 (setf (rewrite-piece-done piece) next)
                 (when (>= next next-checkpoint)
                   (piece-checkpoint piece next (piece-written piece writer))
                   (setf next-checkpoint (+ next interval)))))
             (stopped-p () (car cancel)))
      (cond (goes-on
             (multiple-value-bind (reach untold)
                 (if (< start end)
                     (map-piece-records #'rewrite-line rope start end (rewrite-high job) (line-rewrite-crlf job)
                                        goes-on #'stopped-p)
                     (values start nil))
               (setf (rewrite-piece-untold piece) untold
                     ;; nothing after a record that is not told is for the pieces after this one to do
                     (rewrite-piece-reach piece) (if untold (rewrite-high job) reach))))
            ((< start end)
             (map-piece-lines #'rewrite-line rope start end (line-rewrite-crlf job) #'stopped-p)))
      (unless (car cancel)
        (finish-piece piece writer changes lines)))))

(defun start-line-job (buffer from to make-per-line &key doing what verb leaves report announce prepare goal
                                                ends goes-on ask)
  "Rewrite the lines of BUFFER from the one holding FROM to the one holding
TO, in the background on all but two cores, a line at a time. MAKE-PER-LINE is
called as the job begins with the text it changes (a rope) and FROM and TO on
that text, where they stand when its turn comes. It gives PER-LINE, which says
what changes: a function of (FUNCTION SLICE) called for each line, SLICE a
LINE-SLICE giving the line's start, its end (before the line's end, that is its
newline, or with carriage return and line feed (CRLF) the carriage return), the
next line's start, and the octets read around the line (SLICE-OCTET,
SLICE-OCTETS read them). It calls FUNCTION with (START END OCTETS) for each
change it makes, in order, within the line and its line end. DOING names the
work in a word and WHAT names it in full, for the list of jobs. VERB names it as
a verb, for when it fails, and LEAVES says what stopping it leaves (REWRITE).
REPORT says how it ended. ANNOUNCE, the work in words, is said to go on in the
background as it starts (SAY-IN-BACKGROUND). PREPARE, when given, runs first on
the job's thread, once the records are told: a function of the text, where its
lines start and end, a function of none answering true once the work is stopped,
and how records end (RECORD-ENDS) with ENDS, else NIL. GOAL, when given, a
function of FROM as the job starts, gives the job's GOAL (REWRITE). ENDS, true
for lines of records that may hold line breaks (RECORD-ENDS), has the records of
those lines taken whole, told on the job's thread (TELL-RECORDS), and a record
edited meanwhile stay whole. With GOES-ON (RECORD-GOES-ON) as well, PER-LINE is
called for each record and not each line, SLICE then giving the record's start
and where its last line ends. From one whose end is not told on, nothing is
changed, and its line is said. ASK is asked before the change is made, as
CHANGE-LINES-FITTING says. One change for undo, edits made meanwhile kept,
\\[stop-job] stops it. Returns the job, or :QUEUED when another job runs or
waits in BUFFER, or its lines are still being counted: it then waits its turn,
FROM and TO followed meanwhile."
  (when (queue-if-busy buffer what (list (cons from :before) (cons to :after))
                       (lambda (from to)
                         (start-line-job buffer from to make-per-line :doing doing :what what :verb verb :leaves leaves
                                                                 :report report :announce announce
                                                                 :prepare prepare :goal goal
                                                                 :ends ends :goes-on goes-on :ask ask))
                       :counted t)
    (return-from start-line-job :queued))
  (tuatara.buffer:ensure-indexed buffer)
  (multiple-value-bind (rope given to since made) (job-begins-where-given buffer from to)
    (multiple-value-bind (from high) (lines-touched rope given to)
      (let* ((per-line (funcall make-per-line rope given to))
             (crlf (buffer-crlf-p buffer))
             (known (list nil))
             (ends (and ends (record-ends buffer known)))
             (tells (and ends (record-goes-on buffer)))
             (job (%make-line-rewrite
                   :buffer buffer :base (tuatara.buffer:buffer-version buffer) :rope rope
                   :low from :high high :words "the lines" :what what :doing doing
                   :verb verb :leaves leaves :report report
                   :goal (and goal (funcall goal from)) :point (tuatara.buffer:buffer-point buffer)
                   :per-line per-line :crlf crlf :ends ends :goes-on goes-on :ask ask
                   :prepare (lambda (job)
                              (when tells
                                (tell-records job from high tells known)
                                (setf high (rewrite-high job)))
                              (let ((cancel (rewrite-cancel job)))
                                (when (and prepare (not (car cancel)))
                                  (funcall prepare (rewrite-rope job) (rewrite-low job) (rewrite-high job)
                                           (lambda () (car cancel)) (rewrite-ends job)))))
                   ;; each change told as a match whose groups are its octets (GIVEN-OCTETS)
                   :mapper (lambda (function start end halt)
                             (let ((edit (lambda (a z octets) (funcall function a z nil octets))))
                               (if goes-on
                                   ;; START is a piece's or a checkpoint's, where a record begins
                                   (map-piece-records (lambda (record) (funcall per-line edit record))
                                                      rope start (min end high) high crlf goes-on halt)
                                   (map-piece-lines (lambda (line)
                                                      (when (>= (line-slice-start line) start)
                                                        (funcall per-line edit line)))
                                                    rope (tuatara.text:rope-line-start rope start) (min end high) crlf
                                                    halt))))
                   :pieces (rewrite-pieces-for rope from high)
                   :checkpoint *rewrite-checkpoint* :hook *rewrite-piece-hook*
                   :directory (tuatara.io:buffer-scratch-directory buffer))))
        (launch-rewrite job "tuatara lines" (format nil "octets ~:d to ~:d" from high) :since since :made made)
        (when announce (say-in-background announce))
        job))))

(defun await-line-job (job what)
  "Wait *SORT-WAIT* seconds for JOB, just started by a command (START-LINE-JOB),
and take it in when it has ended, what it asks asked inside the command, else
say that WHAT goes on in the background (TAKE-IN-SOON)."
  (setf (line-rewrite-awaited job) t)
  (unwind-protect (take-in-soon job *sort-wait* what)
    (setf (line-rewrite-awaited job) nil)))

(defun rewrite-doing-word (job)
  "What JOB is doing, in a word: Replacing, Counting, or its own DOING."
  (or (rewrite-doing job) (if (rewrite-count-only job) "Counting" "Replacing")))

(defun install-rewrites ()
  "Show the text background replacements are changing."
  (pushnew 'rewrite-highlights *job-highlight-functions*))
