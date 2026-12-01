;;;; lisp/selecting/split-jobs.lisp --- Split: searching a large text and writing out of sight, in the background.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Over a large stretch the search for matches to put cursors at runs in the
;;;; background, cut into pieces searched on all but two cores at once, and the
;;;; cursors stand when it ends. Past their limit only the cursors in sight are
;;;; held; what the verb did at those is written on the other lines by a job of
;;;; its own once it is done, and the buffer is not saved before that job is.

(in-package #:tuatara.defaults)

;;; Searching a large text in the background

(defun scope-extent (scope)
  "The octets SCOPE, a list of (START . END) stretches or a BLOCK-SCOPE, spans."
  (if (block-scope-p scope)
      (- (block-scope-high scope) (block-scope-top scope))
      (loop for (start . end) in scope sum (- end start))))

(defun scope-positions (scope)
  "What SCOPE, a list of (START . END) stretches or a BLOCK-SCOPE, reads its
text by, as (OFFSET . BIAS) for anchors to follow while a job over it waits."
  (if (block-scope-p scope)
      (list (cons (block-scope-top scope) :before) (cons (block-scope-high scope) :after))
      (loop for (start . end) in scope collect (cons start :before) collect (cons end :after))))

(defun scope-at (scope positions)
  "SCOPE as its SCOPE-POSITIONS stand now, at POSITIONS."
  (if (block-scope-p scope)
      (make-block-scope (first positions) (second positions) (block-scope-left scope) (block-scope-right scope)
                        (block-scope-wide scope) (block-scope-crlf scope) (block-scope-tab-width scope))
      (loop for (start end) on positions by #'cddr collect (cons start end))))

(defun scope-shade (buffer scope)
  "The SHADE of a job over SCOPE of BUFFER waiting its turn: a block's columns
row by row, or its stretches."
  (if (block-scope-p scope)
      (let ((rows (block-shade buffer (block-scope-left scope) (block-scope-right scope)
                               :tab-width (block-scope-tab-width scope) :wide (block-scope-wide scope))))
        ;; a block reaches past its last row's end; its rows are the lines starting before that
        (lambda (positions from to)
          (funcall rows (list (first positions) (max (first positions) (1- (second positions)))) from to)))
      #'ranges-shade))

(defun scope-groups (rope scope)
  "SCOPE, a list of (START . END) stretches or a BLOCK-SCOPE, cut into pieces for
the workers, as a list of (STRETCH . PIECES) in order: a stretch's pieces end
at line starts (REWRITE-PIECES-FOR); between two stretches, a piece of the
text left alone, its stretch NIL, so that the pieces cover what the first
stretch starts to what the last ends."
  (if (block-scope-p scope)
      (let ((stretch (cons (block-scope-top scope) (block-scope-high scope))))
        (list (cons stretch (coerce (rewrite-pieces-for rope (car stretch) (cdr stretch)) 'list))))
      (let ((groups '()) (at nil))
        (dolist (range scope (nreverse groups))
          (when (and at (< at (car range)))
            (push (cons nil (list (make-rewrite-piece at (car range)))) groups))
          (push (cons range (coerce (rewrite-pieces-for rope (car range) (cdr range)) 'list)) groups)
          (setf at (cdr range))))))

(defun split-matcher (regexp block)
  "How a split finds REGEXP, the MATCHER the search prompt's replacements use
too (MAKE-PATTERN-MATCHER). Case is ignored when it has no capital letter. It
is found as literal text when nothing in it is special. ^ and $ match at every
kind of line end. It is always compiled for a block's rows (BLOCK), whose
parts of lines are matched as text. Signals why when it does not compile."
  (multiple-value-bind (matcher problem)
      (make-pattern-matcher regexp :regex t :compiled block)
    (or matcher (refuse "Regexp ~a: ~a" regexp problem))))

(defun stretch-holding (groups from to)
  "The stretch of GROUPS (SCOPE-GROUPS) that holds the text from FROM to TO, as
(START . END), or NIL when they lie in none, in the text between stretches."
  (car (find-if (lambda (group)
                  (let ((stretch (car group)))
                    (and stretch (<= (car stretch) from) (<= to (cdr stretch)))))
                groups)))

(defun piece-matches (function rope matcher scope groups from to halt &key texts allowed)
  "Call FUNCTION as STRETCH-MATCHES does for each match of MATCHER in the piece
of SCOPE from FROM below TO, in order, as one scan of the stretch finds them
going on from FROM; with ALLOWED, the first offset a first match on a line may
start at there, only the first on each line as they are, every other told as
passed over (FIRST-PER-LINE-MATCHES). Matches are found within the stretch of
GROUPS each is part of (none in the text between stretches). A match may run on
past TO to the stretch's end, and the empty match at the stretch's end is
included when the piece ends it. For a block, the matches are found within each
of the rows the piece holds, with its line before it as the pattern's context
\(TUATARA.SYNTAX:MAP-SLICE-MATCHES). The empty match at its end is included, and
the search starts from the whole row FROM is in (a caller that starts after a
match passes over those before it). A stretch with no text, and a row the
block has no text of (one that ends before its columns), hold no match, an
empty one neither. Two values: true when FUNCTION stopped it, and where the
next first match on a line may start."
  (if (block-scope-p scope)
      (let* ((wide (block-scope-wide scope))
             (gate (and allowed (first-on-line-gate rope 0)))
             (function (if gate
                           (lambda (s e m g)
                             (if (funcall gate s e) (funcall function s e m g) (pass-over function s e)))
                           function))
             (rows 0))
        (declare (type fixnum rows))
        (values
         (block each-row
           (tuatara.syntax:with-decoder (decoder)
             (tuatara.text:with-octet-block (reused (* 1024 1024))
               (apply
                #'tuatara.text:map-line-slices
                (lambda (line s e start-column end-column line-end)
                  (declare (ignore start-column end-column))
                  (when (and halt (zerop (logand (incf rows) 1023)) (funcall halt)) (return-from each-row nil))
                  (let ((s (if wide line s)) (e (if wide line-end e)))
                    (unless (= s e)
                      (when (tuatara.syntax:map-slice-matches function rope (matcher-scanner matcher) line s e
                                                              :decoder decoder :texts texts)
                        (return-from each-row t)))))
                ;; from the start of the line FROM is in: the rows are read whole, and a
                ;; walk over the matches may begin just after one
                rope (tuatara.text:rope-line-start rope from) to
                (if wide 0 (block-scope-left scope)) (if wide 0 (block-scope-right scope))
                :block reused
                (tuatara.display:screen-slice-keys (block-scope-crlf scope) (block-scope-tab-width scope)))))
           nil)
         allowed))
      (let ((range (stretch-holding groups from to)))
        (cond ((or (null range) (= (car range) (cdr range))) (values nil allowed))
              (allowed
               (multiple-value-bind (stopped next)
                   (first-per-line-matches function rope matcher from to (max allowed (car range))
                                           :ends (eql to (cdr range)) :texts texts :halt halt :bound (cdr range))
                 (values stopped next)))
              (t (stretch-matches function rope matcher from to (eql to (cdr range)) texts halt (cdr range)))))))

(defun block-mapper (rope matcher block texts)
  "A job's mapper (REWRITE), a function of (FUNCTION FROM TO HALT), over the
rows of BLOCK, a BLOCK-SCOPE, in ROPE: FUNCTION is called with each match of
MATCHER within the block's columns on the rows from FROM below TO
\(PIECE-MATCHES), none starting before FROM, so that a walk may begin just after
a match. TEXTS is what the replacement needs of each match."
  (lambda (function from to halt)
    ;; PIECE-MATCHES reads FROM's row whole
    (piece-matches (lambda (s e text groups) (and (>= s from) (funcall function s e text groups)))
                   rope matcher block nil from to halt :texts texts)))

(defun block-matches (rope matcher block rows &key halt)
  "The matches of MATCHER within the columns of BLOCK, a BLOCK-SCOPE, on the
lines of ROPE that start in each of ROWS, (START . END) in order, as lists
\(START END TEXT GROUPS) in order, each row searched as PIECE-MATCHES searches
it. HALT is asked now and then whether to give way."
  (let ((found '()))
    (loop for (from . to) in rows
          do (piece-matches (lambda (s e text groups)
                              (push (list s e (or text (tuatara.text:rope-string rope :start s :end e)) groups) found)
                              nil)
                            rope matcher block nil from to halt :texts t))
    (nreverse found)))

(defparameter *block-asking-octets* 65536
  "About how many octets of a large rectangle's rows are read at once while a
replacement asks at each match in it (BLOCK-NEXT-MATCH).")

(defun block-next-match (buffer matcher block low high all &key stop)
  "A NEXT-MATCH for QUERY-REPLACE-LOOP over the rows of BLOCK, a BLOCK-SCOPE,
the lines of BUFFER from LOW below HIGH: from an offset, the next match within
the block's columns, without ALL the first on each row, each told where it
stands after the replacements made since (ASKED-WHERE-IT-STANDS). The rows are
read as the asking comes to them, about *BLOCK-ASKING-OCTETS* at a time, never
the block ahead: a row's part is matched as text of its own, so the rows are
not walked as one stretch is (PIECES-NEXT-MATCH). STOP is asked now and then
while rows are read, and :STOPPED is the answer then. As a second value, a
function of an offset giving four values for \\`!': the matches left on the
rows read, told where they stand now; where the rows not yet read begin (NIL
when all are read) and where the block ends, both as they stood when the
asking began; and how far the answers have moved them since."
  (let ((rope (tuatara.buffer:buffer-text buffer))
        (row low)
        (queue '()))
    (flet ((from (pos) (member-if (lambda (m) (>= (first m) pos)) queue))
           (read-rows ()
             ;; through the end of the line a batch's octets on; true when a key cut it short
             (let* ((to (min high (1+ (tuatara.text:rope-line-end rope (min (1- high) (+ row *block-asking-octets*))))))
                    (stopped nil)
                    (found (block-matches rope matcher block (list (cons row to))
                                          :halt (and stop (lambda () (and (funcall stop) (setf stopped t)))))))
               (unless stopped
                 (setf queue (if all found (first-per-line rope found))
                       row to))
               stopped)))
      (asked-where-it-stands
       buffer
       (lambda (pos)
         (loop
           (setf queue (from pos))
           (cond (queue (return (first queue)))
                 ((>= row high) (return nil))
                 ((read-rows) (return :stopped)))))
       (lambda (pos)
         (values (from pos) (and (< row high) row) high))))))

(defun piece-search (offsets rope matcher scope groups from to
                     &key limit counter allowed folds hidden halt seen count-on)
  "Find the matches of MATCHER in the piece of SCOPE from FROM below TO
\(PIECE-MATCHES, which takes ROPE, GROUPS, HALT and ALLOWED, the first match on
each line alone when ALLOWED is given), adding the start and end of each to
OFFSETS, an adjustable vector of fixnums: the one way a split's search reads a
piece, on the editor's thread and in the background. A match FOLDS hide any of
\(TUATARA.DISPLAY:FOLDS-HIDING) is left out and counted in the car of HIDDEN;
one that is the match last added, found again where two stretches meet, is
left out. The others are counted in the car of COUNTER (TALLY). With LIMIT the
search ends when the count reaches it, in this piece or another; with
COUNT-ON it goes on counting past LIMIT, keeping no more than LIMIT matches
here. SEEN, when given, is called with the end of every match come to. Two
values: true when the count reached LIMIT, and where the next first match on
a line may start."
  (multiple-value-bind (stopped after)
      (piece-matches (lambda (s e m g)
                       (declare (ignore g) (type fixnum s e))
                       (when seen (funcall seen e))
                       (let ((n (fill-pointer offsets)))
                         (cond ((eq m :passed))
                               ((and folds (tuatara.display:folds-hiding folds s e)) (tally hidden))
                               ((and (>= n 2) (= (aref offsets (- n 2)) s) (= (aref offsets (- n 1)) e)))
                               (t (when (or (null limit) (< n (* 2 limit)))
                                    (vector-push-extend s offsets)
                                    (vector-push-extend e offsets))
                                  (tally counter))))
                       (and limit (not count-on) (>= (car counter) limit)))
                     rope matcher scope groups from to halt :allowed allowed)
    (declare (ignore stopped))
    (values (and limit (>= (car counter) limit)) after)))

(define-record (search-rewrite (:include rewrite) (:constructor %make-search-rewrite) (:copier nil))
  "A REWRITE that writes nothing: a split's search for the matches of MATCHER
over SCOPE (START-SPLIT-SEARCH), its pieces those of GROUPS (SCOPE-GROUPS).
With FIRST-ONLY only the first match on each line is found. Each piece's
matches are kept at its place (INDEX) in FOUND. The matches FOLDS hide any of,
when FOLDS is not NIL, are counted in the car of HIDDEN, the others in the car
of COUNT. LIMIT is one more than may be held: the search stops when the count
reaches it. With COUNT-ON, for a pattern whose matches may run over a line's
end, a piece alone may count matches one scan of the scope does not find, so
the search goes on to the end and the count is judged once the pieces are
joined (MEND-SEAMS)."
  (matcher nil :documentation "The MATCHER JOB finds the matches of.")
  (first-only nil :documentation "True when JOB finds only the first match on each line.")
  (scope nil :documentation "What JOB searches: a list of (START . END) stretches or a BLOCK-SCOPE.")
  (groups nil :documentation "The stretches of the scope of JOB with their pieces (SCOPE-GROUPS).")
  (found nil :documentation "A vector holding each piece's matches of JOB, start and end offsets in pairs.")
  (index nil :documentation "A hash table of each piece of JOB to its place in FOUND.")
  (limit nil :documentation "One more than the most matches JOB may hold, NIL for no limit.")
  (count-on nil :documentation "True when JOB counts on past its LIMIT, to be judged when its pieces are joined.")
  (count nil :documentation "A cons whose car counts the matches JOB has found.")
  (content nil :documentation "The content number of the buffer of JOB as it began.")
  (folds nil :documentation "The folds of the buffer as JOB began, NIL when none.")
  (hidden nil :documentation "A cons whose car counts the matches JOB left out because a fold hides them."))

(defmethod write-piece ((job search-rewrite) piece)
  "Find the matches of JOB's MATCHER in PIECE (PIECE-SEARCH), with FIRST-ONLY
the first on each line from where the piece's ALLOWED says, and keep them at
the piece's place (INDEX) in FOUND. The job is stopped when the count reaches
its LIMIT, unless it counts on (COUNT-ON). A match may run past the piece's
end (MEND-SEAMS)."
  (start-piece job piece nil)
  (let ((cancel (rewrite-cancel job))
        (offsets (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (start (rewrite-piece-start piece))
        (end (rewrite-piece-end piece)))
    (multiple-value-bind (full after)
        (piece-search offsets (rewrite-rope job) (search-rewrite-matcher job) (search-rewrite-scope job)
                      (search-rewrite-groups job) start end
                      :limit (search-rewrite-limit job) :counter (search-rewrite-count job)
                      :allowed (and (search-rewrite-first-only job) (rewrite-piece-allowed piece))
                      :folds (search-rewrite-folds job) :hidden (search-rewrite-hidden job)
                      :halt (lambda () (car cancel)) :count-on (search-rewrite-count-on job)
                      :seen (lambda (e)
                              (setf (rewrite-piece-done piece) e
                                    (rewrite-piece-reach piece) (max e (rewrite-piece-reach piece)))))
      (when (and full (not (search-rewrite-count-on job))) (setf (car cancel) t))
      (setf (rewrite-piece-allowed-after piece) (or after start)))
    (setf (svref (search-rewrite-found job) (gethash piece (search-rewrite-index job))) offsets)
    (unless (car cancel) (setf (rewrite-piece-done piece) end))))

(defun cursors-standing (buffer)
  "Where the cursors of the split in force in BUFFER stand and what they
select, as a list of (START END CURSOR) positions in order; NIL when no split
is there. Positions, not places: a split settled meanwhile has new places
where the old stood."
  (and (split-here-p buffer)
       (loop for place across (split-places *split*)
             collect (multiple-value-bind (start end) (place-bounds buffer place)
                       (list start end (cursor-position buffer place))))))

(defun search-ended-here-p (buffer content standing)
  "Why what a search in the background found in BUFFER cannot be taken up now,
a message, or NIL when it can: BUFFER is still the one here, with the text it
had (CONTENT, its content number), in NORMAL state and with nothing asked. It
is busy too while something made meanwhile would be taken over: a selection,
a rectangle or a mark run, or a split or cursors other than those STANDING
when the search began (CURSORS-STANDING)."
  (flet ((not-held (why) (format nil (substitute-command-keys why :for-format t) (tuatara.buffer:buffer-name buffer))))
    (cond ((not (eq buffer (current-buffer)))
           (not-held "Not held: ~a was left while \\<normal>\\[split-selection] searched it"))
          ((not (eql content (tuatara.buffer:buffer-content-number buffer)))
           (not-held "Not held: ~a changed while \\<normal>\\[split-selection] searched it"))
          ((or (editor-minibuffer-active *editor*) (not (eq (modal-state buffer) :normal))
               (not (equal standing (cursors-standing buffer)))
               (tuatara.buffer:buffer-mark-active-p buffer) (mark-run-on-p))
           (not-held "Not held: ~a was busy when \\<normal>\\[split-selection] finished searching it")))))

(defun selection-given-back (buffer job selection)
  "Make active again in BUFFER the selection a search in the background, JOB
\(a SEARCH-REWRITE), let go as it began and now holds nothing of: SELECTION, as
\(POINT MARK RECTANGLE RECTANGLE-POINT), the last two what made it a
rectangle, or NIL. It comes back, a rectangle a rectangle again, when point
and mark are still there and nothing else was selected or made meanwhile, so
that the next command has what was searched. Two values: true when BUFFER
is as the search left it, and true when the selection is back."
  (let* ((untouched (and (eq buffer (current-buffer))
                         (eql (search-rewrite-content job) (tuatara.buffer:buffer-content-number buffer))
                         (not (split-here-p buffer))
                         (not (tuatara.buffer:buffer-mark-active-p buffer))))
         (back (and untouched selection
                    (eql (first selection) (tuatara.buffer:buffer-point buffer))
                    (eql (second selection) (tuatara.buffer:buffer-mark buffer)))))
    (when back
      (setf (tuatara.buffer:buffer-mark-active-p buffer) t
            (tuatara.buffer:buffer-local buffer :rectangle) (third selection)
            (tuatara.buffer:buffer-local buffer :rectangle-point) (fourth selection)))
    (values untouched back)))

(defun split-search-refusal (buffer job selection)
  "What a search in the background, JOB (a SEARCH-REWRITE), says when it found
more matches in BUFFER than may be held (TOO-MANY-MATCHES-WORDS). SELECTION,
the selection the search let go as it began, is given back
\(SELECTION-GIVEN-BACK), so that a replacement has the scope that was
searched, and only then, or with nothing selected to begin with, do the words
name the replacement."
  (multiple-value-bind (untouched back) (selection-given-back buffer job selection)
    (too-many-matches-words (1- (search-rewrite-limit job))
                            :replace (and untouched (or back (null selection)))
                            :folds (plusp (car (search-rewrite-hidden job))))))

(defun split-search-take-in (buffer regexp words reach job standing selection)
  "Hold as a split what JOB, a search in the background (SEARCH-REWRITE), found
in BUFFER, in order, the matches of REGEXP in the scope named WORDS that REACH
asks for (SPLIT-INPUT); as many as its LIMIT or more are refused
\(SPLIT-SEARCH-REFUSAL), the count being the one its pieces joined give. The
matches left alone because a fold hides them are said, as HOLD-SPLIT says
them. Only while the search can be taken up (SEARCH-ENDED-HERE-P, which takes
STANDING). When nothing is held, SELECTION, the selection the search let go
as it began, is given back (SELECTION-GIVEN-BACK), as a search done at once
leaves it. Returns what to say."
  (let ((found (search-rewrite-found job)))
    (cond ((>= (car (search-rewrite-count job)) (search-rewrite-limit job))
           (split-search-refusal buffer job selection))
          ((search-ended-here-p buffer (search-rewrite-content job) standing))
          (t (let* ((spans (loop for offsets across found
                                 nconc (loop for k from 0 below (length offsets) by 2
                                             collect (cons (aref offsets k) (aref offsets (1+ k))))))
                    (before *split*)
                    ;; point stays where moving about meanwhile left it: the verbs go to the places
                    (said (hold-split buffer regexp spans words reach
                                      :move nil :hidden (car (search-rewrite-hidden job)))))
               (if (eq *split* before)
                   (progn (selection-given-back buffer job selection) said)
                   (armed-between-commands said)))))))

(defun armed-between-commands (said)
  "Return SAID, after a transient map was set between commands: the next
command is asked whether it keeps it, as the one that set it would not be."
  (setf (editor-transient-fresh *editor*) nil)
  said)

(defun start-split-search (buffer regexp scope words reach)
  "Search SCOPE of BUFFER (a list of (START . END) stretches or a BLOCK-SCOPE),
named WORDS, for REGEXP in the background, the matches REACH asks for
\(SPLIT-INPUT: the first on each line without one), cut into pieces searched on
all but two cores at once, and hold the matches as a split when it ends
\(SPLIT-SEARCH-TAKE-IN). One more match than may be held (PLACE-LIMIT) is a
refusal: for a pattern kept within a line the search stops as it finds that
one; for one whose matches may run over a line's end it goes on to the end,
the count judged once its pieces are joined. A match that a fold hides any of
as the search starts is left out. Cursors standing in BUFFER stay while it
searches, and take its matches only when they still stand as they stood; a
selection is let go meanwhile, and made active again by a refusal. Returns
the job, or :QUEUED when another job runs or waits in BUFFER: it then waits
its turn, SCOPE followed meanwhile."
  (when (queue-if-busy buffer (job-words :search :doing (format nil "~a for ~a" words regexp)) (scope-positions scope)
                       (lambda (&rest positions)
                         (start-split-search buffer regexp (scope-at scope positions) words reach))
                       :shade (scope-shade buffer scope))
    (return-from start-split-search :queued))
  (multiple-value-bind (cap why) (place-limit)
    (let* ((rope (tuatara.buffer:buffer-text buffer))
           (matcher (split-matcher regexp (block-scope-p scope)))
           (groups (scope-groups rope scope))
           (pieces (coerce (loop for group in groups append (cdr group)) 'simple-vector))
           (index (let ((table (make-hash-table :test 'eq)))
                    (loop for piece across pieces for i from 0 do (setf (gethash piece table) i))
                    table))
           (standing (cursors-standing buffer))
           (selection (and (not standing) (tuatara.buffer:buffer-mark-active-p buffer)
                           (list (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-mark buffer)
                                 (tuatara.buffer:buffer-local buffer :rectangle)
                                 (tuatara.buffer:buffer-local buffer :rectangle-point))))
           (job (%make-search-rewrite
                 :buffer buffer :base (tuatara.buffer:buffer-version buffer) :rope rope
                 :low (car (car (first groups))) :high (cdr (car (car (last groups))))
                 :words (format nil "the matches of ~a" regexp)
                 :what (job-words :search :doing (format nil "~a for ~a" words regexp))
                 :count-only t :doing (job-words :search :doing)
                 :verb (job-words :search :verb (format nil "for ~a" regexp)) :leaves "nothing held"
                 :matcher matcher :first-only (null reach) :scope scope :groups groups
                 :found (make-array (length pieces) :initial-element #()) :index index
                 ;; one more than may be held: finding it is the refusal
                 :limit (1+ cap)
                 ;; a block's rows are searched each alone, as lines are
                 :count-on (not (or (block-scope-p scope) (matcher-within-line-p matcher)))
                 :count (list 0) :content (tuatara.buffer:buffer-content-number buffer)
                 :folds (tuatara.display:folds-now buffer) :hidden (list 0)
                 :report (lambda (job how changes seconds kept)
                           (declare (ignore changes seconds kept))
                           (ecase how
                             (:done (split-search-take-in buffer regexp words reach job standing selection))
                             ;; stopped at the limit, not by hand
                             (:stopped (and (>= (car (search-rewrite-count job)) (search-rewrite-limit job))
                                            (split-search-refusal buffer job selection)))))
                 :pieces pieces
                 :checkpoint *rewrite-checkpoint* :hook *rewrite-piece-hook*)))
      (launch-rewrite job "tuatara split" (format nil "~:d octets in ~d piece~:p, at most ~:d (~(~a~))"
                                                  (scope-extent scope) (length pieces) cap why))
      ;; the selection searched let go meanwhile: a key typed before the split comes acts at the
      ;; cursor, not on all of it
      (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)
      (say-in-background (job-words :search :doing (format nil "~a for ~a" words regexp))
                         "the split comes when it is done")
      job)))

;;; Writing at the places out of sight

(defvar *split-writers* '()
  "The jobs writing in the background at the places of splits they did not
hold, each (BUFFER JOB WORDS JOINS): JOB a REWRITE, or a QUEUED-JOB waiting its
turn, WORDS what the places are called, and JOINS the buffer's undo stack as
the verb left it at the places in sight, whose change the job's joins.")

(defun note-split-writer (buffer job words joins)
  "Note JOB, writing at the places of a split in BUFFER called WORDS (a
REWRITE, or :QUEUED when it waits its turn there), so that the buffer is not
saved before it is done; JOINS is the buffer's undo stack as the verb left
it at the places in sight, so that an undo of that stops the job
(STOP-SPLIT-WRITER)."
  (let ((entry (list buffer (if (eq job :queued) (car (last (queued-in buffer))) job) words joins)))
    (when (queued-job-p (second entry))
      ;; the job its turn starts takes the waiting one's place
      (let* ((queued (second entry)) (starter (queued-job-starter queued)))
        (setf (queued-job-starter queued)
              (lambda (&rest positions)
                (let ((started (apply starter positions)))
                  (when (rewrite-p started) (setf (second entry) started))
                  started)))))
    (when (second entry) (push entry *split-writers*))))

(defun split-writer (buffer)
  "The entry of *SPLIT-WRITERS* for a job writing at a split's places in
BUFFER that is not done yet: running, waiting its turn, or ended with its
result not yet taken in; NIL when none."
  (setf *split-writers*
        (remove-if-not (lambda (entry)
                         (let ((job (second entry)))
                           (if (queued-job-p job) (member job *job-queue*) (member job tuatara.runtime:*jobs*))))
                       *split-writers*))
  (find buffer *split-writers* :key #'first))

(defun stop-split-writer (buffer)
  "Before an undo in BUFFER that takes back what a split's verb did at the
places in sight: stop the job writing the same at the places out of sight, or
drop it from the queue when it waits its turn, so that the undo takes the verb
back whole and nothing is written behind it. A job that has ended, its result
not yet taken in, is stopped as well: it is taken in as stopped, its result
left out. Only while that change is the newest in BUFFER's undo history. Says
so, and returns true, when it stopped one."
  (let* ((writer (split-writer buffer))
         (job (second writer))
         (stack (tuatara.buffer:buffer-undo-stack buffer)))
    (when (and writer stack (fourth writer) (eq (cdr stack) (cdr (fourth writer)))
               (cond ((queued-job-p job) (drop-queued-job job) t)
                     ;; running, or ended and not taken in yet (SPLIT-WRITER)
                     (t (tuatara.runtime:job-stop job) t)))
      (message "The writing at ~a is stopped: they are as they were, and the undo takes back the places in sight"
               (third writer))
      t)))

(defun virtual-typed (typing)
  "What TYPING, a SPLIT-TYPING, deleted beside the places, for
WRITE-VIRTUAL-PLACES: how many characters, :BACK and :FORWARD, with the offsets
of their line breaks, :BACK-BREAKS and :FORWARD-BREAKS."
  (multiple-value-bind (before after) (edge-texts (split-typing-edges typing))
    (list :back (length before) :back-breaks (line-break-offsets before)
          :forward (length after) :forward-breaks (line-break-offsets after))))

(defun start-virtual-job (split &key typing kind)
  "Write at the places of SPLIT past its limit that it does not hold, in the
background, what was done at those it holds: what TYPING (a SPLIT-TYPING)
typed there, or KIND :DELETE, :WRAP or :UNWRAP.
The places held are left as they are, and the change joins theirs for undo
when nothing comes between. Says so; returns the job, :QUEUED or NIL."
  (let* ((b (split-buffer split))
         (virtual (split-virtual split))
         (typed (and typing (virtual-typed typing)))
         (joins (tuatara.buffer:buffer-undo-stack b)))
    (when (and typing (equal (split-typing-original typing) (split-text split)) (null (split-typing-edges typing))
               (not (eq (virtual-mode virtual) :clear)))
      (return-from start-virtual-job nil))
    (let ((job (write-virtual-places virtual split (or kind :type)
                                     :typed typed :text (if typing (split-text split) "")
                                     :skip (held-spans split) :joins joins)))
      (when job
        (setf (virtual-started virtual) t)
        (note-split-writer b job *virtual-words* joins)
        (say-in-background (job-words (or kind :type) :doing *virtual-words*)))
      job)))

(defun write-virtual-places (virtual split kind &key typed text skip joins)
  "Start the job writing on the rows of SPLIT past its limit that it holds no
cursor on, as VIRTUAL says, what was done at those it holds (START-LINES-JOB):
KIND :TYPE as TYPED says (VIRTUAL-TYPED), the primary place holding TEXT, or
:DELETE; the places of SKIP, held, left as they are, the change joining JOINS
for undo. A wrap (KIND :WRAP or :UNWRAP), and a deletion across a line's end,
are made only at the rows in sight. Returns the job, :QUEUED, or NIL, saying
why, when nothing is written."
  (cond ((member kind '(:wrap :unwrap))
         (message "~@(~a~) were left as they were: a wrap is made only at those in sight" *virtual-words*)
         nil)
        ((or (getf typed :back-breaks) (getf typed :forward-breaks))
         (message "~@(~a~) were left as they were: a deletion across a line's end is made only at those in sight"
                  *virtual-words*)
         nil)
        (t (start-lines-job (split-buffer split) virtual kind
                            :text text :back (or (getf typed :back) 0) :forward (or (getf typed :forward) 0)
                            :skip skip :joins joins))))
