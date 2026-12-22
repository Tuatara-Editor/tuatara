;;;; src/display/folds.lisp --- Folds: parts of a buffer hidden from its windows, an ellipsis in their place.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A buffer's folds are ranges of its text that its windows do not show: a
;;;; row reaching one shows an ellipsis and goes on after it. Each fold's ends
;;;; are anchors, so that it stays where it was through edits elsewhere; a
;;;; fold an edit empties goes. The text itself is never changed by folding,
;;;; and point is kept out of folds: moved into one, it goes to its start or,
;;;; going forward, its end. A mode's outline folds with them.
;;;;
;;;; The lines search filters hide are folds too, but of a kind of their own
;;;; (HIDE-RANGES): there may be millions of them, so they are kept in one
;;;; vector of offsets, carried through each change at once, rather than as
;;;; anchors; and the text they hide is never changed by an edit of what is
;;;; shown (HIDDEN-EDIT-P says which edits would).

(in-package #:tuatara.display)

(defun buffer-folds (buffer)
  "BUFFER's folds as ranges of octets, each (START . END), in order, those
that overlap or touch made one, those emptied by edits left out (FOLD-VECTOR):
a new list each time, its ranges never to be changed in place."
  (coerce (fold-vector buffer) 'list))

(defun put-fold-range (out members w start end folds)
  "Put the range from START below END, made by FOLDS, after the W ranges of
OUT, a vector of (START . END) in order, and MEMBERS, the folds of each, in no
order: joined to the last when it overlaps or touches it. Returns how many
ranges OUT holds then. O(length of FOLDS)."
  (if (and (plusp w) (<= start (cdr (svref out (1- w)))))
      (progn (setf (svref out (1- w)) (cons (car (svref out (1- w))) (max end (cdr (svref out (1- w)))))
                   (svref members (1- w)) (append folds (svref members (1- w))))
             w)
      (progn (setf (svref out w) (cons start end)
                   (svref members w) folds)
             (1+ w))))

(defun merge-fold-ranges (ranges)
  "RANGES, each (START END FOLDS), START below END and FOLDS the folds of the
buffer that make the range, in order of their starts: those that overlap or
touch made one (PUT-FOLD-RANGE), as two vectors in order, the ranges
\(START . END) and the folds that make each."
  (let* ((n (length ranges))
         (out (make-array n))
         (members (make-array n))
         (w 0))
    (loop for (start end folds) in ranges
          do (setf w (put-fold-range out members w start end folds)))
    (values (subseq out 0 w) (subseq members 0 w))))

(defun fold-ranges-at (folds version)
  "Each of FOLDS, a list of a buffer's folds, as (START END (FOLD)) in the text
of VERSION, those emptied left out, in order of their starts."
  (sort (loop for fold in folds
              for s = (tuatara.text:anchor-position (car fold) version)
              for e = (tuatara.text:anchor-position (cdr fold) version)
              when (< s e) collect (list s e (list fold)))
        #'< :key #'first))

(defun carry-fold-vector (ranges members batch version)
  "RANGES and MEMBERS, as MERGE-FOLD-RANGES gives them, in the text before
BATCH, carried through it to the text of VERSION, which it made: two new
vectors, or the same ones when every range ends before the first edit. Those
starting after the last edit move by what the edits add, those about the
edits are worked out again from their folds' ends, and those before them are
copied: O(ranges) at most, nothing for a change below every fold."
  (let ((n (tuatara.text:batch-edit-count batch)))
    (when (zerop n)
      (return-from carry-fold-vector (values ranges members)))
    (let* ((low (tuatara.text:batch-edit-start batch 0))
           (high (tuatara.text:batch-edit-end batch (1- n)))
           (delta (tuatara.text:batch-growth batch))
           (first (fold-index ranges (lambda (range) (>= (cdr range) low))))
           (after (fold-index ranges (lambda (range) (> (car range) high)))))
      (when (= first (length ranges))
        (return-from carry-fold-vector (values ranges members)))
      (let ((about (fold-ranges-at (loop for i from first below after append (svref members i)) version)))
        (multiple-value-bind (middle middle-members) (merge-fold-ranges about)
          (let* ((size (+ first (length middle) (- (length ranges) after)))
                 (out (make-array size))
                 (out-members (make-array size))
                 (w first))
            (replace out ranges :end2 first)
            (replace out-members members :end2 first)
            (flet ((put (start end folds)
                     (setf w (put-fold-range out out-members w start end folds))))
              (loop for range across middle
                    for folds across middle-members
                    do (put (car range) (cdr range) folds))
              (loop for i from after below (length ranges)
                    for range = (svref ranges i)
                    do (put (+ (car range) delta) (+ (cdr range) delta) (svref members i))))
            (if (= w size)
                (values out out-members)
                (values (subseq out 0 w) (subseq out-members 0 w)))))))))

(defun fold-region (buffer start end)
  "Hide the octets of BUFFER from START below END from its windows, an
ellipsis in their place."
  (when (< start end)
    (let ((version (tuatara.buffer:buffer-version buffer)))
      (push (cons (tuatara.text:make-anchor version start :bias :after)
                  (tuatara.text:make-anchor version end :bias :before))
            (tuatara.buffer:buffer-local buffer :folds)))))

(defun unfold-region (buffer start end)
  "Show again what BUFFER's folds hide from START below END: the folds
overlapping it go."
  (unfold-ranges buffer (vector (cons start end))))

(defun unfold-ranges (buffer ranges)
  "Show again what BUFFER's folds hide in RANGES, a vector of (START . END) in
order, none overlapping another: the folds overlapping any of them go, all in
one pass over the folds, each range found by halving."
  (when (plusp (length ranges))
    (let ((version (tuatara.buffer:buffer-version buffer)))
      (setf (tuatara.buffer:buffer-local buffer :folds)
            (remove-if (lambda (fold)
                         (let* ((s (tuatara.text:anchor-position (car fold) version))
                                (e (tuatara.text:anchor-position (cdr fold) version))
                                (i (fold-index ranges (lambda (range) (> (cdr range) s)))))
                           (or (>= s e) (and (< i (length ranges)) (< (car (svref ranges i)) e)))))
                       (tuatara.buffer:buffer-local buffer :folds))))))

(defun unfold-all (buffer)
  "Show all of BUFFER again: its folds go."
  (setf (tuatara.buffer:buffer-local buffer :folds) '()))

;;; Lines hidden by search filters

(define-record (hidden-ranges (:constructor make-hidden-ranges (version bounds leading)) (:copier nil))
  "The stretches of a buffer's text that search filters hide: BOUNDS, a
vector of fixnums holding the start and end of each in turn, in order and
apart, as offsets into the text of VERSION. Each starts at the line end of
the line shown before it and ends at the line end of its last line, or at the
end of the text; when LEADING is true, the first is of the lines hidden at
the start of the text, before any line shown, and runs from 0 to the start of
the first line shown (HIDDEN-LINES). TOUCHED is true once a change reached
into one of them, or replaced the whole text, which shows everything again."
  (version nil :documentation "The version of a text HIDDEN-RANGES' bounds are offsets into.")
  (bounds nil :type (simple-array fixnum (*)) :documentation "The start and end of each stretch hidden, in
turn, a vector of fixnums.")
  (leading nil :documentation "True when the first stretch of HIDDEN-RANGES hides the lines at the start of the
text, before any line shown.")
  (touched nil :documentation "True once a change reached into what HIDDEN-RANGES hides."))

(defun hide-ranges (buffer bounds &key version (leading nil leading-given))
  "Hide from BUFFER's windows the stretches of its text BOUNDS gives, a vector
of fixnums holding the start and end of each in turn, in order and apart, as
offsets into the text of VERSION (BUFFER's version now unless given). Those
hidden before are shown again. This is how the lines search filters leave out
are hidden, each stretch from the line end of a line shown to the line end of
the last line it hides; with LEADING true, the first stretch is of the lines
at the start of the text, before any line shown, and runs from 0 to the start
of the first line shown (HIDDEN-LINES). Without LEADING, a first stretch from
0 is taken as that kind as STRETCH-STARTS-TEXT-P reads it. NIL or an empty
vector hides nothing."
  (setf (tuatara.buffer:buffer-local buffer :hidden-ranges)
        (and bounds (plusp (length bounds))
             (let ((version (or version (tuatara.buffer:buffer-version buffer))))
               (make-hidden-ranges version (coerce bounds '(simple-array fixnum (*)))
                                   (if leading-given
                                       (and leading (zerop (aref bounds 0)))
                                       (stretch-starts-text-p (tuatara.text:version-rope version)
                                                              (aref bounds 0) (aref bounds 1))))))))

(defun line-start-after (rope at)
  "Where the line after the one ending at AT in ROPE starts: past the carriage
return and newline there, else past the one octet; the end of the text when AT
is there or past it."
  (let ((size (tuatara.text:rope-octet-length rope)))
    (cond ((>= at size) size)
          ((tuatara.text:rope-crlf-p rope at) (+ at 2))
          (t (1+ at)))))

(defun line-end-before (rope at crlf)
  "Where the text of the line ending just before AT, a line's start past the
first, ends in ROPE: at the carriage return before the newline when carriage
return and line feed (CRLF) are true and there is one, else at the newline."
  (if (and crlf (>= at 2) (tuatara.text:rope-crlf-p rope (- at 2))) (- at 2) (1- at)))

(defun stretch-starts-text-p (rope start end)
  "True when the stretch of ROPE from START to END, as HIDE-RANGES takes one
it is not told the kind of, hides the lines at the start of the text, before
any line shown: it starts at 0, and does not end at a line end before the end
of the text while the text starts with one, as a stretch after an empty first
line shown does. A stretch from 0 to the end of a text that starts with a
line end and ends with none may be either kind; it is taken as this one."
  (let ((size (tuatara.text:rope-octet-length rope)))
    (flet ((line-end-p (at) (member (tuatara.text:rope-octet rope at) '(10 13))))
      (and (zerop start) (or (>= end size) (not (line-end-p 0)) (not (line-end-p end))) t))))

(defun hidden-lines (rope start end leading)
  "The lines of ROPE the stretch from START to END hides (HIDE-RANGES), each
whole with its line end, as three values: where the first of them starts,
where the line shown after them starts (the end of the text when none is),
and true when no line is shown before them, the stretch starting the text.
LEADING is true when the first of the stretches hidden hides the lines at
the start of the text (HIDDEN-LEADING-P); such a stretch runs from 0 to the
start of the first line shown. A stretch from 0 is of the other kind, after
an empty first line shown, when LEADING is false. O(log n)."
  (if (and leading (zerop start))
      (values 0 end t)
      (values (line-start-after rope start) (line-start-after rope end) nil)))

(defun hidden-edit-p (a z start end rope leading &optional octets (from 0) (to (length octets)))
  "True when an edit to be made to ROPE, taking away the octets from A below Z
and putting in the octets of OCTETS from FROM below TO (none when OCTETS is
NIL), would change a line hidden by the stretch from START to END (HIDE-RANGES,
HIDDEN-LINES, with LEADING as it takes it): an insertion inside its lines, or
at the line end of the last of them unless what goes in begins a line of its
own; a deletion or replacement reaching into them or taking the line end after
them. The line end it starts at may go with whole lines shown before it,
deleted from a line's start or put in place by whole lines, as when a line
shown is killed whole or the lines shown are sorted. Nothing goes in before the
lines hidden at the start of the text."
  (let ((first (and octets (< from to) (aref octets from)))
        (last (and octets (< from to) (aref octets (1- to))))
        (size (tuatara.text:rope-octet-length rope)))
    (multiple-value-bind (lines-start shown-after leading) (hidden-lines rope start end leading)
      (let (;; the line end of the last line hidden, where a line may begin
            (last-end (cond ((not leading) end)
                            ((and (= shown-after size) (not (tuatara.text:rope-line-start-p rope size))) size))))
        (if (= a z)
            (and first
                 (or (< (if leading -1 start) a shown-after) (eql a last-end))
                 (not (and (eql a last-end) (member first '(10 13)))))
            (and (< a shown-after) (or leading (> z start))
                 (not (and (not leading) (= z lines-start) (<= a start)
                           (or (zerop a) (= (1- a) (tuatara.text:rope-line-end rope (1- a))))
                           (or (not first) (member last '(10 13)))))))))))

(defun map-hidden-bounds (bounds leading batch rope crlf after)
  "BOUNDS, as HIDE-RANGES takes them, in ROPE, the first of them hiding the
lines at the start of the text when LEADING is true, carried through BATCH,
the edits made to ROPE, giving the text AFTER, its lines ended by a carriage
return and a newline when CRLF is true: a new vector, BOUNDS left as they
were, true as a second value when an edit reached into one of them
\(HIDDEN-EDIT-P), and as a third whether the first of the new stretches
hides the lines at the start of the text. A stretch whose first line end was
deleted with the whole lines shown before it starts at the line end before
those lines, or starts the text when they were the first; stretches meeting are made one, those
emptied go. The stretches before the first edit are copied as they are,
those after the last moved by what the edits add, and only those about the
edits mapped one by one: O(stretches + edits × log edits)."
  (declare (type (simple-array fixnum (*)) bounds))
  (let ((n (tuatara.text:batch-edit-count batch)))
    (if (zerop n)
        (values bounds nil leading)
        (let* ((low (tuatara.text:batch-edit-start batch 0))
               (high (tuatara.text:batch-edit-end batch (1- n)))
               (delta (tuatara.text:batch-growth batch))
               (out (make-array (length bounds) :element-type 'fixnum))
               ;; a line end of two octets is reached from the one after it
               (w (* 2 (hidden-index bounds (lambda (s e) (declare (ignore s)) (>= (+ e 2) low)))))
               (leading-out (and (plusp w) leading))
               (k 0) (touched nil))
          (declare (type fixnum low high delta w k))
          (replace out bounds :end2 w)
          (flet ((put (s e starts-text)
                   (declare (type fixnum s e))
                   (cond ((>= s e))
                         ((and (plusp w) (<= s (aref out (1- w))))
                          ;; a stretch made one with the lines hidden at the start of the text ends where they do
                          (setf (aref out (1- w)) (max (if (and leading-out (= w 2) (not starts-text))
                                                           (line-start-after after e)
                                                           e)
                                                       (aref out (1- w)))))
                         (t (setf (aref out w) s (aref out (1+ w)) e)
                            (when (zerop w) (setf leading-out starts-text))
                            (incf w 2)))))
            (loop for i of-type fixnum from w below (length bounds) by 2
                  for s of-type fixnum = (aref bounds i)
                  for e of-type fixnum = (aref bounds (1+ i))
                  ;; only the first stretch may start the text
                  for starts-text = (and leading (zerop i))
                  do (if (> s high)
                         (put (+ s delta) (+ e delta) starts-text)
                         (let ((lines-start (hidden-lines rope s e starts-text)))
                           (loop while (and (< k n) (< (tuatara.text:batch-edit-end batch k) s)) do (incf k))
                           (let ((ns (tuatara.text:map-position s batch :after))
                                 (ne (tuatara.text:map-position e batch :before))
                                 (gone-before nil))
                             (loop for j from k below n
                                   for a = (tuatara.text:batch-edit-start batch j)
                                   for z = (tuatara.text:batch-edit-end batch j)
                                   while (<= a (1+ e))
                                   do (cond ((multiple-value-call #'hidden-edit-p a z s e rope starts-text
                                               (tuatara.text:batch-edit-insert batch j))
                                             (setf touched t))
                                            ;; the line end it starts at went with the lines before it
                                            ((and (not starts-text) (<= a s) (= z lines-start))
                                             (setf gone-before t))))
                             (cond ((not gone-before) (put ns ne starts-text))
                                   ((zerop ns) (put 0 (line-start-after after ne) t))
                                   (t (put (line-end-before after ns crlf) ne nil))))))))
          (values (if (= w (length out)) out (subseq out 0 w)) touched (and (plusp w) leading-out))))))

(defun hidden-bounds (buffer)
  "The stretches search filters hide of BUFFER's text (HIDE-RANGES), as
offsets into its text as it is now: a vector of fixnums, the start and end of
each in turn; NIL when there are none. Carried through each change once,
when next asked for (MAP-HIDDEN-BOUNDS); a change of the whole text shows
everything again."
  (let ((hidden (tuatara.buffer:buffer-local buffer :hidden-ranges)))
    (when hidden
      (let* ((now (tuatara.buffer:buffer-version buffer))
             (before (hidden-ranges-version hidden))
             (batches (tuatara.text:version-batches before now)))
        (cond ((eq batches :whole)
               (setf (hidden-ranges-bounds hidden) (make-array 0 :element-type 'fixnum)
                     (hidden-ranges-leading hidden) nil
                     (hidden-ranges-touched hidden) t))
              (batches
               ;; the text each batch was made to: the first, the text the bounds were of; the others made
               ;; again from the text now back, as no version holds a later text
               (let ((ropes (let ((rope (tuatara.text:version-rope now)) (ropes '()))
                              (dolist (batch (reverse (rest batches)) (cons (tuatara.text:version-rope before) ropes))
                                (push (setf rope (tuatara.text:batch-rope-before batch rope)) ropes))))
                     (crlf (tuatara.buffer:buffer-crlf-p buffer)))
                 (loop for batch in batches
                       for (rope after) on (append ropes (list (tuatara.text:version-rope now)))
                       do (multiple-value-bind (bounds touched leading)
                              (map-hidden-bounds (hidden-ranges-bounds hidden) (hidden-ranges-leading hidden)
                                                 batch rope crlf after)
                            (setf (hidden-ranges-bounds hidden) bounds
                                  (hidden-ranges-leading hidden) leading)
                            (when touched (setf (hidden-ranges-touched hidden) t)))))))
        (setf (hidden-ranges-version hidden) now)
        (let ((bounds (hidden-ranges-bounds hidden)))
          (and (plusp (length bounds)) bounds))))))

(defun hidden-leading-p (buffer)
  "True when the first stretch search filters hide of BUFFER's text
\(HIDDEN-BOUNDS) hides the lines at the start of the text, before any line
shown, and so runs from 0 to the start of the first line shown."
  (let ((hidden (tuatara.buffer:buffer-local buffer :hidden-ranges)))
    (and hidden (hidden-bounds buffer) (hidden-ranges-leading hidden))))

(defun hidden-touched-p (buffer)
  "True when a change reached into what search filters hide of BUFFER
\(HIDE-RANGES) since they were last set, or replaced its whole text."
  (let ((hidden (tuatara.buffer:buffer-local buffer :hidden-ranges)))
    (and hidden (progn (hidden-bounds buffer) (hidden-ranges-touched hidden)))))

(defun shown-parts (buffer start end)
  "The parts of BUFFER's text from START below END that search filters do not
hide (HIDE-RANGES), a list of (START . END) in order: all of it when they
hide none of it. The lines they hide are left out whole, each with its line
end (HIDDEN-LINES), a carriage return and newline together, so that a part
ending with a line shown ends after that line's line end, and the parts one
after another are the lines shown. O(log n) in the stretches hidden, and the
stretches inside."
  (let ((bounds (hidden-bounds buffer)))
    (if (null bounds)
        (list (cons start end))
        (let ((rope (tuatara.buffer:buffer-text buffer)) (parts '()) (at start) (leading (hidden-leading-p buffer)))
          (loop for k from (hidden-index bounds (lambda (s e) (declare (ignore s)) (>= (+ e 2) start)))
                for stretch = (hidden-stretch bounds k)
                while stretch
                do (multiple-value-bind (from to) (hidden-lines rope (car stretch) (cdr stretch) leading)
                     (when (>= from end) (loop-finish))
                     (when (< at from) (push (cons at from) parts))
                     (setf at (max at to))))
          (when (< at end) (push (cons at end) parts))
          (nreverse parts)))))

(defun row-shown-span (row shown)
  "Two values: the first octet ROW shows, past what a line scrolled sideways
hides and what stands for no character before it (an indentation that is no
text), and the end of what it shows; with SHOWN, or for a row cut short, where
what it shows ends, else its line's end. Complexity: O(the row's width)."
  (let* ((bytes (row-bytes row))
         (start (if (row-mixed row)
                    (let ((low most-positive-fixnum))
                      (loop for byte across bytes when (>= byte 0) do (setf low (min low byte)))
                      (if (< low most-positive-fixnum) low (row-start row)))
                    (or (find-if-not #'minusp bytes) (row-start row)))))
    (values start (max start (row-shown-end row) (if (or shown (row-truncated-p row)) 0 (row-end row))))))

(defun note-shown-spans (rows kept &key shown)
  "The octets each of ROWS shows (ROW-SHOWN-SPAN, with SHOWN), as a vector of
fixnums, a start and an end for each row in turn, written into KEPT, the vector
this gave for the same window before (NIL the first time) when it has room; and
true as a second value when they are not the ones KEPT held. For a function
painting the text of a window to keep what it found from one frame to the next,
found again only when the octets shown change. Complexity: O(rows and their
width); no garbage when the number of rows is the same."
  (let* ((n (* 2 (length rows)))
         (spans (if (and kept (= (length kept) n)) kept (make-array n :element-type 'fixnum :initial-element -1)))
         (changed (not (eq spans kept))))
    (declare (type (simple-array fixnum (*)) spans))
    (loop for row across rows
          for i fixnum from 0 by 2
          do (multiple-value-bind (start end) (row-shown-span row shown)
               (unless (and (= start (aref spans i)) (= end (aref spans (1+ i))))
                 (setf changed t (aref spans i) start (aref spans (1+ i)) end))))
    (values spans changed)))

(defun shown-ranges (rows &key (join 4096) shown buffer)
  "The octets ROWS show, as a list of (START . END) in order, rows less than
JOIN octets apart joined: a screen of lines is one range, a line of megabytes
cut short on screen (a minified script) only what of it shows. With SHOWN, a
row's range ends where what it shows does, never at its line's end. With
BUFFER, the buffer the rows show, what its search filters and its folds hide
in the rows and between them is left out (UNHIDDEN-PARTS). Complexity: O(rows),
and O(log n) in what is hidden for each range."
  (let ((ranges '()))
    (loop for row across rows
          do (multiple-value-bind (start end) (row-shown-span row shown)
               (cond ((and ranges (< (- start (cdr (first ranges))) join))
                      (setf (cdr (first ranges)) (max end (cdr (first ranges)))))
                     ;; a row showing nothing, past the end of the text, adds nothing
                     ((< start end) (push (cons start end) ranges)))))
    (if buffer
        (loop for (start . end) in (nreverse ranges)
              nconc (unhidden-parts buffer start end))
        (nreverse ranges))))

(defun unfolded-parts (buffer start end)
  "The parts of BUFFER's text from START below END that its folds do not
hide, a list of (START . END) in order. O(log n) in the folds, and the folds
inside."
  (let ((folds (if (tuatara.buffer:buffer-local buffer :folds) (fold-vector buffer) #()))
        (parts '()) (at start))
    (loop for k from (fold-index folds (lambda (fold) (> (cdr fold) start))) below (length folds)
          for (s . e) = (svref folds k)
          while (< s end)
          do (when (< at s) (push (cons at s) parts))
             (setf at (max at e)))
    (when (< at end) (push (cons at end) parts))
    (nreverse parts)))

(defun unhidden-parts (buffer start end)
  "The parts of BUFFER's text from START below END that neither its search
filters (SHOWN-PARTS) nor its folds (UNFOLDED-PARTS) hide, a list of (START .
END) in order: all of it when nothing there is hidden. The lines shown are
those that begin in a part. Complexity: O(log n) in the stretches hidden and
the folds, and the ones inside."
  (let ((shown (shown-parts buffer start end))
        (unfolded (unfolded-parts buffer start end))
        (parts '()))
    ;; the two lists are in order and each part apart: walk them side by side
    (loop while (and shown unfolded)
          do (let ((from (max (car (first shown)) (car (first unfolded))))
                   (to (min (cdr (first shown)) (cdr (first unfolded)))))
               (when (< from to) (push (cons from to) parts))
               (if (< (cdr (first shown)) (cdr (first unfolded))) (pop shown) (pop unfolded))))
    (nreverse parts)))

(defun lines-left-out (buffer start end parts)
  "How many lines of BUFFER from START below END are not in PARTS, the parts
of it shown as SHOWN-PARTS gives them: the lines search filters hide there."
  (let ((count 0) (at start))
    (flet ((gap (a b)
             (when (< a b)
               (incf count (1+ (- (tuatara.buffer:buffer-line-number buffer (1- b))
                                  (tuatara.buffer:buffer-line-number buffer a)))))))
      (loop for (s . e) in parts do (gap at s) (setf at e))
      (gap at end))
    count))

(defun buffer-hides-p (buffer)
  "True when any of BUFFER's text is hidden from its windows: by folds, or
by search filters."
  (and (or (tuatara.buffer:buffer-local buffer :folds) (hidden-bounds buffer)) t))

(defun hidden-index (bounds test)
  "The index of the first stretch of BOUNDS (as HIDE-RANGES takes them) for
which TEST, a function of its start and end, holds, TEST holding for every
one after one it holds for; the number of stretches when none. O(log n)."
  (declare (type (simple-array fixnum (*)) bounds) (type function test))
  (tuatara.runtime:bisect (k 0 (ash (length bounds) -1))
                          (not (funcall test (aref bounds (* 2 k)) (aref bounds (1+ (* 2 k)))))))

(defun hidden-stretch (bounds k)
  "Stretch K of BOUNDS as (START . END), or NIL past the last."
  (and (< (* 2 k) (length bounds)) (cons (aref bounds (* 2 k)) (aref bounds (1+ (* 2 k))))))

(defun hidden-stretch-at (bounds position)
  "The stretch of BOUNDS, the stretches search filters hide as HIDDEN-BOUNDS
gives them, that hides POSITION, as (START . END): its start hidden, its end
not. NIL when none does. O(log n)."
  (let ((stretch (hidden-stretch bounds (hidden-index bounds (lambda (s e) (declare (ignore s)) (> e position))))))
    (and stretch (<= (car stretch) position) stretch)))

(defun hidden-around (buffer position)
  "The stretch hidden by search filters (HIDE-RANGES) that POSITION of
BUFFER is inside of, as (START . END): after its start and before the start
of the line shown after it (HIDDEN-LINES), so at its end too, since what is
typed there would go on the last line it hides; from the start of the text
for the lines hidden there. NIL when there is none. O(log n)."
  (let ((bounds (hidden-bounds buffer)))
    (when bounds
      (let* ((k (1- (hidden-index bounds (lambda (s e) (declare (ignore e)) (> s position)))))
             (stretch (and (>= k 0) (hidden-stretch bounds k))))
        (when stretch
          (multiple-value-bind (from to leading)
              (hidden-lines (tuatara.buffer:buffer-text buffer) (car stretch) (cdr stretch) (hidden-leading-p buffer))
            (declare (ignore from))
            (and (< position to) (or leading (< (car stretch) position)) stretch)))))))

(defun fold-at (buffer position)
  "The fold of BUFFER holding POSITION, inside it (not at its start), as
\(START . END), or NIL (FOLD-HIDING). O(log n) in the folds."
  (let ((fold (fold-hiding buffer position)))
    (and fold (< (car fold) position) fold)))

(defun point-out-of-folds (buffer previous)
  "Move BUFFER's point out of the fold it is inside, if any: when it came from
before the fold (PREVIOUS, where it was), on past it, to the start of the line
after it; else back to its start, at the end of the line it hides the rest of.
Out of the lines search filters hide (HIDDEN-AROUND) the same way: on to the
line after them, or back to the end of the line shown before them, which is
also where point goes when no line follows them; always on from the lines
hidden at the start of the text."
  (let ((hidden (hidden-around buffer (tuatara.buffer:buffer-point buffer))))
    (when hidden
      (multiple-value-bind (from to leading)
          (hidden-lines (tuatara.buffer:buffer-text buffer) (car hidden) (cdr hidden) (hidden-leading-p buffer))
        (declare (ignore from))
        (setf (tuatara.buffer:buffer-point buffer)
              (if (or leading
                      (and previous (<= previous (car hidden)) (< (cdr hidden) (tuatara.buffer:buffer-size buffer))))
                  to
                  (car hidden))))))
  (let* ((point (tuatara.buffer:buffer-point buffer))
         (fold (and (tuatara.buffer:buffer-local buffer :folds) (fold-at buffer point))))
    (when fold
      (setf (tuatara.buffer:buffer-point buffer)
            (if (and previous (<= previous (car fold)))
                (let ((rope (tuatara.buffer:buffer-text buffer)) (end (cdr fold)))
                  (if (or (= end (tuatara.text:rope-line-end rope end)) (tuatara.text:rope-crlf-p rope end))
                      (line-start-after rope end)
                      end))
                (car fold))))))

;;; Finding folds by halving, and the lines a window shows

(defun fold-vector (buffer)
  "BUFFER's folds as ranges of octets, each (START . END), in a vector in
order, to find one by halving: those that overlap or touch made one, those
emptied by edits left out. Kept, and carried through each change once when
next asked for (CARRY-FOLD-VECTOR), so that an edit costs nothing for the
folds before it; made again from the folds when they change or the whole
text was swapped. Never to be changed in place."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (folds (tuatara.buffer:buffer-local buffer :folds))
         (kept (tuatara.buffer:buffer-local buffer 'folds-merged)))
    (destructuring-bind (&optional kept-version kept-folds ranges members) kept
      (cond ((and kept (eq kept-folds folds) (eq kept-version version))
             ranges)
            (t
             (let ((batches (and kept (eq kept-folds folds) (tuatara.text:version-batches kept-version version))))
               (if (and (consp batches) (null (rest batches)))
                   (multiple-value-setq (ranges members) (carry-fold-vector ranges members (first batches) version))
                   (multiple-value-setq (ranges members) (merge-fold-ranges (fold-ranges-at folds version)))))
             (setf (tuatara.buffer:buffer-local buffer 'folds-merged) (list version folds ranges members))
             ranges)))))

(defun fold-index (folds test)
  "The index of the first of FOLDS, a vector of them in order, for which TEST
holds, TEST holding for every fold after one it holds for; the length of FOLDS
when it holds for none. Halving: O(log n)."
  (tuatara.runtime:bisect (mid 0 (length folds)) (not (funcall test (svref folds mid)))))

(defun fold-hiding (buffer position &optional (hidden t))
  "The fold of BUFFER that hides the octet at POSITION, as (START . END), or
NIL: its start is hidden too, its end is not. Unless HIDDEN is NIL, the lines
search filters hide are such folds too (HIDE-RANGES), true as a second value
then. O(log n) in the folds."
  (or (when (tuatara.buffer:buffer-local buffer :folds)
        (let* ((folds (fold-vector buffer))
               (i (fold-index folds (lambda (fold) (> (cdr fold) position)))))
          (and (< i (length folds)) (<= (car (svref folds i)) position) (svref folds i))))
      (let* ((bounds (and hidden (hidden-bounds buffer)))
             (stretch (and bounds (hidden-stretch-at bounds position))))
        (and stretch (values stretch t)))))

(defun range-folded-p (buffer start end)
  "True when one fold of BUFFER hides the whole of the octets from START to
END: the last fold starting at or before START, when it reaches END. O(log n)
in the folds."
  (when (tuatara.buffer:buffer-local buffer :folds)
    (let* ((folds (fold-vector buffer))
           (i (fold-index folds (lambda (fold) (> (car fold) start)))))
      (and (plusp i) (>= (cdr (svref folds (1- i))) end)))))

(defun nearer-stretch (fold stretch later)
  "Of FOLD and STRETCH, each (START . END) or NIL, the one starting first, or
with LATER the one starting last; the other when one is NIL."
  (cond ((null fold) stretch)
        ((null stretch) fold)
        ((if later (> (car stretch) (car fold)) (< (car stretch) (car fold))) stretch)
        (t fold)))

(defun fold-from (buffer position)
  "The first fold of BUFFER starting at POSITION or after it, as (START .
END), or NIL; the lines search filters hide count as folds."
  (let ((fold (when (tuatara.buffer:buffer-local buffer :folds)
                (let* ((folds (fold-vector buffer))
                       (i (fold-index folds (lambda (fold) (>= (car fold) position)))))
                  (and (< i (length folds)) (svref folds i)))))
        (stretch (let ((bounds (hidden-bounds buffer)))
                   (and bounds
                        (hidden-stretch bounds
                                        (hidden-index bounds (lambda (s e) (declare (ignore e)) (>= s position))))))))
    (nearer-stretch fold stretch nil)))

(defun fold-before (buffer position)
  "The last fold of BUFFER starting before POSITION, as (START . END), or
NIL; the lines search filters hide count as folds."
  (let ((fold (when (tuatara.buffer:buffer-local buffer :folds)
                (let* ((folds (fold-vector buffer))
                       (i (fold-index folds (lambda (fold) (>= (car fold) position)))))
                  (and (plusp i) (svref folds (1- i))))))
        (stretch (let ((bounds (hidden-bounds buffer)))
                   (when bounds
                     (let ((k (hidden-index bounds (lambda (s e) (declare (ignore e)) (>= s position)))))
                       (and (plusp k) (hidden-stretch bounds (1- k))))))))
    (nearer-stretch fold stretch t)))

(define-record (fold-set (:constructor make-fold-set (folds bounds leading rope)) (:copier nil))
  "A buffer's folds as they stand at a moment (FOLDS-NOW): FOLDS, a vector of (START
. END) in order; BOUNDS, the stretches search filters hide, as HIDE-RANGES
takes them, or NIL, the first hiding the lines at the start of the text when
LEADING is true; ROPE, the text they are in."
  (folds #() :type simple-vector :documentation "The folds of a FOLD-SET, a vector of (START . END) in order.")
  (bounds nil :documentation "The stretches search filters hide in a FOLD-SET, or NIL.")
  (leading nil :documentation "True when the first stretch of a FOLD-SET's BOUNDS hides the lines at the start of
the text (HIDDEN-LEADING-P).")
  (rope nil :documentation "The text a FOLD-SET's folds are in."))

(defun folds-cut (now start end)
  "The first fold of NOW, a FOLD-SET as FOLDS-NOW gives it, that deleting the
octets from START below END would cut into, taking some of the text it hides
but not all of it, as (START . END), or NIL when that deletion takes every fold it touches
whole or touches none. A stretch search filters hide is cut by any deletion
that would change what it hides (HIDDEN-EDIT-P), whole or not, :HIDDEN as a
second value then. Only the folds in that stretch are looked at: O(log n)
in the folds."
  (when (< start end)
    (let* ((folds (fold-set-folds now))
           (i (fold-index folds (lambda (fold) (> (cdr fold) start)))))
      (or (loop for k from i below (length folds)
                for fold = (svref folds k)
                while (< (car fold) end)
                unless (and (<= start (car fold)) (<= (cdr fold) end)) return fold)
          (let ((bounds (fold-set-bounds now)))
            (when bounds
              (loop for k from (hidden-index bounds (lambda (s e) (declare (ignore s)) (>= (1+ e) start)))
                    for stretch = (hidden-stretch bounds k)
                    while (and stretch (< (car stretch) end))
                    when (hidden-edit-p start end (car stretch) (cdr stretch)
                                        (fold-set-rope now) (fold-set-leading now))
                      return (values stretch :hidden))))))))

(defun folds-hiding (now start end)
  "The first fold of NOW, a FOLD-SET as FOLDS-NOW gives it, that hides any of
the octets from START below END, as (START . END), the lines search filters
hide counted too; for an empty stretch, START equal to END, the fold START is
inside of (not at its start). NIL when all of the stretch is shown. O(log n)
in the folds."
  (let* ((folds (fold-set-folds now))
         (i (fold-index folds (lambda (fold) (> (cdr fold) start)))))
    (or (and (< i (length folds)) (< (car (svref folds i)) end) (svref folds i))
        (let ((bounds (fold-set-bounds now)))
          (when bounds
            (let ((stretch (hidden-stretch bounds
                                           (hidden-index bounds (lambda (s e) (declare (ignore s)) (> e start))))))
              (and stretch (< (car stretch) end) stretch)))))))

(defun filters-hide-line-p (now line)
  "True when search filters hide the line starting at octet LINE
\(HIDDEN-LINES), the first line among them, as NOW, which FOLDS-NOW gives,
has it; a fold does not count. O(log n) in the stretches hidden."
  (let ((bounds (fold-set-bounds now)))
    (and bounds
         (loop for k from (hidden-index bounds (lambda (s e) (declare (ignore s)) (>= (+ e 2) line)))
                 below (ash (length bounds) -1)
               do (multiple-value-bind (from to)
                      (hidden-lines (fold-set-rope now) (aref bounds (* 2 k)) (aref bounds (1+ (* 2 k)))
                                    (fold-set-leading now))
                    (cond ((> from line) (return nil))
                          ((< line to) (return t))))))))

(defun folds-hide-line-p (now line)
  "True when NOW, as FOLDS-NOW gives it, hides the line starting at octet
LINE: a fold hides the line end before it, so that a window shows the line
with the one before it, passing over it, or search filters hide the line
\(FILTERS-HIDE-LINE-P). O(log n) in the folds and the stretches hidden."
  (let ((folds (fold-set-folds now)))
    (or (and (plusp line)
             (let ((i (fold-index folds (lambda (fold) (>= (cdr fold) line)))))
               (and (< i (length folds)) (< (car (svref folds i)) line))))
        (filters-hide-line-p now line))))

(defun hold-folds (buffer spans)
  "Have BUFFER's folds keep hidden what is written at the edges of those of
SPANS (a sequence, each (START . END) or (START END)) that a fold hides any of
\(FOLDS-HIDING): a fold starting where such a stretch starts stays before text
put in there, and one ending where it ends takes text put in there in. Returns
the folds' ends so changed, for RELEASE-FOLDS to put back once the writing is
done; NIL when BUFFER has no folds. O(f + s) in the folds and the stretches."
  (let ((folds (folds-now buffer)))
    (when folds
      (let ((starts (make-hash-table)) (ends (make-hash-table))
            (version (tuatara.buffer:buffer-version buffer))
            (changed '()))
        (map nil (lambda (span)
                   (let ((s (car span)) (e (if (consp (cdr span)) (cadr span) (cdr span))))
                     (when (folds-hiding folds s e)
                       (setf (gethash s starts) t (gethash e ends) t))))
             spans)
        (when (plusp (+ (hash-table-count starts) (hash-table-count ends)))
          (dolist (fold (tuatara.buffer:buffer-local buffer :folds))
            (destructuring-bind (start . end) fold
              (when (and (gethash (tuatara.text:anchor-position start version) starts)
                         (eq (tuatara.text:anchor-bias start) :after))
                (setf (tuatara.text:anchor-bias start) :before)
                (push start changed))
              (when (and (gethash (tuatara.text:anchor-position end version) ends)
                         (eq (tuatara.text:anchor-bias end) :before))
                (setf (tuatara.text:anchor-bias end) :after)
                (push end changed)))))
        changed))))

(defun release-folds (buffer held)
  "Put back the ends of BUFFER's folds that HOLD-FOLDS changed, HELD, now that
what was written at them is in BUFFER's text: a fold's start goes after text
put in at it again, its end stays before it."
  (let ((version (tuatara.buffer:buffer-version buffer)))
    (dolist (anchor held)
      ;; brought to the text now first, so that its new bias counts only for what is put in from here
      (tuatara.text:anchor-position anchor version)
      (setf (tuatara.text:anchor-bias anchor) (if (eq (tuatara.text:anchor-bias anchor) :before) :after :before)))))

(defun folds-now (buffer)
  "What of BUFFER's text is hidden from its windows now, by its folds and by
search filters: NIL when nothing is, else a FOLD-SET that stays as it is
while the buffer changes, for a job in the background reading the text as it
is now to ask which lines were hidden (FOLDS-HIDE-LINE-P) or what a
deletion would cut into (FOLDS-CUT). O(1) when nothing changed since it was
last asked for."
  (let ((folds (if (tuatara.buffer:buffer-local buffer :folds) (fold-vector buffer) #()))
        (bounds (hidden-bounds buffer)))
    (when (or bounds (plusp (length folds)))
      (make-fold-set folds bounds (hidden-leading-p buffer) (tuatara.buffer:buffer-text buffer)))))

(defun visible-line-start (buffer position &key (hidden t))
  "The start of the line a window shows POSITION of BUFFER on: the start of
its line, or where the folds that hide that line's start leave off, the line
whose end they hide. With HIDDEN NIL the lines search filters hide are not
taken with the line before them, as when that line is taken by itself."
  (let ((start (tuatara.buffer:buffer-line-start buffer position)))
    (loop for fold = (and (plusp start) (fold-hiding buffer (1- start) hidden))
          while fold
          do (setf start (tuatara.buffer:buffer-line-start buffer (car fold))))
    start))

(defun visible-line-end (buffer position &key (hidden t))
  "The end of the line a window shows POSITION of BUFFER on, before its
newline: the end of its line, or, when a fold hides that, the end of the line
the fold ends on, and so on past each fold that hides one. With HIDDEN NIL
the lines search filters hide are not taken with the line before them."
  (let ((end (tuatara.buffer:buffer-line-end buffer position)))
    (loop for fold = (fold-hiding buffer end hidden)
          while fold
          do (setf end (tuatara.buffer:buffer-line-end buffer (cdr fold))))
    end))
