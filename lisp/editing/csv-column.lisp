;;;; lisp/editing/csv-column.lisp --- A CSV or TSV shown in columns: csv-column-mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As column -t sets a file, but on the screen alone: each field is followed
;;;; by blanks up to where the next column begins, the separator shown as the
;;;; first of them, or standing at their start (*CSV-COLUMN-HIDE-SEPARATOR*; a
;;;; tab or a space always a blank). The text is never changed; the blanks are
;;;; what the window shows in place of each separator (display replacements),
;;;; so that point, search and editing work on the text as written. Fields are
;;;; read as CSV mode reads them (DO-CSV-OCTETS), quotes holding separators and
;;;; line breaks. A column is as wide as the widest field seen in it so far, the
;;;; header too while it is kept at the top, and never narrows while the mode
;;;; stays on, so that the columns stand still as the window scrolls. Only the
;;;; records a window shows are read, so a file of any size costs the same.

(in-package #:tuatara.defaults)

(define-setting *csv-column-limit* 40
  "The most columns a field takes while \\[csv-column-mode] sets a CSV in
columns. A wider field is cut there, an ellipsis in the :fold-ellipsis face
standing for the rest, which is still in the text: point on it shows on the
ellipsis.
- a whole number, 2 or more: that many columns."
  :values (integer 2 *))

(define-setting *csv-column-hide-separator* t
  "Whether \\[csv-column-mode] shows each separator as a blank, the columns
then standing as column -t prints them. The separator is still in the text:
point on it shows on that blank, and search and editing see it. Quotes around
fields are shown either way.
- t: each separator shown as a blank.
- nil: each separator shown, at the start of the blanks after its field."
  :values boolean)

(defun csv-column-unsuited-p (buffer)
  "True when BUFFER is not a CSV or TSV buffer, where \\[csv-column-mode]
cannot set its text in columns: \"in a file opened safely\" when it is a file
opened safely, which has no major mode (\\[end-safe-visit] opens it as usual)."
  (cond ((typep (buffer-major-mode buffer) 'csv-mode) nil)
        ((tuatara.io:safe-visit-p buffer) "in a file opened safely")
        (t t)))

(define-display-toggle csv-column "CSV columns"
  "Show the fields of the current CSV or TSV buffer in columns, or as
written: each followed by blanks up to where the next column begins, the
separator shown as the first of them, or at their start while
*CSV-COLUMN-HIDE-SEPARATOR* is nil (a tab or a space always a blank). A
column is as wide as the widest field seen in it since the mode was turned
on, the header too while \\[list-toggle-header-lock] keeps it at the top,
and never narrows, so that the columns stand still as the window scrolls;
turning the mode off and on again, or reverting the file, measures them
afresh. A field wider than *CSV-COLUMN-LIMIT* columns is cut with an
ellipsis; \\<csv-mode>\\[csv-column-widen] shows the column at point whole. The
text itself is not changed: point, search and editing work on it as written.
The mode line says Columns while it is on."
  :command csv-column-mode :lookup csv-column-p
  :global *global-csv-column-mode*
  :what "set the fields of a CSV in columns, each as wide as the widest field seen in it"
  :example "'((csv-mode . t))"
  :mode-line "Columns"
  :unless (csv-column-unsuited-p "outside CSV and TSV buffers")
  :switched csv-column-switched)

(defvar *csv-column-generation* 0
  "How many times \\[global-csv-column-mode] has been switched: the widths a
buffer measured before the last switch are let go.")

(defconstant +csv-column-gap+ 2
  "The columns between the end of the widest field of a column and the start
of the next: the separator and a blank, or two blanks.")

(defconstant +csv-column-reach+ (* 1024 1024)
  "The most octets read from the start of a record at a time to set it in
columns: the fields after them are shown as written.")

(defconstant +csv-column-header-reach+ 65536
  "The most octets read of the header record while it is kept at the top: the
fields after them are measured with the rows under it.")

(defconstant +csv-column-whole-limit+ 4096
  "The most columns a field takes in a column shown whole
\(\\<csv-mode>\\[csv-column-widen]): a wider one is cut there with an ellipsis.")

(defconstant +csv-column-part-size+ 5
  "Fixnums kept for each piece of a field read (CSV-COLUMN-MEASURE): its
column, its start, its end, its kind and the screen columns it takes.")

(defparameter *csv-column-cut-sign* "…"
  "What stands, in one column, for the rest of a field cut at
*CSV-COLUMN-LIMIT* columns.")

(defparameter *csv-column-results-kept* 128
  "The most stretches of a buffer whose replacements are kept at once
\(CSV-COLUMN-REPLACEMENTS): one for each part of each window that shows it
between folds and hidden lines, and the moves of point. The one used last is
the last to be let go.")

(defparameter *csv-column-entries-kept* 32768
  "The most replacements a buffer keeps for the stretches it was asked for,
or four times as many as the largest stretch of the same text held, so that
the header and three windows on a wide file all stay kept: past it, those
asked for longest ago are let go, the latest stretch always kept.")

(define-record (csv-column-result (:constructor make-csv-column-result
                                      (version stamp tab-width limit hide invisible crlf from stop tails))
                                  (:copier nil) (:predicate nil))
  "The replacements CSV-COLUMN-REPLACEMENTS worked out for the records of a
buffer read from FROM below STOP, and what they hold for: the text's version,
the widths' stamp and the settings they were made under."
  (version nil :documentation "The version of the text they were read from.")
  (stamp 0 :type fixnum :documentation "The stamp of the widths they were padded to (CSV-COLUMN-STATE-STAMP).")
  (tab-width 8 :type fixnum :documentation "The tab width they were measured with.")
  (limit 0 :type fixnum :documentation "The value of *CSV-COLUMN-LIMIT* they were cut at.")
  (hide nil :documentation "The value of *CSV-COLUMN-HIDE-SEPARATOR* they were made under.")
  (invisible nil :documentation "How characters that draw nothing were shown when they were measured.")
  (crlf nil :documentation "True when a carriage return and a newline ended a line when they were measured.")
  (from 0 :type fixnum :documentation "The start of the record they were read from.")
  (stop 0 :type fixnum :documentation "Where the reading stopped.")
  (tails #() :type simple-vector
         :documentation "Each tail of the list of replacements, (START END TEXT FACE), in order: the Ith holds the
Ith on."))

(define-record (csv-column-state (:constructor make-csv-column-state
                                     (generation delimiter
                                      &aux (mark (if (member delimiter '(9 32)) "" (string (code-char delimiter))))))
                                 (:copier nil) (:predicate nil))
  "What a buffer keeps while \\[csv-column-mode] sets it in columns."
  (generation 0 :type fixnum
              :documentation "The value of *CSV-COLUMN-GENERATION* the widths were measured under.")
  (delimiter 44 :type fixnum :documentation "The octet the fields were separated by.")
  (mark "," :type simple-string
        :documentation "The separator as it is shown before the blanks after a field: empty for a tab or a space.")
  (widths (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)
          :documentation "The columns of each column's widest field seen, the first column's first.")
  (starts (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)
          :documentation "The screen column where each column begins, worked out from the widths.")
  (stamp 0 :type fixnum :documentation "How many times a width has grown.")
  (starts-stamp -1 :type fixnum :documentation "STAMP as STARTS was worked out.")
  (parts (make-array 256 :element-type 'fixnum :adjustable t :fill-pointer 0)
         :documentation "The pieces of the fields last read, +CSV-COLUMN-PART-SIZE+ fixnums each.")
  (header-version nil :documentation "The text version whose header was last measured, or NIL.")
  (whole (make-array 0 :element-type 'bit) :type simple-bit-vector
         :documentation "The columns shown whole (CSV-COLUMN-WIDEN): a 1 at the index from 0 of each.")
  (blanks (make-array 64 :initial-element nil) :type simple-vector
          :documentation "The texts shown in place of a separator, kept by how many blanks follow it: each a piece
of BLANKS-RUN, shared, not a copy.")
  (blanks-mark "" :type simple-string :documentation "What the texts kept in BLANKS begin with.")
  (blanks-run "" :type simple-string
              :documentation "BLANKS-MARK followed by blanks, as many as the most asked for: the text BLANKS share.")
  (kept '() :documentation "The results worked out lately (CSV-COLUMN-RESULT), the one used last first."))

(defun csv-column-switched (buffer)
  "Let go of the widths BUFFER measured, or with BUFFER NIL those of every
buffer, as \\[csv-column-mode] is switched."
  (if buffer
      (setf (tuatara.buffer:buffer-local buffer 'csv-column-state) nil)
      (incf *csv-column-generation*)))

(defun csv-column-state (buffer)
  "What BUFFER keeps for setting it in columns (CSV-COLUMN-STATE): made
afresh once \\[global-csv-column-mode] has been switched or the separator has
changed since."
  (let ((state (tuatara.buffer:buffer-local buffer 'csv-column-state))
        (delimiter (csv-delimiter buffer)))
    (if (and state (= (csv-column-state-generation state) *csv-column-generation*)
             (= (csv-column-state-delimiter state) delimiter))
        state
        (setf (tuatara.buffer:buffer-local buffer 'csv-column-state)
              (make-csv-column-state *csv-column-generation* delimiter)))))

(defun csv-column-note-change (buffer batch)
  "After an edit of BUFFER: when its whole text was taken anew (a revert),
let go of the widths measured."
  (when (tuatara.text:batch-swap batch)
    (setf (tuatara.buffer:buffer-local buffer 'csv-column-state) nil)))

(defun csv-column-whole-p (state field)
  "True when column FIELD (its index from 0) of STATE's is shown whole
\(CSV-COLUMN-WIDEN). Complexity: O(1)."
  (declare (type fixnum field))
  (let ((whole (csv-column-state-whole state)))
    (and (< field (length whole)) (= 1 (sbit whole field)))))

(defun csv-column-field-limit (state field limit)
  "The most columns a piece of field FIELD (its index from 0) takes in STATE's
columns: +CSV-COLUMN-WHOLE-LIMIT+ for a column shown whole, else LIMIT.
Complexity: O(1)."
  (declare (type fixnum field limit))
  (if (csv-column-whole-p state field) +csv-column-whole-limit+ limit))

(defun csv-column-measure (state buffer from stop limit &key one)
  "Read the records of BUFFER from FROM, a record's start, below STOP, as CSV
mode reads them, with ONE the first alone, into STATE's parts: for each piece
of a field, its column, its start, its end, its kind (0 ended by a separator,
1 by a line break inside quotes, 2 by the record's end, 3 by STOP) and its
screen columns, no more than the field's limit (CSV-COLUMN-FIELD-LIMIT); and
widen STATE's widths to those columns. A piece wider than its limit is kept
with its end negated, -1 - END. Complexity: O(the octets read), the columns
of each piece counted no further than its limit."
  (declare (type fixnum from stop limit))
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (delimiter (csv-column-state-delimiter state))
         (tab-width (tuatara.display:tab-width-of buffer))
         (crlf (tuatara.buffer:buffer-crlf-p buffer))
         (invisible (tuatara.display:invisible-characters-of buffer))
         (parts (csv-column-state-parts state))
         (widths (csv-column-state-widths state))
         (field 0) (piece-start from) (quoted nil))
    (declare (type fixnum field piece-start))
    (flet ((add (end kind)
             (declare (type fixnum end kind))
             (multiple-value-bind (at columns line-end)
                 (tuatara.display:scan-columns rope piece-start end tab-width
                                               :limit (csv-column-field-limit state field limit)
                                               :crlf crlf :invisible invisible)
               (declare (type fixnum at columns))
               (let ((wide (and (< at end) (not line-end))))
                 (vector-push-extend field parts)
                 (vector-push-extend piece-start parts)
                 (vector-push-extend (if wide (- -1 end) end) parts)
                 (vector-push-extend kind parts)
                 (vector-push-extend columns parts)
                 (loop while (<= (fill-pointer widths) field) do (vector-push-extend 0 widths))
                 (when (> columns (aref widths field))
                   (setf (aref widths field) columns)
                   (incf (csv-column-state-stamp state)))))))
      (do-csv-octets (b at quoted) (rope from stop :delimiter delimiter)
        (cond ((and (= b delimiter) (not quoted))
               (add at 0)
               (incf field)
               (setf piece-start (1+ at)))
              ((= b 10)
               (add at (if quoted 1 2))
               (unless quoted
                 (when one (return-from csv-column-measure))
                 (setf field 0))
               (setf piece-start (1+ at)))))
      (when (< piece-start stop)
        (add stop 3)))))

(defun csv-column-shown-mark (state)
  "What a separator of STATE's is shown as before the blanks after its field:
nothing while *CSV-COLUMN-HIDE-SEPARATOR* is true, the separator then standing
as the first blank, else the separator (CSV-COLUMN-STATE-MARK)."
  (if *csv-column-hide-separator* "" (csv-column-state-mark state)))

(defun csv-column-blanks (state pad mark)
  "The text shown in place of a separator of STATE's followed by PAD blanks:
MARK (CSV-COLUMN-SHOWN-MARK) and the blanks. Each is the start of one run of
blanks STATE keeps (CSV-COLUMN-STATE-BLANKS-RUN), shared, not a copy, and is
kept for its PAD, so that a frame makes none it made before and what is kept
grows only with the most blanks asked for. Complexity: O(PAD) when the run
grows, O(1) after."
  (declare (type fixnum pad) (type simple-string mark))
  (let ((blanks (csv-column-state-blanks state))
        (run (csv-column-state-blanks-run state))
        (size (+ (length mark) pad)))
    (declare (type simple-string run) (type fixnum size))
    (unless (and (eq mark (csv-column-state-blanks-mark state)) (<= size (length run)))
      ;; a new run, as long again as the last at least: the pieces of the last let go
      (setf run (concatenate 'string mark (tuatara.text:spaces (max pad (* 2 (- (length run) (length mark))))))
            (csv-column-state-blanks-run state) run
            (csv-column-state-blanks-mark state) mark)
      (fill blanks nil))
    (unless (< pad (length blanks))
      (setf blanks (replace (make-array (max (1+ pad) (* 2 (length blanks))) :initial-element nil) blanks)
            (csv-column-state-blanks state) blanks))
    (or (svref blanks pad)
        (setf (svref blanks pad) (make-array size :element-type 'character :displaced-to run)))))

(defun csv-column-starts (state)
  "STATE's starts, where each column begins on the screen: the first at 0,
each next one +CSV-COLUMN-GAP+ past the end of the one before. They are worked
out again from its widths only when one has changed or a column was added.
Complexity: O(the columns) then, else O(1)."
  (let ((widths (csv-column-state-widths state))
        (starts (csv-column-state-starts state))
        (stamp (csv-column-state-stamp state)))
    (unless (and (= stamp (csv-column-state-starts-stamp state)) (= (fill-pointer starts) (fill-pointer widths)))
      (setf (fill-pointer starts) 0
            (csv-column-state-starts-stamp state) stamp)
      (loop with column of-type fixnum = 0
            for width across widths
            do (vector-push-extend column starts)
               (incf column (+ width +csv-column-gap+))))
    starts))

(defun csv-column-entries (state buffer limit)
  "What a window shows in place of the text of BUFFER whose pieces of fields
STATE's parts hold (CSV-COLUMN-MEASURE): each separator as blanks up to the
next column's start, the first of them the separator itself while
*CSV-COLUMN-HIDE-SEPARATOR* is nil (CSV-COLUMN-SHOWN-MARK), and the rest of
each piece wider than its limit (CSV-COLUMN-FIELD-LIMIT) as an ellipsis, as
\(START END TEXT FACE) in order; each tail of that list in a vector, the
first the whole list. Complexity: O(the pieces), and the columns of each
piece cut counted to its limit."
  (declare (type fixnum limit))
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (parts (csv-column-state-parts state))
         (starts (csv-column-starts state))
         (tab-width (tuatara.display:tab-width-of buffer))
         (crlf (tuatara.buffer:buffer-crlf-p buffer))
         (invisible (tuatara.display:invisible-characters-of buffer))
         (mark (csv-column-shown-mark state))
         (glyph (length mark))
         (out (list nil)) (tail out) (count 0)
         ;; the screen column where the piece read next begins
         (column 0))
    (declare (type fixnum column glyph count))
    (flet ((emit (from to text face)
             (setf (cdr tail) (list (list from to text face))
                   tail (cdr tail))
             (incf count)))
      (loop for i of-type fixnum from 0 below (fill-pointer parts) by +csv-column-part-size+
            do (let* ((field (aref parts i))
                      (piece-start (aref parts (+ i 1)))
                      (stored (aref parts (+ i 2)))
                      (piece-end (if (minusp stored) (- -1 stored) stored))
                      (kind (aref parts (+ i 3)))
                      (shown (if (minusp stored)
                                 ;; cut a column short of LIMIT, the sign taking that column
                                 (multiple-value-bind (cut columns)
                                     (tuatara.display:scan-columns
                                      rope piece-start piece-end tab-width
                                      :limit (1- (csv-column-field-limit state field limit)) :crlf crlf
                                      :invisible invisible)
                                   (emit cut piece-end *csv-column-cut-sign* :fold-ellipsis)
                                   (1+ columns))
                                 (aref parts (+ i 4)))))
                 (declare (type fixnum field piece-start piece-end kind shown))
                 (incf column shown)
                 (case kind
                   (0 (let ((pad (max 1 (- (if (< (1+ field) (fill-pointer starts))
                                               (aref starts (1+ field))
                                               (+ column +csv-column-gap+))
                                           column glyph))))
                        (emit piece-end (1+ piece-end) (csv-column-blanks state pad mark) nil)
                        (incf column (+ glyph pad))))
                   ((1 2) (setf column 0))))))
    (let ((tails (make-array count)))
      (loop for at on (cdr out)
            for i of-type fixnum from 0
            do (setf (svref tails i) at))
      tails)))

(defun csv-column-answer (result start end)
  "The replacements of RESULT (CSV-COLUMN-RESULT) that overlap START below END,
in order: a tail of its list when they run to its end, so that nothing is
made, else a list made of them. Complexity: O(log replacements + those
given)."
  (declare (type fixnum start end))
  (let* ((tails (csv-column-result-tails result))
         (count (length tails))
         ;; the first ending past START: the ends are in order as the starts are
         (first (let ((low 0) (high count))
                  (declare (type fixnum low high))
                  (loop while (< low high)
                        do (let ((middle (floor (+ low high) 2)))
                             (if (> (the fixnum (second (car (svref tails middle)))) start)
                                 (setf high middle)
                                 (setf low (1+ middle)))))
                  low)))
    (declare (type fixnum count first))
    (cond ((= first count) '())
          ((< (the fixnum (first (car (svref tails (1- count))))) end) (svref tails first))
          (t (loop for i of-type fixnum from first below count
                   for entry = (car (svref tails i))
                   while (< (the fixnum (first entry)) end)
                   collect entry)))))

(defun csv-column-keep (state result stamp)
  "Keep RESULT, just read, first among those STATE holds, STAMP the state's
before it was read. Those for the text as it was, or for narrower widths, are
let go, then the oldest past *CSV-COLUMN-RESULTS-KEPT* of them or past the
replacements they may hold (*CSV-COLUMN-ENTRIES-KEPT*). When a column widened,
what was given before for this text is drawn anew."
  (let ((kept (csv-column-state-kept state))
        (version (csv-column-result-version result))
        (stamp-now (csv-column-result-stamp result)))
    (when (and (/= stamp-now stamp)
               (find-if (lambda (r) (eq (csv-column-result-version r) version)) kept))
      (incf tuatara.display:*replacements-generation*))
    (flet ((current-p (r)
             (and (eq (csv-column-result-version r) version) (= (csv-column-result-stamp r) stamp-now))))
      (let ((cap (max *csv-column-entries-kept*
                      (* 4 (loop for r in (cons result kept)
                                 when (current-p r)
                                   maximize (length (csv-column-result-tails r)))))))
        (declare (type fixnum cap))
        (setf (csv-column-state-kept state)
              (cons result
                    (loop with entries of-type fixnum = (length (csv-column-result-tails result))
                          for r in kept
                          for count from 1 below *csv-column-results-kept*
                          when (current-p r)
                            do (incf entries (length (csv-column-result-tails r)))
                               (when (> entries cap) (loop-finish))
                            and collect r)))))))

(defun csv-column-replacements (buffer start end)
  "What a window shows in place of the text of BUFFER, a CSV or TSV buffer
set in columns (\\[csv-column-mode]), from START below END, as
CSV-COLUMN-ENTRIES makes them: each (START END TEXT FACE) that overlaps START
below END, in order. The header, while it is kept at the top, is read each
time the text changes, no more than +CSV-COLUMN-HEADER-REACH+ octets of it.
Each stretch asked for is answered from one read before that holds it, while
the text, the widths and the settings are as they were
\(*CSV-COLUMN-RESULTS-KEPT*); else the records from the one holding START are
read, no more than +CSV-COLUMN-REACH+ octets of them, a column's width
growing to its widest field read, never narrowing; what a record holds past
that is given as it is, nothing read. Complexity: O(the stretches kept, at
most *CSV-COLUMN-RESULTS-KEPT*, and log the replacements in one) for a stretch
held, O(the octets read) for one read."
  (declare (type fixnum start end))
  (let* ((state (csv-column-state buffer))
         (version (tuatara.buffer:buffer-version buffer))
         (limit *csv-column-limit*)
         (hide (and *csv-column-hide-separator* t))
         (tab-width (tuatara.display:tab-width-of buffer))
         (invisible (tuatara.display:invisible-characters-of buffer))
         (crlf (tuatara.buffer:buffer-crlf-p buffer))
         (rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (stamp (csv-column-state-stamp state)))
    (declare (type fixnum limit tab-width size stamp))
    ;; the header, while it is kept at the top of the window: its own record alone
    (when (and (tuatara.display:buffer-header-line buffer)
               (not (eq (csv-column-state-header-version state) version)))
      (setf (csv-column-state-header-version state) version
            (fill-pointer (csv-column-state-parts state)) 0)
      (csv-column-measure state buffer 0 (min size +csv-column-header-reach+) limit :one t))
    (let* ((kept (csv-column-state-kept state))
           (record nil)
           (held (flet ((held-p (result)
                          (and (eq (csv-column-result-version result) version)
                               (= (csv-column-result-stamp result) (csv-column-state-stamp state))
                               (= (csv-column-result-tab-width result) tab-width)
                               (= (csv-column-result-limit result) limit)
                               (eq (csv-column-result-hide result) hide)
                               (eq (csv-column-result-invisible result) invisible)
                               (eq (csv-column-result-crlf result) crlf))))
                   (or (find-if (lambda (result)
                                  (and (held-p result)
                                       (<= (csv-column-result-from result) start)
                                       (or (<= end (csv-column-result-stop result))
                                           (= (csv-column-result-stop result) size))))
                                kept)
                       ;; a record longer than is read of one: what was read of it is all there is to give
                       (progn
                         (setf record (csv-record-start buffer (tuatara.text:rope-line-start rope (min start size))))
                         (find-if (lambda (result)
                                    (and (held-p result)
                                         (= (csv-column-result-from result) record)
                                         (= (csv-column-result-stop result) (+ record +csv-column-reach+))))
                                  kept))))))
      (cond ((and record (>= start (+ record +csv-column-reach+))) '())
            (held
             ;; the one used last first
             (unless (eq held (first kept))
               (setf (csv-column-state-kept state) (cons held (delete held kept :count 1))))
             (csv-column-answer held start end))
            (t
             (let* ((stop (min end size (+ record +csv-column-reach+))))
               (setf (fill-pointer (csv-column-state-parts state)) 0)
               (csv-column-measure state buffer record stop limit)
               (let ((result (make-csv-column-result version (csv-column-state-stamp state) tab-width limit hide
                                                     invisible crlf record stop
                                                     (csv-column-entries state buffer limit))))
                 (csv-column-keep state result stamp)
                 (csv-column-answer result start end))))))))

(define-command csv-column-widen (:cursors :once)
  "Show the column point is in whole, as wide as its widest field seen, while
\\[csv-column-mode] sets this buffer in columns; run again in that column, cut
it at *CSV-COLUMN-LIMIT* columns again. Only the records the windows show are
read, as before, so the column widens further as wider fields come into
view, and never narrows while it is shown whole. The choice is this buffer's
until the mode is turned off or the file is reverted. A field wider than
4096 columns is still cut."
  (let* ((buffer (current-buffer))
         (field (if (csv-column-p buffer)
                    (csv-field-at buffer (tuatara.buffer:buffer-point buffer))
                    (refuse "This buffer is not set in columns (~a)" "csv-column-mode")))
         (state (csv-column-state buffer))
         (widths (csv-column-state-widths state))
         (whole (and field (csv-column-whole-p state field))))
    (unless field
      (refuse "Point is too far into its record to tell its column"))
    (let ((bits (csv-column-state-whole state)))
      (unless (< field (length bits))
        (setf bits (replace (make-array (1+ field) :element-type 'bit :initial-element 0) bits)
              (csv-column-state-whole state) bits))
      (setf (sbit bits field) (if whole 0 1)))
    (when (and whole (< field (fill-pointer widths)))
      (setf (aref widths field) (min (aref widths field) *csv-column-limit*)))
    ;; what was worked out before is padded and cut as it was: measured again, the header too
    (setf (csv-column-state-header-version state) nil)
    (incf (csv-column-state-stamp state))
    (incf tuatara.display:*replacements-generation*)
    (message "Column ~:d ~:[shown whole~;cut at ~d columns~]"
             (user-count-number field :column) whole *csv-column-limit*)))

(defmethod mode-enter :after ((mode csv-mode) buffer)
  "Have BUFFER's windows set its fields in columns while \\[csv-column-mode]
is on there, measured afresh."
  (setf (tuatara.buffer:buffer-local buffer 'csv-column-state) nil)
  (pushnew 'csv-column-note-change (tuatara.buffer:buffer-change-functions buffer))
  (tuatara.display:add-replacements buffer :csv-columns 'csv-column-replacements :when 'csv-column-p))

(defmethod mode-exit :after ((mode csv-mode) buffer)
  "Stop setting BUFFER's fields in columns."
  (setf (tuatara.buffer:buffer-change-functions buffer)
        (remove 'csv-column-note-change (tuatara.buffer:buffer-change-functions buffer))
        (tuatara.buffer:buffer-local buffer 'csv-column-state) nil)
  (tuatara.display:remove-replacements buffer :csv-columns))
