;;;; lisp/editing/csv-column.lisp --- A CSV or TSV shown in columns: csv-column-mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As column -s, -t sets a file, but on the screen alone: each field is
;;;; followed by blanks up to where the next column begins, the separator
;;;; standing at the start of those blanks (a tab or a space only blanks). The
;;;; text is never changed; the blanks are what the window shows in place of
;;;; each separator (display replacements), so that point, search and editing
;;;; work on the text as written. Fields are read as CSV mode reads them
;;;; (DO-CSV-OCTETS), quotes holding separators and line breaks. A column is as
;;;; wide as the widest field seen in it so far, the header too while it is
;;;; kept at the top, and never narrows while the mode stays on, so that the
;;;; columns stand still as the window scrolls. Only the records a window
;;;; shows are read, so a file of any size costs the same.

(in-package #:tuatara.defaults)

(define-setting *csv-column-limit* 40
  "The most columns a field takes while \\[csv-column-mode] sets a CSV in
columns. A wider field is cut there, an ellipsis in the :fold-ellipsis face
standing for the rest, which is still in the text: point on it shows on the
ellipsis.
- a whole number, 2 or more: that many columns."
  :values (integer 2 *))

(defun csv-column-unsuited-p (buffer)
  "True when BUFFER is not a CSV or TSV buffer, where \\[csv-column-mode]
cannot set its text in columns."
  (not (typep (buffer-major-mode buffer) 'csv-mode)))

(define-display-toggle csv-column "CSV columns"
  "Show the fields of the current CSV or TSV buffer in columns, or as
written: each followed by blanks up to where the next column begins, the
separator at the start of those blanks (a tab or a space only blanks). A
column is as wide as the widest field seen in it since the mode was turned
on, the header too while \\[list-toggle-header-lock] keeps it at the top,
and never narrows, so that the columns stand still as the window scrolls;
turning the mode off and on again, or reverting the file, measures them
afresh. A field wider than *CSV-COLUMN-LIMIT* columns is cut with an
ellipsis. The text itself is not changed: point, search and editing work on
it as written. The mode line says Columns while it is on."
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
                                      (version stamp tab-width limit invisible crlf from stop tails))
                                  (:copier nil) (:predicate nil))
  "The replacements CSV-COLUMN-REPLACEMENTS worked out for the records of a
buffer read from FROM below STOP, and what they hold for: the text's version,
the widths' stamp and the settings they were made under."
  (version nil :documentation "The version of the text they were read from.")
  (stamp 0 :type fixnum :documentation "The stamp of the widths they were padded to (CSV-COLUMN-STATE-STAMP).")
  (tab-width 8 :type fixnum :documentation "The tab width they were measured with.")
  (limit 0 :type fixnum :documentation "The value of *CSV-COLUMN-LIMIT* they were cut at.")
  (invisible nil :documentation "How characters that draw nothing were shown when they were measured.")
  (crlf nil :documentation "True when a carriage return and a newline ended a line when they were measured.")
  (from 0 :type fixnum :documentation "The start of the record they were read from.")
  (stop 0 :type fixnum :documentation "Where the reading stopped.")
  (tails #() :type simple-vector
         :documentation "Each tail of the list of replacements, (START END TEXT FACE), in order: the Ith holds the
Ith on."))

(define-record (csv-column-state (:constructor make-csv-column-state (generation delimiter))
                                 (:copier nil) (:predicate nil))
  "What a buffer keeps while \\[csv-column-mode] sets it in columns."
  (generation 0 :type fixnum
              :documentation "The value of *CSV-COLUMN-GENERATION* the widths were measured under.")
  (delimiter 44 :type fixnum :documentation "The octet the fields were separated by.")
  (widths (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)
          :documentation "The columns of each column's widest field seen, the first column's first.")
  (starts (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)
          :documentation "The screen column where each column begins, worked out from the widths.")
  (stamp 0 :type fixnum :documentation "How many times a width has grown.")
  (parts (make-array 256 :element-type 'fixnum :adjustable t :fill-pointer 0)
         :documentation "The pieces of the fields last read, +CSV-COLUMN-PART-SIZE+ fixnums each.")
  (header-version nil :documentation "The text version whose header was last measured, or NIL.")
  (blanks (make-array 64 :initial-element nil)
          :documentation "The texts shown in place of a separator, kept by how many blanks follow it.")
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

(defun csv-column-measure (state buffer from stop limit &key one)
  "Read the records of BUFFER from FROM, a record's start, below STOP, as CSV
mode reads them, with ONE the first alone, into STATE's parts: for each piece
of a field, its column, its start, its end, its kind (0 ended by a separator,
1 by a line break inside quotes, 2 by the record's end, 3 by STOP) and its
screen columns, no more than LIMIT; and widen STATE's widths to those
columns. A piece wider than LIMIT is kept with its end negated, -1 - END.
Complexity: O(the octets read), the columns of each piece counted no further
than LIMIT."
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
                 (tuatara.display:scan-columns rope piece-start end tab-width :limit limit :crlf crlf
                                                                              :invisible invisible)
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

(defun csv-column-blanks (state pad)
  "The text shown in place of a separator of STATE's followed by PAD blanks:
the separator and the blanks, or for a tab or a space the blanks alone. Kept
for each PAD, so that a frame makes none it made before."
  (declare (type fixnum pad))
  (let* ((blanks (csv-column-state-blanks state))
         (delimiter (csv-column-state-delimiter state))
         (glyph (if (or (= delimiter 9) (= delimiter 32)) "" (string (code-char delimiter)))))
    (flet ((make () (concatenate 'string glyph (tuatara.text:spaces pad))))
      (if (< pad (length blanks))
          (or (svref blanks pad) (setf (svref blanks pad) (make)))
          (make)))))

(defun csv-column-starts (state)
  "STATE's starts, where each column begins on the screen, worked out again
from its widths: the first at 0, each next one +CSV-COLUMN-GAP+ past the end
of the one before."
  (let ((widths (csv-column-state-widths state))
        (starts (csv-column-state-starts state)))
    (setf (fill-pointer starts) 0)
    (loop with column of-type fixnum = 0
          for width across widths
          do (vector-push-extend column starts)
             (incf column (+ width +csv-column-gap+)))
    starts))

(defun csv-column-entries (state buffer limit)
  "What a window shows in place of the text of BUFFER whose pieces of fields
STATE's parts hold (CSV-COLUMN-MEASURE): each separator as itself and the
blanks up to the next column's start, and the rest of each piece wider than LIMIT as an
ellipsis, as (START END TEXT FACE) in order; each tail of that list in a
vector, the first the whole list. Complexity: O(the pieces), and the columns
of each piece cut counted to LIMIT."
  (declare (type fixnum limit))
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (parts (csv-column-state-parts state))
         (starts (csv-column-starts state))
         (tab-width (tuatara.display:tab-width-of buffer))
         (crlf (tuatara.buffer:buffer-crlf-p buffer))
         (invisible (tuatara.display:invisible-characters-of buffer))
         (glyph (if (member (csv-column-state-delimiter state) '(9 32)) 0 1))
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
                                     (tuatara.display:scan-columns rope piece-start piece-end tab-width
                                                                   :limit (1- limit) :crlf crlf :invisible invisible)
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
                        (emit piece-end (1+ piece-end) (csv-column-blanks state pad) nil)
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

(defun csv-column-replacements (buffer start end)
  "What a window shows in place of the text of BUFFER, a CSV or TSV buffer
set in columns (\\[csv-column-mode]), from START below END: each separator
as itself followed by blanks up to where the next column begins, and the
rest of a field wider than *CSV-COLUMN-LIMIT* as an ellipsis, each (START
END TEXT FACE) that overlaps START below END, in order. The header, while it
is kept at the top, is read each time the text changes, no more than
+CSV-COLUMN-HEADER-REACH+ octets of it. Each stretch asked for is answered
from one read before that holds it, while the text, the widths and the
settings are as they were (*CSV-COLUMN-RESULTS-KEPT*); else the records from
the one holding START are read, no more than +CSV-COLUMN-REACH+ octets of
them, a column's width growing to its widest field read, never narrowing. Complexity: O(log replacements kept) for a
stretch held, O(the octets read) for one read."
  (declare (type fixnum start end))
  (let* ((state (csv-column-state buffer))
         (version (tuatara.buffer:buffer-version buffer))
         (limit *csv-column-limit*)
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
           (held (find-if (lambda (result)
                            (and (eq (csv-column-result-version result) version)
                                 (= (csv-column-result-stamp result) (csv-column-state-stamp state))
                                 (= (csv-column-result-tab-width result) tab-width)
                                 (= (csv-column-result-limit result) limit)
                                 (eq (csv-column-result-invisible result) invisible)
                                 (eq (csv-column-result-crlf result) crlf)
                                 (<= (csv-column-result-from result) start)
                                 (or (<= end (csv-column-result-stop result))
                                     (= (csv-column-result-stop result) size))))
                          kept)))
      (cond (held
             ;; the one used last first
             (unless (eq held (first kept))
               (setf (csv-column-state-kept state) (cons held (delete held kept :count 1))))
             (csv-column-answer held start end))
            (t
             (let* ((record (csv-record-start buffer (tuatara.text:rope-line-start rope (min start size))))
                    (stop (min end size (+ record +csv-column-reach+))))
               (setf (fill-pointer (csv-column-state-parts state)) 0)
               (csv-column-measure state buffer record stop limit)
               (let* ((stamp-now (csv-column-state-stamp state))
                      (result (make-csv-column-result version stamp-now tab-width limit invisible crlf record stop
                                                      (csv-column-entries state buffer limit))))
                 ;; widened: what was given before for this text is padded too narrow now
                 (when (and (/= stamp-now stamp)
                            (find-if (lambda (r) (eq (csv-column-result-version r) version)) kept))
                   (incf tuatara.display:*replacements-generation*))
                 ;; those for text as it was, or narrower widths, let go; then the oldest past the limits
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
                                         and collect r)))))
                 (csv-column-answer result start end))))))))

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
