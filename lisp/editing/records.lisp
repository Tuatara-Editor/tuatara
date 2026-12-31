;;;; lisp/editing/records.lisp --- The fields of a file of records, asked for and tried.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file of records, a line each, cuts its records into fields as its mode
;;;; says (MODE-RECORD-FIELDS): a CSV by its separator, a log and the hosts
;;;; file by spaces, the password file by colons, JSON Lines by its keys,
;;;; todo.txt by its parts. A filter (keep-lines, C-x / f and the others)
;;;; asks for one field here and tries its pattern on that alone.
;;;;
;;;; What a mode says of its records is defined here too: how they are cut
;;;; into fields, whether a filter hides their lines, and how many are the
;;;; header.  The methods of csv-mode and the other modes are below, so this
;;;; file is loaded after the modes and before what asks them.

(in-package #:tuatara.defaults)

(defparameter *record-fields-offered* 256
  "The most fields of a record the question for one offers; one past them is
still taken by its number.")

(defparameter *record-keys-looked-at* 64
  "How many records are read for the names their fields go by (JSON Lines'
keys), to offer them.")

(define-setting *line-record-modes*
  '(log-mode jsonl-mode todotxt-mode hosts-generic-mode etc-passwd-generic-mode
    pip-requirements-mode gitignore-mode dotenv-mode)
  "The major modes whose files hold a record a line, as a log does. Search
filters (\\[search-filter-regex]) narrow them, and the modes made from them,
by hiding the lines they leave out, as they narrow a CSV.
- a list of mode names: log-mode, jsonl-mode, todotxt-mode and the others
  of the standard list."
  :values (list-of symbol))

(defgeneric filters-hide-lines-p (mode buffer)
  (:documentation "True when search filters (\\[search-filter-regex]) narrow BUFFER, in
major mode MODE, by hiding its lines, each a record matched as it stands,
rather than as a list of entries: the lines no filter leaves hidden from its
windows, its header lines always shown (RECORD-HEADER-LINES), and its text
never changed by them (a CSV, a log).")
  (:method (mode buffer)
    "A file of a mode in *LINE-RECORD-MODES*, or made from one."
    (declare (ignore buffer))
    (and mode (loop for name in (mode-precedence mode) thereis (member name *line-record-modes*)) t)))

(defgeneric record-header-lines (mode buffer)
  (:documentation "How many lines at the top of BUFFER, a file of records in major mode MODE,
are its header unless \\[list-toggle-header] says otherwise (a CSV's one).")
  (:method (mode buffer)
    "No header: every line is a record."
    (declare (ignore mode buffer))
    0))

(defun list-header-p (buffer)
  "True when the first line of BUFFER, a file of records, is its header,
always shown by search filters and never deleted by \\[list-keep-records]: as
\\[list-toggle-header] said for BUFFER, else as its mode has it
\(RECORD-HEADER-LINES: a CSV's first line, unless *CSV-HEADER* is NIL)."
  (let ((said (tuatara.buffer:buffer-local buffer :list-header :mode)))
    (if (eq said :mode)
        (plusp (record-header-lines (buffer-major-mode buffer) buffer))
        said)))

(define-record (record-fields (:constructor make-record-fields (&key each names keys)) (:copier nil))
  "How the records of a file are cut into fields, for a filter to try its
pattern on one."
  (each nil :documentation "A function of the text of a record, its length, a field and a function FN:
calls FN with a string and where a value of the field stands in it (its start
and end), for each value till FN returns true, returning what it returned; NIL
when there is no such value. Makes nothing where it can.")
  (names nil :documentation "The names of the fields in order, a field being its number from 0; those past
the last named go by their numbers.")
  (keys nil :documentation "NIL when a field is its number; else a function of the buffer giving the names
its records' fields go by, a field being its name (JSON Lines' keys)."))

(setf (documentation 'make-record-fields 'function)
      "Make how a mode cuts its records into fields, for MODE-RECORD-FIELDS to give.
EACH is a function of a record's text, its length, a field and a function FN,
calling FN with a string and where a value of the field stands in it for each
value till FN returns true. NAMES is the fields' names in order, a field being
its number from 0. Or KEYS is a function of the buffer giving the names its
fields go by, a field being its name.")

(defgeneric mode-record-fields (mode buffer)
  (:documentation "How the records of BUFFER, in major mode MODE, are cut into fields (a
RECORD-FIELDS): \\[search-filter-show-records], \\[keep-lines] and the others ask for
one and try the pattern on it alone. NIL when only the whole line is tried.")
  (:method (mode buffer)
    "No fields: the whole line."
    (declare (ignore mode buffer))
    nil))

(defun record-ends (buffer &optional known)
  "How the records of BUFFER, a file of records, end: NIL when each is a line;
for a CSV or TSV, whose quoted fields may hold line breaks, a function of a text
and a record's start giving the end of its last line, the start of the line
after it and true when a quoted field was left open, or of a line's start and a
record's start known before it, or T, giving the start of its record
\(CSV-RECORD-ENDS, by BUFFER's separator, KNOWN as there: work that changes the
text gives one, and has it filled by RECORDS-TOLD). With KNOWN a record is read
until a quoted field is open for *REWRITE-LINE-LIMIT* octets."
  (and (typep (buffer-major-mode buffer) 'csv-mode)
       (csv-record-ends (csv-delimiter buffer) known (and known *rewrite-line-limit*))))

(defun record-goes-on (buffer)
  "How work over all the records of BUFFER in turn (MAP-PIECE-RECORDS) tells
those of several lines, as RECORD-ENDS says how one ends: NIL when each is a
line; for a CSV or TSV a function of a line, a LINE-SLICE, and whether a quoted
field is open where it starts, giving whether one is open where it ends
\(CSV-GOES-ON)."
  (and (record-ends buffer) (csv-goes-on (csv-delimiter buffer))))

(defun record-ends-from (ends start)
  "ENDS (RECORD-ENDS) for work on one thread over a text from START on, where a
record starts: where the record of a line starts is found going on from the last
one found before it, so that what lies before is not read again. NIL when ENDS
is."
  (and ends
       (let ((last start))
         (lambda (rope at &optional record-start)
           (cond ((null record-start) (funcall ends rope at))
                 ((< at start) (funcall ends rope at record-start))
                 (t (setf last (funcall ends rope at (if (<= last at) last start)))))))))

(defun records-read (rope start end crlf goes-on limit halt)
  "Read the records of ROPE from START, where one does begin, to the end of the
one the line before END is of, in pieces on all but two cores: a piece begun
where a record only seemed to begin is read again. CRLF, GOES-ON and HALT are as
MAP-PIECE-RECORDS takes them. LIMIT is too, but NIL has a record read to its
end however long it is. Four values: where the last record begins, or NIL when
there is none; where it ends; where one begins that is not told, all after it
unread, or NIL; and where a record begins every +CSV-RECORD-CHECKPOINT+ octets
or so, a list, the last first. Complexity: O(the octets read)."
  (let* ((total (tuatara.text:rope-octet-length rope))
         (guess-limit *rewrite-line-limit*)
         (pieces (coerce (tuatara.text:rope-line-pieces rope start end *rewrite-piece*) 'simple-vector))
         (last nil) (reach start) (untold nil) (marks '()))
    (flet ((read-from (from to limit)
             ;; FROM, the last record's start, where the records end, one not told, and the starts noted
             (let ((record nil) (noted '()) (next from))
               (declare (type fixnum next))
               (multiple-value-bind (reach untold)
                   (map-piece-records (lambda (slice)
                                        (let ((at (line-slice-start slice)))
                                          (setf record at)
                                          (when (>= at next)
                                            (push at noted)
                                            (setf next (+ at +csv-record-checkpoint+)))))
                                      rope from to total crlf goes-on halt limit)
                 (list from record reach untold noted))))
           (take (part)
             (destructuring-bind (from record to open noted) part
               (declare (ignore from))
               (when record (setf last record))
               (setf reach to untold open marks (nconc noted marks)))))
      (let ((parts (tuatara.runtime:run-tasks
                    (map 'simple-vector
                         (lambda (piece)
                           (destructuring-bind (from to) piece
                             (lambda ()
                               (read-from (if (= from start)
                                              from
                                              (multiple-value-bind (record after) (record-around rope from goes-on)
                                                (if (< record from) after from)))
                                          to guess-limit))))
                         pieces)
                    :parallelism (max 1 (- (tuatara.runtime:cpu-count) 2)))))
        (loop for part across parts
              for (nil to) across pieces
              until (or untold (funcall halt))
              do (cond ((= reach (first part)) (take part))
                       ((< reach to) (take (read-from reach to (or limit guess-limit)))))
                 (when (and untold (null limit))
                   ;; as long as it is: to its end, or to the text's when it has none
                   (take (read-from untold (max to (1+ untold)) most-positive-fixnum))
                   (when untold (setf last untold reach total untold nil))))))
    (values last reach untold marks)))

(defun records-told (rope from to crlf goes-on &key marked (halt (constantly nil)))
  "The whole records of ROPE that its lines from FROM below TO, line starts, are
of, told from the text's start and never guessed: four values, where they start
and end; where one begins that is not told (a quoted field never closed, or open
for more than *REWRITE-LINE-LIMIT* octets), which they then end before, or NIL;
and a function giving for a line's start the start of a record at or before it,
near it, or NIL when none is known, for CSV-RECORD-ENDS. When TO is the text's
end the last two are looked for only with MARKED: work that goes over the
records itself finds the one not told. CRLF and GOES-ON are
as MAP-PIECE-RECORDS takes them. NIL alone once HALT, a function of none, called
on several threads, has answered true. Complexity: O(the octets before TO), on
all but two cores."
  (let ((low from) (high to) (untold nil) (marks '()))
    (when (plusp from)
      (multiple-value-bind (last reach open noted) (records-read rope 0 from crlf goes-on nil halt)
        (declare (ignore open))
        (when (> reach from) (setf low last))
        (setf marks noted)))
    (when (and (not (funcall halt)) (or marked (< to (tuatara.text:rope-octet-length rope))))
      (multiple-value-bind (last reach open noted)
          (records-read rope low to crlf goes-on *rewrite-line-limit* halt)
        (declare (ignore last))
        (setf high (or open (max to reach)) untold open marks (nconc noted marks))))
    (unless (funcall halt)
      (let ((starts (coerce (nreverse marks) '(simple-array fixnum (*)))))
        (values low high untold
                (lambda (line)
                  (let ((k (tuatara.runtime:bisect (k 0 (length starts)) (<= (aref starts k) line))))
                    (and (plusp k) (aref starts (1- k))))))))))

(defun records-told-soon (rope from to crlf goes-on marked)
  "What RECORDS-TOLD gives, as a list, when it is told while a command may be
waited for on the editor's thread (TUATARA.RUNTIME:*SLOW-CALL-SECONDS*); else
NIL. MARKED is as there: true for whoever needs the record not told, or the
starts, though TO is the text's end."
  (let ((until (tuatara.runtime:deadline-in tuatara.runtime:*slow-call-seconds*)) (over nil))
    (let ((told (multiple-value-list
                 (records-told rope from to crlf goes-on
                               :marked marked
                               :halt (lambda ()
                                       (or over (setf over (tuatara.runtime:deadline-passed-p until))))))))
      (and (first told) told))))

(defun records-told-waiting (rope from to crlf goes-on marked)
  "What RECORDS-TOLD gives, as a list, waited for with the editor reading keys
\(LOOKED-FOR-WAITING); NIL, said, when \\`C-g' stopped it."
  (let ((told (multiple-value-list
               (looked-for-waiting (lambda (halt) (records-told rope from to crlf goes-on :marked marked :halt halt))
                                   "Looking for where the records begin"))))
    (cond ((and (first told) (not (eq (second told) :stopped))) told)
          (t (message "Stopped: the lines are as they were") nil))))

(defun buffer-record-start (buffer line-start)
  "Where the record holding the line of BUFFER, a file of records, that starts at
LINE-START begins: there, but in a CSV or TSV whose quoted fields hold line
breaks. Record starts found before are gone on from (CSV-RECORD-START)."
  (if (record-ends buffer) (csv-record-start buffer line-start) line-start))

(defun record-bounds (rope start ends)
  "Two values for the record of ROPE beginning at START, a line's start: the
end of its text and the start of the line after it, its records ending as
ENDS says (RECORD-ENDS), a line each when ENDS is NIL."
  (if ends
      (funcall ends rope start)
      (let ((line-end (tuatara.text:rope-line-end rope start)))
        (values line-end (min (tuatara.text:rope-octet-length rope) (1+ line-end))))))

(define-record (record-memo (:constructor make-record-memo ()) (:copier nil))
  "What LINE-RECORD keeps of the last record one thread found: the ROPE it is
in, where it STARTs, where the text of its last line ends (TEXT-END), where
the line AFTER it starts, and the VERDICT RECORD-VERDICT gave it, :UNKNOWN
until then."
  (rope nil :documentation "The rope MEMO's record is in, NIL before one was found.")
  (start 0 :type fixnum :documentation "Where the record of MEMO starts, an octet.")
  (text-end 0 :type fixnum :documentation "Where the text of the last line of the record of MEMO ends, an octet.")
  (after 0 :type fixnum :documentation "Where the line after the record of MEMO starts, an octet.")
  (verdict :unknown :documentation "What RECORD-VERDICT gave the record of MEMO, :UNKNOWN until then."))

(setf (documentation 'make-record-memo 'function) "A RECORD-MEMO that knows no record yet.")

(defun line-record (memo rope line next ends)
  "The record of ROPE holding its line from LINE to NEXT (the start of the
line after it), records ending as ENDS says (RECORD-ENDS), a line each when
ENDS is NIL: three values, where it starts, where the text of its last line
ends and where the line after it starts. MEMO (a RECORD-MEMO), kept by one
thread, holds the last record found and what was decided of it, so that the
record's other lines, and the record after it, are known at once, and one further
on is looked for from there and not from far back: going through a text in order
reads it once."
  (declare (type record-memo memo) (type fixnum line next))
  (let ((same (eq rope (record-memo-rope memo))))
    (unless (and same (<= (record-memo-start memo) line) (< line (record-memo-after memo)))
      (let ((start (cond ((or (null ends) (and same (= line (record-memo-after memo)))) line)
                         ((and same (< (record-memo-after memo) line))
                          (funcall ends rope line (record-memo-after memo)))
                         (t (funcall ends rope line t)))))
        (multiple-value-bind (text-end after) (record-bounds rope start ends)
          ;; a quote left open: the record found ended with its first line, and LINE is one of its own
          (when (<= after line)
            (setf start line)
            (multiple-value-setq (text-end after) (record-bounds rope line ends)))
          (setf (record-memo-rope memo) rope (record-memo-start memo) start
                (record-memo-text-end memo) text-end (record-memo-after memo) (max after next)
                (record-memo-verdict memo) :unknown)))))
  (values (record-memo-start memo) (record-memo-text-end memo) (record-memo-after memo)))

(defun record-text-end (rope text-end crlf)
  "TEXT-END, where a record's last line of ROPE ends, before the carriage
return there when its lines end in carriage return and line feed (CRLF)."
  (tuatara.text:rope-line-text-end rope 0 text-end crlf))

(defun record-verdict (memo rope start text-end crlf limit holder decide)
  "What DECIDE, a function of a string and how many of its first characters
are the text, says of the record of ROPE from START, the text of its last
line ending at TEXT-END (its line ends carriage return and line feed (CRLF)
when CRLF is true), true or NIL. The record's text is read up to LIMIT octets
and decoded into the string in HOLDER's car (DECODE-INTO). Decided once a
record: MEMO, LINE-RECORD's for that record, keeps it for its other lines."
  (if (eq (record-memo-verdict memo) :unknown)
      (setf (record-memo-verdict memo)
            (let* ((octets (tuatara.text:rope-octets
                            rope :start start :end (min (record-text-end rope text-end crlf) (+ start limit))))
                   ;; before the string is read: decoding may put a larger one in its place
                   (length (decode-into octets 0 (length octets) holder)))
              (and (funcall decide (car holder) length) t)))
      (record-memo-verdict memo)))

(defun record-line (buffer start)
  "The text of BUFFER's record from START, a line start, its last line end
left out (RECORD-ENDS: a CSV's record may hold line breaks in quoted fields):
its first megabyte at most, a byte-order mark the file begins with no part of
it (BYTE-ORDER-MARK-LENGTH)."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (end (min (record-bounds rope start (record-ends buffer)) (+ start +csv-scan-limit+))))
    (tuatara.text:lenient-string
     (tuatara.text:rope-octets rope :start (min end (+ start (byte-order-mark-length rope start))) :end end))))

(defun first-records (buffer)
  "The text of BUFFER's first records, *RECORD-KEYS-LOOKED-AT* at most, its
header left out (LIST-HEADER-P)."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (ends (record-ends buffer)))
    (loop repeat *record-keys-looked-at*
          for at = (records-start rope (if (list-header-p buffer) 1 0) ends)
            then (nth-value 1 (record-bounds rope at ends))
          while (< at size)
          collect (record-line buffer at))))

(defun record-field-value (fields text field)
  "The first value of FIELD in the record TEXT holds, cut as FIELDS has it,
as a string; NIL when it has none."
  (funcall (record-fields-each fields) text (length text) field
           (lambda (string start end) (subseq string start end))))

(defun offered-fields (buffer fields)
  "The fields of BUFFER's records, cut as FIELDS has them, as a question
offers them: a list of (NAME FIELD SAMPLE), NAME NIL for one that goes by its
number, SAMPLE the first record's value (NIL when it is empty). Named by
FIELDS, else by the header when the first line is one (LIST-HEADER-P). Every
field the first record or the header has is offered, empty or not, up to
*RECORD-FIELDS-OFFERED*."
  (let* ((header (list-header-p buffer))
         (top (record-line buffer 0))
         (sample (if header
                     (record-line buffer (records-start (tuatara.buffer:buffer-text buffer) 1 (record-ends buffer)))
                     top))
         (keys (record-fields-keys fields)))
    (flet ((value (text field) (let ((v (record-field-value fields text field))) (and v (plusp (length v)) v))))
      (if keys
          (mapcar (lambda (key) (list key key (value sample key))) (funcall keys buffer))
          (let ((names (record-fields-names fields)))
            (loop for n from 0 below *record-fields-offered*
                  for heading = (and header (value top n))
                  for name = (or (nth n names) heading)
                  while (or (< n (length names)) (record-field-value fields sample n)
                            (and header (record-field-value fields top n)))
                  collect (list name n (value sample n))))))))

(defun answered-field (answer offered keyed)
  "The field ANSWER names among OFFERED (as OFFERED-FIELDS gives them): a
name, the first of those alike (in any case when none is written so); for
fields that go by their number, a number, or $ and a number, the first numbered
as *COLUMN-NUMBER-START* says ($1 as standard), a number below it refused
\(USER-COUNT-INDEX); for KEYED fields, any other name as typed. NIL for the
whole record (an empty answer, \"whole record\" or $*); :UNKNOWN for anything
else."
  (let ((answer (string-trim " " answer)))
    (cond ((or (string= answer "") (string-equal answer "whole record") (string= answer "$*")) nil)
          ((second (find answer offered :key #'first :test #'equal)))
          ((second (find answer offered :key #'first :test (lambda (a b) (and b (string-equal a b))))))
          (keyed answer)
          (t (let ((number (whole-number (string-left-trim "$" answer))))
               (if number (user-count-index number :column) :unknown))))))

(defun read-offered-field (offered keyed prompt
                           &key (words (lambda (field)
                                         (if (integerp field)
                                             (format nil "$~d" (user-count-number field :column))
                                             field))))
  "Ask with PROMPT for one of OFFERED, fields as OFFERED-FIELDS gives them,
offering the whole record first, then each by its name, or by its number
\(from *COLUMN-NUMBER-START*) when it has none, the first record's value
beside it; with KEYED, any name typed is taken. Two values: the field, NIL
for the whole record; and what WORDS, a function of the field, names it by
\(\"$2\"), NIL for the whole record. An error for no such field."
  (let* ((candidates (cons (make-candidate "whole record" :annotation "the line as it is")
                           (loop for (name field sample) in offered
                                 for shown = (and sample (tuatara.display:shorten-told sample 40))
                                 ;; chosen, the field itself: two columns may have one name
                                 collect (if name
                                             (make-candidate name :value field :annotation
                                                             (format nil "~@[$~d ~]~@[~a~]"
                                                                     (and (integerp field)
                                                                          (user-count-number field :column))
                                                                     shown))
                                             (make-candidate (format nil "$~d" (user-count-number field :column))
                                                             :value field :annotation (or shown ""))))))
         (answer (completing-read prompt candidates :keep-order t))
         (field (if (stringp answer) (answered-field answer offered keyed) answer)))
    (when (eq field :unknown)
      (refuse "No such column~@[: ~a~] (~:[~;a name, or ~]a number from ~d)"
              (and (not *secret-at-hand*) (string-trim " " answer)) (some #'first offered)
              (user-count-number 0 :column)))
    (values field (and field (funcall words field)))))

(defun read-record-field (buffer fields prompt)
  "Ask with PROMPT for a field of BUFFER's records, cut as FIELDS has them
\(READ-OFFERED-FIELD): two values, the field, NIL for the whole record, and
words naming it, \"$2\" or its name."
  (read-offered-field (offered-fields buffer fields) (and (record-fields-keys fields) t) prompt))

(defun read-list-column (list prompt)
  "Ask with PROMPT for a column of LIST, a table made by RENDER-TABLE-LIST,
by its title (READ-OFFERED-FIELD): two values, its index from 0, NIL for
the whole line, and its title."
  (let ((offered (list-table-columns list)))
    (read-offered-field offered nil prompt
                        :words (lambda (column)
                                 (or (first (find column offered :key #'second))
                                     (format nil "$~d" (user-count-number column :column)))))))

(defun filter-line-matcher (buffer)
  "What a filter of BUFFER's lines tries its pattern on: in a file of records
cut into fields (MODE-RECORD-FIELDS), the field asked for (READ-RECORD-FIELD),
else the whole line. Two values: a function of the compiled pattern, the text
of a line and its length, true when the pattern matches; and words naming the
field (\"$2\"), NIL for the whole line."
  (let ((fields (mode-record-fields (buffer-major-mode buffer) buffer)))
    (multiple-value-bind (field what) (and fields (read-record-field buffer fields "Filter by the column: "))
      (values (if field
                  (field-line-matcher (record-fields-each fields) field)
                  (lambda (scanner text length)
                    (and (tuatara.runtime:stoppable (cl-ppcre:scan scanner text :start 0 :end length)) t)))
              what))))

(defun field-line-matcher (each field)
  "A filter's matcher that tries its pattern on FIELD of a line, the value
EACH (a RECORD-FIELDS-EACH) gives: a function of the compiled pattern, the
text of a line and its length, true when the pattern matches there."
  (lambda (scanner text length)
    (and (funcall each text length field
                  (lambda (string start end)
                    (tuatara.runtime:stoppable (cl-ppcre:scan scanner string :start start :end end))))
         t)))

;;; Fields apart by spaces, or by one character

(defun blank-separated-each (text length field fn)
  "Call FN with TEXT and where field FIELD (from 0) of its first LENGTH
characters stands, fields being apart by spaces and tabs (TEXT-FIELD-BOUNDS)."
  (multiple-value-bind (start end) (text-field-bounds text 0 length (1+ field))
    (and start (funcall fn text start end))))

(defun separated-each (separator)
  "A RECORD-FIELDS-EACH for fields apart by the character SEPARATOR, none
quoted."
  (lambda (text length field fn)
    (let ((start 0))
      (dotimes (i field (funcall fn text start (or (position separator text :start start :end length) length)))
        (let ((at (position separator text :start start :end length)))
          (if at (setf start (1+ at)) (return nil)))))))

(defmethod filters-hide-lines-p ((mode csv-mode) buffer)
  "A CSV's records, a line each under its header line."
  (declare (ignore buffer))
  t)

(defmethod record-header-lines ((mode csv-mode) buffer)
  "A CSV's first line, naming its columns, unless *CSV-HEADER* is NIL."
  (declare (ignore buffer))
  (if *csv-header* 1 0))

(defmethod mode-record-fields ((mode csv-mode) buffer)
  "A CSV's fields, apart by its separator, each value without its quotes (a
doubled quote in it read as one); named by the header when the first line is
one."
  (make-record-fields
   ;; the separator as it is when a record is tried, after csv-define-separator too
   :each (lambda (text length field fn)
           (multiple-value-bind (field-start field-end) (csv-field-bounds text 0 length (csv-delimiter buffer) field)
             (when field-start
               (multiple-value-call fn (csv-value-text text field-start field-end)))))))

(defmethod mode-record-fields ((mode log-mode) buffer)
  "A log's words, apart by spaces, named by its header when the first line is one."
  (declare (ignore buffer))
  (make-record-fields :each #'blank-separated-each))

(defmethod mode-record-fields ((mode hosts-generic-mode) buffer)
  "The hosts file's address, its name, then its other names."
  (declare (ignore buffer))
  (make-record-fields :each #'blank-separated-each :names '("address" "name")))

(defmethod mode-record-fields ((mode etc-passwd-generic-mode) buffer)
  "The password file's seven fields, apart by colons."
  (declare (ignore buffer))
  (make-record-fields :each (separated-each #\:) :names '("user" "password" "uid" "gid" "info" "home" "shell")))

;;; Fields of their own: .env, requirements, todo.txt and JSON Lines

(defun trimmed-end (text start end)
  "END moved back over the spaces and tabs of TEXT before it, no further than START."
  (loop while (and (> end start) (space-or-tab-char-p (char text (1- end)))) do (decf end))
  end)

(defun dotenv-each (text length field fn)
  "The name (field 0) or value (field 1) of an environment file's line, export
before it left out, the value's quotes taken off (a \\\" within double quotes
does not end it), a comment after an unquoted one left out."
  (let* ((start (or (position-if-not #'space-or-tab-char-p text :end length) length))
         (start (if (and (<= (+ start 7) length) (string= "export " text :start2 start :end2 (+ start 7)))
                    (+ start 7)
                    start))
         (equals (position #\= text :start start :end length)))
    (when equals
      (case field
        (0 (funcall fn text start (trimmed-end text start equals)))
        (1 (let* ((from (or (position-if-not #'space-or-tab-char-p text :start (1+ equals) :end length) length))
                  (quote (and (< from length) (find (char text from) "\"'")))
                  (close (and quote
                              (loop for i = (1+ from) then (1+ i)
                                    while (< i length)
                                    do (cond ((char= (char text i) quote) (return i))
                                             ((and (char= quote #\") (char= (char text i) #\\)) (incf i)))))))
             (if close
                 (funcall fn text (1+ from) close)
                 (funcall fn text from
                          ;; the blank before a comment may be the one after the equals sign
                          (trimmed-end text from (max from (or (search " #" text :start2 (1+ equals) :end2 length)
                                                               length)))))))))))

(defmethod mode-record-fields ((mode dotenv-mode) buffer)
  "An environment file's name and value."
  (declare (ignore buffer))
  (make-record-fields :each #'dotenv-each :names '("name" "value")))

(defun requirement-each (text length field fn)
  "The name (field 0, with its extras in brackets), the versions asked for
\(field 1) or the markers after ; (field 2) of a line of a Python
requirements file, a comment after # left out."
  (let* ((end (trimmed-end text 0 (or (search " #" text :end2 length)
                                      (and (plusp length) (char= (char text 0) #\#) 0)
                                      length)))
         (start (or (position-if-not #'space-or-tab-char-p text :end end) end))
         (name-end (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "._-[],")))
                                        text :start start :end end)
                       end))
         (semicolon (or (position #\; text :start name-end :end end) end)))
    (flet ((give (from to)
             (let ((from (or (position-if-not #'space-or-tab-char-p text :start from :end to) to)))
               (funcall fn text from (trimmed-end text from to)))))
      (case field
        (0 (and (< start name-end) (funcall fn text start name-end)))
        (1 (give name-end semicolon))
        (2 (and (< semicolon end) (give (1+ semicolon) end)))))))

(defmethod mode-record-fields ((mode pip-requirements-mode) buffer)
  "A requirement's name, the versions asked for and its markers."
  (declare (ignore buffer))
  (make-record-fields :each #'requirement-each :names '("name" "version" "markers")))

(defparameter *todotxt-fields* '("done" "priority" "completed" "created" "text" "project" "context")
  "The parts of a todo.txt task a filter may try, in order, before the keys
of its key:value tags.")

(defun todotxt-date-p (text start length)
  "True when TEXT holds a date, 2026-10-19, from START, a space or the end
after it."
  (and (<= (+ start 10) length)
       (every (lambda (i)
                (if (member i '(4 7)) (char= (char text (+ start i)) #\-) (digit-char-p (char text (+ start i)))))
              '(0 1 2 3 4 5 6 7 8 9))
       (or (= (+ start 10) length) (space-or-tab-char-p (char text (+ start 10))))))

(defun todotxt-each (text length field fn)
  "A part of a todo.txt task, FIELD one of *TODOTXT-FIELDS* or the key of a
key:value tag: done (its x), priority (the letter), completed and created
\(the dates), text (the rest), each project after +, each context after @,
each value of the tag."
  (let ((p 0) done priority completed created)
    (flet ((skip () (loop while (and (< p length) (space-or-tab-char-p (char text p))) do (incf p))))
      (when (and (< (1+ p) length) (char= (char text 0) #\x) (space-or-tab-char-p (char text 1)))
        (setf done (cons 0 1) p 1) (skip)
        (when (todotxt-date-p text p length) (setf completed (cons p (+ p 10)) p (+ p 10)) (skip)))
      (when (and (<= (+ p 3) length)
                 (char= (char text p) #\()
                 (upper-case-p (char text (1+ p)))
                 (char= (char text (+ p 2)) #\))
                 (or (= (+ p 3) length) (space-or-tab-char-p (char text (+ p 3)))))
        (setf priority (cons (1+ p) (+ p 2)) p (+ p 3)) (skip))
      (when (todotxt-date-p text p length) (setf created (cons p (+ p 10)) p (+ p 10)) (skip)))
    (flet ((give (span) (and span (funcall fn text (car span) (cdr span))))
           (each-word (test)
             (let ((n 1))
               (loop (multiple-value-bind (start end) (text-field-bounds text p length n)
                       (unless start (return nil))
                       (let ((from (funcall test start end)))
                         (when from
                           (let ((it (funcall fn text from end))) (when it (return it)))))
                       (incf n))))))
      (cond ((equal field "done") (give done))
            ((equal field "priority") (give priority))
            ((equal field "completed") (give completed))
            ((equal field "created") (give created))
            ((equal field "text") (and (< p length) (funcall fn text p (trimmed-end text p length))))
            ((member field '("project" "context") :test #'equal)
             (let ((sign (if (equal field "project") #\+ #\@)))
               (each-word (lambda (start end) (and (> end (1+ start)) (char= (char text start) sign) (1+ start))))))
            (t (let ((key (length field)))
                 (each-word (lambda (start end)
                              (and (> end (+ start key 1)) (char= (char text (+ start key)) #\:)
                                   (string= field text :start2 start :end2 (+ start key))
                                   (+ start key 1))))))))))

(defun todotxt-keys (buffer)
  "The parts of a todo.txt task (*TODOTXT-FIELDS*), then the keys of the
key:value tags of BUFFER's first tasks (FIRST-RECORDS)."
  (let ((keys (reverse *todotxt-fields*)))
    (dolist (text (first-records buffer) (nreverse keys))
      (cl-ppcre:do-register-groups (key) ("(?:^|\\s)([^\\s:+@]+):\\S" text)
        (pushnew key keys :test #'string=)))))

(defmethod mode-record-fields ((mode todotxt-mode) buffer)
  "A task's parts and the keys of its tags."
  (declare (ignore buffer))
  (make-record-fields :each #'todotxt-each :keys #'todotxt-keys))

(defun json-line-each ()
  "A RECORD-FIELDS-EACH for JSON Lines: the value of key FIELD, or of a path
of keys apart by dots (user.id), of the JSON object a line holds; a string as
it reads, escapes undone; anything else as JSON. NIL for a line that is no
JSON, or a key it lacks or that holds null. The value is found where it lies
in the line (JSON-PATH-BOUNDS): a string without escapes, a whole number,
true and false are given from the line itself, nothing made. The path of the
field last asked for is kept, cut once for all the lines it is tried on, and
the lines may be tried on several threads at once."
  (let ((kept nil))
    (lambda (text length field fn)
      (let ((cut kept))
        (unless (equal field (first cut))
          (setf cut (list field (list field) (uiop:split-string field :separator "."))
                kept cut))
        (destructuring-bind (whole path) (rest cut)
          (json-line-value text length whole path fn))))))

(defun json-line-value (text length whole path fn)
  "FN called with the value at key WHOLE, else at the keys of PATH, of the
JSON object TEXT holds in its first LENGTH characters, as JSON-LINE-EACH
gives it: a string, its start and its end. NIL when there is none."
  (multiple-value-bind (start end) (tuatara.text:json-path-bounds text whole :end length)
    (when (and (not start) (not (equal path whole)))
      (setf (values start end) (tuatara.text:json-path-bounds text path :end length)))
    (when start
      (let ((c (char text start)))
        (cond ((char= c #\n) nil)
              ((and (char= c #\") (not (find #\\ text :start start :end end)))
               (funcall fn text (1+ start) (1- end)))
              ((or (char= c #\t) (char= c #\f)
                   (and (or (char= c #\-) (digit-char-p c))
                        (not (find-if (lambda (ch) (find ch ".eE")) text :start start :end end))
                        (not (string= "-0" text :start2 start :end2 end))))
               (funcall fn text start end))
              (t (let* ((value (tuatara.text:json-read text :start start :end end))
                        (string (if (stringp value) value (tuatara.text:json-write value))))
                   (funcall fn string 0 (length string)))))))))

(defun json-line-keys (buffer)
  "The keys of the objects BUFFER's first lines hold (FIRST-RECORDS), in the
order they first come."
  (let ((keys '()))
    (dolist (text (first-records buffer) (nreverse keys))
      (let ((object (handler-case (tuatara.text:json-read text) (tuatara.text:json-error () nil))))
        (when (hash-table-p object)
          (loop for key being the hash-keys of object
                do (pushnew key keys :test #'string=)))))))

(defmethod mode-record-fields ((mode jsonl-mode) buffer)
  "A JSON Lines record's keys."
  (declare (ignore buffer))
  (make-record-fields :each (json-line-each) :keys #'json-line-keys))
