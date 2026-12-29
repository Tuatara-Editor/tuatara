;;;; lisp/modes/csv.lisp --- Delimited data: a colour per column, the column at point.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Colouring reads only the rows on screen (and, for a wrapped line whose start
;;;; is above the window, that line's beginning), so a 100-million-line file costs
;;;; the same as a small one. Quoted fields may contain the delimiter and line
;;;; breaks; a quote opens one only where a field begins, so that 12" in a field
;;;; is a plain character, and a quote inside one is written twice. The header
;;;; lock shows the first line in the window's header line, laid out and coloured
;;;; the same way, a row of work a frame. Coloured sparsely, only the
;;;; separators, the quoted fields and the lines that start with # are coloured.

(in-package #:tuatara.defaults)

(define-major-mode csv-mode text-mode
  "Delimited data such as comma-separated values: each column in its own colour,
cycling through eight (\\[rotate-colouring] colours fewer things, or none), and
the column at point with its header in the mode line, numbered from
*COLUMN-NUMBER-START* (col 1 the first, as standard).
Fields are separated by *CSV-SEPARATOR*, a comma unless set;
\\<csv-mode>\\[csv-define-separator] sets the separator for the buffer.
\\[csv-column-mode] sets the fields in columns, and \\[csv-column-widen] then
shows the column at point whole.
\\[list-toggle-header-lock] keeps the first line, the header, at the top of the
window as the rest scrolls under it. \\[search-filter-regex] hides the records
a pattern does not match, the mode line saying how many it leaves."
  :lighter "CSV" :extensions ("csv"))

(defmethod mode-wraps-p ((mode csv-mode))
  "A CSV file is read in columns: its lines never wrap."
  nil)

(define-major-mode tsv-mode csv-mode
  "Tab-separated values: CSV mode with the tab as the delimiter."
  :lighter "TSV" :extensions ("tsv" "tab"))

(defvar *csv-colouring* nil
  "How CSV and TSV buffers are set to be coloured: :RICH each column in its own
colour, cycling through eight; :SPARSE only the separators, the quoted fields
and the lines that start with #; :NONE nothing; NIL, the default, as set for
text-mode or every buffer, else rich. Set it in the init file with
\(set-colouring 'csv-mode :sparse); \\[rotate-colouring] in a CSV buffer goes on
to the next.")

(defun csv-colouring (mode)
  "The style a CSV or TSV buffer of major mode MODE (an instance) is coloured
in: as set for CSV, else for the nearest mode it is made from or every buffer
\(COLOURING-RULE), else :RICH."
  (or *csv-colouring* (values (colouring-rule mode))))

(defparameter *csv-faces*
  #(:csv-column-0 :csv-column-1 :csv-column-2 :csv-column-3
    :csv-column-4 :csv-column-5 :csv-column-6 :csv-column-7)
  "The faces columns cycle through.")

(defconstant +csv-scan-limit+ (* 1024 1024)
  "Most octets of one line scanned for colouring or for the column at point;
a longer line is coloured up to here.")

(defconstant +quote-octet+ 34 "The octet of the double quote that encloses fields.")

(defun byte-order-mark-length (rope start)
  "How many octets from START of ROPE are the UTF-8 byte-order mark a file may
begin with, which is no part of its first line's first field: 3 when START is
0 and ROPE begins EF BB BF, else 0."
  (if (zerop start)
      (tuatara.text:utf-8-mark-length (lambda (i) (tuatara.text:rope-octet rope i))
                                      (tuatara.text:rope-octet-length rope))
      0))

(defmacro do-csv-octets ((octet position quoted) (rope start end &key (quote '+quote-octet+) delimiter closed)
                         &body body)
  "Run BODY for each octet of ROPE from START below END, read where the text is
kept and nothing copied, a byte-order mark at the start of the text passed
over (BYTE-ORDER-MARK-LENGTH): OCTET bound to it and POSITION to where it is.
QUOTED names a variable of the caller's, true inside quotes: BODY sees it as
it was before the octet. QUOTE is the octet of the quote that encloses fields.
Without DELIMITER every quote turns QUOTED over after it. With DELIMITER, the
octet that separates fields or a list of those that may, a quote opens a
quoted field only where a field begins (at the start of the text, after
DELIMITER or a line end), and two quotes inside one stand for one quote, BODY
seeing QUOTED true for the second. CLOSED names a variable of the caller's that
is true when the octet before START, and after the whole the last one read,
closed a quoted field, so that text may be read a part at a time. BODY leaves
the whole with RETURN, whose value the form then has; else NIL."
  (let ((node (gensym "NODE")) (from (gensym "FROM")) (to (gensym "TO")) (at (gensym "AT"))
        (sap (gensym "SAP")) (base (gensym "BASE")) (i (gensym "I")) (visit (gensym "VISIT"))
        (q (gensym "QUOTE")) (d (gensym "DELIMITER")) (before (gensym "BEFORE")) (doubled (gensym "DOUBLED"))
        (shut (or closed (gensym "CLOSED"))))
    `(block nil
       (let* ((,at ,start) (,q ,quote) (,d ,delimiter)
              ;; the octet before, NIL where the text begins
              (,before (and (< 0 ,at ,end) (tuatara.text:rope-octet ,rope (1- ,at))))
              ,@(unless closed `((,shut nil))))
         (declare (type fixnum ,at) (type (unsigned-byte 8) ,q) (type (or list (unsigned-byte 8)) ,d)
                  (type (or null (unsigned-byte 8)) ,before))
         (incf ,at (byte-order-mark-length ,rope ,at))
         (flet ((,visit (,node ,from ,to)
                  (declare (type fixnum ,from ,to))
                  (tuatara.text:with-piece-sap (,sap ,base) ,node
                    (loop for ,i of-type fixnum from ,from below ,to
                          do (let* ((,octet (sb-sys:sap-ref-8 ,sap (+ ,base ,i)))
                                    (,position (+ ,at (- ,i ,from)))
                                    (,doubled (and ,d ,shut (= ,octet ,q))))
                               (declare (type (unsigned-byte 8) ,octet) (type fixnum ,position) (ignorable ,position))
                               (when ,doubled (setf ,quoted t))
                               (setf ,shut nil)
                               ,@body
                               (cond ((or ,doubled (/= ,octet ,q)))
                                     ((null ,d) (setf ,quoted (not ,quoted)))
                                     (,quoted (setf ,quoted nil ,shut t))
                                     ((or (null ,before) (if (consp ,d) (member ,before ,d) (= ,before ,d))
                                          (= ,before 10) (= ,before 13))
                                      (setf ,quoted t)))
                               (setf ,before ,octet))))
                  (incf ,at (- ,to ,from))))
           (declare (dynamic-extent #',visit))
           (when (< ,at ,end)
             (tuatara.text:map-leaf-pieces #',visit ,rope :start ,at :end ,end))))
       nil)))

(defun detect-delimiter (rope)
  "The octet that separates fields in ROPE: whichever of comma, semicolon, tab
and pipe occurs most often outside quoted fields in the first line (up to 64
KB), a quote opening one only at the line's start or after one of the four;
comma when none does. True as a second value when one does."
  (let* ((reach (min (tuatara.text:rope-octet-length rope) 65536))
         (end (or (tuatara.text:rope-find-line-end rope :end reach) reach))
         (counts (list (cons 44 0) (cons 59 0) (cons 9 0) (cons 124 0)))
         (quoted nil))
    (do-csv-octets (b at quoted) (rope 0 end :delimiter (mapcar #'car counts))
      (unless quoted
        (let ((entry (assoc b counts))) (when entry (incf (cdr entry))))))
    (let ((best (reduce (lambda (a b) (if (> (cdr b) (cdr a)) b a)) counts)))
      (if (plusp (cdr best)) (values (car best) t) 44))))

(define-setting *csv-separator* :detect
  "What separates the fields of the files CSV mode shows. Files ending in .tsv
or .tab are separated by tabs. \\<csv-mode>\\[csv-define-separator] sets the
separator for one buffer.
- :detect: whichever of comma, semicolon, tab and pipe the first line of
  each file has most of, as standard (a comma while it has none, until one
  is typed there, in an empty file, or one made empty).
- a character, such as #\\, #\\; or #\\Tab: that one, always, whatever the
  file holds."
  :values (or (member :detect) character))

(define-setting *csv-header* t
  "Whether the first line of the files CSV mode shows is their header, naming
the columns. \\[list-toggle-header] says so for one buffer.
- t: it is the header, always shown by search filters, never deleted by
  \\[list-keep-records], its names offered for a column.
- nil: it is a record like the rest, the columns offered by their numbers."
  :values boolean)

(defparameter *csv-separator-names*
  '(("comma" . #\,) ("semicolon" . #\;) ("tab" . #\Tab) ("pipe" . #\|) ("colon" . #\:) ("space" . #\Space))
  "The separators \\<csv-mode>\\[csv-define-separator] offers by name.")

(defun csv-separator-char (separator)
  "The character SEPARATOR stands for as a separator of fields: a character, a
string of one, or one of the names of *CSV-SEPARATOR-NAMES*; NIL for anything
else, and for a character that cannot separate fields, one outside ASCII, a
line end or the double quote."
  (let ((char (typecase separator
                (character separator)
                (string (if (= (length separator) 1)
                            (char separator 0)
                            (cdr (assoc separator *csv-separator-names* :test #'string-equal)))))))
    (and char (< (char-code char) 128) (not (member char '(#\Newline #\Return #\"))) char)))

(defun csv-separator-octet (separator rope)
  "The octet that separates fields in ROPE by SEPARATOR, a value
*CSV-SEPARATOR* may have: its character; for :DETECT, what the first line has
most of (DETECT-DELIMITER), true as a second value when it has any; a comma for
anything else."
  (if (eq separator :detect)
      (detect-delimiter rope)
      (char-code (or (csv-separator-char separator) #\,))))

(defun csv-separator-name (octet)
  "The separator OCTET as it is named: comma, tab and the others of
*CSV-SEPARATOR-NAMES* by their names, another character as itself."
  (let ((named (rassoc (code-char octet) *csv-separator-names*)))
    (if named (car named) (string (code-char octet)))))

(defun csv-delimiter (buffer)
  "The code of the character that separates the fields of BUFFER, a CSV or TSV
buffer: as detected or set (\\<csv-mode>\\[csv-define-separator]), a comma when
it has none."
  (tuatara.buffer:buffer-local buffer :csv-delimiter 44))

(defun first-line-touched-p (rope batch)
  "True when BATCH, the change that made ROPE, touched its first line."
  (or (tuatara.text:batch-swap batch)
      (let ((first-end (or (tuatara.text:rope-find-line-end rope) (tuatara.text:rope-octet-length rope))))
        ;; the edits are in order: the first starts soonest
        (and (plusp (tuatara.text:batch-edit-count batch)) (<= (tuatara.text:batch-edit-start batch 0) first-end)))))

(defun csv-note-change (buffer batch)
  "After an edit of BUFFER, whose separator is detected: while its first line
has none yet (an empty file, or one made empty), detect it again from what is
typed there."
  (let ((detecting (tuatara.buffer:buffer-local buffer :csv-detecting)))
    (when detecting
      (if (zerop (tuatara.buffer:buffer-size buffer))
          (setf (tuatara.buffer:buffer-local buffer :csv-detecting) :open)
          (when (and (eq detecting :open) (first-line-touched-p (tuatara.buffer:buffer-text buffer) batch))
            (multiple-value-bind (octet found) (detect-delimiter (tuatara.buffer:buffer-text buffer))
              (when found
                (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) octet
                      (tuatara.buffer:buffer-local buffer :csv-detecting) :done))))))))

(defmethod mode-enter ((mode csv-mode) buffer)
  "Find BUFFER's separator (*CSV-SEPARATOR*) and follow its edits to find it
again while it is open."
  (call-next-method)
  (multiple-value-bind (octet found) (csv-separator-octet *csv-separator* (tuatara.buffer:buffer-text buffer))
    (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) octet
          (tuatara.buffer:buffer-local buffer :csv-detecting)
          (and (eq *csv-separator* :detect) (if found :done :open))))
  (pushnew 'csv-note-change (tuatara.buffer:buffer-change-functions buffer))
  (set-header-lock buffer (and *list-header-lock* (list-header-p buffer))))

(defmethod mode-exit ((mode csv-mode) buffer)
  "Stop following BUFFER's edits for its separator."
  (setf (tuatara.buffer:buffer-change-functions buffer)
        (remove 'csv-note-change (tuatara.buffer:buffer-change-functions buffer))
        (tuatara.buffer:buffer-local buffer :csv-detecting) nil)
  (call-next-method))

(defmethod mode-enter ((mode tsv-mode) buffer)
  "Take the tab as BUFFER's separator, whatever its text holds."
  (call-next-method)
  (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) 9
        (tuatara.buffer:buffer-local buffer :csv-detecting) nil))

(defun csv-count-fields (rope start end delimiter field quoted &optional closed)
  "The column index and quoting at the end of ROPE's octets from START below
END (at most +CSV-SCAN-LIMIT+ of them), FIELD, QUOTED and CLOSED being those at
START, as CSV-SCAN gives them: read where the text is kept, nothing copied."
  (declare (type fixnum start end field))
  (do-csv-octets (b at quoted)
                 (rope start (min end (+ start +csv-scan-limit+)) :delimiter delimiter :closed closed)
    (when (and (= b delimiter) (not quoted)) (incf field)))
  (values field quoted closed))

(defun csv-scan (rope start end delimiter field quoted &key (ranges t) closed)
  "Scan ROPE from byte START below END (at most +CSV-SCAN-LIMIT+ octets) as
delimited data, its fields separated by DELIMITER, an octet. FIELD and QUOTED
are the column index and quoting at START, which may be in the middle of a
field; CLOSED is true when the octet before START closed a quoted field. A
quote opens a quoted field only where a field begins (DO-CSV-OCTETS). Returns
four values: the column ranges (START END FACE) when RANGES is true, and the
column index, quoting and CLOSED at the end of the scan."
  (declare (type fixnum start end field))
  (unless ranges
    (multiple-value-bind (field quoted closed) (csv-count-fields rope start end delimiter field quoted closed)
      (return-from csv-scan (values '() field quoted closed))))
  (let* ((stop (min end (+ start +csv-scan-limit+)))
         (out '())
         (field-start start))
    (declare (type fixnum stop field-start))
    (do-csv-octets (b here quoted) (rope start stop :delimiter delimiter :closed closed)
      (when (and (= b delimiter) (not quoted))
        (when (> here field-start)
          (push (list field-start here (aref *csv-faces* (mod field 8))) out))
        (incf field)
        (setf field-start (1+ here))))
    (when (> stop field-start)
      (push (list field-start stop (aref *csv-faces* (mod field 8))) out))
    (values (nreverse out) field quoted closed)))

(defun csv-sparse-scan (rope start end delimiter quoted &optional closed)
  "Scan ROPE from byte START below END (at most +CSV-SCAN-LIMIT+ octets) as
delimited data coloured sparsely, its fields separated by DELIMITER, an octet,
QUOTED and CLOSED being the quoting at START, as CSV-SCAN reads them. Returns
three values: the ranges (START END FACE) of its quoted fields, in :string, and
of its separators, in :csv-separator; and the quoting and CLOSED at the end of
the scan."
  (declare (type fixnum start end))
  (let* ((stop (min end (+ start +csv-scan-limit+)))
         (out '())
         (opened (and quoted start))
         ;; the quoting after the octet before
         (was quoted))
    (flet ((turned (at)
             ;; the octet before AT opened or closed a quoted field
             (cond ((and quoted (not was)) (setf opened (1- at)))
                   ((and was (not quoted)) (push (list opened at :string) out) (setf opened nil)))
             (setf was quoted)))
      (do-csv-octets (b at quoted) (rope start stop :delimiter delimiter :closed closed)
        (turned at)
        (when (and (= b delimiter) (not quoted))
          (push (list at (1+ at) :csv-separator) out)))
      (turned stop))
    (when (and opened (< opened stop))
      (push (list opened stop :string) out))
    (values (nreverse out) quoted closed)))

(defconstant +csv-record-checkpoint+ 16384
  "Octets between the record starts kept along a long scan for the start of a
record (CSV-RECORD-START), so that a line above the one asked about is found
again by reading no more than this.")

(defun record-scan-anchor (rope line-start known)
  "Where to read ROPE from to find the start of the record holding the line
starting at LINE-START: KNOWN, a record start before it, when given; else the
start of the text when that is within +CSV-SCAN-LIMIT+ octets, or the start
of the first line within them, taken to begin a record."
  (cond (known known)
        ((<= line-start +csv-scan-limit+) 0)
        (t (let ((newline (tuatara.text:rope-find-line-end rope :start (- line-start +csv-scan-limit+)
                                                                :end line-start)))
             (if newline (1+ newline) line-start)))))

(defun record-starts-between (rope anchor line-start &key (quote +quote-octet+) delimiter)
  "Read ROPE from ANCHOR, a record's start, below LINE-START, a line's: two
values, the last line start at or before LINE-START outside quotes, which
begins the record holding that line, and the record starts met every
+CSV-RECORD-CHECKPOINT+ octets on the way, the last first. QUOTE and
DELIMITER are as DO-CSV-OCTETS takes them."
  (declare (type fixnum anchor line-start))
  (let ((start anchor) (quoted nil) (found '()) (checkpoint (+ anchor +csv-record-checkpoint+))
        ;; a carriage return outside quotes just read: a line end unless a newline comes next
        (return-before nil))
    (declare (type fixnum start checkpoint))
    (flet ((line-ended (next)
             (setf start next)
             (when (>= start checkpoint)
               (push start found)
               (setf checkpoint (+ start +csv-record-checkpoint+)))))
      (do-csv-octets (b at quoted) (rope anchor line-start :quote quote :delimiter delimiter)
        (when (and return-before (/= b 10)) (line-ended at))
        (setf return-before (and (= b 13) (not quoted)))
        (when (and (= b 10) (not quoted)) (line-ended (1+ at))))
      (when return-before (line-ended line-start)))
    (values start found)))

(defun csv-record-start (buffer line-start)
  "Where the record holding the line of BUFFER starting at LINE-START begins: a
quoted field may hold line breaks, so the last line start at or before it
outside quotes. Read from the nearest record start found before, for the
buffer's text, or before the first change made since, at most
+CSV-SCAN-LIMIT+ octets back; else from where
RECORD-SCAN-ANCHOR says. The record starts met every +CSV-RECORD-CHECKPOINT+
octets on the way are kept too (the last 512 found), so that moving a line at
a time reads a line or so going down and no more than that many octets going
up. Complexity: O(the octets read)."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (delimiter (csv-delimiter buffer))
         ;; (version delimiter start ...)
         (kept (let ((kept (tuatara.buffer:buffer-local buffer 'csv-record-start)))
                 (and kept (eql (second kept) delimiter)
                      (if (eq (first kept) version)
                          (cddr kept)
                          (let ((unchanged (tuatara.text:unchanged-before (first kept) version)))
                            ;; the starts before the first change since stand
                            (and unchanged (remove-if (lambda (k) (>= k unchanged)) (cddr kept))))))))
         (known (let ((best nil))
                  (dolist (k kept best)
                    (when (and (<= k line-start) (<= (- line-start k) +csv-scan-limit+)
                               (or (null best) (> k best)))
                      (setf best k)))))
         (rope (tuatara.buffer:buffer-text buffer))
         (anchor (record-scan-anchor rope line-start known)))
    (multiple-value-bind (start found) (record-starts-between rope anchor line-start :delimiter delimiter)
      (dolist (k (list* anchor start found))
        (unless (member k kept) (push k kept)))
      ;; the oldest let go in place: a copy made at every call would be garbage at every key
      (let ((last (nthcdr 511 kept)))
        (when last (setf (cdr last) nil)))
      (setf (tuatara.buffer:buffer-local buffer 'csv-record-start) (list* version delimiter kept))
      start)))

(defun rope-record-start (rope line-start &key (quote +quote-octet+) delimiter known)
  "Where the record of ROPE, CSV text, holding the line starting at LINE-START
begins (as CSV-RECORD-START finds it, nothing kept): for work on a copy of a
text, on any thread. QUOTE is the octet of the quote that encloses fields, a
double quote unless given. Without DELIMITER every quote opens or closes a
quoted field; with DELIMITER, the octet that separates fields, a quote opens one
only where a field begins, and two quotes inside one stand for one. KNOWN, when
given, is a record's start at or before LINE-START, read on from however far
back it is. Up to the first quote no field is looked at."
  (let* ((anchor (record-scan-anchor rope line-start known))
         (first (tuatara.text:rope-find-octet rope quote :start anchor :end line-start)))
    (if first
        (values (record-starts-between rope (max anchor (tuatara.text:rope-line-start rope first)) line-start
                                       :quote quote :delimiter delimiter))
        line-start)))

(defun csv-record-end (rope start &key (quote +quote-octet+) delimiter limit)
  "Where the record of ROPE, CSV text, beginning at START ends: a quoted field
may hold line breaks, so the first line end after START outside quotes. Three
values: that line end (the end of the text when there is none), the start of
the line after it, and true when a quoted field was still open where the
reading ended. No more than +CSV-SCAN-LIMIT+ octets are read: a record not
ended within them ends with its first line. With LIMIT, octets, it is read
however long its lines are, and ends with its first line when a quoted field is
still open at a line's end that many octets on, as MAP-PIECE-RECORDS tells it.
QUOTE and DELIMITER are as ROPE-RECORD-START takes them."
  (declare (type fixnum start))
  (let* ((size (tuatara.text:rope-octet-length rope))
         (stop (if limit size (min size (+ start +csv-scan-limit+))))
         ;; where a line may end at the latest with a quoted field open
         (open-to (if limit (+ start limit) size))
         (quoted nil) (cut nil)
         ;; a carriage return outside quotes just read: a line end unless a newline comes next
         (return-before nil))
    (declare (type fixnum size stop open-to))
    (do-csv-octets (b at quoted) (rope start stop :quote quote :delimiter delimiter)
      (when (and return-before (/= b 10))
        (return-from csv-record-end (values (1- at) at)))
      (setf return-before (and (= b 13) (not quoted)))
      (when (= b 10)
        (unless quoted (return-from csv-record-end (values at (1+ at)))))
      (when (and quoted (>= at open-to) (or (= b 10) (= b 13)))
        (setf cut t)
        (return)))
    (when (and return-before (= stop size))
      (return-from csv-record-end (values (1- size) size)))
    (if (and (= stop size) (not cut))
        (values size size quoted)
        (let ((line-end (tuatara.text:rope-line-end rope start)))
          (values line-end (min size (1+ line-end)) quoted)))))

(defun csv-record-ends (delimiter &optional known limit)
  "A function telling where the records of a CSV text end, its fields separated
by DELIMITER, an octet: given the text, a rope, and a record's start, it gives
the end of the record's last line, the start of the line after it and whether a
quoted field was left open (CSV-RECORD-END); given a line's start and as a
third argument a record's start known before it, or T for none, the start of
the record holding that line (ROPE-RECORD-START). A start further back than
+CSV-SCAN-LIMIT+ octets is not gone back to, and a record is read no further.

For work that changes the text, which may not guess, KNOWN is a cons. Its car,
once a function of a line's start, gives a record's start at or before that line
\(RECORDS-TOLD), or NIL when none is known; what lies between is then read,
however much. A record is then read to its end, LIMIT as CSV-RECORD-END takes
it."
  (lambda (rope at &optional record-start)
    (if record-start
        (rope-record-start rope at :delimiter delimiter
                                   :known (let ((told (and (car known) (funcall (the function (car known)) at)))
                                                (given (and (integerp record-start)
                                                            (<= 0 (- at record-start) +csv-scan-limit+)
                                                            record-start)))
                                            (if (and told given) (max told given) (or told given))))
        (csv-record-end rope at :delimiter delimiter :limit limit))))

(defun csv-octets-open-p (octets start end delimiter open)
  "True when a quoted field is open at END of OCTETS, the text of a line of a CSV
from START, OPEN true when one is where the line starts: as CSV-RECORD-END reads
quotes, DELIMITER the octet that separates fields. Makes nothing."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (type (unsigned-byte 8) delimiter)
           (optimize speed))
  (let ((from start))
    (declare (type fixnum from))
    (loop
      (let ((at (and (< from end) (position +quote-octet+ octets :start from :end end))))
        (cond
          ((null at) (return (and open t)))
          ((not open)
           ;; a quote opens a field only where one begins
           (setf open (or (= at start) (= (aref octets (1- at)) delimiter))
                 from (1+ at)))
          ;; two quotes in a quoted field stand for one
          ((and (< (1+ at) end) (= (aref octets (1+ at)) +quote-octet+)) (setf from (+ at 2)))
          (t (setf open nil from (1+ at))))))))

(defun csv-comment-line-p (rope line-start)
  "True when the line of ROPE starting at LINE-START starts with #, a byte-order
mark before it passed over."
  (let ((start (+ line-start (byte-order-mark-length rope line-start))))
    (and (< start (tuatara.text:rope-octet-length rope))
         (= (tuatara.text:rope-octet rope start) 35))))

(defun csv-colours (buffer rows delimiter sparse)
  "The ranges (START END FACE) the fields ROWS of BUFFER show are coloured in,
its fields separated by DELIMITER, an octet: each column in its own colour, or
only the separators, quoted fields and comment lines when SPARSE is true."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (ranges (list nil))
         (tail ranges)
         (field 0) (quoted nil) (closed nil) (carried nil) (comment nil))
    (flet ((add (list)
             (setf (cdr tail) list
                   tail (last tail))))
      (loop for row across rows
            do (let* ((start (tuatara.display:row-start row))
                      ;; a row goes on past the lines search filters hide after it: those are not read
                      (end (min (tuatara.display:row-shown-end row) (tuatara.text:rope-line-end rope start))))
                 (cond ((not carried)
                        ;; the first row shown: the state at its start, read from its record's start
                        (let* ((line-start (if (tuatara.display:row-continuation-p row)
                                               (tuatara.text:rope-line-start rope start)
                                               start))
                               (record (csv-record-start buffer line-start)))
                          (setf comment (and sparse (= record line-start) (csv-comment-line-p rope line-start)))
                          (multiple-value-setq (field quoted closed)
                            (csv-count-fields rope record start delimiter 0 nil))))
                       ;; a new line starts a record, unless a quoted field goes on over the line break
                       ((and (not (tuatara.display:row-continuation-p row)) (not quoted))
                        (setf field 0
                              closed nil
                              comment (and sparse (csv-comment-line-p rope start)))))
                 (cond (comment
                        (when (< start end)
                          (add (list (list start end :comment))))
                        (setf carried t))
                       (sparse
                        (multiple-value-bind (row-ranges q c) (csv-sparse-scan rope start end delimiter quoted closed)
                          (add row-ranges)
                          (setf quoted q closed c carried t)))
                       (t
                        (multiple-value-bind (row-ranges f q c)
                            (csv-scan rope start end delimiter field quoted :closed closed)
                          (add row-ranges)
                          (setf field f quoted q closed c carried t)))))))
    (cdr ranges)))

(defun rows-match-p (bounds rows)
  "True when BOUNDS, a vector of fixnums, holds the start and shown end of each
of ROWS in turn, two places a row."
  (declare (type (simple-array fixnum (*)) bounds) (type vector rows))
  (and (= (length bounds) (* 2 (length rows)))
       (loop for row across rows
             for i of-type fixnum from 0 by 2
             always (and (= (aref bounds i) (tuatara.display:row-start row))
                         (= (aref bounds (1+ i)) (tuatara.display:row-shown-end row))))))

(defparameter *csv-colour-sets-kept* 16
  "The most sets of rows whose colours a CSV buffer keeps at once: one for
each window on it and each header line shown over one.")

(defmethod mode-syntax-highlights ((mode csv-mode) buffer rows)
  "Colour the fields ROWS of BUFFER show, each column its own colour, as
*CSV-COLOURING* says. The colours of each set of rows asked for are kept, a
window's and its header line's, for every window on the buffer
\(*CSV-COLOUR-SETS-KEPT* at most), for as long as the text, the separator and
the style are as they were: a frame with nothing changed reads nothing."
  (let ((style (csv-colouring mode)))
    (unless (eq style :none)
      (let* ((version (tuatara.buffer:buffer-version buffer))
             (delimiter (csv-delimiter buffer))
             ;; each (version delimiter style bounds colours), the latest first
             (kept (tuatara.buffer:buffer-local buffer 'csv-colours)))
        (dolist (entry kept)
          (destructuring-bind (v d s bounds colours) entry
            (when (and (eq v version) (eql d delimiter) (eq s style) (rows-match-p bounds rows))
              (return-from mode-syntax-highlights colours))))
        (let ((colours (list (csv-colours buffer rows delimiter (eq style :sparse))))
              (bounds (make-array (* 2 (length rows)) :element-type 'fixnum)))
          (loop for row across rows
                for i from 0 by 2
                do (setf (aref bounds i) (tuatara.display:row-start row)
                         (aref bounds (1+ i)) (tuatara.display:row-shown-end row)))
          ;; the sets kept for text as it was, or another separator or style, let go
          (setf (tuatara.buffer:buffer-local buffer 'csv-colours)
                (cons (list version delimiter style bounds colours)
                      (loop for entry in kept
                            for count from 1 below *csv-colour-sets-kept*
                            when (destructuring-bind (v d s &rest more) entry
                                   (declare (ignore more))
                                   (and (eq v version) (eql d delimiter) (eq s style)))
                              collect entry)))
          colours)))))

(defun csv-field-spans (text start end delimiter spans &optional (first 0) last)
  "Put where the fields of the record in TEXT, a string, from START below END
begin and end, as written, quotes kept, into SPANS, a vector of fixnums with
two places to a field: from field FIRST (from 0) on, as many as it has room
for. A DELIMITER (a character, or its code) inside double quotes is no
field's end; a double quote opens a quoted field only where a field begins,
and two inside a quoted field stand for one. How many fields the record has;
with LAST, a field's number, the record is read no further than that field's
end, and one more than LAST is the answer when the record has it. Makes
nothing, for work on every line of a large file."
  (declare (type simple-string text) (type fixnum start end first)
           (type (or null fixnum) last)
           (type (simple-array fixnum (*)) spans) (optimize speed))
  (let ((delimiter (if (characterp delimiter) delimiter (code-char delimiter)))
        (room (length spans)) (field 0) (field-start start) (quoted nil)
        ;; the character before closed a quoted field
        (closed nil))
    (declare (type character delimiter) (type fixnum room field field-start))
    (flet ((put (field-end)
             (let ((at (* 2 (- field first))))
               (declare (type fixnum at))
               (when (and (>= field first) (< (1+ at) room))
                 (setf (aref spans at) field-start (aref spans (1+ at)) field-end)))))
      (loop for i of-type fixnum from start below end
            for c = (schar text i)
            do (cond ((char/= c #\") (setf closed nil))
                     (quoted (setf quoted nil closed t))
                     ;; a doubled quote in a quoted field, or one opening a field
                     ((or closed (= i field-start)) (setf quoted t closed nil)))
               (when (and (char= c delimiter) (not quoted))
                 (put i)
                 (when (eql field last) (return-from csv-field-spans (1+ field)))
                 (incf field)
                 (setf field-start (1+ i))))
      (put end)
      (1+ field))))

(defun csv-field-bounds (text start end delimiter index)
  "Where field INDEX (from 0) of the record in TEXT, a string, from START
below END, begins and ends, as written, quotes kept: two values; when the
record has fewer fields, NIL and how many it has (CSV-FIELD-SPANS). Reads
no further than that field, and makes nothing."
  (let ((spans (make-array 2 :element-type 'fixnum :initial-element 0)))
    (declare (dynamic-extent spans))
    (let ((count (csv-field-spans text start end delimiter spans index index)))
      (if (< index count) (values (aref spans 0) (aref spans 1)) (values nil count)))))

(defun csv-fields (text start end delimiter)
  "The fields of the record in TEXT, a string, from START below END, as a
vector of (START . END) each, as written: the record read twice, once to
count its fields and once to place them (CSV-FIELD-SPANS)."
  (let* ((count (csv-field-spans text start end delimiter (make-array 0 :element-type 'fixnum)))
         (spans (make-array (* 2 count) :element-type 'fixnum :initial-element 0))
         (fields (make-array count)))
    (csv-field-spans text start end delimiter spans)
    (dotimes (i count fields)
      (setf (svref fields i) (cons (aref spans (* 2 i)) (aref spans (1+ (* 2 i))))))))

(defun csv-value-bounds (text start end)
  "Where the value of the field of TEXT from START below END stands: the field
as written, spaces about it kept as RFC 4180 has them, a carriage return
ending a record left out; and true as a third value when it is quoted, a
double quote first and last, its quotes left out too (a doubled quote inside
then stands for one). Makes nothing."
  (declare (type simple-string text) (type fixnum start end) (optimize speed))
  (when (and (> end start) (char= (schar text (1- end)) #\Return))
    (decf end))
  (if (and (>= (- end start) 2) (char= (schar text start) #\") (char= (schar text (1- end)) #\"))
      (values (1+ start) (1- end) t)
      (values start end nil)))

(defun csv-unquoted-value (text start end)
  "The text of TEXT from START below END, the inside of a quoted value, as a new
string with each doubled quote made one."
  (let ((value (make-string (- end start))) (n 0) (i start))
    (loop while (< i end)
          do (setf (char value n) (char text i))
             (incf n)
             (incf i (if (and (char= (char text i) #\") (< (1+ i) end) (char= (char text (1+ i)) #\")) 2 1)))
    (subseq value 0 n)))

(defun csv-value-text (text start end)
  "The value of the field of TEXT from START below END (CSV-VALUE-BOUNDS), as
three values: a string holding it, and where in that string it starts and
ends. That is TEXT itself, nothing made, unless the value is quoted and holds
a doubled quote; then it is a new string, each doubled quote made one."
  (multiple-value-bind (start end quoted) (csv-value-bounds text start end)
    (if (and quoted (search "\"\"" text :start2 start :end2 end))
        (let ((value (csv-unquoted-value text start end)))
          (values value 0 (length value)))
        (values text start end))))

(defun csv-field-value (text start end)
  "The value of the field of TEXT from START below END (CSV-VALUE-TEXT), as a
new string, a doubled quote inside a quoted value read as one."
  (multiple-value-bind (value start end) (csv-value-text text start end)
    (if (eq value text) (subseq text start end) value)))

(defun csv-header-names (buffer)
  "The names of the columns of BUFFER, a CSV or TSV buffer, as its first line,
the header, gives them, in order, without enclosing quotes (CSV-FIELD-VALUE);
of a first line longer than a megabyte, only the fields of its first
megabyte. A quoted name may hold a line break, the header then going on over
it (CSV-RECORD-END). A byte-order mark the file begins with is no part of
the first name. The octet where the header's text read ends is the second
value."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (delimiter (csv-delimiter buffer))
         (end (record-text-end rope (min (csv-record-end rope 0 :delimiter delimiter) +csv-scan-limit+)
                               (buffer-crlf-p buffer)))
         (text (tuatara.text:lenient-string
                (tuatara.text:rope-octets rope :start (byte-order-mark-length rope 0) :end end))))
    (values (map 'list (lambda (field) (csv-field-value text (car field) (cdr field)))
                 (csv-fields text 0 (length text) delimiter))
            end)))

(defun kept-from-head (buffer name key compute)
  "What COMPUTE, a function of no arguments, makes of the start of BUFFER,
kept in its local NAME and made again only once KEY is another (EQL) or the
text it was made from changed (UNCHANGED-BEFORE). COMPUTE returns it and, as a
second value, the octet from which on a change leaves it as it is."
  (let ((version (tuatara.buffer:buffer-version buffer))
        (kept (tuatara.buffer:buffer-local buffer name)))
    (when (and kept (not (eq (first kept) version)) (eql (third kept) key)
               (let ((low (tuatara.text:unchanged-before (first kept) version)))
                 (and low (>= low (second kept)))))
      (setf (first kept) version))
    (unless (and kept (eq (first kept) version) (eql (third kept) key))
      (multiple-value-bind (made from) (funcall compute)
        (setf kept (list version from key made)
              (tuatara.buffer:buffer-local buffer name) kept)))
    (fourth kept)))

(defun csv-header-name (buffer index)
  "The name of column INDEX (from 0) of BUFFER, as CSV-HEADER-NAMES gives
them, or NIL. The names are kept while the header and the separator are
unchanged (UNCHANGED-BEFORE): an edit below the header reads it no more."
  (let ((names (kept-from-head buffer 'csv-header-names (csv-delimiter buffer)
                               (lambda ()
                                 (multiple-value-bind (names end) (csv-header-names buffer)
                                   ;; a change at the end of the header's line changes it
                                   (values (coerce names 'simple-vector) (1+ end)))))))
    (and (< index (length names)) (svref names index))))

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

(defmethod mode-line-extra ((mode csv-mode) buffer)
  "What the mode line says of the column point is in (CSV-COLUMN-WORDS),
worked out once for the text, point, separator, header setting and
*COLUMN-NUMBER-START* as they are."
  (let ((version (tuatara.buffer:buffer-version buffer))
        (point (tuatara.buffer:buffer-point buffer))
        (delimiter (csv-delimiter buffer))
        (header (list-header-p buffer))
        (start (user-count-number 0 :column))
        (kept (tuatara.buffer:buffer-local buffer 'csv-mode-line)))
    (if (and kept (eq (first kept) version) (eql (second kept) point)
             (eql (third kept) delimiter) (eq (fourth kept) header) (eql (fifth kept) start))
        (sixth kept)
        (let ((words (csv-column-words buffer point)))
          (setf (tuatara.buffer:buffer-local buffer 'csv-mode-line) (list version point delimiter header start words))
          words))))

(defun csv-field-at (buffer point)
  "The index from 0 of the field of BUFFER, a CSV or TSV buffer, that POINT is
in, a separator counting with the field before it: the fields counted from the
start of its record (CSV-RECORD-START); NIL when POINT is more than
+CSV-SCAN-LIMIT+ octets into its record. Complexity: O(the octets from the
record's start to POINT)."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (record (csv-record-start buffer (tuatara.text:rope-line-start rope point)))
         (delimiter (csv-delimiter buffer))
         (version (tuatara.buffer:buffer-version buffer)))
    (when (<= (- point record) +csv-scan-limit+)
      ;; counted on from the last place counted to, when that is further back in the same record
      (destructuring-bind (&optional seen-version seen-delimiter seen-record (at record) (field 0) quoted closed)
          (tuatara.buffer:buffer-local buffer 'csv-field-counted)
        (unless (and (eq seen-version version) (eql seen-delimiter delimiter) (eql seen-record record) (<= at point))
          (setf at record field 0 quoted nil closed nil))
        (multiple-value-setq (field quoted closed)
          (csv-count-fields rope at point delimiter field quoted closed))
        (setf (tuatara.buffer:buffer-local buffer 'csv-field-counted)
              (list version delimiter record point field quoted closed))
        field))))

(defun csv-column-words (buffer point)
  "What the mode line of BUFFER says of the column POINT is in: col 3 price,
the fields counted from the start of its record (CSV-FIELD-AT), the first
numbered as *COLUMN-NUMBER-START* says; NIL on a record too long to read at
every key."
  (let ((field (csv-field-at buffer point)))
    (when field
      (let ((header (and (list-header-p buffer) (csv-header-name buffer field))))
        (format nil "col ~:d~@[ ~a~]" (user-count-number field :column)
                (and header (plusp (length header)) (tuatara.display:shorten-string header 24)))))))

(define-command csv-define-separator (:cursors :once)
  "Ask for the character that separates the fields of this buffer and show
them separated by it. Give comma, semicolon, tab, pipe, colon or space by
name, or any other character of ASCII typed as itself
\(\\<minibuffer>\\[minibuffer-submit-input] takes what is typed as it is).
Giving detect takes whichever of comma, semicolon, tab and pipe the first line
has most of, or has once one is typed there. *CSV-SEPARATOR* sets it for every
CSV buffer."
  (let* ((buffer (current-buffer))
         (current (csv-delimiter buffer))
         (candidates (append (loop for (name . char) in *csv-separator-names*
                                   collect (make-candidate name :annotation (if (member char '(#\Tab #\Space))
                                                                                "" (string char))))
                             (list (make-candidate "detect" :annotation "what the first line has most of"))))
         (answer (completing-read "Separator: " candidates :keep-order t :default (csv-separator-name current)))
         (detect (string-equal answer "detect")))
    (multiple-value-bind (octet found)
        (if detect
            (detect-delimiter (tuatara.buffer:buffer-text buffer))
            (let ((char (csv-separator-char answer)))
              (unless char
                (refuse "Not a separator~@[: ~a~] (one character of ASCII, not a line end or a double quote)"
                        (and (not *secret-at-hand*) answer)))
              (char-code char)))
      (setf (tuatara.buffer:buffer-local buffer :csv-delimiter) octet
            (tuatara.buffer:buffer-local buffer :csv-detecting) (and detect (if found :done :open)))
      (message "Fields separated by ~a" (csv-separator-name octet)))))

(defun install-csv ()
  "Give CSV buffers their keys: \\`C-c C-s' sets the separator, \\`C-c C-w' widens
the column at point while it is set in columns; their commands work there
alone."
  (commands-for-mode 'csv-mode "CSV and TSV buffers" 'csv-define-separator 'csv-column-widen)
  (define-keys (mode-keymap 'csv-mode) '(("C-c C-s" csv-define-separator) ("C-c C-w" csv-column-widen))))
