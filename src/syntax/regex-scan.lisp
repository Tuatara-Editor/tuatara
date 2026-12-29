;;;; src/syntax/regex-scan.lisp --- Regular-expression search over decoded windows of a rope.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Regular expressions go through cl-ppcre over decoded windows, built from
;;;; the pattern's traits (regex-analysis.lisp): the text is decoded a window at
;;;; a time into buffers reused from one search to the next, and the scan jumps
;;;; to the fixed text or run of places the pattern needs wherever it has one.
;;;; Directional searches go parallel beyond a serial window, and can be stopped
;;;; between pieces.

(in-package #:tuatara.syntax)

(define-record (decoder (:constructor make-decoder ()) (:copier nil))
  "Buffers reused while decoding windows of a rope for a regex scan: the OCTETS
read, the decoded text in BASE (a base string, for ASCII windows) or WIDE (for
the rest), TABLE from character index to octet offset for WIDE, and SKIP for
the literal scan that skips ahead to a pattern's required text."
  (octets (tuatara.text:make-octets 0) :type tuatara.text:octets
          :documentation "A DECODER's buffer of the octets last read.")
  (skip (tuatara.text:make-octets 0) :type tuatara.text:octets
        :documentation "A DECODER's buffer for skipping ahead to a pattern's fixed text.")
  (base (make-string 0 :element-type 'base-char) :type simple-base-string
        :documentation "A DECODER's text decoded from an ASCII window, a base string.")
  (wide (make-string 0 :element-type 'character) :type (simple-array character (*))
        :documentation "A DECODER's text decoded from a window past ASCII.")
  (table (make-array 0 :element-type '(unsigned-byte 32)) :type (simple-array (unsigned-byte 32) (*))
         :documentation "A DECODER's octet offset of each character of its wide text."))

(setf (documentation 'make-decoder 'function) "Return a decoder with empty buffers; they grow on first use.")

(sb-ext:defglobal **spare-decoders**
    (tuatara.runtime:make-spares (lambda () (make-decoder))
                                 :keep-p (lambda (decoder) (<= (length (decoder-octets decoder)) (* 256 1024))))
  "Decoders not in use, kept so that the pieces of a regex search on several
cores reuse their buffers instead of making new ones; one a long match grew
past 256 KB is let go.")

(defmacro with-decoder ((var) &body body)
  "Run BODY with VAR bound to a decoder taken from the spares and given back after."
  `(tuatara.runtime:with-spare (,var **spare-decoders**) ,@body))

(defun decode-window (decoder rope from to)
  "Decode ROPE's octets from FROM below TO into DECODER's buffers. Returns the
string, the number of characters in it (the string may be longer), and the
table from character index to octet offset from FROM, or NIL when every octet
is ASCII and the offsets equal the indices."
  (declare (type decoder decoder) (type fixnum from to) (optimize speed (safety 1)))
  (let ((n (- to from)))
    (declare (type fixnum n))
    (when (< (length (decoder-octets decoder)) n)
      (setf (decoder-octets decoder) (tuatara.text:make-octets n)))
    (let ((octets (decoder-octets decoder)))
      (tuatara.text:rope-copy-into rope from to octets)
      (if (loop for i of-type fixnum from 0 below n always (< (aref octets i) #x80))
          (progn
            (when (< (length (decoder-base decoder)) n)
              (setf (decoder-base decoder) (make-string n :element-type 'base-char)))
            (let ((string (decoder-base decoder)))
              (loop for i of-type fixnum from 0 below n
                    do (setf (schar string i) (code-char (aref octets i))))
              (values string n nil)))
          (progn
            (when (< (length (decoder-wide decoder)) n)
              (setf (decoder-wide decoder) (make-string n :element-type 'character)
                    (decoder-table decoder) (make-array (1+ n) :element-type '(unsigned-byte 32))))
            (let ((string (decoder-wide decoder)) (table (decoder-table decoder)) (i 0) (k 0))
              (declare (type fixnum i k))
              (loop while (< i n)
                    do (multiple-value-bind (code len) (tuatara.text:octets-decode octets i n)
                         (setf (schar string k) (code-char code) (aref table k) i)
                         (incf k) (incf i len)))
              (setf (aref table k) n)
              (values string k table)))))))

(declaim (inline index-octet))
(defun index-octet (table index)
  "Octet offset of character INDEX through TABLE, or INDEX itself for an ASCII window."
  (if table (aref (the (simple-array (unsigned-byte 32) (*)) table) index) index))

(defun octet-index (table octet count)
  "The first character index whose octet offset is at least OCTET through
TABLE (COUNT characters), or OCTET itself for an ASCII window."
  (declare (type fixnum octet count))
  (if table
      (locally (declare (type (simple-array (unsigned-byte 32) (*)) table))
        (tuatara.runtime:bisect (mid 0 count) (< (aref table mid) octet)))
      octet))

(defun matched-text (texts string start end)
  "What a scan gives FUNCTION for the text a match took, from START below END
of STRING: NIL without TEXTS; the text itself when TEXTS is T; else what
TEXTS, a function of STRING, START and END, makes of it (its letter case,
say), so that nothing need be copied for each of a great many matches."
  (cond ((null texts) nil)
        ((eq texts t) (subseq string start end))
        (t (funcall texts string start end))))

(defun matched-groups (texts string group-starts group-ends)
  "The texts of a match's groups, as a vector (NIL for a group that took no
part), when TEXTS is T and the pattern has groups; NIL otherwise."
  (and (eq texts t) (plusp (length group-starts))
       (map 'simple-vector (lambda (gs ge) (and gs (subseq string gs ge))) group-starts group-ends)))

(defun map-slice-matches (function rope scanner start end &key decoder texts)
  "Call FUNCTION with (MATCH-START MATCH-END MATCHED GROUPS), byte offsets, for
each match of SCANNER in ROPE starting at or after START and ending by END, a
slice of a line: the text before START, as much of it as the pattern looks back
over, is its context (\\A matches at the text's start alone, as in any other
search), none after END is seen, empty matches are reported, at END too. MATCHED
and GROUPS only with TEXTS, as MAP-REGEX-MATCHES gives them. Made for many short
slices, a rectangle's rows: it decodes no more than the slice and its context.
Stops as soon as FUNCTION returns true and returns that value; else returns NIL.
DECODER, when given, holds the text decoded; else a spare one does
\(WITH-DECODER)."
  (declare (type fixnum start end) (type function function))
  (unless decoder
    (return-from map-slice-matches
      (with-decoder (spare) (map-slice-matches function rope scanner start end :decoder spare :texts texts))))
  (let* ((traits (gethash scanner **regex-traits**))
         (low (tuatara.text:rope-char-start
               rope (max 0 (- start (if traits (regex-traits-context traits) +regex-context+))))))
    (declare (type fixnum low))
    (multiple-value-bind (string count table) (decode-window decoder rope low end)
      (let ((from (octet-index table (- start low) count))
            (scanner (scanner-for-rope scanner rope)))
        (declare (type fixnum from))
        (loop
          (when (> from count) (return nil))
          (multiple-value-bind (ms me group-starts group-ends)
              (tuatara.runtime:stoppable (cl-ppcre:scan scanner string :start from :end count :real-start-pos 0))
            (unless ms (return nil))
            (let* ((bs (+ low (index-octet table ms)))
                   (be (+ low (index-octet table me)))
                   (result (funcall function bs be
                                    (matched-text texts string ms me)
                                    (matched-groups texts string group-starts group-ends))))
              (when result (return result))
              (setf from (if (= ms me) (1+ ms) me)))))))))

(defun scanner-for-rope (scanner rope &optional (traits (gethash scanner **regex-traits**)))
  "The scanner to match SCANNER's pattern with in ROPE: where ROPE holds no
carriage return, its lines ending at newlines alone, the pattern as written
\(REGEX-TRAITS-PLAIN), which matches the same there and quicker; else SCANNER.
O(1)."
  (let ((plain (and traits (regex-traits-plain traits))))
    (if (and plain (not (tuatara.text:rope-holds-return-p rope))) plain scanner)))

(defun regex-within-line-p (scanner)
  "True when every match of SCANNER, made by COMPILE-REGEX, surely lies within
one line, its lookaheads too (REGEX-TRAITS). O(1)."
  (let ((traits (gethash scanner **regex-traits**)))
    (and traits (regex-traits-line-bound traits) t)))

(defvar *regex-reach-most* nil
  "The most octets a scan looks past the stretch a match starts in, however far
its pattern reaches (REGEX-REACH), or NIL for no other bound than the pattern's:
a look that must end in a moment, as one for each frame drawn, sets it, and may
then miss or cut short a match longer than that.")

(defun scan-reach (traits)
  "How far, in octets, a scan now looks past the stretch a match starts in, TRAITS
its pattern's REGEX-TRAITS, or NIL for one with none: the pattern's reach, at most
*REGEX-REACH-MOST*. O(1)."
  (let ((reach (if traits (regex-traits-reach traits) +regex-overlap+)))
    (if *regex-reach-most* (min reach *regex-reach-most*) reach)))

(defun regex-reach (scanner)
  "How far, in octets, a scan for SCANNER (made by COMPILE-REGEX) looks past
the stretch a match starts in (REGEX-TRAITS): +REGEX-OVERLAP+ or as far as its shortest match may
run when that is further, or for one compiled thoroughly as far as its longest match may run, up to
*REGEX-LONGEST-MATCH*. A look at a few rows costs time in step with it. O(1)."
  (let ((traits (gethash scanner **regex-traits**)))
    (if traits (regex-traits-reach traits) +regex-overlap+)))

(defun regex-looks-far-p (scanner)
  "True when a lookahead of SCANNER, made by COMPILE-REGEX, may look over any
number of lines (REGEX-TRAITS), so that a search reads the same text over and
over. O(1)."
  (let ((traits (gethash scanner **regex-traits**)))
    (and traits (regex-traits-far traits) t)))

(defun regex-thorough-p (scanner)
  "True when SCANNER was made by COMPILE-REGEX to find every match of up to
*REGEX-LONGEST-MATCH* octets whole (*REGEX-THOROUGH*). O(1)."
  (let ((traits (gethash scanner **regex-traits**)))
    (and traits (regex-traits-thorough traits) t)))

(defun regex-line-alone-p (scanner)
  "True when no match of SCANNER, made by COMPILE-REGEX, depends on anything
outside the line it lies on (REGEX-TRAITS, LINE-ALONE-P): texts put one
after another, a line end between them, are then searched as one. O(1)."
  (let ((traits (gethash scanner **regex-traits**)))
    (and traits (regex-traits-alone traits) t)))

(defun needle-line (octets filled needle fold from &optional variants)
  "The line of the first occurrence of NEEDLE (folded when FOLD), or of one of
VARIANTS (FOLD-VARIANTS) when that comes first, in the first FILLED octets of
OCTETS at or after FROM, as two offsets. They are where it starts, FROM at the
earliest, and where it ends, after the octet that ends it
\(TUATARA.TEXT:LINE-END-OCTET-P; a carriage return as the last octet filled
taken for one a newline may follow) or at FILLED. NIL when NEEDLE is not
there."
  (declare (type tuatara.text:octets octets needle) (type fixnum filled from) (optimize speed))
  (let* ((found (scan-chunk octets needle fold from filled filled))
         (at (or (and variants (variant-position octets variants from (or found filled) filled)) found)))
    (when at
      (let ((before (tuatara.text:octets-line-end-position-backward octets from at filled))
            (after (tuatara.text:octets-line-end-position octets at filled nil)))
        (values (if before (1+ (the fixnum before)) from)
                (if after (1+ (the fixnum after)) filled))))))

(defun line-start-within (rope position floor)
  "Where the line holding POSITION of ROPE starts, or FLOOR when that is
later. Complexity: O(log n + POSITION - FLOOR)."
  (let ((newline (tuatara.text:rope-find-line-end-backward rope :start floor :end position)))
    (if newline (1+ newline) floor)))

(defconstant +halt-stride+ (* 16 +search-chunk+)
  "Octets a scan looks through for the text every match of its pattern holds
before it asks again whether to give way (MAP-REGEX-MATCHES): a megabyte, a
millisecond or two, so that a text without it holds nothing up.")

(defun fixed-place-span (traits)
  "The octets read past each stretch for what every match of a pattern holds
\(TRAITS, a REGEX-TRAITS) to be seen whole across its edge (FIXED-PLACE): its
needle's or shape's length, at least 4 when a letter's other case is looked
for too; 0 when it holds neither."
  (let ((needle (regex-traits-needle traits)) (shape (regex-traits-shape traits)))
    (cond ((not (or needle shape)) 0)
          ((regex-traits-variants traits) (max (length (or needle shape)) 4))
          (t (length (or needle shape))))))

(defun regex-fixed-place-finder (scanner)
  "A function of a rope, START, END and HALT giving the first place starting
in [START, END) of the rope where what every match of SCANNER, a compiled
regular expression, holds stands (FIXED-PLACE), or NIL when none does or HALT,
a function or NIL, answers true; HALT is asked after each megabyte looked
through. NIL in place of the function when the pattern holds nothing fixed.
The function keeps one chunk for all its calls, so it makes no garbage once
made; call it from one thread. Complexity: O(END - START) for each call."
  (let ((traits (gethash scanner **regex-traits**)))
    (when (and traits (or (regex-traits-needle traits) (regex-traits-shape traits)))
      (let* ((span (fixed-place-span traits))
             (chunk (tuatara.text:make-octets (+ +search-chunk+ span))))
        (lambda (rope start end halt)
          (declare (type fixnum start end))
          (loop for from of-type fixnum = start then below
                for below of-type fixnum = (min end (+ from +halt-stride+))
                while (< from end)
                do (let ((at (fixed-place rope traits from below chunk span)))
                     (cond (at (return at))
                           ((and halt (funcall halt)) (return nil))))))))))

(defun fixed-place (rope traits start end chunk span)
  "The first place starting in [START, END) of ROPE where what every match of
a pattern holds stands, its needle or else its shape (TRAITS, a
REGEX-TRAITS), read through CHUNK with SPAN octets past each stretch read; or
where a character stands that a letter of the pattern is one with when case
is ignored (REGEX-TRAITS-VARIANTS), which a match may hold in the letter's
place, when that comes first, a second value true then. NIL when neither
stands there."
  (let ((needle (regex-traits-needle traits)) (shape (regex-traits-shape traits))
        (variants (regex-traits-variants traits)) (variant-hit nil))
    (values (cond (variants
                   (flet ((look (filled below)
                            (let* ((at (if needle
                                           (scan-chunk chunk needle (regex-traits-fold traits) 0 below filled)
                                           (scan-shape-chunk chunk shape 0 below filled)))
                                   (other (variant-position chunk variants 0 (or at below) filled)))
                              (setf variant-hit (and other t))
                              (or other at))))
                     (declare (dynamic-extent #'look))
                     (scan-chunks-forward rope start end chunk span #'look)))
                  (needle (scan-range-forward rope needle (regex-traits-fold traits) start end chunk))
                  (t (scan-shape-forward rope shape start end chunk)))
            variant-hit)))

(defvar *scan-cut-short* nil
  "When a cons, a scan sets its car true (MAP-REGEX-MATCHES) where a match may
be longer than it looked for one: a try came to the end of the longest window
\(*REGEX-LONGEST-MATCH*) while the pattern could go on. What the scan found may
not be all there is then. The car is :GIVEN-UP where part of the text was left
\(*LOOK-MOST*). The cdr turns T once the pattern was found to read on for
long, which is then said (*LONG-LOOK-HOOK*), or not when the cdr was :QUIET, as
whoever waits for the scan looks at it. The work done on several threads for a
scan shares the cons.")

(defvar *looks-bounded* nil
  "True while the lookaheads of any pattern read no more than *LOOK-MOST* in one
scan, those of a pattern compiled thoroughly too: for a count shown beside a
question, which nothing is done by. The work done on several threads for it
shares it.")

(defun cut-short-task (task)
  "TASK, a function run on another thread for the work here, made to note in
the same place as this thread whether a scan is cut short (*SCAN-CUT-SHORT*),
its lookaheads reading as much as here (*LOOKS-BOUNDED*)."
  (let ((cell *scan-cut-short*) (bounded *looks-bounded*))
    (if (or cell bounded)
        (lambda () (let ((*scan-cut-short* cell) (*looks-bounded* bounded)) (funcall task)))
        task)))

(pushnew 'cut-short-task tuatara.runtime:*task-wrappers*)

(defun note-cut-short (&optional (how t))
  "Note that the scan under way may miss a match (*SCAN-CUT-SHORT*): HOW is
:GIVEN-UP when it left part of the text."
  (when *scan-cut-short* (setf (car *scan-cut-short*) how)))

(defparameter *look-most* (* 512 1024 1024)
  "How many characters the lookaheads of a pattern that may look over any
number of lines read in one call of MAP-REGEX-MATCHES before that is too many or
is said. Each place such a pattern may start at reads as far as its lookahead
looks, so that all of them cost up to the square of the text. Past this a quick
search, and a count beside a question (*LOOKS-BOUNDED*), give up the rest of the
call's text and note it (*SCAN-CUT-SHORT*). A pattern compiled thoroughly reads
on until it is done or stopped, and that is said once (*LONG-LOOK-HOOK*). It is
counted in characters, not in seconds, so that the same text gives the same
answer on any machine.")

(defparameter *look-at-once* (* 16 1024 1024)
  "How many characters the lookaheads of a pattern read in one call of
MAP-REGEX-MATCHES before work given seconds, as on the editor's thread, is taken
for slow (TUATARA.RUNTIME:LEAVE-AS-SLOW), to go on in the background: about a
fifth of a second of reading, however short each try is.")

(defvar *long-look-hook* nil
  "A function of no arguments called, on whichever thread it is, the first time
the lookaheads of a pattern have read *LOOK-MOST* characters in one call for a
search that lets them read on, once for all that shares *SCAN-CUT-SHORT*; or
NIL. It says so to the person waiting.")

(defun note-long-look ()
  "Note that the pattern reads on for long, and have it said (*LONG-LOOK-HOOK*),
unless it was for the scan under way, whoever waits for it says so
\(*SCAN-CUT-SHORT*), or none notes what it misses."
  (let ((cell *scan-cut-short*))
    (when (and cell (not (eq t (cdr cell))))
      ;; not left half-way by the work being stopped meanwhile
      (sb-sys:without-interrupts
        (let ((quiet (shiftf (cdr cell) t)))
          (when (and *long-look-hook* (not quiet)) (funcall *long-look-hook*)))))))

(defun reading-for (traits)
  "The LOOK-READING of one call for the pattern of TRAITS, a REGEX-TRAITS: past
*LOOK-AT-ONCE* work given seconds is left as slow, and past *LOOK-MOST* the
reading ends, unless the pattern was compiled thoroughly and nothing bounds it
here (*LOOKS-BOUNDED*): it then goes on without end, which is said."
  (let* ((most *look-most*) (first (min most *look-at-once*)) (began t))
    (make-look-reading first
                       (lambda (reading)
                         (when (shiftf began nil)
                           (tuatara.runtime:leave-as-slow)
                           (incf (look-reading-left reading) (- most first)))
                         (when (and (minusp (look-reading-left reading))
                                    (regex-traits-thorough traits) (not *looks-bounded*))
                           (setf (look-reading-left reading) most-positive-fixnum)
                           (note-long-look))))))

(defun note-passed-over (rope traits from to)
  "Note that the scan under way may miss a match (*SCAN-CUT-SHORT*) that starts
before FROM of ROPE, where it is not tried, and goes on to TO: when the pattern
of TRAITS, a REGEX-TRAITS, may take all the text between, its line ends too. The
text is read a piece at a time, no further than to what the pattern cannot take.
Complexity: O(TO - FROM)."
  (declare (type fixnum from to))
  (when (and *scan-cut-short* (not (car *scan-cut-short*)) traits (regex-traits-touching traits))
    (let ((taken (regex-traits-taken traits)) (line-ends (regex-traits-line-ends traits)) (passed 0))
      (declare (type fixnum passed))
      (when (or (and (null taken) (null line-ends))
                (loop with chunk = (tuatara.text:make-octets 4096)
                      for at of-type fixnum = from then (+ at 4096)
                      while (< at to)
                      always (let ((filled (tuatara.text:rope-copy-into rope at (min to (+ at 4096)) chunk)))
                               (loop for i of-type fixnum below filled
                                     for octet = (aref chunk i)
                                     do (when (= octet 10) (incf passed))
                                     always (and (or (null line-ends) (<= passed (the fixnum line-ends)))
                                                 (or (null taken) (>= octet 128)
                                                     (= 1 (sbit (the simple-bit-vector taken) octet))))))))
        (note-cut-short)))))

(defun cut-tail (string start end traits)
  "The first place of STRING from START below END from which a match of the
pattern of TRAITS, a REGEX-TRAITS, may go on to END: what lies between is text
the pattern may take (TAKEN-TAIL), with no more line ends than it may.
Complexity: O(END - START)."
  (declare (type fixnum start end) (type string string))
  (let ((tail (taken-tail string start end (regex-traits-taken traits)))
        (line-ends (regex-traits-line-ends traits)))
    (declare (type fixnum tail))
    (when line-ends
      (loop repeat (1+ (the fixnum line-ends))
            for at of-type (or null fixnum) = (position #\Newline string :start tail :end end :from-end t)
              then (position #\Newline string :start tail :end at :from-end t)
            while at
            finally (when at (setf tail (1+ at)))))
    tail))

(defun window-touched-p (traits string from below end window cut)
  "True when some way of matching the pattern of TRAITS, a REGEX-TRAITS, from a
start in STRING, a window of a text decoded, from FROM below BELOW, comes to END,
where the window is cut short of the text, so that a match longer than the
window may be there; true too when that cannot be told, the pattern too deep or
too large.
WINDOW and CUT as WINDOW-SCAN takes them. Costs one more try of the pattern."
  (tuatara.runtime:stoppable
    (let ((*window-open* nil) (*window-rope* window) (*window-cut* cut) (*window-reached* nil)
          (*window-cut-met* nil) (*window-cut-touched* nil) (*window-cut-gave-up* nil) (*look-reading* nil)
          (*touching-below* below))
      (handler-case (catch 'touching
                      (let ((scanner (funcall (the function (regex-traits-touching traits)))))
                        (if scanner
                            (cl-ppcre:scan scanner string :start from :end end :real-start-pos 0)
                            (setf *window-cut-touched* t))))
        (storage-condition () (setf *window-cut-touched* t)))
      *window-cut-touched*)))

(defun fixed-place-end (rope traits start end bound reach variants)
  "Below where in ROPE the fixed text or shape of TRAITS, a REGEX-TRAITS, may
start and still lie within a match starting from START below END: past END by
the pattern's REACH, but not past BOUND, or for matches within a line to the end
of the line holding END - 1. END itself for a text matches begin with, unless a
character standing in for a letter, one of VARIANTS, may come after where a
match starts."
  (declare (type fixnum start end bound reach))
  (cond ((or (>= start end) (and (regex-traits-prefix traits) (not variants))) end)
        ((regex-traits-line-bound traits)
         (let ((cap (min bound (+ end *regex-longest-match*))))
           (or (tuatara.text:rope-find-line-end rope :start (max start (1- end)) :end cap) cap)))
        (t (min bound (+ end reach)))))

(defun skip-chunk (decoder size)
  "The octets DECODER keeps for looking through a text for what every match
holds, SIZE of them at the least."
  (when (< (length (decoder-skip decoder)) size)
    (setf (decoder-skip decoder) (tuatara.text:make-octets size)))
  (decoder-skip decoder))

(defun map-regex-matches (function rope scanner start end &key bound decoder halt (texts t) empty (floor 0))
  "Call FUNCTION with (MATCH-START MATCH-END MATCHED-STRING GROUPS), byte
offsets, the text matched and a vector of the groups' texts (NIL for a group
that took no part; NIL instead of the vector for a pattern without groups).
Both are NIL when TEXTS is NIL, which spares copying them. With TEXTS a
function, it is what it makes of the text and no groups: MATCHED-TEXT. It is
called for each non-empty, non-overlapping match of SCANNER in ROPE that
starts at or after START and before END, in order. With EMPTY, each empty
match too (^ at every line start, for one). The pattern sees no text past
BOUND (the text end by default), so every match ends by then, and none before
FLOOR (the text's start by default), which \\A and a lookbehind take for the
start of the text: a text standing among others in ROPE is searched as it
would be alone. Stops as soon as FUNCTION returns true and returns that value;
else returns NIL. HALT, when given, is asked before each window, and every
+HALT-STRIDE+ octets looked through for the text every match holds, and gives
up the scan (returning NIL) when it answers true.
For a scanner from COMPILE-REGEX (see REGEX-TRAITS), stretches without the
text every match holds, or the shape (REQUIRED-SHAPE), are skipped at literal
speed. A pattern whose matches lie within a line gets windows that end after a
line and are looked for from the start of the line its fixed text is on. Its
matches are so found whole and from where they begin on lines up to
*REGEX-LONGEST-MATCH* octets. When the fixed text does not begin them, only
the lines holding it are tried. \\z and \\Z match at the end of the text the
pattern sees, wherever they stand in the pattern, and never at a window's end
\(*WINDOW-CUT*); a pattern every match of which ends there is looked for at
the end only. $, \\b and \\B at a window's end read the text after it, and a
lookahead whose body meets that end has the window grow, up to
*REGEX-LONGEST-MATCH*, and past that gives that way of matching up
\(WINDOW-CUT-TREE): no match is found that the whole text does not have,
though one that needs a larger window to be decided may be missed, as one cut
short is; what a quick search reads for such lookaheads is bounded
\(*LOOK-MOST*). The scanners doing so are tried on the last stretch of the window
that holds only what the pattern may take (REGEX-TRAITS-GUARDED, TAKEN-TAIL),
the pattern's own scanners before it.
Otherwise a match needing text more than the pattern's reach (REGEX-TRAITS:
+REGEX-OVERLAP+ octets, a thorough scanner's *REGEX-LONGEST-MATCH*) past the
stretch it starts in may be cut short or missed. So may one whose fixed text
lies further than that from its start.
Where a match may be missed or cut short so, *SCAN-CUT-SHORT* is told.
DECODER, when given, holds the text decoded; else a spare one does
\(WITH-DECODER), so that a search piece after piece on several cores makes no
new buffers."
  (declare (type fixnum start end floor) (type function function))
  (unless decoder
    (return-from map-regex-matches
      (with-decoder (spare)
        (map-regex-matches function rope scanner start end
                           :bound bound :decoder spare :halt halt :texts texts :empty empty :floor floor))))
  (let* ((total (tuatara.text:rope-octet-length rope))
         (bound (if bound (tuatara.text:rope-char-start rope (min bound total)) total))
         (end (min end bound))
         (pos (character-start-from rope (min start total)))
         (last-end -1)
         ;; below here no match begins, for want of room (PLACE-WITH-ROOM)
         (roomless 0)
         (traits (gethash scanner **regex-traits**))
         (scanner (scanner-for-rope scanner rope traits))
         ;; for a window that is all ASCII, where no letter is written another way
         (narrow (let ((pair (and traits (regex-traits-narrow traits))))
                   (and pair (or (and (not (tuatara.text:rope-holds-return-p rope)) (cdr pair)) (car pair)))))
         (needle (and traits (regex-traits-needle traits)))
         (shape (and traits (regex-traits-shape traits)))
         ;; a character a letter of the pattern is one with when case is ignored may stand in a
         ;; match in place of that letter: where one stands is looked at too
         (variants (and traits (or needle shape) (regex-traits-variants traits)))
         (variant-hit nil) (q nil)
         (needle-length (cond (needle (length needle)) (shape (length shape)) (t 0)))
         ;; the octets read past a chunk, for what is looked for to be seen whole
         (span (if traits (fixed-place-span traits) 0))
         (prefix-p (and traits (regex-traits-prefix traits)))
         (line-bound (and traits (regex-traits-line-bound traits)))
         (end-anchored (and traits (regex-traits-end-anchored traits)))
         ;; each match lies within a line holding NEEDLE: only those lines are tried
         (lines (and needle line-bound (not prefix-p) (plusp (length needle))))
         (overlap (scan-reach traits))
         (context (if traits (regex-traits-context traits) +regex-context+))
         ;; the window a filter may read the rope around (*WINDOW-ROPE*): one list, set for each window
         (window (list rope 0 0 bound))
         ;; for a pattern with lookaheads, the scanner guarding them at a window's cut, and what it takes
         (guarded (let ((pair (and traits (regex-traits-guarded traits))))
                    (and pair
                         (if (and (cdr pair) (not (tuatara.text:rope-holds-return-p rope))) (cdr pair) (car pair)))))
         (far (and traits (regex-traits-far traits)))
         (reading (and guarded (reading-for traits)))
         (taken (and traits (regex-traits-taken traits)))
         (room (and traits (regex-traits-room traits)))
         ;; whether to note where a match may be longer than it is looked for (*SCAN-CUT-SHORT*)
         (noting (and *scan-cut-short* (not (car *scan-cut-short*)) traits (regex-traits-touching traits)))
         (chunk (and (or needle shape) (skip-chunk decoder (+ +search-chunk+ span))))
         (scan-end (if (or needle shape) (fixed-place-end rope traits pos end bound overlap variants) end)))
    (declare (type fixnum total bound end pos last-end roomless overlap context scan-end))
    (when end-anchored
      ;; \z and \Z match only at the end: look there alone, in one window reaching BOUND
      (let ((near (tuatara.text:rope-char-start rope (max 0 (- bound *regex-longest-match*)))))
        (when (> near pos)
          (when noting (note-passed-over rope traits near bound))
          (setf pos near))))
    (loop while (< pos end)
          do (when (and halt (funcall halt)) (return))
             (let ((range (if end-anchored (max 1 (- end pos)) (max +search-chunk+ overlap))))
               (when (or needle shape)
                 ;; every match holds NEEDLE, or SHAPE: find its next occurrence at literal speed and
                 ;; start there when matches begin with it; else at the start of its line
                 ;; when matches lie within a line, or where a match of the pattern's reach
                 ;; could contain it. After a long jump the occurrences are sparse: only
                 ;; the starts up to this one are worth the regex, the next jump finds the
                 ;; next occurrence.
                 ;; a stride at a time when there is a HALT to ask: the fixed text may stand nowhere
                 (loop with from fixnum = pos
                       do (let ((to (if halt (min scan-end (+ from +halt-stride+)) scan-end)))
                            (multiple-value-setq (q variant-hit) (fixed-place rope traits from to chunk span))
                            (when (or q (>= to scan-end)) (return))
                            (when (funcall halt) (return-from map-regex-matches nil))
                            (setf from to)))
                 (unless q
                   ;; what a match starting before END holds may lie further on than was looked
                   (when (and noting (or variants (not prefix-p)) (< end scan-end bound))
                     (note-passed-over rope traits end scan-end))
                   (return))
                 (let ((to (cond ((and prefix-p (not variant-hit)) q)
                                 (line-bound (line-start-within rope q (max pos (- q *regex-longest-match*))))
                                 (t (tuatara.text:rope-char-start rope (max 0 (- (+ q needle-length) overlap)))))))
                   (when (and noting (> to pos) (or variant-hit (not prefix-p))
                              (not (and line-bound (tuatara.text:rope-line-start-p rope to))))
                     (note-passed-over rope traits to q))
                   (if shape
                       ;; a shape is found as fast as the window is made: try the pattern
                       ;; only from where it can start up to this place of the shape; one with a
                       ;; long shortest match holds the shape at each place of a run, taken together
                       (setf pos (max pos to) range (max (if room overlap 1) (- (1+ q) pos)))
                       (progn (when (> to (+ pos overlap)) (setf range (max overlap (- (1+ q) to))))
                              (setf pos (max pos to)))))
                 (when (>= pos end) (return)))
             (let* ((context-start (tuatara.text:rope-char-start rope (max floor (- pos context))))
                    (limit (let ((l (tuatara.text:rope-char-start rope (min end (+ pos range)))))
                             (if (> l pos) l (min bound (tuatara.text:rope-next-boundary rope pos)))))
                    (reach (cond (end-anchored bound)
                                 ;; every match lies within a line: the window ends after the
                                 ;; line holding the last start it answers for, and is exact
                                 (line-bound
                                  (let* ((cap (min bound (+ limit *regex-longest-match*)))
                                         (newline (tuatara.text:rope-find-line-end rope :start (max pos (1- limit))
                                                                                        :end cap)))
                                    (if newline (1+ newline) cap)))
                                 (t (+ limit overlap))))
                    ;; a match reported from the range before may run into this one
                    (resume (max pos last-end)))
               (declare (type fixnum context-start limit reach resume))
               (loop ; once per window size: a match reaching the window's end grows the window
                 (let ((window-end (tuatara.text:rope-char-start rope (min bound reach))))
                   (multiple-value-bind (string count table) (decode-window decoder rope context-start window-end)
                     (let ((from (octet-index table (- resume context-start) count))
                           (window (progn (setf (second window) context-start (third window) window-end)
                                          window))
                           ;; where the last stretch of what the pattern takes begins before TAIL-END, found
                           ;; once for each end the pattern is tried up to
                           (tail-end -1) (tail-at 0)
                           ;; from where a match may go on past the window, when it is cut short and that is noted
                           (cut-from (and noting (not (car *scan-cut-short*)) (< window-end bound)
                                          (not (and line-bound (tuatara.text:rope-line-start-p rope window-end)))
                                          -1))
                           (growing (and (< window-end bound) (< (- window-end context-start) *regex-longest-match*))))
                       (declare (type fixnum from tail-end tail-at) (type (or null fixnum) cut-from))
                       (when (loop
                               (when (> from count) (return t))
                               (let ((try-end count) (tail 0))
                                 (declare (type fixnum try-end tail))
                                 (when lines
                                   ;; the pattern is tried on the next line holding its text alone
                                   (multiple-value-bind (line-start line-end)
                                       (needle-line (decoder-octets decoder) (- window-end context-start) needle
                                                    (regex-traits-fold traits) (index-octet table from) variants)
                                     (unless line-start (return t))
                                     (setf from (max from (octet-index table line-start count))
                                           try-end (octet-index table line-end count))))
                                 (when (and room (< from try-end))
                                   (setf from (place-with-room string from try-end traits (< window-end bound))
                                         roomless (+ context-start (index-octet table from))))
                                 ;; from where what the pattern takes may reach a cut at TRY-END
                                 (setf tail (cond ((not (and guarded (or far (< try-end count) (< window-end bound))))
                                                   try-end)
                                                  ((= tail-end try-end) (max from tail-at))
                                                  (t (setf tail-end try-end
                                                           tail-at (taken-tail string from try-end taken)))))
                                 (macrolet ((try (scanner start &optional guarded)
                                              `(window-scan ,scanner string ,start try-end window
                                                            (and (= try-end count) (< window-end bound))
                                                            (and (or (< try-end count) (< window-end bound))
                                                                 (+ context-start (index-octet table try-end)))
                                                            ,guarded)))
                                   (when guarded (setf (look-reading-grows reading) (and growing (= try-end count))))
                                   (multiple-value-bind (ms me group-starts group-ends reached cut-met)
                                       (if (and (<= tail from) (< tail try-end))
                                           (values nil)
                                           (try (if (and narrow (null table)) narrow scanner) from))
                                     (when (and (< tail try-end) (or (null ms) (>= ms tail)))
                                       ;; the last stretch, through which a lookahead may meet the cut: tried
                                       ;; with the lookaheads guarded there
                                       (multiple-value-setq (ms me group-starts group-ends reached cut-met)
                                         (try guarded (max from tail) reading)))
                                     (when (and guarded (minusp (look-reading-left reading)))
                                       (note-cut-short :given-up)
                                       (return-from map-regex-matches nil))
                                     (when (and cut-met growing (= try-end count))
                                       ;; a lookahead met the window's end and could not be decided: look again
                                       ;; in a larger one
                                       (setf resume (+ context-start (index-octet table from))
                                             reach (+ window-end (- window-end context-start)))
                                       (return nil))
                                     (when (and cut-from (= try-end count)
                                                (not (and ms growing (= me count) (> me ms))))
                                       (when (minusp cut-from) (setf cut-from (cut-tail string from count traits)))
                                       (let ((low (max from cut-from))
                                             (below (octet-index table (- limit context-start) count)))
                                         (when (and (< low below) (or (null ms) (>= ms low))
                                                    (window-touched-p traits string low below count window window-end))
                                           (note-cut-short)
                                           (setf cut-from nil))))
                                     (cond
                                       ((and cut-met ms (nth-value 5 (try guarded ms reading)))
                                        ;; the window grows no more, and the match was found by giving a
                                        ;; lookahead up: another way of matching than the text's, so none
                                        (setf from (1+ ms)))
                                       ((null ms)
                                        (if (= try-end count)
                                            (return t)
                                            (setf from try-end)))
                                       (t
                                        (let ((bs (+ context-start (index-octet table ms))))
                                          (when (>= bs limit) (return t))
                                          (when (and reached (= me count) (> me ms))
                                            ;; a filter read the match on past the window: it ends there
                                            (let* ((whole (and texts
                                                               (tuatara.text:octets-string
                                                                (tuatara.text:rope-octets rope :start bs :end reached)
                                                                :base t)))
                                                   (result (funcall function bs reached
                                                                    (and whole
                                                                         (matched-text texts whole 0 (length whole)))
                                                                    (matched-groups texts string
                                                                                    group-starts group-ends))))
                                              (when result (return-from map-regex-matches result))
                                              (setf last-end reached)
                                              (return t)))
                                          (when (and growing (= me count))
                                            ;; the match may go on past the window: look again in a larger one
                                            (setf resume (+ context-start (index-octet table from))
                                                  reach (+ window-end (- window-end context-start)))
                                            (return nil))
                                          (if (= ms me)
                                              (progn ; an empty match: reported when asked for, then look further on
                                                (when empty
                                                  (let ((result (funcall function bs bs
                                                                         (matched-text texts "" 0 0) nil)))
                                                    (when result (return-from map-regex-matches result))))
                                                (setf from (1+ ms)))
                                              (let* ((be (+ context-start (index-octet table me)))
                                                     (result (funcall function bs be
                                                                      (matched-text texts string ms me)
                                                                      (matched-groups texts string
                                                                                      group-starts group-ends))))
                                                (when result (return-from map-regex-matches result))
                                                (setf last-end be from me))))))))))
                         (return))))))
               (setf pos (max limit last-end roomless)))))
    nil))

(defun window-scan (scanner string start end window open cut guarded)
  "SCANNER tried on STRING, a window of a text decoded, from START below END,
as cl-ppcre:scan tries it: the start and end of the match, the starts and ends
of its groups, where a filter read it on to past the window
\(*WINDOW-REACHED*), and, when GUARDED, whether a lookahead met the cut
\(*WINDOW-CUT-MET*). WINDOW is the list *WINDOW-ROPE* is bound to, OPEN
whether the match may go on past END (*WINDOW-OPEN*), CUT the octet of the
text END stands at when the window is cut short of what the pattern may see
\(*WINDOW-CUT*), else NIL. GUARDED is NIL, or the LOOK-READING of the call.
It can be stopped (TUATARA.RUNTIME:STOPPABLE)."
  (tuatara.runtime:stoppable
    (let ((*window-open* open) (*window-rope* window) (*window-cut* cut) (*window-reached* nil))
      (flet ((scan ()
               (multiple-value-bind (ms me group-starts group-ends)
                   (cl-ppcre:scan scanner string :start start :end end :real-start-pos 0)
                 (values ms me group-starts group-ends *window-reached* (and guarded *window-cut-met*)))))
        (if guarded
            (let ((*window-cut-met* nil) (*window-cut-touched* nil) (*window-cut-gave-up* nil)
                  (*look-reading* guarded))
              ;; left for a larger window, or when the lookaheads have read all they may
              (block tried
                (catch 'undecided (return-from tried (scan)))
                (values nil nil nil nil nil *window-cut-met*)))
            (scan))))))

(defun place-with-room (string start end traits open)
  "The first place of STRING from START where a match of the pattern of TRAITS, a
REGEX-TRAITS, has room before END: as many characters in a row that it may take
as its shortest match holds (ROOM), or as many as there are up to END when OPEN,
the text going on there. END when there is none. Complexity: O(END - START)."
  (declare (type fixnum start end) (type string string))
  (let ((taken (regex-traits-taken traits)) (room (regex-traits-room traits)) (from start))
    (declare (type fixnum room from))
    (loop
      (let ((stop (if taken
                      (loop for at of-type fixnum from from below (min end (+ from room))
                            for code = (char-code (char string at))
                            unless (or (>= code 128) (= 1 (sbit (the simple-bit-vector taken) code)))
                              return at)
                      nil)))
        (cond (stop (setf from (1+ (the fixnum stop))))
              ((or open (<= (+ from room) end)) (return from))
              (t (return end)))))))

(defun taken-tail (string start end taken)
  "Where the last stretch of STRING below END that holds only characters a
pattern may take begins, START at the earliest: TAKEN is the ASCII ones
\(ASCII-TAKEN), NIL for any; every character past ASCII may be taken.
Complexity: O(the stretch)."
  (declare (type fixnum start end) (type string string))
  (if (null taken)
      start
      (let ((at end))
        (declare (type fixnum at) (type simple-bit-vector taken))
        (loop while (and (> at start)
                         (let ((code (char-code (char string (1- at)))))
                           (or (>= code 128) (= 1 (sbit taken code)))))
              do (decf at))
        at)))

(defun regex-scanner (regex case-fold)
  "REGEX itself when it is already a compiled scanner, else its scanner."
  (if (stringp regex) (compile-regex regex :case-fold case-fold) regex))

(defun first-regex-match (rope scanner start end bound decoder &key halt empty)
  "The first match starting in [START, END) and ending by BOUND as a list
(START END STRING GROUPS), or NIL; HALT and EMPTY as for MAP-REGEX-MATCHES."
  (map-regex-matches (lambda (s e m g) (list s e m g)) rope scanner start end
                     :bound bound :decoder decoder :halt halt :empty empty))

(defun match-chain-start (map rope position floor reach &optional most)
  "Where in ROPE a scan should begin so that the matches it finds from POSITION
on are those one scan from FLOOR finds, not some begun in the middle of others:
before POSITION, or there, never before FLOOR. MAP is a function of (FUNCTION
FROM TO) that calls FUNCTION with the start and end of each match starting in
[FROM, TO), as one scan from FROM finds them, until it answers true. Two scans
that both end a match at one place find the same from there on. So the matches
are looked for from REACH octets back, and again from places within the first
few of them. When all come together before POSITION, a scan from further back
does too. When not, as within a long run that a pattern matches a part at a
time, it is looked at from four times as far back, up to FLOOR or MOST octets.
A second value is NIL when MOST was too little to tell."
  (loop for back = reach then (* 4 back)
        for from = (tuatara.text:rope-char-start rope (max floor (- position back)))
        for ends = (make-array 16 :adjustable t :fill-pointer 0)
        for first = nil
        for few = '()
        for start = from
        do (when (= from floor) (return (values from t)))
           (funcall map
                    (lambda (s e)
                      (unless first (setf first s))
                      ;; those with a place inside to begin at
                      (when (and (< (length few) 4) (> e (tuatara.text:rope-next-boundary rope s)))
                        (push (cons s e) few))
                      (setf start s)
                      (vector-push-extend e ends)
                      nil)
                    from position)
           (when (or (null few)
                     (>= (- first from) reach)
                     (loop for (low . high) in few
                           always (loop for k from 0 to 3
                                        for at = (if (zerop k)
                                                     (tuatara.text:rope-next-boundary rope low)
                                                     (tuatara.text:rope-char-start
                                                      rope (+ low (floor (* k (- high low)) 4))))
                                        always (or (<= at low) (>= at (min high position))
                                                   (chain-joins-p map ends at position)))))
             (return (values start t)))
           (when (and most (>= back most)) (return (values start nil)))))

(defun chain-joins-p (map ends from position)
  "True when the matches MAP finds from FROM (MATCH-CHAIN-START) end where one
of those ending at ENDS, a vector in order, does, before a match starts at
POSITION or after; or when none of either lies over POSITION."
  (let ((i 0) (last from))
    (or (funcall map
                 (lambda (s e)
                   (declare (ignore s))
                   (setf last e)
                   (loop while (and (< i (length ends)) (< (aref ends i) e)) do (incf i))
                   (and (< i (length ends)) (= (aref ends i) e)))
                 from position)
        (and (<= last position) (<= (aref ends (1- (length ends))) position)))))

(defun regex-resync-start (rope scanner position floor &key bound decoder halt empty most)
  "Where a scan should begin so that the matches of SCANNER it finds from
POSITION of ROPE on are those one scan from FLOOR finds, not a match begun in
the middle of another. It is the start of POSITION's line for a pattern whose
matches lie within a line, else as MATCH-CHAIN-START tells from the pattern's
reach (REGEX-TRAITS), with MOST and its second value. BOUND, DECODER, HALT and
EMPTY as for MAP-REGEX-MATCHES."
  (let* ((traits (gethash scanner **regex-traits**))
         (limit (max floor (- position *regex-longest-match*)))
         (line (if (and traits (regex-traits-line-bound traits)) (line-start-within rope position limit) limit)))
    (if (or (> line limit) (= position floor))
        (values line t)
        (match-chain-start (lambda (function from to)
                             (map-regex-matches (lambda (s e m g) (declare (ignore m g)) (funcall function s e))
                                                rope scanner from to :bound bound :decoder decoder :halt halt
                                                                     :empty empty :texts nil))
                           rope position floor (scan-reach traits) most))))

(defun last-regex-match (rope scanner start end bound decoder &key halt (floor start) empty)
  "The last match starting in [START, END) and ending by BOUND as a list
(START END STRING GROUPS), or NIL. Scans +SEARCH-CHUNK+ pieces from END
backward, stopping at the first piece with a match; a piece with one is
scanned again from further back (REGEX-RESYNC-START, never before FLOOR), so
that of a run the pattern matches whole the start of the run is found, as a
forward scan finds it. The pieces are scanned without the texts of their
matches; the text and groups of the one kept are taken after. HALT and EMPTY
as for MAP-REGEX-MATCHES."
  (let ((last -1) (last-end -1))
    (declare (type fixnum last last-end))
    (flet ((keep (s e m g)
             (declare (ignore m g))
             (setf last s last-end e)
             nil))
      (loop for b of-type fixnum = end then a
            for a of-type fixnum = (max start (- b +search-chunk+))
            while (< a b)
            do (map-regex-matches #'keep rope scanner a b
                                  :bound bound :decoder decoder :halt halt :empty empty :texts nil)
               (when (and halt (funcall halt)) (return-from last-regex-match nil))
               (when (>= last a)
                 (let ((from (regex-resync-start rope scanner a floor :bound bound :decoder decoder :halt halt
                                                                      :empty empty)))
                   (when (< from a)
                     (setf last -1)
                     (map-regex-matches (lambda (s e m g) (when (>= s a) (keep s e m g)))
                                        rope scanner from b :bound bound :decoder decoder :halt halt :empty empty
                                                            :texts nil)
                     (when (and halt (funcall halt)) (return-from last-regex-match nil))))
                 (when (>= last a)
                   (return-from last-regex-match
                     (or (first-regex-match rope scanner last (1+ last) bound decoder :empty empty)
                         (list last last-end nil nil)))))
            until (= a start)))))

(defun regex-serial-window ()
  "Octets a regex search scans on the calling thread before going parallel: at
most a mebibyte, since a pattern without fixed text scans at tens of megabytes
a second."
  (min *serial-window* (* 1024 1024)))

(defun regex-search-forward (rope regex &key (start 0) (end (tuatara.text:rope-octet-length rope)) bound
                                              (case-fold (and (stringp regex) (regex-case-fold-p regex)))
                                              (threads (tuatara.runtime:cpu-count)) stop empty)
  "The first match of REGEX (a pattern string or a compiled scanner) in ROPE
that starts at or after START and before END and ends by BOUND (the text end by
default; the pattern sees nothing past it): values match start and end (byte
offsets), the matched string and its groups (as MAP-REGEX-MATCHES); NIL when
none. With EMPTY, an empty match counts too (^ at a line start, for one). A
pattern without upper-case letters ignores case. The first REGEX-SERIAL-WINDOW
octets are scanned on the calling thread, the rest in pieces run in order on
THREADS threads (DIRECTIONAL-SEARCH). STOP, when given, is asked on the calling
thread between windows of the scan, every few milliseconds; when it answers true
the search gives up and returns NIL and :STOPPED."
  (let ((scanner (regex-scanner regex case-fold)))
    (multiple-value-bind (hit stopped)
        (directional-search start (min end (or bound end)) (regex-serial-window)
                            (lambda (from to halt)
                              (with-decoder (decoder)
                                (first-regex-match rope scanner from to bound decoder :halt halt :empty empty)))
                            :stop stop :threads threads)
      (if hit (values-list hit) (values nil stopped)))))

(defun regex-search-backward (rope regex &key (start (tuatara.text:rope-octet-length rope)) (end 0) bound
                                               (case-fold (and (stringp regex) (regex-case-fold-p regex)))
                                               (threads (tuatara.runtime:cpu-count)) stop empty)
  "The last match of REGEX in ROPE that starts before START and at or after END
and ends by BOUND: values as REGEX-SEARCH-FORWARD, EMPTY too; NIL when none.
Matches are found as a forward scan finds them, so of a run that a pattern
matches whole the start of the run is found. Scans back from START a
REGEX-SERIAL-WINDOW on the calling thread, then pieces going back, in parallel;
STOP as for SEARCH-FORWARD."
  (let ((scanner (regex-scanner regex case-fold)))
    (multiple-value-bind (hit stopped)
        (directional-search start end (regex-serial-window)
                            (lambda (from to halt)
                              (with-decoder (decoder)
                                (last-regex-match rope scanner from to bound decoder
                                                  :halt halt :floor end :empty empty)))
                            :backward t :stop stop :threads threads)
      (if hit (values-list hit) (values nil stopped)))))

(defun regex-search-all (rope regex &key (start 0) (end (tuatara.text:rope-octet-length rope)) bound
                                          (case-fold (and (stringp regex) (regex-case-fold-p regex)))
                                          (limit most-positive-fixnum) halt)
  "All non-empty, non-overlapping matches of REGEX in ROPE that start at or
after START and before END and end by BOUND, as a list of (START END STRING
GROUPS) in order (GROUPS as for MAP-REGEX-MATCHES), at most LIMIT of them. It
runs on the calling thread, for a range of the size of a screen; for more,
COLLECT-MATCHES runs in parallel and can be stopped. HALT, when given, is
asked before each window; once it answers true the matches found so far are
returned, and :STOPPED as a second value."
  (let ((scanner (regex-scanner regex case-fold)) (matches '()) (count 0) (halted nil))
    (map-regex-matches (lambda (s e m g)
                         (push (list s e m g) matches)
                         (>= (incf count) limit))
                       rope scanner start end :bound bound :halt (and halt (lambda () (setf halted (funcall halt)))))
    (values (nreverse matches) (and halted :stopped))))

(defun map-literal-matches (function rope string start end &key bound (case-fold (case-fold-p string)) texts halt)
  "Call FUNCTION with (MATCH-START MATCH-END TEXT NIL) for each non-overlapping
occurrence of STRING in ROPE that starts at or after START and before END and
ends by BOUND (the text end by default), in order. TEXT is the text matched
when TEXTS is true, else NIL. Stops and returns FUNCTION's value as soon as it
returns true, or returns NIL when HALT, asked before each chunk, answers true;
else returns NIL. CASE-FOLD ignores case, as for SEARCH-FORWARD: a chunk
holding a character a letter of STRING is one with then (FOLD-VARIANTS, the
long s for s) is searched through the pattern of the text, where a match may
be longer than STRING.
The text is read a chunk at a time into a spare decoder's buffer
\(WITH-DECODER), so that a search piece after piece on several cores makes no
new ones. A match's text is taken from that chunk, and given again as it was
for a match of the same octets as the one before, so that billions of matches
of a few texts make nothing each."
  (declare (type fixnum start end))
  (when (by-pattern-p string case-fold)
    (return-from map-literal-matches
      (map-regex-matches function rope (literal-scanner string case-fold) start end
                         :bound bound :halt halt :texts texts)))
  (with-decoder (decoder)
    (let* ((needle (needle-octets string case-fold)) (n (length needle))
           (total (tuatara.text:rope-octet-length rope))
           (bound (min (or bound total) total))
           (end (min end (1+ (- bound n)))) ; the last start that fits, exclusive
           ;; a letter of STRING written another way (the long s): a chunk holding one goes by the pattern
           (variants (and case-fold (fold-variants string)))
           (scanner (and variants (lazy-literal-scanner string)))
           (span (if variants (* 3 n) n))
           (chunk (progn (when (< (length (decoder-skip decoder)) (+ +search-chunk+ span))
                           (setf (decoder-skip decoder) (tuatara.text:make-octets (+ +search-chunk+ span))))
                         (decoder-skip decoder)))
           (next start)
           ;; the octets last matched and what was given for them: a pattern matches few texts
           (last-octets (and texts (tuatara.text:make-octets n))) (last-text nil) (last-p nil))
      (declare (type fixnum n total end next))
      (flet ((text-at (hit)
               (declare (type fixnum hit))
               (if (and last-p (loop for k of-type fixnum below n
                                     always (= (aref chunk (+ hit k)) (aref last-octets k))))
                   last-text
                   (let ((text (tuatara.text:octets-string chunk :start hit :end (+ hit n))))
                     (replace last-octets chunk :start2 hit :end2 (+ hit n))
                     (setf last-p t last-text (matched-text texts text 0 (length text)))))))
        (when (plusp n)
          (loop for pos of-type fixnum from start below end by +search-chunk+
                do (when (and halt (funcall halt)) (return-from map-literal-matches nil))
                   (let* ((chunk-end (min total (+ pos +search-chunk+ (1- span))))
                          (filled (tuatara.text:rope-copy-into rope pos chunk-end chunk))
                          (below (min filled +search-chunk+ (- end pos)))
                          (i (max 0 (- next pos)))
                          (other-case (cons nil nil)))
                     (declare (type fixnum filled below i))
                     (if (and variants (variant-position chunk variants 0 filled filled))
                         (let ((result (map-regex-matches (lambda (s e m g)
                                                            (setf next e)
                                                            (funcall function s e m g))
                                                          rope (funcall scanner)
                                                          (max pos next) (+ pos below)
                                                          :bound bound :halt halt :texts texts)))
                           (when result (return-from map-literal-matches result)))
                         (loop
                           (let ((hit (and (< i below) (scan-chunk chunk needle case-fold i below filled other-case))))
                             (unless hit (return))
                             (let* ((s (+ pos hit)) (e (+ s n))
                                    (result (funcall function s e (and texts (text-at hit)) nil)))
                               (when result (return-from map-literal-matches result))
                               (setf next e i (+ hit n))))))))))
        nil)))
