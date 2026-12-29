;;;; src/syntax/highlight.lisp --- Syntax colours from a tree and a query.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A query's captures name what to colour, and where several cover the same
;;;; text, the one to show is chosen so: of captures of the very same text the
;;;; last pattern wins, and an inner node's colour shows over an outer one's. A
;;;; capture may win its text and colour nothing, which is how fewer things are
;;;; coloured with the same rules.

(in-package #:tuatara.syntax)

(defvar *spare-ranges* nil
  "While SYNTAX-HIGHLIGHTS works out the colours of a text, those it worked
out for an older tree of it, which are never asked for again: the new ranges
take their room (RANGE-CELL), so that colouring a text after each edit makes
next to no garbage.")

(defvar *capture-table* nil
  "While SYNTAX-HIGHLIGHTS works out colours, the table RICH-HIGHLIGHTS sorts
out the captures in, emptied and used again; NIL elsewhere, a new one made.")

(defun range-cell (start end face rest)
  "A list of the colour range (START END FACE) followed by REST, in the room
of one of *SPARE-RANGES* while there is one."
  (let ((cell *spare-ranges*))
    (if cell
        (let ((range (car cell)))
          (setf *spare-ranges* (cdr cell)
                (first range) start (second range) end (third range) face
                (cdr cell) rest)
          cell)
        (cons (list start end face) rest))))

(defun rich-highlights (query tree rope start end faces)
  "The colours QUERY gives the text of ROPE (whose syntax tree is TREE) from
octet START below END: a list of (START END FACE) ranges, outer ones first, so
that painting them in order leaves each character the colour of the innermost
node captured there. FACES holds the face of each capture of QUERY by number,
NIL for a capture that colours nothing. Of captures of the very same text, the
one from the pattern latest in the query wins; a capture whose face is :NONE
may win and then takes the colour away."
  (let ((best (if *capture-table* (clrhash *capture-table*) (make-hash-table))))
    (map-query-matches
     (lambda (pattern captures count)
       (dotimes (i count)
         (let* ((capture (aref captures (* 4 i)))
                (face (aref faces capture))
                (s (aref captures (+ 1 (* 4 i))))
                (e (aref captures (+ 2 (* 4 i)))))
           (when (and face (< s e))
             ;; the pattern and the capture as one number, the pattern above
             (let* ((key (range-key s e))
                    (old (gethash key best)))
               (when (or (null old) (>= pattern (ash old -32)))
                 (setf (gethash key best) (logior (ash pattern 32) capture))))))))
     query tree rope start end :partial t)
    (let ((ranges '()))
      (maphash (lambda (key value)
                 (let ((face (aref faces (logand value #xffffffff))))
                   ;; a capture of none wins its text but colours nothing
                   (unless (eq face :none)
                     (setf ranges (range-cell (ash key (- +range-key-bits+)) (ldb (byte +range-key-bits+ 0) key)
                                              face ranges)))))
               best)
      (sort ranges (lambda (a b)
                     (or (< (first a) (first b))
                         (and (= (first a) (first b)) (> (second a) (second b)))))))))

;;; Text in another language

(defun directive-p (properties key)
  "True when the #set! directives of a pattern, PROPERTIES, set KEY, with a
value or without."
  (loop for (k) on properties by #'cddr thereis (eq k key)))

(defun content-ranges (low high children from to)
  "The parts of the text from LOW below HIGH between the children whose
starts and ends are the numbers of the fixnum vector CHILDREN from FROM
below TO, two each, as a list of (START . END); the whole of it when there
are none."
  (let ((ranges '()) (at low))
    (loop for i from from below to by 2
          do (when (< at (aref children i)) (push (cons at (min (aref children i) high)) ranges))
             (setf at (max at (aref children (1+ i)))))
    (when (< at high) (push (cons at high) ranges))
    (nreverse ranges)))

(defparameter *later-colours-stretch* (* 16 1024)
  "The octets of the stretches of a text in another language whose colours
are worked out in the background together, from a multiple of it to a
multiple of it: what is shown is coloured with the stretches around it, so
that scrolling within them finds the colours worked out.")

(define-record (injection-texts (:constructor make-injection-texts (tree properties found texts count asked))
                                (:copier nil))
  "The texts in another language a language's injection rules found in TREE,
before the children of their nodes are known: FOUND, for each match finding
some, (NAME . HOW-MANY) in order, the language and how many of TEXTS are its;
TEXTS, seven numbers for each of COUNT nodes holding such text: its match's
pattern, 0 when all its children are part of it, 1 when only its named ones
are left out, else 2; the part of it wanted (start, end); the node's start,
end and symbol. ASKED of them need their children; PROPERTIES are the rules'
#set! directives by pattern."
  (tree nil :read-only t :documentation "The tree the texts were found in.")
  (properties #() :read-only t :documentation "The rules' #set! directives by pattern.")
  (found '() :read-only t :documentation "For each match finding text, its language and how many texts.")
  (texts #() :type (simple-array fixnum (*)) :read-only t
         :documentation "Seven numbers for each node holding such text.")
  (count 0 :type fixnum :read-only t :documentation "How many nodes hold such text.")
  (asked 0 :type fixnum :read-only t :documentation "How many of the nodes need their children."))

(defun injection-name-text (rope from to)
  "The text of ROPE from octet FROM below TO, at most 256 octets of it, cut
before a character the limit falls in: the start of a #! line or a file name
that names a language."
  (tuatara.text:rope-string rope :start from :end (tuatara.text:rope-char-start rope (min to (+ from 256)))))

(defun find-injection-texts (query tree rope start end from to)
  "The texts in another language QUERY, a language's injection rules, finds
in TREE (the tree of ROPE) touching octets START below END, of them only
what lies from FROM below TO, as INJECTION-TEXTS; NIL when there are none."
  (let ((names (query-captures query))
        (properties (query-properties query))
        (found '())
        (texts (make-array 0 :element-type 'fixnum))
        (count 0)
        (asked 0))
    (declare (type (simple-array fixnum (*)) texts) (type fixnum count asked))
    (map-query-matches
     (lambda (pattern captures n)
       (let* ((set (aref properties pattern))
              (name (or (getf set :injection.language)
                        (loop for i from 0 below n
                              for capture = (aref names (aref captures (* 4 i)))
                              for from = (aref captures (+ 1 (* 4 i)))
                              for to = (aref captures (+ 2 (* 4 i)))
                              when (string= capture "injection.language")
                                return (tuatara.text:rope-string rope :start from :end to)
                              ;; the language a #! line names, or a file name's
                              when (string= capture "injection.shebang")
                                return (let* ((head (injection-name-text rope from to))
                                              (line (string-left-trim '(#\Space #\Tab) head)))
                                         (and (> (length line) 2) (string= "#!" line :end2 2)
                                              (list :shebang (subseq line 0 (position #\Newline line)))))
                              when (string= capture "injection.filename")
                                return (list :filename (injection-name-text rope from to)))))
              (children (cond ((directive-p set :injection.include-children) 0)
                              ((directive-p set :injection.include-unnamed-children) 1)
                              (t 2)))
              (before count))
         (when name
           (dotimes (i n)
             (when (string= (aref names (aref captures (* 4 i))) "injection.content")
               (let ((low (max (aref captures (+ 1 (* 4 i))) from))
                     (high (min (aref captures (+ 2 (* 4 i))) to)))
                 (when (< low high)
                   (when (> (* 7 (1+ count)) (length texts))
                     (setf texts (replace (make-array (max 70 (* 2 (length texts))) :element-type 'fixnum) texts)))
                   (let ((at (* 7 count)))
                     (setf (aref texts at) pattern (aref texts (+ at 1)) children
                           (aref texts (+ at 2)) low (aref texts (+ at 3)) high
                           (aref texts (+ at 4)) (aref captures (+ 1 (* 4 i)))
                           (aref texts (+ at 5)) (aref captures (+ 2 (* 4 i)))
                           (aref texts (+ at 6)) (aref captures (+ 3 (* 4 i)))))
                   (unless (= children 0) (incf asked))
                   (incf count)))))
           (when (> count before) (push (cons name (- count before)) found)))))
     query tree rope start end :partial t)
    (and (plusp count)
         (make-injection-texts tree properties (nreverse found) texts count asked))))

(defvar *injected-children* nil
  "While the colours of a buffer's text are worked out
\(CALL-WITH-INJECTIONS-KEPT), the children of the nodes holding its texts in
other languages asked for lately, by the request, for its text as it is; NIL
elsewhere, none kept.")

(defparameter *injected-children-kept* 256
  "The most answers of INJECTION-TEXTS-CHILDREN kept for one buffer: past
them, or past *INJECTED-CHILDREN-MOST* numbers in them, all are let go.")

(defparameter *injected-children-most* (* 1024 1024)
  "The most numbers of the answers of INJECTION-TEXTS-CHILDREN kept for one
buffer, eight octets each.")

(defun injection-texts-children (all helper)
  "The children of the nodes of each of ALL, INJECTION-TEXTS of trees HELPER
holds, that need them, asked for in one request: two values as
NODE-CHILDREN-MANY gives them, in the order of ALL; NIL when none are asked
for or they cannot be had. The answers for the same nodes of a tree of the
same HELPER are given again from *INJECTED-CHILDREN*, so that the parts of one
frame ask once."
  (let ((asked (loop for texts in all sum (injection-texts-asked texts))))
    (when (plusp asked)
      (let ((nodes (make-array (* 7 asked) :element-type 'fixnum)) (k 0))
        (dolist (found all)
          (let ((texts (injection-texts-texts found)) (number (tree-number (injection-texts-tree found))))
            (dotimes (i (injection-texts-count found))
              (let ((at (* 7 i)))
                (unless (= (aref texts (+ at 1)) 0)
                  (setf (aref nodes k) number
                        (aref nodes (+ k 1)) (aref texts (+ at 4)) (aref nodes (+ k 2)) (aref texts (+ at 5))
                        (aref nodes (+ k 3)) (aref texts (+ at 6))
                        (aref nodes (+ k 4)) (if (= (aref texts (+ at 1)) 1) 1 0)
                        (aref nodes (+ k 5)) (aref texts (+ at 2)) (aref nodes (+ k 6)) (aref texts (+ at 3)))
                  (incf k 7))))))
        (let* ((table *injected-children*)
               (kept (and table (gethash nodes table))))
          (if (and kept (eq (first kept) helper))
              (values (second kept) (cddr kept))
              (multiple-value-bind (pairs starts) (node-children-many helper nodes asked)
                (when (and table pairs)
                  (let ((size (+ (length pairs) (length starts) (gethash :size table 0))))
                    (when (or (>= (hash-table-count table) *injected-children-kept*)
                              (> size *injected-children-most*))
                      (clrhash table)
                      (setf size (+ (length pairs) (length starts))))
                    (setf (gethash :size table) size
                          (gethash nodes table) (list* helper pairs starts))))
                (values pairs starts))))))))

(defun injection-texts-layers (found pairs starts first)
  "The texts of FOUND, INJECTION-TEXTS, as INJECTION-LAYERS gives them, the
children of its nodes that need them in PAIRS from the FIRST of STARTS on
\(INJECTION-TEXTS-CHILDREN); the whole of each node's text when PAIRS is NIL.
Those put together of what the matches of one pattern find come first; a second
value lists what each of them is told by, (PATTERN . NAME), in the same order."
  (let ((texts (injection-texts-texts found))
        (properties (injection-texts-properties found))
        (combined '()) (keys '()) (layers '()) (i 0) (j first))
    (declare (type fixnum i j))
    (loop for (name . texts-of-match) in (injection-texts-found found)
          for pattern = (aref texts (* 7 i))
          for ranges = (loop repeat texts-of-match
                             for at = (* 7 i)
                             for low = (aref texts (+ at 2)) for high = (aref texts (+ at 3))
                             append (if (= (aref texts (+ at 1)) 0)
                                        (list (cons low high))
                                        (prog1 (if pairs
                                                   (content-ranges low high pairs (aref starts j) (aref starts (1+ j)))
                                                   (list (cons low high)))
                                          (incf j)))
                             do (incf i))
          do (if (directive-p (aref properties pattern) :injection.combined)
                 (let ((entry (assoc (cons pattern name) combined :test #'equal)))
                   (if entry
                       ;; in no order, put in order as they are merged: a text of many matches costs no more each
                       (setf (cdr entry) (revappend ranges (cdr entry)))
                       (push (cons (cons pattern name) ranges) combined)))
                 (push (list name (tuatara.text:merge-ranges ranges)) layers)))
    (dolist (entry (reverse combined) (values layers keys))
      (push (car entry) keys)
      (push (list (cdar entry) (tuatara.text:merge-ranges (cdr entry))) layers))))

(defun found-layers (query tree rope start end from to)
  "The layers INJECTION-LAYERS gives, those put together of several texts of the
texts touching octets START below END alone, and what those are told by, as two
values (INJECTION-TEXTS-LAYERS). Complexity: that of running QUERY there."
  (let ((found (find-injection-texts query tree rope start end from to)))
    (when found
      (multiple-value-bind (pairs starts) (injection-texts-children (list found) (tree-helper tree))
        (injection-texts-layers found pairs starts 0)))))

(defparameter *injection-time-limit* 0.5
  "The seconds a parse of text in another language may take while lines are
coloured; past it that text is left without its colours.")

(defun note-parse-failure (grammar why helper)
  "Turn GRAMMAR off for the text being parsed (*PARSING-BUFFER*'s, else
HELPER's), and for all once it has gone wrong on several
\(GRAMMAR-WENT-WRONG). This is done when a parse of text in it went wrong as
WHY says: a failure inside the grammar's own code, or the program parsing
ending as it parsed or taking too long. The grammar is then not tried again on
each redraw."
  (let ((where (or *parsing-buffer* helper)))
    (case why
      (:failed (grammar-went-wrong grammar where (make-condition 'grammar-failure :grammar grammar)))
      ((:crashed :hung) (grammar-went-wrong grammar where why)))))

(defun parse-ranges (grammar rope ranges)
  "A syntax tree of ROPE's text in GRAMMAR, reading only RANGES, each (START .
END), in order and apart; NIL when it cannot be parsed, with why as a second
value (PARSE-ROPE). A failure turns the grammar off (NOTE-PARSE-FAILURE)."
  (let ((helper (current-helper)))
    (unless (or (null helper) (grammar-off-p grammar (or *parsing-buffer* helper)))
      (multiple-value-bind (tree why)
          (parse-rope-ranges grammar rope ranges :limit *injection-time-limit* :helper helper
                                                 :budget (parse-memory-limit (tuatara.text:ranges-octets ranges)))
        (note-parse-failure grammar why helper)
        (values tree why)))))

(defmacro with-text-syntax ((syntax grammar rope buffer) &body body)
  "Run BODY with SYNTAX bound to a syntax tree of ROPE, a text of its own (the
code of a note's source block), in GRAMMAR, parsed now in BUFFER's helper
\(BUFFER-HELPER-SOON), what goes wrong counted to BUFFER; it is read as a
buffer's syntax is (NODE-ANCESTRY, SYNTAX-TREE) and let go after BODY.
SYNTAX is NIL when the text cannot be parsed now: no helper is running for
BUFFER yet, or the grammar is off or fails on it. Complexity: one parse of
ROPE."
  (let ((tree (gensym "TREE")))
    `(let ((,tree (let ((*helper* (or (buffer-helper-soon ,buffer) :none))
                        (*parsing-buffer* ,buffer))
                    (parse-ranges ,grammar ,rope (list (cons 0 (tuatara.text:rope-octet-length ,rope)))))))
       (unwind-protect
            (let ((,syntax (and ,tree (text-syntax ,grammar ,rope ,tree))))
              ,@body)
         (when ,tree (free-tree ,tree))))))

(defun text-syntax (grammar rope tree)
  "A SYNTAX of ROPE in GRAMMAR, TREE its tree, held by no buffer: read as a
buffer's syntax is, never parsed again."
  (let ((syntax (%make-syntax nil grammar nil)))
    (setf (syntax-tree syntax) tree
          (syntax-rope syntax) rope
          (syntax-helper syntax) (tree-helper tree)
          (syntax-current syntax) t)
    syntax))

(defparameter *injection-depth* 3
  "How deeply text in another language may hold text in yet another.")

(defparameter *injection-reach* (* 64 1024)
  "How much of a text in another language before and after the lines being
coloured is parsed with them, in octets, at least (INJECTION-WINDOW): enough
for its colours there to be right, while a very long one (a code block of
megabytes) costs no more than a short one.")

(defun injection-cut (rope byte)
  "Where to cut a text in another language near BYTE of ROPE: the start of
BYTE's line when it is within 4,096 octets, else a character boundary."
  (let ((newline (tuatara.text:rope-find-line-end-backward rope :start (max 0 (- byte 4096)) :end byte)))
    (cond (newline (1+ newline))
          ((<= byte 4096) 0)
          (t (tuatara.text:rope-char-start rope byte)))))

(defun injection-window (rope start end &optional (low 0) (high (tuatara.text:rope-octet-length rope)))
  "The part of ROPE read of a text in another language from octet LOW below
HIGH for its colours from octet START below END, as two values: from
*INJECTION-REACH* before the multiple of *LATER-COLOURS-STRETCH* at or before
START to as far past the one at or past END, cut at a line's start
\(INJECTION-CUT) and within LOW and HIGH. The same while what is coloured
moves within those multiples, so that a window scrolling over a long text
reads the same part of it, its tree and colours kept."
  (let ((reach *injection-reach*) (unit *later-colours-stretch*))
    (values (injection-cut rope (max low (- (* unit (floor start unit)) reach)))
            (tuatara.text:rope-char-start rope (min high (+ (* unit (ceiling end unit)) reach))))))

(defparameter *locals-reach* (* 256 1024)
  "How far before the lines being coloured the definitions of local names
are looked for, in octets: a name defined further back, as a parameter of a
function of many thousands of lines can be, keeps the colour it has.")

(defvar *injected-trees* nil
  "While the colours of a buffer's text are worked out, the table of the trees
of the texts in other languages in it (KEEP-INJECTED-TREES), by (NAME
RANGES): the tree of each text parsed, or NIL for one that could not be. NIL
elsewhere, each such text then parsed for the one use.")

(defvar *injected-placed* nil
  "While the colours of a buffer's text are worked out, the table of the
colours of its texts in other languages worked out in the background, kept
by where they are (PLACED-COLOURS); NIL elsewhere.")

(defparameter *injected-trees-kept* 64
  "The most trees of text in other languages kept for one buffer's colours:
past them, those kept are let go and parsed again as they are needed. The
work of one round in the background is kept whole, however much it made,
those kept before it let go first; four times as many are let go at once.")

(defparameter *later-colours-failures* 2
  "How often the colours of a stretch of text worked out in the background may
fail before it is left plain until the text changes; each failure is said in
the debug log.")

(define-record (injections-kept (:constructor make-injections-kept (buffer)) (:copier nil))
  "What is kept for the colours of BUFFER's text worked out with the work in
the background (CALL-WITH-INJECTIONS-KEPT): those of its texts in other
languages and those of its own text that take longer than the editor's
thread gives them. TABLE holds the trees of the texts in other languages,
CHILDREN the children of the nodes holding them (*INJECTED-CHILDREN*), GATHERED
those put together of several (GATHERED-LAYERS), and
PLACED their colours worked out in the background; OWN the colours of the
buffer's own text worked out there for the rules OWN-KEY (OWN-ENTRIES),
OWN-SIZE how many; all for the text as it was at GENERATION, of KIND,
counted by OWNER, the buffer's syntax tree then (or NIL). COLOURS holds the
colours of short texts, by their octets (*INJECTED-COLOURS*). JOB is the work
under way in the background (START-INJECTED-PARSE), NEXT that gathered for it
on the editor's thread and not started yet, and ROUND a number changed
whenever work done in the background is taken in. The job's results are
handed over under LOCK, DONE signalled then; the rest is only touched by the
thread colouring the buffer, the editor's. COMBINED is kept from one text to the
next, moved with its edits (COMBINED-PART)."
  (buffer nil :read-only t :documentation "The buffer whose texts these are.")
  (owner nil :documentation "The buffer's syntax tree GENERATION counts, or NIL for its version.")
  (kind :version :documentation "What GENERATION counts: :VERSION, the text's versions, or :TREE, its tree's.")
  (generation nil :documentation "What the text was when TABLE was made: its tree's generation, or its version.")
  (table nil :documentation "The trees kept, as *INJECTED-TREES* holds them, or NIL.")
  (placed nil :documentation "The colours worked out in the background, as *INJECTED-PLACED* holds them, or NIL.")
  (children nil :documentation "The children of the nodes holding the texts, as *INJECTED-CHILDREN* holds them.")
  (colours nil :documentation "The colours of short texts kept by their octets (KEPT-LAYER), or NIL.")
  (gathered '() :documentation "The texts put together of several found lately, as GATHERED-LAYERS keeps them.")
  (combined '() :documentation "The colours of texts put together of several shown lately (COMBINED-PART).")
  (own-key nil :documentation "The rules the colours of the own text are kept for, (:OWN QUERY FACES ...).")
  (own '() :documentation "The colours of the own text worked out in the background, as OWN-ENTRIES gives them.")
  (own-size 0 :type fixnum :documentation "How many colours OWN holds.")
  (job nil :documentation "The work under way in the background (INJECTED-PARSE), or NIL.")
  (next nil :documentation "The work gathered for the background and not started yet (INJECTED-PARSE), or NIL.")
  (round 0 :type fixnum :documentation "A number that changes whenever work done in the background is taken in.")
  (lock (sb-thread:make-mutex :name "texts in other languages") :read-only t
        :documentation "The lock the results of the work in the background are handed over under.")
  (done (sb-thread:make-waitqueue :name "texts in other languages") :read-only t
        :documentation "Signalled when the work in the background is done."))

(setf (documentation 'make-injections-kept 'function)
      "Return an INJECTIONS-KEPT for BUFFER, nothing kept in it yet.")

(defun forget-injected-trees (kept &key (own t))
  "Let go of the trees of texts in other languages KEPT, an INJECTIONS-KEPT,
holds and of the colours it holds by place (*INJECTED-TREES*,
*INJECTED-PLACED*), the tables emptied where they are, so that one bound
meanwhile stays the one used; with OWN, of the colours of its own text
\(OWN-ENTRIES) too."
  (let ((table (injections-kept-table kept)))
    (when table
      (maphash (lambda (key value) (declare (ignore key)) (when (tree-p value) (free-tree value))) table)
      (clrhash table)))
  (when (injections-kept-placed kept)
    (clrhash (injections-kept-placed kept)))
  (when (injections-kept-children kept)
    (clrhash (injections-kept-children kept)))
  (setf (injections-kept-gathered kept) '())
  (when own
    (setf (injections-kept-own kept) '() (injections-kept-own-size kept) 0))
  ;; work gathered and not started holds those trees too
  (drop-next kept))

(defun keep-injected-trees (kept generation &key (room t))
  "The table of the trees of the texts in other languages that KEPT, an
INJECTIONS-KEPT, holds for its buffer's text as it is at GENERATION
\(*INJECTED-TREES*): those for an earlier text let go first, and with ROOM,
all once there are four times *INJECTED-TREES-KEPT*; without it, as while
trees are in use, none is. So the text in other languages a window shows is
parsed once for each change of the text, not again each time the window
scrolls."
  (let ((table (injections-kept-table kept)))
    (when (and table (or (not (eql generation (injections-kept-generation kept)))
                         (and room (>= (hash-table-count table) (* 4 *injected-trees-kept*)))))
      (forget-injected-trees kept :own (not (eql generation (injections-kept-generation kept)))))
    (setf (injections-kept-generation kept) generation)
    (unless (injections-kept-placed kept)
      (setf (injections-kept-placed kept) (make-hash-table :test 'equal)
            (injections-kept-children kept) (make-hash-table :test 'equalp)))
    (or table (setf (injections-kept-table kept) (make-hash-table :test 'equal)))))

(defvar *injected-colours* nil
  "While the colours of a buffer's text are worked out, the colours of the
texts in other languages in it worked out lately, by their text
\(KEPT-LAYER); NIL elsewhere, none kept.")

(defparameter *injected-colours-kept* 512
  "The most colours of texts in other languages kept for one buffer: past
them, all are let go and worked out again as they are needed.")

(defparameter *injected-text-most* 4096
  "The most octets of a text in another language whose colours are kept.")

(define-record (kept-layer (:constructor make-kept-layer (name query faces depth offsets columns octets colours))
                          (:copier nil))
  "The colours worked out for a text in another language: NAME the language
as the rules name it, QUERY and FACES its colouring rules and faces, DEPTH
how deep in texts in other languages it lies, OFFSETS its ranges, each
\(START . END), and COLOURS its ranges of colour, (START END FACE), both from
the start of its first range; COLUMNS the column, in octets, each range
starts at in its line, and OCTETS the text of each, as a grammar may read
them. Colours worked out in the background are kept by where the text is
\(*INJECTED-PLACED*), their OFFSETS, COLUMNS and OCTETS NIL."
  (name nil :read-only t :documentation "The language of the text, as the rules name it.")
  (query nil :read-only t :documentation "The colouring rules the colours were worked out with.")
  (faces nil :read-only t :documentation "The faces the colours were worked out in.")
  (depth 1 :read-only t :documentation "How deep in texts in other languages the text lies.")
  (offsets nil :read-only t :documentation "The text's ranges, from the start of its first.")
  (columns nil :read-only t :documentation "The column, in octets, each range starts at in its line.")
  (octets nil :read-only t :documentation "The octets of each of the text's ranges.")
  (colours nil :read-only t :documentation "The colours, from the start of the text's first range."))

(setf (documentation 'make-kept-layer 'function) "A KEPT-LAYER of NAME, QUERY, FACES, DEPTH,
OFFSETS, COLUMNS, OCTETS and COLOURS.")

(defun name-hash (rope start end)
  "A fixnum made of the octets of ROPE from START below END, the same for the
same octets wherever they stand: the low bits of their hash as
TUATARA.TEXT:ROPE-HASH gives it, made with no garbage, for each name a
colouring looks at."
  (ldb (byte 62 0) (tuatara.text:rope-hash rope start end)))

(defun layer-text-hash (rope ranges)
  "A number made of the octets of ROPE in RANGES, each (START . END), the same
for the same octets wherever they stand (TUATARA.TEXT:ROPE-HASH)."
  (let ((hash tuatara.text:+fnv-offset+))
    (loop for (start . end) in ranges
          do (setf hash (tuatara.text:rope-hash rope start end hash)))
    hash))

(defun layer-keepable-p (ranges start end)
  "True when the colours of a text in another language in RANGES may be kept
for the text from octet START below END: it lies wholly within that, so
that none of its colours depend on where that begins or ends, and is short."
  (and *injected-colours* ranges
       (<= start (car (first ranges))) (<= (cdr (car (last ranges))) end)
       (<= (tuatara.text:ranges-octets ranges) *injected-text-most*)))

(defun octet-column (rope byte)
  "The column, in octets, octet BYTE of ROPE stands at in its line."
  (- byte (tuatara.text:row->byte rope (tuatara.text:byte->row rope byte))))

(defun kept-layer (name query faces depth rope ranges start end)
  "The KEPT-LAYER of the text of ROPE in RANGES read as the language NAME with
QUERY and FACES, DEPTH deep in texts in other languages, kept for the text
from octet START below END. It is one worked out for the same octets in
ranges the same distance apart, each starting at the same column of its line,
wherever they stood. It is NIL when there is none."
  (when (layer-keepable-p ranges start end)
    (let ((base (car (first ranges))))
      (find-if (lambda (kept)
                 (and (equal name (kept-layer-name kept))
                      (eq query (kept-layer-query kept)) (eq faces (kept-layer-faces kept))
                      (= depth (kept-layer-depth kept))
                      (= (length ranges) (length (kept-layer-offsets kept)))
                      (loop for (s . e) in ranges
                            for (ks . ke) in (kept-layer-offsets kept)
                            for column in (kept-layer-columns kept)
                            for octets in (kept-layer-octets kept)
                            always (and (= (- s base) ks) (= (- e base) ke)
                                        (= column (octet-column rope s))
                                        (tuatara.text:rope-octets-equal-p rope s e octets)))))
               (gethash (layer-text-hash rope ranges) *injected-colours*)))))

(defun keep-layer (name query faces depth rope ranges start end colours)
  "Keep COLOURS, worked out for the text of ROPE in RANGES read as the language
NAME with QUERY and FACES, DEPTH deep, for the text from octet START below
END, as KEPT-LAYER finds them."
  (when (layer-keepable-p ranges start end)
    (when (>= (hash-table-count *injected-colours*) *injected-colours-kept*)
      (clrhash *injected-colours*))
    (let ((base (car (first ranges))))
      (push (make-kept-layer name query faces depth
                             (loop for (s . e) in ranges collect (cons (- s base) (- e base)))
                             (loop for (s . nil) in ranges collect (octet-column rope s))
                             (loop for (s . e) in ranges collect (tuatara.text:rope-octets rope :start s :end e))
                             (loop for (s e face) in colours collect (list (- s base) (- e base) face)))
            (gethash (layer-text-hash rope ranges) *injected-colours*)))))

(defun kept-layer-ranges (kept base &optional (start 0) (end most-positive-fixnum))
  "The colours KEPT, a KEPT-LAYER, for its text when it starts at octet BASE,
those from octet START below END, cut to them, in the room of *SPARE-RANGES*
where there is some (RANGE-CELL)."
  (let* ((head (list nil)) (tail head))
    (loop for (s e face) in (kept-layer-colours kept)
          for from = (max start (+ s base))
          for to = (min end (+ e base))
          when (< from to)
            do (setf tail (setf (cdr tail) (range-cell from to face nil))))
    (cdr head)))

(define-record (layer-work (:constructor make-layer-work) (:copier nil))
  "What LAYERS-HIGHLIGHTS works with for one text in a language: its NAME,
GRAMMAR and RANGES; its colouring rules COLOURS and their FACES; its rules
for text in yet other languages, INNER, and for local names, LOCALS, with
FACE-OF giving the face of each kind of definition and LOCAL-FROM where
local names are looked for from; KEY, what its tree is kept by, and TREE,
that tree when kept. KEPT is the colours kept for its text (KEPT-LAYER), its
text then starting at octet BASE, and nothing else is needed. GIVEN-UP is
true once the matches of its rules were given up on (TOO-MANY-MATCHES).
WANTED is the number of the frame that last showed what its colours are
worked out for in the background, or NIL when they are wanted whatever is
shown (ITEM-WANTED-P)."
  (name nil :documentation "The language of the text, as the rules name it.")
  (grammar nil :documentation "The grammar the text is parsed with.")
  (ranges nil :documentation "The text's ranges, each (START . END).")
  (colours nil :documentation "The language's colouring rules.")
  (faces nil :documentation "The faces of the colouring rules' captures.")
  (inner nil :documentation "The rules for text in yet other languages, or NIL.")
  (locals nil :documentation "The rules for local names, or NIL.")
  (face-of nil :documentation "The face of each kind of definition, or NIL.")
  (local-from 0 :documentation "Where local names are looked for from.")
  (key nil :documentation "What the text's tree is kept by (its layer in LAYERS-HIGHLIGHTS), or NIL.")
  (tree nil :documentation "The text's tree when kept, or NIL.")
  (kept nil :documentation "The colours kept for the text (KEPT-LAYER), or NIL.")
  (base 0 :documentation "Where the text starts, for colours kept.")
  (given-up nil :documentation "True once the matches of its rules were given up on.")
  (wanted nil :documentation "The frame that last showed what it is worked out for, or NIL for any."))

(setf (documentation 'make-layer-work 'function) "Return a LAYER-WORK of what its keys say.")

(defvar *later-injected* nil
  "While the colours of a buffer's text are worked out on the editor's thread
\(CALL-WITH-INJECTIONS-KEPT), its INJECTIONS-KEPT: a text in another language
whose tree is not kept is then parsed in the background, and one whose
matches are not found in the time given (*QUICK-MATCHES-END*) coloured
there, as is a part of the buffer's own text whose matches take longer
\(OWN-COLOURS-LATER), each shown without those colours until then; NIL
elsewhere, each such text parsed and coloured when asked.")

(defparameter *gathered-kept* 16
  "The most answers of GATHERED-LAYERS kept for one buffer's text as it is.")

(defun gathered-layers (query tree rope start end from to low high &optional (origin 0))
  "The texts in another language put together of several, as an alist of their
layers by what tells them (INJECTION-TEXTS-LAYERS), that QUERY finds in TREE from
the multiple of *LATER-COLOURS-STRETCH* at or before octet START to the one at or
past END, no further than LOW and HIGH, where TREE's text begins and ends, and of
them what lies from FROM below TO: the same whichever lines within those are
asked for. The multiples are counted from ORIGIN octets before ROPE. NIL when
that is no more than START to END. Kept on the editor's thread while the text is
the same (INJECTIONS-KEPT-GATHERED). Complexity: that of running QUERY on that
part, once."
  (let* ((unit *later-colours-stretch*)
         (first (max low (- (* unit (floor (+ start origin) unit)) origin)))
         (last (min high (- (* unit (ceiling (+ end origin) unit)) origin)))
         (kept (and *injected-children* *later-injected*)))
    (when (or (< first start) (< end last))
      (let ((entry (and kept
                        (find-if (lambda (entry)
                                   (destructuring-bind (its-query its-tree its-first its-last its-from its-to . layers)
                                       entry
                                     (declare (ignore layers))
                                     (and (eq query its-query) (eq tree its-tree) (= first its-first)
                                          (= last its-last) (= from its-from) (= to its-to))))
                                 (injections-kept-gathered kept)))))
        (if entry
            (nthcdr 6 entry)
            (multiple-value-bind (layers keys) (found-layers query tree rope first last from to)
              (let ((gathered (loop for key in keys for layer in layers collect (cons key layer))))
                (when kept
                  (let ((others (injections-kept-gathered kept)))
                    (setf (injections-kept-gathered kept)
                          (cons (list* query tree first last from to gathered)
                                (if (< (length others) *gathered-kept*) others (butlast others))))))
                gathered)))))))

(defun widened-layers (layers keys gathered)
  "LAYERS, those put together of several texts first and told by KEYS, each of
those as GATHERED, an alist as GATHERED-LAYERS gives it, has it."
  (loop for layer in layers
        for key = (pop keys)
        collect (or (and key (cdr (assoc key gathered :test #'equal))) layer)))

(defun injection-layers (query tree rope start end &optional (from 0) (to most-positive-fixnum) (origin 0))
  "The texts in another language that QUERY, a language's injection rules,
finds in TREE (the tree of ROPE) touching octets START below END: a list of
\(NAME RANGES), NAME the language as the rules name it, or as (:SHEBANG LINE)
or (:FILENAME NAME) where a #! line or a file name says which, and RANGES its
text, each (START . END), in order, of it only what lies from FROM below TO:
all of a node's text when the rules include its children, the parts between
its named children when they include its unnamed ones, else the parts
between all its children. What the matches of one pattern that combines its
texts find is one text, those in the whole stretches around START and END in it
too (GATHERED-LAYERS), so that it is the same text, and coloured the same,
whichever lines within those are asked for: ORIGIN is the octets before ROPE when
it is a slice of a longer text."
  (multiple-value-bind (layers keys) (found-layers query tree rope start end from to)
    (if keys
        (widened-layers layers keys (gathered-layers query tree rope start end from to
                                                     0 (tuatara.text:rope-octet-length rope) origin))
        layers)))

(define-record (injected-parse (:constructor make-injected-parse (generation helper rope host)) (:copier nil))
  "Work on the texts in other languages of a buffer in the background for its
colours (START-INJECTED-PARSE), in HELPER, on its text ROPE as it was at
GENERATION. Each of ITEMS, the newest first, is (LAYER), a LAYER-WORK whose
text is to be parsed, or (LAYER WORK START END TREE), one whose colours from
octet START below END are to be worked out from TREE, a copy of its tree
made as it is asked or as the work starts, or NIL: WORK, a function of the
text, START, END and TREE, gives them, and as a second value a function to
call on the editor's thread when they are taken in, or NIL; those are
gathered in THEN. RESULTS holds for each once FINISHED (TREE WHY), as
PARSE-TEXTS gives them, or a KEPT-LAYER of the colours, :FAILED, or :SKIPPED
for one no longer wanted (ITEM-WANTED-P), as SHOWN, what the windows show of
the text, tells; HOST is woken then; THREAD does the work, between items
stopping once STOP is true."
  (generation nil :read-only t :documentation "What the buffer's text was when the work was asked for.")
  (helper nil :read-only t :documentation "The helper the work is done in.")
  (rope nil :read-only t :documentation "The buffer's text the work is on.")
  (host nil :read-only t :documentation "The host woken once the work is done, or NIL.")
  (items '() :documentation "What is to be done, for each text.")
  (thread nil :documentation "The thread doing the work.")
  (results '() :documentation "The result for each of the items once done.")
  (stop nil :documentation "True once the work is to stop, given up or for a text since changed.")
  (then '() :documentation "The functions to call on the editor's thread when the results are taken in.")
  (shown '() :documentation "The octets the windows showed when a frame showing the text was last drawn.")
  (finished nil :documentation "True once the work is done."))

(setf (documentation 'make-injected-parse 'function)
      "An INJECTED-PARSE for the text ROPE at GENERATION in HELPER, waking HOST, nothing in it yet.")

(defun free-items-trees (items)
  "Let go of the copies of trees ITEMS, as INJECTED-PARSE has them, hold."
  (dolist (item items)
    (when (fifth item) (free-tree (fifth item)))))

(defun drop-next (kept)
  "Drop the work gathered for the background for KEPT, an INJECTIONS-KEPT, and
not started yet, the copies of trees it holds let go."
  (let ((next (injections-kept-next kept)))
    (when next
      (free-items-trees (injected-parse-items next))
      (setf (injections-kept-next kept) nil))))

(defun colours-stretch (ranges start end)
  "The stretch of the text in RANGES, each (START . END), whose colours are
worked out in the background for those from octet START below END: from the
multiple of *LATER-COLOURS-STRETCH* at or before START to the one at or past
END, within the text, and at most four of them long; as two values. The
colours are kept and found by it (PLACED-COLOURS)."
  (let* ((size *later-colours-stretch*)
         (from (max (car (first ranges)) (* size (floor start size)))))
    (values from (min (cdr (car (last ranges))) (* size (ceiling end size)) (+ from (* 4 size))))))

(defun map-stretch-pieces (function start end)
  "Call FUNCTION with the octets of each piece of the part from START below
END that one stretch of colours worked out in the background holds whole
\(COLOURS-STRETCH): up to the next multiple of four *LATER-COLOURS-STRETCH*,
and so on to END; a list of its values, in order. Complexity: O((END -
START) / *LATER-COLOURS-STRETCH*) calls."
  (let ((piece (* 4 *later-colours-stretch*)))
    (loop for from = start then to
          while (< from end)
          for to = (min end (* piece (1+ (floor from piece))))
          collect (funcall function from to))))

(defun stretches-apart-p (start end)
  "True when the part from START below END crosses a multiple of four
*LATER-COLOURS-STRETCH*, so that no one stretch of colours worked out in the
background holds it whole (MAP-STRETCH-PIECES)."
  (let ((piece (* 4 *later-colours-stretch*)))
    (and (< start end) (/= (floor start piece) (floor (1- end) piece)))))

(defun placed-colours (key start end)
  "The colours of the text kept by KEY, (NAME RANGES), worked out in the
background for a stretch holding octets START below END, as COLOURS-STRETCH
gives it (*INJECTED-PLACED*): a KEPT-LAYER, or a number, how often working them
out failed; NIL when there are none."
  (loop for (from to kept) in (and *injected-placed* (gethash key *injected-placed*))
        when (and (<= from start) (<= end to)) return kept))

(defun item-same-p (item key from to)
  "True when ITEM, as INJECTED-PARSE has them, is the text kept by KEY parsed
\(FROM and TO NIL), or coloured from octet FROM below TO."
  (and (equal key (layer-work-key (first item))) (eql from (third item)) (eql to (fourth item))))

(defun later-p (key &optional from to)
  "True when the text kept by KEY is being parsed in the background, or its
colours from octet FROM below TO worked out there, or either is waiting to
be, for the buffer being coloured on the editor's thread (*LATER-INJECTED*)."
  (let ((kept *later-injected*))
    (flet ((same (item) (item-same-p item key from to)))
      (declare (dynamic-extent #'same))
      (and kept (kept-work-item kept #'same) t))))

(defun kept-work-item (kept test)
  "The first item of the work for KEPT, an INJECTIONS-KEPT, under way in the
background or gathered for it, for which TEST, a function of an item as
INJECTED-PARSE has it, is true; NIL when there is none. Complexity: O(the
items), at most *LATER-ITEMS-MOST* waiting."
  (flet ((in (job) (and job (find-if test (injected-parse-items job)))))
    (or (in (injections-kept-job kept)) (in (injections-kept-next kept)))))

(defun resolve-layers (resolve layers helper where rope start end depth)
  "For each of LAYERS, (NAME RANGES) as LAYERS-HIGHLIGHTS takes them, its
LAYER-WORK, its tree kept by it, or NIL for one not to be coloured now: what
RESOLVE gives for its language, or the colours kept for its text, or the tree
kept of it in HELPER, HELPER parsing, its grammar off for WHERE. As a second
value, true unless a text is to be tried again later or is being worked on in
the background (LATER-P)."
  (let ((settled t))
    (values
     (loop for asked in layers
           for (name ranges) = asked
           collect (multiple-value-bind (grammar colours faces inner locals face-of) (funcall resolve name)
                     ;; no helper yet, or a parse that went wrong this time: tried again later
                     (unless helper (setf settled nil))
                     (and helper grammar colours ranges (not (grammar-off-p grammar where))
                          (let* ((kept (kept-layer name colours faces depth rope ranges start end))
                                 (key (and (not kept) *injected-trees* asked))
                                 ;; found by the stretch they are kept for, which may be within the part
                                 (placed (and key (= depth 1)
                                              (multiple-value-call #'placed-colours key
                                                (colours-stretch ranges start end)))))
                            (cond (kept (make-layer-work :kept kept :base (car (first ranges))))
                                  ((and (kept-layer-p placed)
                                        (eq colours (kept-layer-query placed)) (eq faces (kept-layer-faces placed)))
                                   (make-layer-work :kept placed :base (car (first ranges))))
                                  ;; failed too often in the background: plain until the text changes
                                  ((and (numberp placed) (>= placed *later-colours-failures*)) nil)
                                  ((and key (or (later-p key)
                                                (and (= depth 1)
                                                     (multiple-value-call #'later-p key
                                                       (colours-stretch ranges start end)))))
                                   (setf settled nil)
                                   nil)
                                  (t
                                   (multiple-value-bind (tree known)
                                       (if key (gethash key *injected-trees*) (values nil nil))
                                     ;; one in a helper since ended or replaced is parsed again
                                     (when (and tree (not (eq (tree-helper tree) helper)))
                                       (setf tree nil known nil))
                                     (when (and known (null tree)) (setf settled nil))
                                     (and (or tree (not known))
                                          (make-layer-work :name name :grammar grammar :ranges ranges
                                                           :colours colours :faces faces
                                                           :inner (and (< depth *injection-depth*) inner)
                                                           :locals (and face-of locals) :face-of face-of
                                                           :key key :tree tree
                                                           :local-from (max (car (first ranges))
                                                                            (- start *locals-reach*)))))))))))
     settled)))

(defun layer-parse (layer start end)
  "The TEXT-PARSE asking for LAYER's text, a LAYER-WORK, parsed (or its tree
kept) and its rules' matches from octet START below END."
  (make-text-parse (layer-work-grammar layer) (layer-work-ranges layer) (layer-work-tree layer)
                   (remove nil (list (list (layer-work-colours layer) start end)
                                     (and (layer-work-locals layer)
                                          (list (layer-work-locals layer) (layer-work-local-from layer) end))
                                     (and (layer-work-inner layer) (list (layer-work-inner layer) start end))))
                   *injection-time-limit*
                   (parse-memory-limit (tuatara.text:ranges-octets (layer-work-ranges layer)))))

(defun layer-own-colours (layer tree rope start end)
  "The colours of LAYER's text, a LAYER-WORK parsed as TREE, from octet START
below END, its local names' among them, without those of text in yet other
languages."
  (multiple-value-bind (local-ranges references)
      (and (layer-work-locals layer)
           (local-highlights (layer-work-locals layer) tree rope (layer-work-local-from layer) start end
                             (layer-work-face-of layer)))
    (nconc (let ((*local-references* references))
             (rich-highlights (layer-work-colours layer) tree rope start end (layer-work-faces layer)))
           local-ranges)))

(defparameter *later-items-most* 32
  "The most items of work gathered for the background and not started yet
\(ASK-LATER): the newest are kept, the rest dropped and asked again when
they are shown again.")

(defun ask-later (kept helper rope item)
  "Gather ITEM, as INJECTED-PARSE has them, for the work on the text of
KEPT, an INJECTIONS-KEPT, next started in the background
\(INJECTIONS-KEPT-NEXT), in HELPER on ROPE's text, waiting there while other
work runs, the newest first and at most *LATER-ITEMS-MOST*. Work gathered
for another text or helper is dropped for it; one asked for already is not
asked again. A copy of a tree ITEM holds is let go with it when dropped."
  (let ((next (injections-kept-next kept)))
    (unless (and next (eq helper (injected-parse-helper next)) (eq rope (injected-parse-rope next))
                 (eql (injections-kept-generation kept) (injected-parse-generation next)))
      (drop-next kept)
      (setf next (setf (injections-kept-next kept)
                       (make-injected-parse (injections-kept-generation kept) helper rope tuatara.runtime:*host*))))
    (if (find-if (lambda (other) (item-same-p other (layer-work-key (first item)) (third item) (fourth item)))
                 (injected-parse-items next))
        (free-items-trees (list item))
        (let ((items (push item (injected-parse-items next))))
          (let ((last (nthcdr (1- *later-items-most*) items)))
            (when (rest last)
              (free-items-trees (rest last))
              (setf (rest last) nil)))))))

(defun later-colours (rope item)
  "A KEPT-LAYER of the colours of ITEM's text, (LAYER WORK START END TREE) as
INJECTED-PARSE has it, from octet START below END of ROPE, those of text in yet
other languages in it among them, worked out by WORK from TREE with the time
work away from the editor's thread is given, and as a second value what WORK
gives as its second when that is a function, to be called on the editor's
thread as the colours are taken in, else NIL. The trees of the text in yet
other languages are let go once done."
  (destructuring-bind (layer work start end tree) item
    (let ((table (make-hash-table :test 'equal))
          (base (car (first (layer-work-ranges layer)))))
      (setf (gethash (layer-work-key layer) table) tree)
      (unwind-protect
           (multiple-value-bind (colours then)
               (let ((*injected-trees* table) (*injected-colours* nil) (*later-injected* nil))
                 (funcall work rope start end tree))
             (values (make-kept-layer (layer-work-name layer) (layer-work-colours layer) (layer-work-faces layer) 1
                                      nil nil nil
                                      (loop for (s e face) in colours collect (list (- s base) (- e base) face)))
                     (and (functionp then) then)))
        (maphash (lambda (key value)
                   (declare (ignore key))
                   (when (and (tree-p value) (not (eq value tree))) (free-tree value)))
                 table)))))

(defun text-colours-work (resolve layer)
  "The work of colouring LAYER's text, a LAYER-WORK, in the background, as
INJECTED-PARSE takes it: a function of the text, START, END and its tree,
kept by LAYER's key, giving its colours from octet START below END as
LAYERS-HIGHLIGHTS works them out, RESOLVE as it takes it."
  (let ((layers (list (layer-work-key layer))))
    (lambda (rope start end tree)
      (declare (ignore tree))
      (first (layers-highlights resolve layers rope start end 1)))))

(defun injected-results (job rope items helper)
  "The result of each of ITEMS, as INJECTED-PARSE has them, worked out in
HELPER on ROPE's text, in order, for JOB: once JOB is to stop, each item left
fails (FAILED-RESULT), and one no longer wanted is skipped (ITEM-WANTED-P,
:SKIPPED). What the work of each gives to call on the editor's thread is
gathered in JOB's THEN. The copies of trees ITEMS hold are let go, and the
trees parsed too when the work does not end."
  (let ((made '()) (done nil))
    (unwind-protect
         (let* ((parses (remove-if #'rest items))
                (left (setf made (and parses
                                      (parse-texts rope
                                                   (loop for (layer) in parses
                                                         collect (make-text-parse
                                                                  (layer-work-grammar layer)
                                                                  (layer-work-ranges layer) nil '()
                                                                  *injection-time-limit*
                                                                  (parse-memory-limit
                                                                   (tuatara.text:ranges-octets
                                                                    (layer-work-ranges layer)))))
                                                   #'identity :helper helper))))
                (results (loop for item in items
                               collect (cond ((not (rest item)) (pop left))
                                             ;; given up, or the text changed: what is left not done
                                             ((injected-parse-stop job) (failed-result item))
                                             ;; scrolled away: what is in view comes sooner
                                             ((not (item-wanted-p item (injected-parse-shown job))) :skipped)
                                             (t (multiple-value-bind (kept then) (later-colours rope item)
                                                  (when then (push then (injected-parse-then job)))
                                                  kept))))))
           (setf done t)
           results)
      (unless done
        (loop for (tree) in made when tree do (free-tree tree)))
      (dolist (item items)
        (when (fifth item) (free-tree (fifth item)))))))

(defgeneric host-shown-ranges (host buffer)
  (:documentation "The octets of BUFFER's text the windows show now, in every frame, a list of
\(START . END) in no order: the colours of what is shown are not let go.
Asked on the editor's thread. On the core's own host, none.")
  (:method ((host tuatara.runtime:host) buffer)
    (declare (ignore buffer))
    '()))

(defun item-wanted-p (item shown)
  "True when the colours ITEM, as INJECTED-PARSE has them, is to work out are
still wanted: its LAYER-WORK-WANTED is NIL, or the frame it names is one of
the last two drawn (**OWN-FRAMES**), or they are of some of the octets SHOWN,
an INJECTED-PARSE's, however many frames were drawn since. Any thread may
ask."
  (let ((wanted (layer-work-wanted (first item))))
    (or (null wanted) (>= wanted (1- (current-own-frame)))
        (tuatara.text:ranges-overlap-p shown (third item) (fourth item)))))

(defun item-span (item)
  "The octets of the text that ITEM's work, as INJECTED-PARSE has it, is for,
as (START . END): those it colours, else those of the text it parses."
  (if (rest item)
      (cons (third item) (fourth item))
      (let ((ranges (layer-work-ranges (first item))))
        (cons (car (first ranges)) (cdr (first (last ranges)))))))

(defun failed-result (item)
  "The result of ITEM, as INJECTED-PARSE has them, when the work in the
background ended before it was done: its text failed to parse, or :FAILED,
its colours to be worked out again (*LATER-COLOURS-FAILURES*)."
  (if (rest item) :failed (list nil :failed)))

(defun free-job-trees (job)
  "Let go of the trees JOB, an INJECTED-PARSE that is done, made."
  (loop for item in (injected-parse-items job)
        for result in (injected-parse-results job)
        when (and (null (rest item)) (first result)) do (free-tree (first result))))

(defun start-injected-parse (kept job)
  "Start JOB, an INJECTED-PARSE of the texts in other languages of KEPT, an
INJECTIONS-KEPT, in the background, unless other work on them is under way:
its texts are parsed and its colours worked out, each text to colour given
a copy of its tree (COPY-TREE-POINTER) unless it holds one made as it was
asked, left out when none can be had and asked for again in a later round;
one with no tree given NIL. The newest are worked on first. Its results are
taken in once done (TAKE-IN-INJECTED-PARSE), the editor woken then; a
failure, or no thread to be had for it, is said in the debug log. True when
it was started. Returns at once."
  (unless (injections-kept-job kept)
    (setf (injected-parse-items job)
          (loop for item in (injected-parse-items job)
                for made = (fifth item)
                for tree = (and (rest item) (not made) (layer-work-tree (first item)))
                for copy = (and tree (copy-tree-pointer tree))
                when (or (null (rest item)) made (null tree) copy)
                  collect (if (and (rest item) (not made)) (append (subseq item 0 4) (list copy)) item)))
    (when (injected-parse-items job)
      (let ((buffer (injections-kept-buffer kept))
            (helper (injected-parse-helper job))
            (rope (injected-parse-rope job))
            (items (injected-parse-items job)))
        (setf (injections-kept-job kept) job
              (injected-parse-shown job) (host-shown-ranges tuatara.runtime:*host* buffer))
        (setf (injected-parse-thread job)
              (handler-case
                  (tuatara.runtime:make-guarded-thread
                    (lambda ()
                      ;; counted until its results are handed over and the editor woken
                      (tuatara.runtime:counting-pending-work
                        (let ((*helper* helper)
                              (*parsing-buffer* buffer)
                              (results :none))
                          ;; handed over however the work ends, a lack of memory too: each text then failed
                          (unwind-protect
                               (setf results (handler-case (injected-results job rope items helper)
                                               (error (failure)
                                                 (tuatara.runtime:debug-report
                                                  :job "work on text in another language in ~a failed: ~a"
                                                  (tuatara.buffer:buffer-name buffer)
                                                  (tuatara.runtime:failure-words failure))
                                                 :none)))
                            (when (eq results :none)
                              (setf results (mapcar #'failed-result items)))
                            (let ((current (sb-thread:with-mutex ((injections-kept-lock kept))
                                             (setf (injected-parse-results job) results
                                                   (injected-parse-finished job) t)
                                             (sb-thread:condition-broadcast (injections-kept-done kept))
                                             (eq (injections-kept-job kept) job))))
                              (if current
                                  (when (injected-parse-host job)
                                    (tuatara.runtime:ignoring-errors-reported
                                        ("waking the editor after working on text in ~a"
                                         (tuatara.buffer:buffer-name buffer))
                                      (tuatara.runtime:host-wake (injected-parse-host job) (list buffer)
                                                                 (mapcar #'item-span items))))
                                  ;; given up on meanwhile: nobody takes the trees in
                                  (free-job-trees job)))))))
                    :name "tuatara work on text in another language")
                ;; no thread to be had: nothing started, said in the debug log
                (error (failure)
                  (setf (injections-kept-job kept) nil)
                  (dolist (item items) (when (fifth item) (free-tree (fifth item))))
                  (tuatara.runtime:debug-report :job "no thread for work on text in another language in ~a: ~a"
                                                (tuatara.buffer:buffer-name buffer)
                                                (tuatara.runtime:failure-words failure))
                  nil)))
        (and (injected-parse-thread job) t)))))

(defun take-in-injected-parse (kept generation &key (wait 0) (round t) (room t))
  "Take in the work on the texts in other languages of KEPT, an
INJECTIONS-KEPT, done in the background, once it is done, waiting at most
WAIT seconds for it. When it is for its buffer's text as it is at GENERATION,
the trees are kept in the table KEEP-INJECTED-TREES gives, a text that could
not be parsed noted as NOTE-PARSE-FAILURE notes it, and the colours by place
\(PLACED-COLOURS), a failure to work them out counted there; else they are
let go; with ROOM, those kept before are let go first when there are too
many (*INJECTED-TREES-KEPT*), else none is, as while trees are in use.
Either way, with ROUND, KEPT's round changes, so that the colours of
texts in other languages are worked out again, and the work left for later
while it ran is asked for again. True when work was kept. On the editor's
thread."
  (let ((job (injections-kept-job kept)))
    (when job
      ;; the lock held throughout, a wait that times out too (TUATARA.RUNTIME:WAIT-ON-UNTIL)
      (sb-thread:with-mutex ((injections-kept-lock kept))
        (if (tuatara.runtime:wait-on-until (injections-kept-done kept) (injections-kept-lock kept)
                                           (lambda () (injected-parse-finished job)) wait)
            (setf (injections-kept-job kept) nil)
            (setf job nil)))
      (when job
        (if (eql (injected-parse-generation job) generation)
            (let ((table (keep-injected-trees kept generation :room room))
                  (placed (injections-kept-placed kept))
                  (*parsing-buffer* (injections-kept-buffer kept)))
              ;; room made for the work as a whole, those kept before let go
              (when (and room (> (+ (hash-table-count table) (count-if-not #'rest (injected-parse-items job)))
                                 *injected-trees-kept*))
                (forget-injected-trees kept :own nil))
              (loop for item in (injected-parse-items job)
                    for result in (injected-parse-results job)
                    for key = (layer-work-key (first item))
                    do (cond
                         ((eq result :skipped))
                         ((and (rest item) (own-key-p key))
                          ;; kept only for the rules they were worked out for
                          (when (equal key (injections-kept-own-key kept))
                            (keep-own kept (third item) (fourth item) result)))
                         ((rest item)
                          (keep-placed placed key (third item) (fourth item) result (injections-kept-buffer kept)))
                         (t
                           (destructuring-bind (tree why) result
                             (note-parse-failure (layer-work-grammar (first item)) why (injected-parse-helper job))
                             (let ((old (gethash key table)))
                               (when (and (tree-p old) (not (eq old tree))) (free-tree old)))
                             (setf (gethash key table) tree)))))
              ;; what the work left to do on the editor's thread
              (dolist (then (reverse (injected-parse-then job)))
                (funcall then))
              (when round (incf (injections-kept-round kept)))
              t)
            ;; the work asked for meanwhile and left for later asked again
            (progn (free-job-trees job)
                   (when round (incf (injections-kept-round kept)))
                   nil))))))

(defparameter *placed-kept* 4
  "The most stretches of one text in another language whose colours worked out
in the background are kept (PLACED-COLOURS): the latest, and those shown
besides, however many.")

(defun keep-placed (placed key from to result buffer)
  "Keep RESULT, the colours of the text kept by KEY worked out in the
background from octet FROM below TO, a KEPT-LAYER, in PLACED, as
PLACED-COLOURS finds them: the latest *PLACED-KEPT* stretches of the text,
and past them those a window shows of BUFFER, whose text it is in
\(HOST-SHOWN-RANGES). For :FAILED, the failures for that stretch are counted
instead."
  (let* ((entries (gethash key placed))
         (old (find-if (lambda (entry) (and (eql from (first entry)) (eql to (second entry)))) entries))
         (value (if (eq result :failed)
                    (if (numberp (third old)) (1+ (third old)) 1)
                    result))
         (others (remove old entries))
         (past (nthcdr (1- *placed-kept*) others))
         (shown (and past (host-shown-ranges tuatara.runtime:*host* buffer))))
    (setf (gethash key placed)
          (cons (list from to value)
                (append (ldiff others past)
                        (remove-if-not (lambda (entry)
                                         (tuatara.text:ranges-overlap-p shown (first entry) (second entry)))
                                       past))))))

(defparameter *own-colours-most* (* 256 1024)
  "The most colours of a buffer's own text worked out in the background kept
for it (KEEP-OWN): past them, those of the stretches neither shown in the
last two frames drawn nor in a window now are let go, the oldest first. Those
shown are kept however many, so a stretch in view is never worked out twice
for one text.")

(defparameter *own-colours-most-together* (* 1024 1024)
  "The most colours of their own text worked out in the background kept for
all buffers together, about 64 MB: past them, those of the buffers drawn
longest ago are let go (HOLD-OWN-COLOURS-DOWN), so that they do not grow with
the number of files open.")

(defparameter *own-stretches-most* 256
  "The most stretches of a buffer's own text whose colours worked out in the
background, or failures to, are kept (KEEP-OWN); past them as past
*OWN-COLOURS-MOST*.")

(defun own-key-p (key)
  "True when KEY, a LAYER-WORK's key, is that of a buffer's own text
\(OWN-COLOURS-LATER), (:OWN QUERY FACES ...)."
  (and (consp key) (eq :own (first key))))

(defun own-entries (kept key)
  "The colours of the own text of KEPT, an INJECTIONS-KEPT, worked out in the
background for the rules KEY, (:OWN QUERY FACES INJECTIONS LOCALS
GENERATION), which may be on the stack: a list of entries, the newest first,
each (FROM TO VALUE FRAME SIZE), VALUE a KEPT-LAYER of the colours from octet
FROM below TO or how often working them out failed, FRAME the number of the
frame that last showed them and SIZE how many colours they are. Those for
other rules are let go first."
  (unless (equal key (injections-kept-own-key kept))
    (setf (injections-kept-own-key kept) (copy-list key)
          (injections-kept-own kept) '()
          (injections-kept-own-size kept) 0))
  (injections-kept-own kept))

(defvar *own-frame* nil
  "While the colours of a frame, or of the parts asked for at once, are
worked out on the editor's thread, a list (END NUMBER): END the internal real
time by which the matches of the buffers' own colours are to be found,
*QUICK-MATCHES-TIME* from the first such request (NIL until then), and set
to now once a part's matches are given up, after which the own colours of
the frame's other parts are worked out in the background without asking
\(OWN-COLOURS-LATER); NUMBER the frame's number, new for each frame drawn
\(WITH-QUICK-BUDGET), else the latest drawn, by which the own colours shown
in it are kept (KEEP-OWN). NIL elsewhere.")

(defun own-entry (kept start end frame)
  "The entry of OWN-ENTRIES of KEPT, an INJECTIONS-KEPT, holding octets START
below END, one of colours before one of failures, marked as shown in the
frame numbered FRAME when it is given; NIL when there is none. Complexity:
O(entries)."
  (let ((entry (loop with failure = nil
                     for entry in (injections-kept-own kept)
                     when (and (<= (first entry) start) (<= end (second entry)))
                       do (if (kept-layer-p (third entry)) (return entry) (setf failure (or failure entry)))
                     finally (return failure))))
    (when (and entry frame) (setf (fourth entry) frame))
    entry))

(defun hold-own-colours-down (kept)
  "Past *OWN-COLOURS-MOST-TOGETHER* colours of their own text kept for all
buffers, let go of all those of a buffer at a time, the one drawn longest ago
first, but never those of KEPT, an INJECTIONS-KEPT, nor of a buffer shown in a
window; they are worked out again when it is shown. On the editor's thread.
Complexity: O(buffers)."
  (let ((total (injections-kept-own-size kept)) (others '()))
    (dolist (buffer tuatara.buffer:*buffers*)
      (let ((other (tuatara.buffer:buffer-local buffer :injections-kept)))
        (when (and other (not (eq other kept)) (plusp (injections-kept-own-size other)))
          (incf total (injections-kept-own-size other))
          (push other others))))
    (when (> total *own-colours-most-together*)
      (dolist (other (sort others #'< :key (lambda (other) (reduce #'max (injections-kept-own other) :key #'fourth))))
        (when (<= total *own-colours-most-together*) (return))
        (unless (host-buffer-shown-p tuatara.runtime:*host* (injections-kept-buffer other))
          (decf total (injections-kept-own-size other))
          (setf (injections-kept-own other) '() (injections-kept-own-size other) 0))))))

(defun keep-own (kept from to result)
  "Keep RESULT, the colours of the own text of KEPT, an INJECTIONS-KEPT,
from octet FROM below TO worked out in the background, a KEPT-LAYER, in its
OWN-ENTRIES; for :FAILED, count a failure there instead. Then, past
*OWN-COLOURS-MOST* colours or *OWN-STRETCHES-MOST* entries, let go of the
oldest shown neither in the last two frames drawn (*OWN-FRAME*) nor in a
window now (HOST-SHOWN-RANGES), as a frame in view is drawn only when what it
shows changes, and hold those of all buffers down (HOLD-OWN-COLOURS-DOWN). On
the editor's thread. Complexity: O(entries + buffers), and past the most kept
O(rows shown) besides."
  (let* ((frame (if *own-frame* (second *own-frame*) 0))
         (entries (injections-kept-own kept))
         (old (loop for entry in entries
                    when (and (= from (first entry)) (= to (second entry))) return entry))
         (value (if (eq result :failed)
                    (if (numberp (third old)) (1+ (third old)) 1)
                    result))
         (size (if (kept-layer-p value) (length (kept-layer-colours value)) 0))
         (total (+ size (- (injections-kept-own-size kept) (if old (fifth old) 0)))))
    (setf entries (cons (list from to value frame size) (remove old entries)))
    (flet ((too-many-p () (or (> total *own-colours-most*) (> (length entries) *own-stretches-most*))))
      (when (too-many-p)
        (let ((shown (host-shown-ranges tuatara.runtime:*host* (injections-kept-buffer kept))))
          (loop for victim = (and (too-many-p)
                                  (find-if (lambda (entry)
                                             (and (< (fourth entry) (1- frame))
                                                  (not (tuatara.text:ranges-overlap-p
                                                        shown (first entry) (second entry)))))
                                           entries :from-end t))
                while victim
                do (decf total (fifth victim))
                   (setf entries (remove victim entries))))))
    (setf (injections-kept-own kept) entries
          (injections-kept-own-size kept) total)
    (hold-own-colours-down kept)))

(defun note-own-shown (kept start end)
  "Mark the colours of the own text of KEPT, an INJECTIONS-KEPT, worked out
in the background for octets START below END as shown in the frame drawn
\(*OWN-FRAME*), so that they are kept (KEEP-OWN) even when the answer of a
part is kept elsewhere, and the work on them in the background as wanted
\(ITEM-WANTED-P). Complexity: O(entries + items), and while work is under way
O(rows shown) besides."
  (let ((frame (and *own-frame* (second *own-frame*))))
    (when frame
      (dolist (entry (injections-kept-own kept))
        (when (and (< (first entry) end) (< start (second entry)))
          (setf (fourth entry) frame)))
      (let ((job (injections-kept-job kept)))
        (when job
          (setf (injected-parse-shown job)
                (host-shown-ranges tuatara.runtime:*host* (injections-kept-buffer kept)))))
      (flet ((mark (item)
               (when (and (rest item) (layer-work-wanted (first item)) (< (third item) end) (< start (fourth item)))
                 (setf (layer-work-wanted (first item)) frame))
               nil))
        (declare (dynamic-extent #'mark))
        (kept-work-item kept #'mark)))))

(defun own-pending-p (kept key start end)
  "True when the colours of the own text of KEPT, an INJECTIONS-KEPT, from
octet START below END are being worked out in the background for the rules
KEY, or wait to be."
  (flet ((holds (item)
           (and (rest item) (equal key (layer-work-key (first item)))
                (<= (third item) start) (<= end (fourth item)))))
    (declare (dynamic-extent #'holds))
    (and (kept-work-item kept #'holds) t)))

(defun abandon-injected-parse (kept)
  "Give up on the work on the text of KEPT, an INJECTIONS-KEPT, in the
background: it stops between items, and what it makes is let go once done;
the work gathered for it is dropped. Returns the thread doing it, or NIL."
  (let ((job nil) (finished nil))
    (drop-next kept)
    (sb-thread:with-mutex ((injections-kept-lock kept))
      (setf job (shiftf (injections-kept-job kept) nil)
            finished (and job (injected-parse-finished job)))
      ;; stopped between items: nobody takes in what it makes
      (when (and job (not finished)) (setf (injected-parse-stop job) t)))
    (when finished
      (free-job-trees job))
    (and job (not finished) (injected-parse-thread job))))

(defun buffer-injections (buffer)
  "The INJECTIONS-KEPT of BUFFER, made when it has none."
  (or (tuatara.buffer:buffer-local buffer :injections-kept)
      (setf (tuatara.buffer:buffer-local buffer :injections-kept) (make-injections-kept buffer))))

(defun forget-buffer-injections (buffer)
  "Let go of what is kept for the colours of the texts in other languages in
BUFFER's text (BUFFER-INJECTIONS), giving up on the work on them under way
in the background. Work that does not stop in time
\(TUATARA.RUNTIME:*STOP-WAIT*) is left to end on its own, said in the debug
log, and BUFFER's file stays mapped for it (BUFFER-LENT-P)."
  (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept)))
    (when kept
      (setf (tuatara.buffer:buffer-local buffer :injections-kept) nil)
      (forget-injected-trees kept)
      (let ((thread (abandon-injected-parse kept)))
        (unless (tuatara.runtime:join-within thread)
          (setf (tuatara.buffer:buffer-lent-p buffer) t)
          (tuatara.runtime:left-running thread "Work on text in another language"))))))

(pushnew 'forget-buffer-injections tuatara.buffer:*kill-buffer-functions*)

(defvar *later-wait-end* nil
  "While the colours of texts in other languages are worked out on the
editor's thread, for a frame or a buffer (CALL-WITH-INJECTIONS-KEPT), a cell
holding in its car the internal real time until which texts parsed in the
background are waited for, *SYNTAX-WAIT* from the first such wait, NIL until
it is made; NIL elsewhere.")

(sb-ext:defglobal **own-frames** (list 0)
  "In its car, the number of the latest frame whose own colours were worked
out on the editor's thread (*OWN-FRAME*).")

(defun next-own-frame ()
  "A new frame's number (**OWN-FRAMES**), for WITH-QUICK-BUDGET."
  (1+ (sb-ext:atomic-incf (car **own-frames**))))

(defun current-own-frame ()
  "The number of the latest frame drawn (**OWN-FRAMES**). Any thread may ask."
  (car **own-frames**))

(defmacro with-quick-budget (&body body)
  "Run BODY, the drawing of a frame on the editor's thread, with one budget
for the colours worked out in it: *QUICK-MATCHES-TIME* for the matches of
the texts in other languages and *SYNTAX-WAIT* for their parses waited for,
from the first of each, and *QUICK-MATCHES-TIME* for those of the buffers'
own colours (*OWN-FRAME*); once spent, the rest are worked out in the
background (CALL-WITH-INJECTIONS-KEPT)."
  `(let ((*quick-matches-end* (list nil)) (*later-wait-end* (list nil)) (*own-frame* (list nil (next-own-frame))))
     ,@body))

(defun start-later (kept &optional own)
  "Start the work gathered for the texts in other languages of KEPT, an
INJECTIONS-KEPT, in the background (INJECTIONS-KEPT-NEXT), unless other work
on them is under way, when it waits to be started after it: the texts to
parse first, those to colour in work of their own after them. With OWN, the
LAYER-WORKs whose texts the caller is to colour once parsed, wait for the
parsing as long as is left of *SYNTAX-WAIT* (*LATER-WAIT-END*), and take it
in: true when it was taken in, the trees then kept in the table bound now.
KEPT's round changes then only when the work held more than OWN's, asked for
earlier. Work gathered for an earlier text than KEPT's is dropped."
  ;; work gathered for an earlier text is not started
  (let ((next (injections-kept-next kept)))
    (when (and next (not (eql (injected-parse-generation next) (injections-kept-generation kept))))
      (drop-next kept)))
  (let ((next (injections-kept-next kept)))
    (when (and next (null (injections-kept-job kept)))
      (let* ((items (injected-parse-items next))
             (parses (remove-if #'rest items))
             (job (if (and parses (find-if #'rest items))
                      (let ((first (make-injected-parse (injected-parse-generation next) (injected-parse-helper next)
                                                        (injected-parse-rope next) (injected-parse-host next))))
                        (setf (injected-parse-items first) parses
                              (injected-parse-items next) (remove-if-not #'rest items))
                        first)
                      (progn (setf (injections-kept-next kept) nil) next))))
        (when (and (start-injected-parse kept job) own parses)
          (take-in-injected-parse kept (injections-kept-generation kept)
                                  :wait (let ((cell *later-wait-end*))
                                          (if cell
                                              (max 0 (tuatara.runtime:seconds-left
                                                      (or (car cell)
                                                          (setf (car cell)
                                                                (tuatara.runtime:deadline-in *syntax-wait*)))))
                                              *syntax-wait*))
                                  ;; the trees of the texts around them may be in use
                                  :room nil
                                  :round (notevery (lambda (item) (member (first item) own))
                                                   (injected-parse-items job))))))))

(defun call-with-injections-kept (buffer generation function &key (kind :version))
  "Call FUNCTION with a number while the colours of BUFFER's text, as it is
at GENERATION (a number or object that changes whenever the text does, of
KIND: :VERSION, its version, or :TREE, its syntax tree's generation; what was
kept for another kind is let go), are worked out with what is kept for them:
the trees of its texts in other languages, parsed once for each change of
the text, and their colours, and the colours of its own text worked out in
the background. The number changes whenever work done in the background is
taken in, so that FUNCTION's answer may be kept while it is the same. On the
editor's thread, a text in another language whose tree is not kept, at any
depth, is parsed in the background, waited for a moment in all
\(*SYNTAX-WAIT*) and coloured at once when it is done in that time; the
matches of their colours are given *QUICK-MATCHES-TIME* in all, and a text
whose matches take longer is coloured in the background, as are the parts of
the buffer's own text whose matches take longer than the frame's own
*QUICK-MATCHES-TIME* (OWN-COLOURS-LATER). Each is shown without those
colours until then, and the editor woken (HOST-WAKE) when they are ready.
Work under way for an earlier text is told to stop. FUNCTION's value, and as
a second, true while work is under way in the background or was taken in
meanwhile, so that the answer is not final. Complexity: O(1) besides
FUNCTION's work, the work in the background asked for at most once for each
text or stretch and change of the text."
  (let* ((kept (buffer-injections buffer))
         (later (and (not (waiting-allowed-p)) kept))
         (owner (buffer-syntax buffer))
         ;; the budget of the frame drawn when there is one (WITH-QUICK-BUDGET)
         (*own-frame* (or *own-frame* (and later (list nil (current-own-frame))))))
    ;; another syntax tree of the text, or none now, or another kind of count: all afresh
    (unless (and (eq owner (injections-kept-owner kept)) (eq kind (injections-kept-kind kept)))
      (forget-injected-trees kept)
      (abandon-injected-parse kept)
      (setf (injections-kept-combined kept) '()
            (injections-kept-owner kept) owner
            (injections-kept-kind kept) kind
            (injections-kept-generation kept) nil))
    (take-in-injected-parse kept generation)
    ;; work on an earlier text stops between items, so that the text as it is comes sooner
    (let ((job (injections-kept-job kept)))
      (when (and job (not (eql generation (injected-parse-generation job))))
        (setf (injected-parse-stop job) t)))
    (let* ((round (injections-kept-round kept))
           (value (let ((*injected-trees* (keep-injected-trees kept generation))
                        (*injected-placed* (injections-kept-placed kept))
                        (*injected-children* (injections-kept-children kept))
                        (*injected-colours* (or (injections-kept-colours kept)
                                                (setf (injections-kept-colours kept) (make-hash-table))))
                        (*later-injected* later)
                        (*quick-matches-end* (or *quick-matches-end* (and later (list nil))))
                        (*later-wait-end* (or *later-wait-end* (and later (list nil)))))
                    (funcall function round))))
      ;; what was asked for after the last wait
      (when later (start-later kept))
      (values value (or (and (injections-kept-job kept) t) (/= round (injections-kept-round kept)))))))

(defun layers-highlights (resolve layers rope start end depth)
  "The colours of each of LAYERS, (NAME RANGES), the text of ROPE in RANGES
read as the language NAME, as LANGUAGE-HIGHLIGHTS gives them: a list of them,
in the order of LAYERS. When ROPE is a slice of a buffer's text each is (NAME
RANGES FROM), FROM the octet the slice starts at, so that what is kept for one
slice is never taken for another's. Those of one depth are parsed and their rules' matches
found in one request, and the children of the nodes holding text in yet other
languages in them asked for in one more. The colours of a text worked out
before for the same octets (KEPT-LAYER) are given again, the text not parsed;
those of a text are kept only when it, and every text in yet other languages in
it, was parsed or is not to be (its grammar off), and its matches were all
found. On the editor's thread (*LATER-INJECTED*), a text whose tree is not
kept, at any depth, is parsed in the background, waited for a moment
\(START-LATER), and one whose matches are not all found in the time given
coloured there, each left without its colours meanwhile, a part longer than a
stretch piece by piece (MAP-STRETCH-PIECES). As a second value, true when none
of LAYERS is left so."
  (let* ((helper (current-helper))
         (where (or *parsing-buffer* helper))
         (later (and *injected-trees* *later-injected*))
         ;; the quick time on the editor's thread (a slice's texts too), the full one elsewhere
         (*quick-matches* (if later t :auto))
         (asked layers))
    ;; a part longer than a stretch: each piece on its own, worked out in the background stretch by stretch
    (when (and later (= depth 1) (stretches-apart-p start end))
      (return-from layers-highlights (layers-by-pieces resolve layers rope start end)))
    (multiple-value-bind (layers settled) (resolve-layers resolve layers helper where rope start end depth)
      (when later
        (let ((fresh (remove-if-not (lambda (layer)
                                      (and layer (not (layer-work-kept layer)) (null (layer-work-tree layer))
                                           (layer-work-key layer)))
                                    layers)))
          (when fresh
            (dolist (layer fresh) (ask-later later helper rope (list layer)))
            ;; parsed in a moment: these coloured at once
            (when (start-later later fresh)
              (return-from layers-highlights (layers-highlights resolve asked rope start end depth)))
            (setf layers (substitute-if nil (lambda (layer) (member layer fresh)) layers)
                  settled nil))))
      (let ((wanted (remove-if (lambda (layer) (or (null layer) (layer-work-kept layer))) layers)))
        (flet ((all-colours (results)
                 ;; the colours of each of LAYERS, kept or worked out now, of a list of those worked out
                 (loop for layer in layers
                       collect (cond ((null layer) nil)
                                     ((layer-work-kept layer)
                                      (kept-layer-ranges (layer-work-kept layer) (layer-work-base layer) start end))
                                     (t (pop results))))))
          (cond
            ((null wanted)
             (values (all-colours '()) settled))
            ;; the frame's time for these matches spent: the rest worked out in the background
            ((and later (quick-budget-spent-p))
             (let ((noted *matches-given-up*))
               (when noted (setf (car noted) t)))
             (when (= depth 1)
               (dolist (layer wanted)
                 (when (layer-work-tree layer)
                   (multiple-value-bind (from to) (colours-stretch (layer-work-ranges layer) start end)
                     (ask-later later helper rope (list layer (text-colours-work resolve layer) from to))))))
             (values (all-colours '()) nil))
            (t
              (multiple-value-bind (colours all-settled)
                  (parse-texts rope
                               (loop for layer in wanted collect (layer-parse layer start end))
                               ;; in HELPER, the current one
                               (lambda (trees)
                                 (multiple-value-bind (results settled)
                                     (parsed-layers-highlights resolve wanted trees helper where rope start end depth
                                                               settled)
                                   (values (all-colours results) settled))))
                (when (and later (= depth 1))
                  (dolist (layer wanted)
                    (when (and (layer-work-given-up layer) (layer-work-tree layer))
                      ;; with the stretches around, so that scrolling finds them
                      (multiple-value-bind (from to) (colours-stretch (layer-work-ranges layer) start end)
                        (ask-later later helper rope (list layer (text-colours-work resolve layer) from to)))
                      (setf all-settled nil))))
                (values colours all-settled)))))))))

(defun layers-by-pieces (resolve layers rope start end)
  "The colours of each of LAYERS from octet START below END, as
LAYERS-HIGHLIGHTS gives them at depth 1, worked out for each piece of the
part on its own (MAP-STRETCH-PIECES) and put together in order, with true as
a second value when every piece's are final. Complexity: O(the pieces) calls
of LAYERS-HIGHLIGHTS."
  (let* ((settled t)
         (pieces (map-stretch-pieces (lambda (from to)
                                       (multiple-value-bind (colours all-settled)
                                           (layers-highlights resolve layers rope from to 1)
                                         (unless all-settled (setf settled nil))
                                         colours))
                                     start end)))
    ;; each piece has a list for each layer; the pieces are as many as the part is long
    (values (loop for nil in layers collect (loop for rest on pieces append (pop (first rest)))) settled)))

(defun layer-origin (layer)
  "The octets of the buffer's text before the one LAYER, a LAYER-WORK, lies in:
0 but for a slice kept as one of its own (LAYERS-HIGHLIGHTS)."
  (or (third (layer-work-key layer)) 0))

(defun layers-within (wanted trees rope start end)
  "For each of WANTED, the layers being worked out, and its tree of TREES,
the layers of the text in yet other languages in it from octet START below
END of ROPE, as INJECTION-TEXTS-LAYERS gives them, NIL for none; the children
of the nodes holding them asked for in one request. NIL when none has any."
  (multiple-value-bind (from to) (injection-window rope start end)
    (let* ((found (loop for layer in wanted
                        for tree in trees
                        collect (let ((inner (layer-work-inner layer)))
                                  (and tree inner (find-injection-texts inner tree rope start end from to)))))
           (all (remove nil found)))
      (when all
        (multiple-value-bind (pairs starts)
            (injection-texts-children all (tree-helper (injection-texts-tree (first all))))
          (let ((first 0))
            (loop for texts in found
                  for layer in wanted
                  for tree in trees
                  ;; kept by the same slice as the text around them
                  for slice = (nthcdr 2 (layer-work-key layer))
                  collect (when texts
                            (multiple-value-bind (layers keys) (injection-texts-layers texts pairs starts first)
                              (incf first (injection-texts-asked texts))
                              (when keys
                                (let ((ranges (layer-work-ranges layer)))
                                  (setf layers (widened-layers layers keys
                                                               (gathered-layers (layer-work-inner layer) tree rope
                                                                                start end from to
                                                                                (car (first ranges))
                                                                                (cdr (car (last ranges)))
                                                                                (layer-origin layer))))))
                              (if slice (loop for inner in layers collect (append inner slice)) layers))))))))))

(defun parsed-layers-highlights (resolve wanted trees helper where rope start end depth settled)
  "The colours of each of WANTED, the layers being worked out, from TREES, as
PARSE-TEXTS gave them parsed in HELPER for WHERE, with those of the text in yet
other languages in them (LAYERS-HIGHLIGHTS at DEPTH one deeper), a list in the
order of WANTED. A tree of a text in another language is kept for it, any
other let go once done, and the colours of a text kept for the same text again
when nothing in it is still to be parsed and its matches were all found; one
whose matches were given up on (TOO-MANY-MATCHES) is marked so
\(LAYER-WORK-GIVEN-UP). As a second value, SETTLED, or NIL when a text was
not parsed and is to be tried again."
  (let ((made '()))
    (unwind-protect
         (let* ((trees (loop for layer in wanted
                             for (tree why) in trees
                             do (note-parse-failure (layer-work-grammar layer) why helper)
                                ;; not parsed, its grammar not turned off for it: tried again later
                                (unless (or tree (layer-work-tree layer)
                                            (grammar-off-p (layer-work-grammar layer) where))
                                  (setf settled nil))
                                (unless (layer-work-tree layer)
                                  (if (layer-work-key layer)
                                      (setf (gethash (layer-work-key layer) *injected-trees*) tree)
                                      (when tree (push tree made))))
                             collect tree))
                ;; each one's own colours, and where text in yet other languages lies in it
                (own (loop for layer in wanted
                           for tree in trees
                           collect (and tree
                                        (multiple-value-bind (given-up colours)
                                            (call-noting-given-up
                                             (lambda () (layer-own-colours layer tree rope start end)))
                                          (when given-up (setf (layer-work-given-up layer) t))
                                          colours))))
                (inner-layers '())
                (inner-settled t)
                (inner (multiple-value-bind (given-up colours)
                           (call-noting-given-up
                            (lambda ()
                              (setf inner-layers (layers-within wanted trees rope start end))
                              (and inner-layers
                                   (multiple-value-bind (colours all-settled)
                                       (layers-highlights resolve (loop for list in inner-layers append list)
                                                          rope start end (1+ depth))
                                     (unless all-settled (setf inner-settled nil settled nil))
                                     colours))))
                         ;; which of them it was in is not known: each with rules for such text
                         (when given-up
                           (dolist (layer wanted)
                             (when (layer-work-inner layer) (setf (layer-work-given-up layer) t))))
                         colours))
                (results (loop for colours in own
                               for list in (or inner-layers (make-list (length own)))
                               collect (nconc colours (loop repeat (length list) nconc (pop inner))))))
           ;; those of a text parsed kept for the same text again, unless a text in
           ;; yet other languages in it is to be parsed again, or its matches were given up
           (loop for layer in wanted
                 for tree in trees
                 for colours in results
                 for list in (or inner-layers (make-list (length wanted)))
                 ;; given up only for the editor's quick time: coloured in the background instead
                 when (and tree (or inner-settled (null list))
                           (not (and (layer-work-given-up layer) *later-injected*)))
                   do (keep-layer (layer-work-name layer) (layer-work-colours layer)
                                  (layer-work-faces layer) depth rope (layer-work-ranges layer)
                                  start end colours))
           (values results settled))
      (dolist (tree made) (free-tree tree)))))

(defun language-highlights (resolve name ranges rope start end &optional (depth 1))
  "The colours of the text of ROPE in RANGES (each (START . END), in order and
apart) read as the language NAME, from octet START below END, as RICH-HIGHLIGHTS
gives them, with those of text in other languages inside it: RESOLVE is a
function of a language's name returning what SYNTAX-HIGHLIGHTS's INJECTIONS
resolve to. NIL for a language not coloured, or text that cannot be parsed."
  (first (layers-highlights resolve (list (list name ranges)) rope start end depth)))

(defvar *rules-generation* (list 0)
  "How many times a language's rules for colouring have been compiled, in its
car: colours kept for a text with other languages in it (a Markdown file's
code, an Org note's) are made again when it grows, those made while one of
those languages' rules was not yet at hand among them.")

;;; Texts put together of several, while typing goes on

(define-record (combined-text (:constructor make-combined-text (key pieces colours)) (:copier nil))
  "What a COMBINED-PART keeps of one text put together of several: KEY, what
tells it (INJECTION-TEXTS-LAYERS); PIECES, those of its ranges touching the part
whose colours are known, each (START . END), in order; COLOURS, its colours
there, three elements for each: start, end and face, start and end the same
where there is none; HOLES, where edits since have made COLOURS wrong, each
\(START . END). The pairs are its own, moved where they are with each edit, and
SPARE is the vector COLOURS were in before: a key makes next to no garbage."
  (key nil :read-only t :documentation "The pattern finding the text and its language, (PATTERN . NAME).")
  (pieces '() :documentation "The text's ranges whose colours are known, each (START . END), in order.")
  (colours #() :type simple-vector :documentation "The colours: a start, an end and a face for each.")
  (holes '() :documentation "The ranges edits since have made COLOURS wrong in.")
  (spare #() :type simple-vector :documentation "A vector the next COLOURS may be put in."))

(setf (documentation 'make-combined-text 'function) "A COMBINED-TEXT of KEY, PIECES and COLOURS.")

(define-record (combined-part (:constructor make-combined-part (version start end query rules texts &optional moved))
                              (:copier nil))
  "The colours of the texts put together of several (COMBINED-TEXT, TEXTS) in a
part of a buffer's text shown lately, from octet START below END at VERSION,
found by QUERY, RULES the generation of all rules then (*RULES-GENERATION*).
MOVED is true once they were moved with edits: right but for what those changed
of the text around them, so worked out anew when typing pauses
\(SETTLE-INJECTIONS)."
  (version nil :documentation "The version of the buffer's text the places are in.")
  (start 0 :type fixnum :documentation "Where the part begins.")
  (end 0 :type fixnum :documentation "Where the part ends.")
  (query nil :read-only t :documentation "The rules that found the texts.")
  (rules nil :read-only t :documentation "The generation of all rules when they were found.")
  (texts '() :documentation "What is kept of each text (COMBINED-TEXT).")
  (moved nil :documentation "True once the colours were moved with an edit."))

(setf (documentation 'make-combined-part 'function)
      "A COMBINED-PART from START below END at VERSION, of TEXTS found by QUERY under RULES, MOVED or not.")

(defparameter *combined-parts-kept* 8
  "The most parts whose colours of texts put together of several are kept for one
buffer (COMBINED-PART).")

(defparameter *combined-edits-most* 16
  "The most edits the colours of texts put together of several are moved with:
after more they are worked out anew.")

(defun packed-colours (colours)
  "COLOURS, each (START END FACE), as a vector of a start, an end and a face for
each. Complexity: O(the colours)."
  (let ((packed (make-array (* 3 (length colours)))) (i 0))
    (loop for (start end face) in colours
          do (setf (svref packed i) start (svref packed (+ i 1)) end (svref packed (+ i 2)) face)
             (incf i 3))
    packed))

(defun move-combined-text (text batch)
  "Move what TEXT, a COMBINED-TEXT, keeps with the edits of BATCH: a piece an
edit touches is known no longer, its colours a hole. Complexity: O((pieces +
colours) × edits)."
  (flet ((move (range)
           (setf (car range) (tuatara.text:map-position (car range) batch :before)
                 (cdr range) (tuatara.text:map-position (cdr range) batch :after)))
         (touched-p (range)
           (loop for k from 0 below (tuatara.text:batch-edit-count batch)
                 thereis (and (<= (tuatara.text:batch-edit-start batch k) (cdr range))
                              (<= (car range) (tuatara.text:batch-edit-end batch k))))))
    (mapc #'move (combined-text-holes text))
    (setf (combined-text-pieces text)
          (delete-if (lambda (piece)
                       (let ((touched (touched-p piece)))
                         (move piece)
                         (when touched (push piece (combined-text-holes text)))
                         touched))
                     (combined-text-pieces text)))
    (let ((colours (combined-text-colours text)))
      (loop for i from 0 below (length colours) by 3
            do (setf (svref colours i) (tuatara.text:map-position (svref colours i) batch :after)
                     (svref colours (+ i 1)) (tuatara.text:map-position (svref colours (+ i 1)) batch :after))))))

(defun move-combined-part (part version)
  "Move PART, a COMBINED-PART, with the edits made since its version to VERSION of
its buffer's text; true unless they are too many (*COMBINED-EDITS-MOST*) or not
known, as when the whole text was swapped."
  (let ((batches (tuatara.text:version-batches (combined-part-version part) version)))
    (when (and (listp batches)
               (<= (loop for batch in batches sum (tuatara.text:batch-edit-count batch)) *combined-edits-most*))
      (dolist (batch batches)
        (when (plusp (tuatara.text:batch-edit-count batch))
          (dolist (text (combined-part-texts part)) (move-combined-text text batch))
          (setf (combined-part-start part) (tuatara.text:map-position (combined-part-start part) batch :before)
                (combined-part-end part) (tuatara.text:map-position (combined-part-end part) batch :after)
                (combined-part-moved part) t)))
      (setf (combined-part-version part) version)
      t)))

(defun settle-pause (syntax)
  "The seconds until the text of SYNTAX has been left alone for
*SYNTAX-SLICE-PAUSE*, 0 or less once it has or when it was never edited."
  (let ((edited (syntax-edited syntax)))
    (if edited (- *syntax-slice-pause* (tuatara.runtime:seconds-since edited)) 0)))

(defun keep-combined-part (kept part)
  "Keep PART, a COMBINED-PART, in KEPT, an INJECTIONS-KEPT, in place of those of
the same rules sharing text with it, *COMBINED-PARTS-KEPT* at most."
  (let ((others (delete-if (lambda (other)
                             (and (eq (combined-part-query other) (combined-part-query part))
                                  (< (combined-part-start other) (combined-part-end part))
                                  (< (combined-part-start part) (combined-part-end other))))
                           (injections-kept-combined kept))))
    (setf (injections-kept-combined kept)
          (cons part (if (< (length others) *combined-parts-kept*) others (butlast others))))))

(defun moved-part (kept query version start end)
  "The COMBINED-PART of KEPT, an INJECTIONS-KEPT, whose colours, moved with the
edits made since, do for octets START below END of the text at VERSION, found by
QUERY, until typing pauses (SETTLE-PAUSE); one with no colours when little of
what is asked for was shown. NIL when they are to be worked out now, typing
having paused."
  (when (plusp (settle-pause (buffer-syntax (injections-kept-buffer kept))))
    (setf (injections-kept-combined kept)
          (delete-if-not (lambda (part)
                           (or (eq version (combined-part-version part)) (move-combined-part part version)))
                         (injections-kept-combined kept)))
    (or (find-if (lambda (part)
                   (and (combined-part-moved part) (eq query (combined-part-query part))
                        (eql (car *rules-generation*) (combined-part-rules part))
                        (>= (* 2 (- (min end (combined-part-end part)) (max start (combined-part-start part))))
                            (- end start))))
                 (injections-kept-combined kept))
        (let ((part (make-combined-part version start end query (car *rules-generation*) '() t)))
          (keep-combined-part kept part)
          part))))

(defun changed-pieces (text part ranges start end)
  "Bring TEXT of PART, a COMBINED-TEXT kept there, or NIL, up to RANGES, those of
its ranges touching octets START below END found now: those whose colours are not
known, or not as far as they are asked for, in order. TEXT keeps the others as
its pieces, and what it had elsewhere becomes a hole. Complexity: O(the ranges)."
  (let ((old (and text (combined-text-pieces text))) (known '()) (changed '()))
    (dolist (range ranges)
      (loop while (and old (< (car (first old)) (car range)))
            do (push (pop old) (combined-text-holes text)))
      (if (and old (equal (first old) range)
               ;; coloured only as far as it was shown
               (<= (combined-part-start part) (max start (car range)))
               (<= (min end (cdr range)) (combined-part-end part)))
          (push (pop old) known)
          (push range changed)))
    (when text
      (setf (combined-text-holes text) (nconc old (combined-text-holes text))
            (combined-text-pieces text) (nreverse known)))
    (nreverse changed)))

(defun cut-colour (function low high face ranges outside)
  "Call FUNCTION with (START END FACE) for each part of the colour FACE from octet
LOW below HIGH within RANGES, each (START . END), in order and apart, or with
OUTSIDE for each part of it outside them. Complexity: O(the ranges)."
  (loop for (from . to) in ranges
        while (and (< low high) (< from high))
        when (< low to)
          do (if outside
                 (when (< low from) (funcall function low from face))
                 (funcall function (max low from) (min high to) face))
             (setf low (min high to)))
  (when (and outside (< low high)) (funcall function low high face)))

(defun fill-holes (text ranges fresh)
  "Take the colours of TEXT, a COMBINED-TEXT, out of its holes and RANGES, and put
those of FRESH, each (START END FACE), that lie in RANGES there: their colours
until typing pauses. TEXT has no holes then. Complexity: O(the colours × (the
holes + the ranges))."
  (let ((holes (and (or ranges (combined-text-holes text))
                    (tuatara.text:merge-ranges (append ranges (combined-text-holes text)))))
        (old (combined-text-colours text)) (new (combined-text-spare text)) (i 0))
    (declare (type simple-vector old new) (type fixnum i))
    (flet ((all (function)
             (loop for k from 0 below (length old) by 3
                   do (cut-colour function (svref old k) (svref old (+ k 1)) (svref old (+ k 2)) holes t))
             (loop for (low high face) in fresh
                   do (cut-colour function low high face ranges nil)))
           (counted (low high face) (declare (ignore low high face)) (incf i 3))
           (put (low high face)
             (setf (svref new i) low (svref new (+ i 1)) high (svref new (+ i 2)) face)
             (incf i 3)))
      (declare (dynamic-extent #'counted #'put))
      (when holes
        (all #'counted)
        (when (< (length new) i)
          ;; room for some more, a key adding a colour now and then
          (setf new (make-array (+ i 96))))
        (setf i 0)
        (all #'put)
        (loop for k from i below (length new) by 3
              do (setf (svref new k) 0 (svref new (+ k 1)) 0 (svref new (+ k 2)) nil))
        (setf (combined-text-colours text) new
              (combined-text-spare text) old
              (combined-text-holes text) '())))))

(defun shown-combined-colours (text start end)
  "The colours of TEXT, a COMBINED-TEXT, that touch octets START below END, as
RICH-HIGHLIGHTS gives them, in the room of *SPARE-RANGES* where there is some."
  (let ((colours (combined-text-colours text)) (ranges '()))
    (loop for i from (- (length colours) 3) downto 0 by 3
          for low = (svref colours i) for high = (svref colours (+ i 1))
          do (when (and (< low high) (< low end) (< start high))
               (setf ranges (range-cell low high (svref colours (+ i 2)) ranges))))
    ranges))

(defun moved-part-highlights (part resolve rope start end layers keys)
  "The colours of LAYERS, those found from octet START below END of ROPE, the ones
put together of several first and told by KEYS, those from PART, a COMBINED-PART
moved there with the edits (MOVED-PART). Only the pieces the edits touched, or
not shown lately, are read again, as one text of what is found from START below
END: right in most texts, and put right when typing pauses. Complexity: O(the
colours in the part), and the work on what is read again."
  (let* ((texts (loop for key in keys
                      for (nil ranges) in layers
                      collect (let ((text (find key (combined-part-texts part) :key #'combined-text-key :test #'equal)))
                                (cons (or text (make-combined-text key '() #()))
                                      (changed-pieces text part ranges start end)))))
         (asked (append (loop for layer in layers for (nil . changed) in texts when changed collect layer)
                        (nthcdr (length texts) layers)))
         (found (and asked (layers-highlights resolve asked rope start end 1))))
    (setf (combined-part-start part) start (combined-part-end part) end
          (combined-part-texts part) (mapcar #'car texts))
    (nconc (loop for (text . changed) in texts
                 do (fill-holes text changed (and changed (pop found)))
                 nconc (shown-combined-colours text start end))
           (loop for colours in found nconc colours))))

(defun settle-injections (buffer)
  "Have the colours of BUFFER's texts put together of several, only moved with
its latest edits (MOVED-PART-HIGHLIGHTS), worked out anew when it is next shown,
once it was left alone for *SYNTAX-SLICE-PAUSE* seconds; the seconds until then,
or NIL when there is nothing to wait for. As a second value, true when they are
now to be worked out. O(the parts kept)."
  (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept)) (syntax (buffer-syntax buffer)))
    (when (and kept syntax (injections-kept-combined kept))
      (let ((left (settle-pause syntax)))
        (cond ((plusp left) (float left))
              ((some #'combined-part-moved (injections-kept-combined kept))
               (setf (injections-kept-combined kept)
                     (delete-if #'combined-part-moved (injections-kept-combined kept)))
               (incf (injections-kept-round kept))
               (values nil t)))))))

(defun injected-highlights (injections tree rope start end &optional (depth 1) (texts-end *quick-matches-end*))
  "The colours of the text in other languages that INJECTIONS finds in TREE (the
tree of ROPE) from octet START below END, as RICH-HIGHLIGHTS gives them, a
name defined earlier in the same text coloured as its definition where the
language has rules for local names. See SYNTAX-HIGHLIGHTS for INJECTIONS.
The texts' own matches get the budget TEXTS-END (*QUICK-MATCHES-END*), and
when given up are not told to CALL-NOTING-GIVEN-UP around it, as they are
worked out on their own (LAYERS-HIGHLIGHTS); those of INJECTIONS in TREE
are, with the budget in force. On the editor's thread, while the text is being
edited, the colours of texts put together of several are those of before, moved
with the edits (MOVED-PART-HIGHLIGHTS)."
  (destructuring-bind (query resolve) injections
    (multiple-value-bind (from to) (injection-window rope start end)
      (multiple-value-bind (layers keys) (found-layers query tree rope start end from to)
        (let* ((kept (and keys (= depth 1) *later-injected*))
               (version (and kept (tuatara.buffer:buffer-version (injections-kept-buffer kept))))
               (part (and kept (moved-part kept query version start end)))
               (wide (if (and keys (not part))
                         (widened-layers layers keys (gathered-layers query tree rope start end from to
                                                                      0 (tuatara.text:rope-octet-length rope)))
                         layers))
               (*matches-given-up* nil)
               (*quick-matches-end* texts-end))
          (cond ((null layers) nil)
                (part (moved-part-highlights part resolve rope start end layers keys))
                (t (multiple-value-bind (found settled) (layers-highlights resolve wide rope start end depth)
                     (when (and kept settled)
                       (keep-combined-part kept
                                           (make-combined-part version start end query (car *rules-generation*)
                                                               (loop for key in keys
                                                                     for (nil ranges) in layers
                                                                     for colours in found
                                                                     collect (make-combined-text
                                                                              key (copy-alist ranges)
                                                                              (packed-colours colours))))))
                     (loop for colours in found nconc colours)))))))))

;;; Local names

(defun fixnums ()
  "An empty vector of fixnums that grows as they are added (VECTOR-PUSH-EXTEND)."
  (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))

(define-record (local-room (:constructor make-local-room ()) (:copier nil))
  "The room LOCAL-HIGHLIGHTS works in, emptied and used again. SCOPES is three
numbers for each scope (start, end, 1 when it sees no definition made outside
it). DEFINITIONS is three for each definition (start, end, the number of its
capture). REFERENCES is two for each name used (start, end). EVENTS is the
definitions and names used in the order of the text. OPENS is the scopes in
the order they open. STACK is the scopes open, two numbers each (end, 1 when
sealed). BINDINGS is four numbers for each definition seen in the scopes open
\(its name's hash, the definition, how many scopes were open, the binding of
the same hash before it, or -1). LATEST is the latest binding of each hash.
LEFT is the names left alone. RESOLVED is the names that name a local
definition. FACES is the face of each kind of definition by its capture's
number, 0 until asked for."
  (scopes (fixnums) :read-only t :documentation "Three numbers for each scope: start, end, sealed.")
  (definitions (fixnums) :read-only t :documentation "Three numbers for each definition: start, end, capture.")
  (references (fixnums) :read-only t :documentation "Two numbers for each name used: start, end.")
  (events (fixnums) :read-only t :documentation "The definitions and names used, in the order of the text.")
  (opens (fixnums) :read-only t :documentation "The scopes, in the order they open.")
  (stack (fixnums) :read-only t :documentation "The scopes open: end and sealed, for each.")
  (bindings (fixnums) :read-only t :documentation "Four numbers a definition seen: hash, definition, depth, before.")
  (latest (make-hash-table) :read-only t :documentation "The latest binding of each hash of a name.")
  (left (make-hash-table) :read-only t :documentation "The names the rules leave alone.")
  (resolved (make-hash-table) :read-only t :documentation "The names that name a local definition.")
  (faces #() :type simple-vector :documentation "The face of each kind of definition by capture, 0 until asked for."))

(setf (documentation 'make-local-room 'function) "An empty LOCAL-ROOM.")

(defvar *local-room* nil
  "While SYNTAX-HIGHLIGHTS works out colours, the LOCAL-ROOM LOCAL-HIGHLIGHTS
works in; NIL elsewhere, a new one made.")

(defvar *capture-roles* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "For each set of rules for local names, the role of each of its captures
\(CAPTURE-ROLES).")

(defun capture-roles (query)
  "What each capture of QUERY, rules for local names, stands for, by its
number: :SCOPE, :REFERENCE, :LEFT (the name is left alone), the kind of a
definition (such as \"variable.parameter\"), or NIL."
  (or (gethash query *capture-roles*)
      (setf (gethash query *capture-roles*)
            (map 'simple-vector
                 (lambda (name)
                   (cond ((string= name "local.scope") :scope)
                         ((string= name "local.reference") :reference)
                         ((and (> (length name) 17) (string= "local.definition." name :end2 17)) (subseq name 17))
                         ((string= name "_") :left)))
                 (query-captures query)))))

(defconstant +local-event-place+ 30
  "How many bits below an event of LOCAL-HIGHLIGHTS the number of its
definition or name used takes: the bit above tells a definition, the place
in the text is above that. A place below 2^31 (+RANGE-KEY-BITS+) so fits a
fixnum.")

(defun local-highlights (query tree rope from start end face-of)
  "The colours QUERY, a language's rules for local names, gives the names in
TREE (the tree of ROPE) from octet START below END that are defined earlier
in a scope around them, read from FROM on (where the definitions of names in
that part may begin). Each such name takes the colour of the kind of its
definition, the definition nearest in the innermost scope winning. FACE-OF is
a function of a kind (such as variable.parameter) returning its face, or NIL
to leave it. Names the rules also capture as _ are left alone. A scope whose
rules set local.scope-inherits to false (a Ruby method) sees no definition
made outside it.
Returns a list of (START END FACE) ranges, as RICH-HIGHLIGHTS gives, and as a
second value the names that name a local definition, as *LOCAL-REFERENCES*
holds them. Names are told apart by their octets: no text is made of them."
  (let* ((room (or *local-room* (make-local-room)))
         (roles (capture-roles query))
         (properties (query-properties query))
         (scopes (local-room-scopes room)) (definitions (local-room-definitions room))
         (references (local-room-references room)) (events (local-room-events room))
         (opens (local-room-opens room)) (stack (local-room-stack room)) (bindings (local-room-bindings room))
         (left (clrhash (local-room-left room)))
         (resolved (clrhash (local-room-resolved room))))
    (dolist (v (list scopes definitions references events opens stack bindings))
      (setf (fill-pointer v) 0))
    (map-query-matches
     (lambda (pattern captures count)
       (dotimes (i count)
         (let ((role (svref roles (aref captures (* 4 i))))
               (s (aref captures (+ 1 (* 4 i))))
               (e (aref captures (+ 2 (* 4 i)))))
           (case role
             (:scope (vector-push-extend s scopes) (vector-push-extend e scopes)
              (vector-push-extend (if (equal (getf (aref properties pattern) :local.scope-inherits) "false") 1 0)
                                  scopes))
             (:reference (vector-push-extend s references) (vector-push-extend e references))
             (:left (setf (gethash (range-key s e) left) t))
             ((nil))
             (t (vector-push-extend s definitions) (vector-push-extend e definitions)
              (vector-push-extend (aref captures (* 4 i)) definitions))))))
     query tree rope from end :partial t)
    ;; more than an event's number holds: no names coloured
    (when (>= (max (floor (length definitions) 3) (floor (length references) 2)) (ash 1 +local-event-place+))
      (return-from local-highlights (values '() resolved)))
    ;; the definitions and the names used shown, by place, a name used before
    ;; one defined at the same place, each as (place, 0 or 1, its number)
    (loop for i from 0 below (length definitions) by 3
          do (vector-push-extend (logior (ash (aref definitions i) (1+ +local-event-place+))
                                         (ash 1 +local-event-place+) (floor i 3))
                                 events))
    (loop for i from 0 below (length references) by 2
          for s = (aref references i) for e = (aref references (1+ i))
          when (and (< s end) (> e start) (not (gethash (range-key s e) left)))
            do (vector-push-extend (logior (ash s (1+ +local-event-place+)) (floor i 2)) events))
    (let ((sorted (sort events #'<)))
      (unless (eq sorted events) (replace events sorted)))
    ;; the scopes by where they open, the outer of two opening together first
    (loop for i from 0 below (floor (length scopes) 3) do (vector-push-extend i opens))
    (let ((sorted (sort opens (lambda (a b)
                                (let ((sa (aref scopes (* 3 a))) (sb (aref scopes (* 3 b))))
                                  (or (< sa sb)
                                      (and (= sa sb) (> (aref scopes (+ 1 (* 3 a))) (aref scopes (+ 1 (* 3 b)))))))))))
      (unless (eq sorted opens) (replace opens sorted)))
    (values (sweep-local-names room rope roles face-of) resolved)))

(defun sweep-local-names (room rope roles face-of)
  "The colours of the names used in ROPE that name a local definition, ROOM
holding the scopes, definitions and names used in the order of the text as
LOCAL-HIGHLIGHTS gathers them, ROLES the role of each capture and FACE-OF
what LOCAL-HIGHLIGHTS takes. Each name so used is noted in ROOM's RESOLVED.
Returns the (START END FACE) ranges, in order. One sweep in the order of the
text: the scopes open at each point; a name takes the latest definition of it
in the scopes open, else one made outside every scope; scopes nest, as the
nodes they are, and the definitions made in a scope are let go as it closes."
  (let* ((scopes (local-room-scopes room)) (definitions (local-room-definitions room))
         (references (local-room-references room)) (events (local-room-events room))
         (opens (local-room-opens room)) (stack (local-room-stack room)) (bindings (local-room-bindings room))
         (latest (clrhash (local-room-latest room))) (resolved (local-room-resolved room))
         ;; the face of each kind of definition, by its capture's number, asked for once
         (faces (let ((faces (local-room-faces room)))
                  (if (= (length faces) (length roles))
                      (fill faces 0)
                      (setf (local-room-faces room) (make-array (length roles) :initial-element 0)))))
         (ranges '())
         (next 0))
    (labels ((close-scope ()
               (decf (fill-pointer stack) 2)
               (let ((depth (floor (length stack) 2)))
                 (loop while (and (plusp (length bindings))
                                  (> (aref bindings (- (length bindings) 2)) depth))
                       do (let* ((at (- (length bindings) 4))
                                 (hash (aref bindings at)) (before (aref bindings (+ at 3))))
                            (if (minusp before) (remhash hash latest) (setf (gethash hash latest) before))
                            (decf (fill-pointer bindings) 4)))))
             (close-ended (at)
               (loop while (and (plusp (length stack)) (<= (aref stack (- (length stack) 2)) at))
                     do (close-scope))))
      (loop for event across events
            for at = (ash event (- (1+ +local-event-place+)))
            for index = (ldb (byte +local-event-place+ 0) event)
            do ;; open the scopes begun by here, closing those ended before each
               (loop while (and (< next (length opens)) (<= (aref scopes (* 3 (aref opens next))) at))
                     do (let ((scope (* 3 (aref opens next))))
                          (close-ended (aref scopes scope))
                          (vector-push-extend (aref scopes (+ scope 1)) stack)
                          (vector-push-extend (aref scopes (+ scope 2)) stack)
                          (incf next)))
               (close-ended at)
               (if (logbitp +local-event-place+ event)
                   ;; a definition: bound in the innermost scope open, or outside them all
                   (let* ((s (aref definitions (* 3 index))) (e (aref definitions (+ 1 (* 3 index))))
                          (hash (name-hash rope s e)))
                     (vector-push-extend hash bindings)
                     (vector-push-extend index bindings)
                     (vector-push-extend (floor (length stack) 2) bindings)
                     (vector-push-extend (gethash hash latest -1) bindings)
                     (setf (gethash hash latest) (- (length bindings) 4)))
                   ;; a name used: the latest definition of the same octets, unless a
                   ;; sealed scope open is inside the scope it was made in
                   (let* ((s (aref references (* 2 index))) (e (aref references (+ 1 (* 2 index))))
                          (binding (loop for b = (gethash (name-hash rope s e) latest -1)
                                           then (aref bindings (+ b 3))
                                         while (>= b 0)
                                         when (let ((d (* 3 (aref bindings (+ b 1)))))
                                                (tuatara.text:rope-ranges-equal-p rope s e (aref definitions d)
                                                                                  (aref definitions (+ d 1))))
                                           return b))
                          (sealed (loop for k from (- (length stack) 1) downto 1 by 2
                                        when (= 1 (aref stack k)) return (1+ (floor k 2))
                                        finally (return 0)))
                          (capture (and binding (>= (aref bindings (+ binding 2)) sealed)
                                        (aref definitions (+ 2 (* 3 (aref bindings (+ binding 1)))))))
                          (kind (and capture (svref roles capture)))
                          (face (and kind (let ((known (svref faces capture)))
                                            (if (eql known 0)
                                                (setf (svref faces capture) (funcall face-of kind))
                                                known)))))
                     (when kind
                       (setf (gethash (range-key s e) resolved) t))
                     (when (and face (not (eq face :none)))
                       (setf ranges (range-cell s e face ranges)))))))
    (nreverse ranges)))

;;; Colours for display

(defparameter *syntax-slice-reach* (* 8 1024)
  "How much of a text before and after the lines being coloured is parsed with
them, in octets, while the parse of the whole text is not ready (a large file
just opened, or changed all through) or the text is too large to parse whole.
The lines shown are coloured at once from it, and as the whole text is parsed
once that parse is done.")

(defparameter *colours-kept* 8
  "How many answers of SYNTAX-HIGHLIGHTS are kept for one buffer: enough for
the parts of it every window shows in a frame.")

(defun kept-entry (syntax key)
  "The entry kept for SYNTAX's colours under KEY (KEPT-COLOURS), as (KEY .
COLOURS), or NIL when there is none."
  (assoc key (syntax-cache syntax) :test #'equal))

(defmacro keep-lately (key make place &key (most '*colours-kept*) (store nil store-p))
  "The value kept under KEY, compared with EQUAL, in PLACE, a list of (KEY .
VALUE); else the value the form MAKE gives, kept there first with the MOST - 1
\(*COLOURS-KEPT* when not given) kept latest before it, under STORE when given
\(a copy of a KEY made on the stack), else KEY. MAKE may change PLACE; what is
kept is put in front of what PLACE holds when it is done."
  (let ((k (gensym "KEY")) (hit (gensym "HIT")) (value (gensym "VALUE")))
    `(let* ((,k ,key)
            (,hit (assoc ,k ,place :test #'equal)))
       (if ,hit
           (cdr ,hit)
           (let ((,value ,make))
             (setf ,place (cons (cons ,(if store-p store k) ,value)
                                (loop for entry in ,place repeat (1- ,most) collect entry)))
             ,value)))))

(defun kept-colours (syntax key make)
  "The colours kept for SYNTAX under KEY, a list compared with EQUAL, which
may be made on the stack (a copy of it is what is kept); else those MAKE, a
function of no arguments, works out, then kept with the *COLOURS-KEPT* - 1
used most lately. Colours kept for an older tree of the text (a KEY beginning
with its generation) are never asked for again: the latest of them give
their room to the new ones (*SPARE-RANGES*), and the lists given out before
are then no longer to be read."
  (keep-lately key
               (let* ((generation (syntax-generation syntax))
                      (old (find-if (lambda (entry)
                                      (let ((made-for (first (car entry))))
                                        (and (integerp made-for) (/= made-for generation))))
                                    (syntax-cache syntax))))
                 (setf (syntax-cache syntax) (remove old (syntax-cache syntax)))
                 (let ((*spare-ranges* (cdr old))
                       (*capture-table* (or (syntax-capture-table syntax)
                                            (setf (syntax-capture-table syntax) (make-hash-table))))
                       (*local-room* (or (syntax-local-room syntax)
                                         (setf (syntax-local-room syntax) (make-local-room)))))
                   (funcall make)))
               (syntax-cache syntax)
               :store (copy-list key)))

(defun moved-position (position batches &optional (bias :after))
  "POSITION, a byte offset in the text before BATCHES (edits, oldest first),
moved to where its text went, BIAS as in TUATARA.TEXT:MAP-POSITION."
  (dolist (batch batches position)
    (setf position (tuatara.text:map-position position batch bias))))

(defun move-kept-ranges (entry batches start end new-key)
  "Move the colour ranges of ENTRY, colours kept as KEPT-COLOURS keeps them,
to where their text went after BATCHES (MOVED-POSITION), drop those left
empty or outside START below END, and keep the rest under NEW-KEY in ENTRY
itself. Returns them."
  (dolist (range (cdr entry))
    (setf (first range) (moved-position (first range) batches)
          (second range) (moved-position (second range) batches)))
  (setf (car entry) new-key
        (cdr entry) (delete-if (lambda (range)
                                 (or (>= (first range) (second range))
                                     (<= (second range) start) (>= (first range) end)))
                               (cdr entry))))

(defun moved-colours (syntax key)
  "The colours kept for SYNTAX's text before its latest edits, moved to where
their text went (TUATARA.TEXT:MAP-POSITION), when they were for the part the
edits made the one KEY asks for (as SYNTAX-HIGHLIGHTS makes it), and the
edits since are known (EDITS-SINCE); kept under KEY. NIL when there are
none such. Only the colours kept latest for those rules are looked at; they
are moved where they are, as they are never asked for again."
  (destructuring-bind (generation start end &rest rules) key
    (let ((entry (find-if (lambda (entry)
                            (let ((made-for (first (car entry))))
                              (and (integerp made-for) (< made-for generation)
                                   (equal (cdddr (car entry)) rules))))
                          (syntax-cache syntax))))
      (when entry
        (let ((batches (edits-since syntax (first (car entry)))))
          (when (and batches (= (moved-position (second (car entry)) batches) start)
                     (= (moved-position (third (car entry)) batches) end))
            (move-kept-ranges entry batches start end (copy-list key))))))))

(defun slice-highlights (syntax query faces start end injections)
  "The colours of SYNTAX's buffer text from octet START below END under QUERY,
from a parse of that text alone and *SYNTAX-SLICE-REACH* octets on either side
of it, as SYNTAX-HIGHLIGHTS gives them (no local names); NIL when it cannot be
parsed. Where the text is too large to parse whole, a parse of its lines that
takes too long or too much memory leaves it uncoloured from then on
\(SYNTAX-BROKEN), so that scrolling never waits on it again. Kept, as
SYNTAX-HIGHLIGHTS keeps its answers, while the text and lines are the same.
While typing goes on in a text whose slices are slow to parse
\(SLICE-PAUSED-P), the colours of the lines before the latest edits are moved
with them instead (MOVED-SLICE-COLOURS), and the lines parsed once it pauses.
Its colours, and those of the texts in other languages in it, are worked out
with what is kept for them for the text as it is (CALL-WITH-INJECTIONS-KEPT):
on the editor's thread, those that take longer than *QUICK-MATCHES-TIME* in
the background (OWN-COLOURS-LATER)."
  (let ((version (tuatara.buffer:buffer-version (syntax-buffer syntax))))
    (flet ((colours (round) (slice-part-colours syntax version query faces start end injections round)))
      (declare (dynamic-extent #'colours))
      (values (call-with-injections-kept (syntax-buffer syntax) version #'colours)))))

(defun slice-part-colours (syntax version query faces start end injections round)
  "The colours SLICE-HIGHLIGHTS gives for SYNTAX's text at VERSION, ROUND the
number CALL-WITH-INJECTIONS-KEPT gives with INJECTIONS, kept for it. On the
editor's thread (*LATER-INJECTED*) they are those OWN-COLOURS-LATER gives
from SLICE-COLOURS, a slice whose matches miss the time given coloured in
the background from a copy of the tree made of it, not parsed again."
  (let* ((key (list :slice version start end query faces (and injections (first injections))
                    (and injections (car *rules-generation*)) round))
         (hit (kept-entry syntax key)))
    (declare (dynamic-extent key))
    (if hit
        (cdr hit)
        (multiple-value-bind (moved found) (and (slice-paused-p syntax) (moved-slice-colours syntax key))
          (if found
              moved
              ;; none while its helper starts: shown once it has (BUFFER-HELPER-SOON)
              (let ((helper (buffer-helper-soon (syntax-buffer syntax))))
                (when helper
                  (kept-colours syntax key
                                (lambda ()
                                  (let ((rope (tuatara.text:version-rope version)))
                                    (if (and *injected-trees* *later-injected*)
                                        (slice-colours-later syntax helper rope query faces start end injections)
                                        (slice-colours syntax helper rope query faces start end
                                                       injections))))))))))))

(defun slice-colours-later (syntax helper rope query faces start end injections)
  "The colours SLICE-COLOURS gives for SYNTAX's text ROPE from octet START
below END, parsed in HELPER, on the editor's thread, as OWN-COLOURS-LATER
gives them: when the slice's matches miss the time given, the colours of
the part of it within the stretch holding START below END are worked out in
the background from a copy of its tree; when the frame's own time was spent
before it was parsed, the stretch's slice is parsed there instead, how long
it took and whether it failed noted as SLICE-COLOURS notes them once taken
in. Either way the slice is parsed once. Complexity: as SLICE-COLOURS."
  (let ((copy nil) (slice nil) (slice-from 0) (slice-to 0))
    (flet ((now (budget)
             (multiple-value-bind (colours tree text from to)
                 (slice-colours syntax helper rope query faces start end injections budget t)
               (setf copy tree slice text slice-from from slice-to to)
               colours))
           (later ()
             (multiple-value-bind (from to)
                 (colours-stretch (list (cons 0 (tuatara.text:rope-octet-length rope))) start end)
               (if copy
                   (let ((text slice) (at slice-from))
                     (values (max from slice-from) (min to slice-to)
                             (lambda (rope start end tree)
                               (slice-tree-colours tree text at rope query faces start end injections))
                             (shiftf copy nil)))
                   ;; not parsed here: the stretch's slice parsed in the background
                   (let ((grammar (syntax-grammar syntax)))
                     (values from to
                             (lambda (rope start end tree)
                               (declare (ignore tree))
                               (multiple-value-bind (colours why took)
                                   (slice-text-colours grammar rope query faces start end injections)
                                 (values colours (lambda () (note-slice-parse syntax why took)))))
                             nil))))))
      (declare (dynamic-extent #'now #'later))
      (let ((*helper* helper) (*parsing-buffer* (syntax-buffer syntax)))
        (unwind-protect (own-colours-later rope query faces injections nil start end nil #'now #'later)
          ;; not asked for: the copy let go
          (when copy (free-tree copy)))))))

(defun moved-slice-colours (syntax key)
  "The colours of lines of SYNTAX's text coloured from a slice before its
latest edits, moved to where their text went (TUATARA.TEXT:MAP-POSITION), when
those lines, so moved, hold the ones KEY asks for (as SLICE-HIGHLIGHTS makes
it); kept for KEY with :MOVED in place of :SLICE, never for KEY itself, so
that the lines are parsed once typing pauses. The latest such colours for the
same rules are the ones moved, those left outside the lines dropped. A second
value is true when there were such colours, NIL when there were none, or the
whole text was replaced since."
  (destructuring-bind (version start end &rest rules) (rest key)
    (let* ((moved-key (cons :moved (rest key)))
           (kept (kept-entry syntax moved-key))
           (entry (and (not kept)
                       (find-if (lambda (entry)
                                  (let ((made (car entry)))
                                    (and (member (first made) '(:slice :moved))
                                         (not (eq (second made) version))
                                         (equal (nthcdr 4 made) rules))))
                                (syntax-cache syntax))))
           (batches (and entry (tuatara.text:version-batches (second (car entry)) version))))
      (cond (kept (values (cdr kept) t))
            ;; text typed where the lines begin is in them
            ((and (consp batches)
                  (<= (moved-position (third (car entry)) batches :before) start)
                  (>= (moved-position (fourth (car entry)) batches) end))
             (values (move-kept-ranges entry batches start end (copy-list moved-key)) t))))))

(defun slice-colours (syntax helper rope query faces start end injections &optional budget keep)
  "The colours SLICE-HIGHLIGHTS works out for SYNTAX's text ROPE from octet
START below END, parsed in HELPER, as SLICE-TEXT-COLOURS gives them with
BUDGET and KEEP, its other values too; how long the parse took kept, and a
text too large to parse whole whose lines are too slow to parse left
uncoloured (SYNTAX-BROKEN)."
  (let ((*helper* helper)
        (*parsing-buffer* (syntax-buffer syntax)))
    (multiple-value-bind (colours why took copy slice from to)
        (slice-text-colours (syntax-grammar syntax) rope query faces start end injections budget keep)
      (note-slice-parse syntax why took)
      (values colours copy slice from to))))

(defun note-slice-parse (syntax why took)
  "Note a parse of a slice of SYNTAX's text that took TOOK, an internal real
time, or NIL, and failed for WHY, or NIL: how long it took kept, and a text
too large to parse whole whose lines are too slow to parse left uncoloured
\(SYNTAX-BROKEN). On the editor's thread."
  (when took (setf (syntax-slice-cost syntax) took))
  (when (and why (syntax-too-big syntax))
    (setf (syntax-broken syntax) why)))

(defun slice-text-colours (grammar rope query faces start end injections &optional budget keep)
  "The colours of the text ROPE from octet START below END under QUERY and
FACES, from a parse in GRAMMAR of that text and *SYNTAX-SLICE-REACH* octets on
either side of it, as SLICE-TREE-COLOURS gives them with BUDGET. As values:
the colours, NIL when the slice could not be parsed; why not, as
PARSE-RANGES says; the internal real time the parse took, NIL when there was
none; and with KEEP, when the matches were given up (*MATCHES-GIVEN-UP*), a
copy of the slice's tree (COPY-TREE-POINTER), the slice, and the octets of
ROPE it holds from and below. Complexity: O(the slice) besides the helper's
work."
  (let* ((bytes (tuatara.text:rope-octet-length rope))
         (from (injection-cut rope (max 0 (- start *syntax-slice-reach*))))
         (to (let ((reach (+ end *syntax-slice-reach*)))
               (if (>= reach bytes) bytes (max end (injection-cut rope reach)))))
         (arrived (tuatara.text:rope-arrived-around rope start from to))
         (from (car arrived))
         (to (cdr arrived))
         ;; the slice is parsed as a text of its own, its places then moved to the buffer's
         ;; and its lines counted when the buffer's are not yet: a few thousand octets
         (slice (and (< from to) (tuatara.text:index-rope (tuatara.text:rope-slice rope from to) :threads 1)))
         (began (get-internal-real-time))
         (why nil)
         (took nil)
         (copy nil)
         (tree (when slice
                 (multiple-value-bind (tree reason) (parse-ranges grammar slice (list (cons 0 (- to from))))
                   (setf took (- (get-internal-real-time) began) why reason)
                   tree))))
    (values
     (when tree
       (unwind-protect
            (prog1 (slice-tree-colours tree slice from rope query faces start end injections budget)
              (when (and keep *matches-given-up* (car *matches-given-up*))
                (setf copy (copy-tree-pointer tree))))
         (free-tree tree)))
     why took copy (and copy slice) from to)))

(defun slice-tree-colours (tree slice from rope query faces start end injections &optional budget)
  "The colours of ROPE's octets START below END under QUERY and FACES, from
TREE, the tree of SLICE, ROPE's text from octet FROM, with those of the texts
in other languages INJECTIONS finds in it: the matches of the text's own
rules with the full time, or with BUDGET, a cell as *OWN-FRAME* is, with what
is left of it (CALL-NOTING-GIVEN-UP is told when they miss it). Any thread
holding TREE may ask. Complexity: O(the colours) besides the helper's work."
  (let ((low (- start from)) (high (- end from)) (frame *quick-matches-end*)
        (*quick-matches* (and budget t)) (*quick-matches-end* budget))
    (nconc (loop for (s e face) in (rich-highlights query tree slice low high faces)
                 collect (list (+ s from) (+ e from) face))
           ;; the texts in other languages, unless the own matches were given up: all in the background then
           (and injections (not (and budget *matches-given-up* (car *matches-given-up*)))
                (slice-injected-colours injections tree slice from rope start end frame)))))

(defun whole-text-offsets-p (rope)
  "True when texts in other languages in ROPE can be worked out by their
places in it: its lines are counted, and its offsets fit a RANGE-KEY."
  (and (tuatara.text:rope-indexed-p rope)
       (< (tuatara.text:rope-octet-length rope) (1- (ash 1 +range-key-bits+)))))

(defun slice-injected-colours (injections tree slice from rope start end &optional (texts-end *quick-matches-end*))
  "The colours of the texts in other languages INJECTIONS finds in TREE, the
tree of SLICE, ROPE's text from octet FROM, for ROPE's octets START below END:
found in the slice, then worked out as LAYERS-HIGHLIGHTS works them out, with
what is kept for them (CALL-WITH-INJECTIONS-KEPT): on the editor's thread,
parsed and coloured in the background. They are worked out in ROPE, so that
those of a text whole in two slices are kept for both, or in SLICE where
ROPE's own places cannot be used (WHOLE-TEXT-OFFSETS-P). The texts' matches
get the budget TEXTS-END, the query finding them the one in force."
  (destructuring-bind (query resolve) injections
    (let ((low (- start from)) (high (- end from)))
      (multiple-value-bind (window-from window-to) (injection-window slice low high)
        (let ((layers (let ((*injected-children* nil))
                        ;; the slice's own tree, made for this one use: nothing of it kept
                        (injection-layers query tree slice low high window-from window-to from))))
          (when layers
            ;; worked out on their own: matches given up for them not told around
            (let ((*matches-given-up* nil) (*quick-matches-end* texts-end))
              (if (whole-text-offsets-p rope)
                  (loop for colours in (layers-highlights resolve
                                                          (loop for (name ranges) in layers
                                                                collect (list name
                                                                              (loop for (s . e) in ranges
                                                                                    collect (cons (+ s from)
                                                                                                  (+ e from)))))
                                                          rope start end 1)
                        nconc colours)
                  (loop for colours in (layers-highlights resolve
                                                          (loop for layer in layers collect (append layer (list from)))
                                                          slice low high 1)
                        nconc (loop for (s e face) in colours collect (list (+ s from) (+ e from) face)))))))))))

(defun syntax-highlights (syntax query faces parts &optional injections locals)
  "The syntax colours of SYNTAX's buffer text in PARTS, each (START . END) in
octets, in order, under QUERY: a list of the colours of each part, lists of
\(START END FACE) ranges to paint in order, a part with none left out. It is
NIL while there is no tree. The tree is made ready once for all the parts, so
that their colours are of the same tree. FACES holds the face of each capture
of QUERY by number (see RICH-HIGHLIGHTS).
INJECTIONS, when given, is (RULES RESOLVE). RULES is the language's injection
rules. RESOLVE is a function of a language's name as they name it. For a
language this editor colours, it returns six values: its grammar, colouring
query, faces, injection rules, rules for local names and the function giving
the face of each kind of definition (as LOCALS below). It returns NIL for one
it does not colour. The text in another language is then coloured as that
language, over the colours of the text around it.
LOCALS, when given, is (RULES FACE-OF): the language's rules for local names
and the face of each kind of definition (see LOCAL-HIGHLIGHTS). A name defined
earlier in a scope around it is then coloured as its definition is.
Waits a moment for a parse under way (see *SYNTAX-WAIT*). While there is no
tree yet, or the text is too large to parse whole, the colours are those of a
parse of these lines alone (SLICE-HIGHLIGHTS). The answers for the last few
parts asked for are kept (KEPT-COLOURS) and given again while nothing they
depend on has changed. The lists of the parts are lent until the text changes
or is parsed again, their room then taken by the next colours worked out. On
the editor's thread a part longer than a stretch of colours worked out in the
background is worked out piece by piece (MAP-STRETCH-PIECES), so that each
piece's colours come from the background on their own, and the parts share
one frame's budget for their own colours unless a frame is drawn
\(*OWN-FRAME*)."
  (let* ((tree (syntax-ready-tree syntax))
         (pieces (not (waiting-allowed-p)))
         ;; the parts asked for at once share one budget for their own colours
         (*own-frame* (or *own-frame* (and pieces (list nil (current-own-frame))))))
    (flet ((colours (start end)
             (cond (tree (part-highlights syntax tree query faces start end injections locals))
                   ((not (syntax-broken syntax))
                    (slice-highlights syntax query faces start end injections)))))
      (declare (dynamic-extent #'colours))
      (when pieces
        (let ((kept (tuatara.buffer:buffer-local (syntax-buffer syntax) :injections-kept)))
          (when kept
            (loop for (start . end) in parts do (note-own-shown kept start end)))))
      (loop for (start . end) in parts
            ;; on the editor's thread a part longer than a stretch piece by piece, each of its own
            for colours = (if (and pieces (stretches-apart-p start end))
                              (loop for piece in (map-stretch-pieces #'colours start end) append piece)
                              (colours start end))
            when colours collect colours))))

(defun part-highlights (syntax tree query faces start end injections locals)
  "The colours of SYNTAX's text from octet START below END, TREE its tree made
ready, as SYNTAX-HIGHLIGHTS gives those of a part, worked out with what is
kept for the colours of its texts in other languages and for its own worked
out in the background (CALL-WITH-INJECTIONS-KEPT)."
  (flet ((colours (round) (part-colours syntax tree query faces start end injections locals round)))
    (declare (dynamic-extent #'colours))
    (values (call-with-injections-kept (syntax-buffer syntax) (syntax-generation syntax) #'colours :kind :tree))))

(defun part-colours (syntax tree query faces start end injections locals round)
  "The colours PART-HIGHLIGHTS gives, ROUND the number CALL-WITH-INJECTIONS-KEPT
gives, kept for it. On the editor's thread (*LATER-INJECTED*) they are those
OWN-COLOURS-LATER gives from OWN-COLOURS; elsewhere the matches of the
text's own rules get the full time."
  (let ((key (list (syntax-generation syntax) start end query faces
                   (and injections (first injections)) (and locals (first locals))
                   (and injections (car *rules-generation*)) round)))
    ;; on the stack: a copy is made only to be kept
    (declare (dynamic-extent key))
    ;; the text edited and not parsed yet: those of before moved with it,
    ;; worked out once the parse is done
    (let ((job (syntax-job syntax)))
      (when (and job (not (parse-job-refresh job)))
        (let ((moved (moved-colours syntax key)))
          (when moved (return-from part-colours moved)))))
    (kept-colours
     syntax key
     (lambda ()
       (let ((*helper* (or (syntax-helper syntax) :none))
             (*parsing-buffer* (syntax-buffer syntax))
             (rope (syntax-rope syntax))
             (grammar (syntax-grammar syntax)))
         (if (and *injected-trees* *later-injected*)
             (flet ((now (budget)
                      (own-colours tree rope query faces injections locals (locals-from tree rope grammar locals start)
                                   start end budget))
                    (later ()
                      (multiple-value-bind (from to)
                          (colours-stretch (list (cons 0 (tuatara.text:rope-octet-length rope))) start end)
                        (values from to
                                (lambda (rope start end tree)
                                  ;; where local names begin found from the copy of the tree, in the background
                                  (own-colours tree rope query faces injections locals
                                               (locals-from tree rope grammar locals start) start end))
                                nil))))
               (declare (dynamic-extent #'now #'later))
               (own-colours-later rope query faces injections locals start end tree #'now #'later))
             (own-colours tree rope query faces injections locals (locals-from tree rope grammar locals start)
                          start end)))))))

(defun locals-from (tree rope grammar locals start)
  "Where the definitions of local names are looked for from for the colours of
the text from octet START, TREE its tree in GRAMMAR, with LOCALS, (RULES
FACE-OF): the start of the top-level form holding START, no more than
*LOCALS-REACH* before it. NIL without LOCALS. Any thread holding TREE may
ask. Complexity: one request to the helper (TREE-ANCESTRY)."
  (and locals
       (let* ((chain (tree-ancestry tree grammar (tuatara.text:rope-octet-length rope) start start))
              (from (if (rest chain) (tree-node-start (car (last chain 2))) start)))
         (max (min from start) (- start *locals-reach*)))))

(defun own-colours (tree rope query faces injections locals local-from start end &optional budget)
  "The colours of the text ROPE, TREE its tree, from octet START below END
under QUERY and FACES, as PART-HIGHLIGHTS gives them: with LOCALS, (RULES
FACE-OF), those of its local names, their definitions looked for from octet
LOCAL-FROM; with INJECTIONS, those of the texts in other languages in it, as
INJECTED-HIGHLIGHTS gives them. The matches of all three rules are asked for
in one request, with the full time; with BUDGET, a cell as *OWN-FRAME* is,
with what is left of its *QUICK-MATCHES-TIME*, as is any other request of
the text's own rules, a part whose matches miss it left without them
\(CALL-NOTING-GIVEN-UP is told). Complexity: O(the colours), besides the
helper's work."
  (let ((frame *quick-matches-end*))
    (flet ((colours ()
             (multiple-value-bind (local-ranges local-references)
                 (and locals (local-highlights (first locals) tree rope local-from start end (second locals)))
               ;; the local names known first, for the rules' #is-not? local
               (nconc (let ((*local-references* local-references))
                        (rich-highlights query tree rope start end faces))
                      local-ranges
                      ;; the texts in other languages: the budget of the frame drawn for them
                      (and injections (injected-highlights injections tree rope start end 1 frame))))))
      (declare (dynamic-extent #'colours))
      (let ((*quick-matches* (and budget t))
            (*quick-matches-end* budget))
        (call-with-prefetched-matches
         (tree-helper tree) (remove nil (list (and locals (list (first locals) tree local-from end))
                                              (list query tree start end)
                                              (and injections (list (first injections) tree start end))))
         #'colours)))))

(defun own-budget-spent-p (frame)
  "True when the time for the matches of the buffers' own colours of FRAME, a
cell as *OWN-FRAME* is, has been spent, or a part's were given up."
  (let ((end (car frame)))
    (and end (tuatara.runtime:deadline-passed-p end))))

(defun own-colours-later (rope query faces injections locals start end tree now later)
  "The colours of a buffer's text ROPE from octet START below END under QUERY,
FACES, INJECTIONS and LOCALS, on the editor's thread (*LATER-INJECTED*):
those worked out in the background for the stretch holding them
\(OWN-ENTRIES) when there are; none while that work is under way or waits;
else those NOW, a function of the frame's own budget (*OWN-FRAME*), finds in
what is left of it. When the frame's own budget is spent, or the matches of
the text's own rules miss it, the colours are worked out in the background
with the full time and shown when ready, kept while the text is the same:
LATER, a function of no arguments, gives that work as four values, the octets
it colours from and below, the function doing it as INJECTED-PARSE takes it
and a copy of the tree it is given made already, or NIL; or NIL when it
cannot be asked for now. TREE is copied for it otherwise, as it starts.
After *LATER-COLOURS-FAILURES* failures there, they are not asked for in the
background again until the text changes, the colours NOW finds shown while
the budget lasts. So a frame waits for the own colours' matches about
*QUICK-MATCHES-TIME* in all. Complexity: O(the colours and the entries kept)
besides NOW."
  (let* ((kept *later-injected*)
         (frame *own-frame*)
         (key (list :own query faces (first injections) (first locals) (car *rules-generation*)))
         (noted (list nil)))
    (declare (dynamic-extent key noted))
    (own-entries kept key)
    (let* ((entry (own-entry kept start end (second frame)))
           (value (third entry))
           (failed (and (numberp value) (>= value *later-colours-failures*))))
      (flet ((ask ()
               (unless failed
                 (multiple-value-bind (from to work copy) (funcall later)
                   (when work
                     (ask-later kept (current-helper) rope
                                (list* (make-layer-work :key (copy-list key)
                                                        :ranges (list (cons 0 (tuatara.text:rope-octet-length rope)))
                                                        :colours query :faces faces :tree (and (not copy) tree)
                                                        :wanted (second frame))
                                       work from to (and copy (list copy)))))))))
        (cond ((kept-layer-p value) (kept-layer-ranges value 0 start end))
              ((own-pending-p kept key start end) nil)
              ;; the frame's own time spent: this part in the background without asking
              ((own-budget-spent-p frame) (ask) nil)
              (t
               (let ((colours (let ((*matches-given-up* noted)) (funcall now frame))))
                 (when (car noted)
                   ;; the rest of the frame's own parts go to the background without asking
                   (setf (car frame) (get-internal-real-time))
                   (ask))
                 colours)))))))
