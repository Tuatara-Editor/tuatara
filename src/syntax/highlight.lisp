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
     query tree rope start end)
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
        ;; seven numbers for each node holding such text: its match's pattern,
        ;; 0 when all its children count, 1 when only its named ones are left
        ;; out, else 2; the part of it wanted; its start, end and symbol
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
     query tree rope start end)
    (and (plusp count)
         (make-injection-texts tree properties (nreverse found) texts count asked))))

(defun injection-texts-children (all helper)
  "The children of the nodes of each of ALL, INJECTION-TEXTS of trees HELPER
holds, that need them, asked for in one request: two values as
NODE-CHILDREN-MANY gives them, in the order of ALL; NIL when none are asked
for or they cannot be had."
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
        (node-children-many helper nodes asked)))))

(defun injection-texts-layers (found pairs starts first)
  "The texts of FOUND, INJECTION-TEXTS, as INJECTION-LAYERS gives them, the
children of its nodes that need them in PAIRS from the FIRST of STARTS on
\(INJECTION-TEXTS-CHILDREN); the whole of each node's text when PAIRS is NIL."
  (let ((texts (injection-texts-texts found))
        (properties (injection-texts-properties found))
        (combined '()) (layers '()) (i 0) (j first))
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
                       (setf (cdr entry) (append (cdr entry) ranges))
                       (push (cons (cons pattern name) ranges) combined)))
                 (push (list name (tuatara.text:merge-ranges ranges)) layers)))
    (dolist (entry (reverse combined) layers)
      (push (list (cdar entry) (tuatara.text:merge-ranges (cdr entry))) layers))))

(defun injection-layers (query tree rope start end &optional (from 0) (to most-positive-fixnum))
  "The texts in another language that QUERY, a language's injection rules,
finds in TREE (the tree of ROPE) touching octets START below END: a list of
(NAME RANGES), NAME the language as the rules name it, or as (:SHEBANG LINE)
or (:FILENAME NAME) where a #! line or a file name says which, and RANGES its
text, each (START . END), in order, of it only what lies from FROM below TO:
all of a node's text when the rules include its children, the parts between
its named children when they include its unnamed ones, else the parts
between all its children. What the matches of one pattern that combines its
texts find is one text."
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
                                                 :budget (parse-memory-limit (loop for (start . end) in ranges
                                                                                   sum (- end start))))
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
coloured is parsed with them, in octets: enough for its colours there to be
right, while a very long one (a code block of megabytes) costs no more than a
short one.")

(defun injection-cut (rope byte)
  "Where to cut a text in another language near BYTE of ROPE: the start of
BYTE's line when it is near, else a character boundary."
  (let ((newline (tuatara.text:rope-find-line-end-backward rope :start (max 0 (- byte 4096)) :end byte)))
    (if newline (1+ newline) (tuatara.text:rope-char-start rope byte))))

(defparameter *locals-reach* (* 256 1024)
  "How far before the lines being coloured the definitions of local names
are looked for, in octets: a name defined further back, as a parameter of a
function of many thousands of lines can be, keeps the colour it has.")

(defvar *injected-trees* nil
  "While SYNTAX-HIGHLIGHTS colours a buffer's text, the table of the trees of
the text in other languages in it already parsed (KEEP-INJECTED-TREES); NIL
elsewhere, each such tree then parsed for the one use.")

(defparameter *injected-trees-kept* 64
  "The most trees of text in other languages kept for one buffer's colours:
past them, those kept are let go and parsed again as they are needed.")

(defun forget-injected-trees (syntax)
  "Let go of the trees of text in other languages kept for SYNTAX's colours."
  (let ((kept (syntax-injected syntax)))
    (when kept
      (maphash (lambda (key tree) (declare (ignore key)) (when tree (free-tree tree))) (cdr kept))
      (setf (syntax-injected syntax) nil))))

(defun keep-injected-trees (syntax)
  "The table of the trees of text in other languages parsed for SYNTAX's
colours, by language name and ranges, for its tree as it is now: those parsed
for an earlier tree, or past *INJECTED-TREES-KEPT*, let go first. So the
text in other languages a window shows is parsed once for each change of
the text, not again each time the window scrolls."
  (let ((kept (syntax-injected syntax)))
    (when (and kept (or (/= (car kept) (syntax-generation syntax))
                        (>= (hash-table-count (cdr kept)) *injected-trees-kept*)))
      (forget-injected-trees syntax))
    (cdr (or (syntax-injected syntax)
             (setf (syntax-injected syntax) (cons (syntax-generation syntax) (make-hash-table :test 'equal)))))))

(defvar *injected-colours* nil
  "While SYNTAX-HIGHLIGHTS colours a buffer's text, the colours of the texts
in other languages in it worked out lately, by their text (KEPT-LAYER); NIL
elsewhere, none kept.")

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
them."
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
       (<= (loop for (s . e) in ranges sum (- e s)) *injected-text-most*)))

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

(defun kept-layer-ranges (kept base)
  "The colours KEPT, a KEPT-LAYER, for its text when it starts at octet BASE,
in the room of *SPARE-RANGES* where there is some (RANGE-CELL)."
  (let* ((head (list nil)) (tail head))
    (loop for (s e face) in (kept-layer-colours kept)
          do (setf tail (setf (cdr tail) (range-cell (+ s base) (+ e base) face nil))))
    (cdr head)))

(define-record (layer-work (:constructor make-layer-work) (:copier nil))
  "What LAYERS-HIGHLIGHTS works with for one text in a language: its NAME,
GRAMMAR and RANGES; its colouring rules COLOURS and their FACES; its rules
for text in yet other languages, INNER, and for local names, LOCALS, with
FACE-OF giving the face of each kind of definition and LOCAL-FROM where
local names are looked for from; KEY, what its tree is kept by, and TREE,
that tree when kept. KEPT is the colours kept for its text (KEPT-LAYER), its
text then starting at octet BASE, and nothing else is needed."
  (name nil :documentation "The language of the text, as the rules name it.")
  (grammar nil :documentation "The grammar the text is parsed with.")
  (ranges nil :documentation "The text's ranges, each (START . END).")
  (colours nil :documentation "The language's colouring rules.")
  (faces nil :documentation "The faces of the colouring rules' captures.")
  (inner nil :documentation "The rules for text in yet other languages, or NIL.")
  (locals nil :documentation "The rules for local names, or NIL.")
  (face-of nil :documentation "The face of each kind of definition, or NIL.")
  (local-from 0 :documentation "Where local names are looked for from.")
  (key nil :documentation "What the text's tree is kept by, or NIL.")
  (tree nil :documentation "The text's tree when kept, or NIL.")
  (kept nil :documentation "The colours kept for the text (KEPT-LAYER), or NIL.")
  (base 0 :documentation "Where the text starts, for colours kept."))

(setf (documentation 'make-layer-work 'function) "Return a LAYER-WORK of what its keys say.")

(defun resolve-layers (resolve layers helper where rope start end depth)
  "For each of LAYERS, (NAME RANGES), its LAYER-WORK, or NIL for one not to
be coloured: what RESOLVE gives for its language, or the colours kept for its
text, or the tree kept of it, HELPER parsing, its grammar off for WHERE. As a
second value, true unless a text is to be tried again later."
  (let ((settled t))
    (values
     (loop for (name ranges) in layers
           collect (multiple-value-bind (grammar colours faces inner locals face-of) (funcall resolve name)
                     ;; no helper yet, or a parse that went wrong this time: tried again later
                     (unless helper (setf settled nil))
                     (and helper grammar colours ranges (not (grammar-off-p grammar where))
                          (let ((kept (kept-layer name colours faces depth rope ranges start end))
                                (key (and *injected-trees* (list name ranges))))
                            (if kept
                                (make-layer-work :kept kept :base (car (first ranges)))
                                (multiple-value-bind (tree known)
                                    (if key (gethash key *injected-trees*) (values nil nil))
                                  (when (and known (null tree)) (setf settled nil))
                                  (and (or tree (not known))
                                       (make-layer-work :name name :grammar grammar :ranges ranges
                                                        :colours colours :faces faces
                                                        :inner (and inner (< depth *injection-depth*) inner)
                                                        :locals (and face-of locals) :face-of face-of
                                                        :key key :tree tree
                                                        :local-from (max (car (first ranges))
                                                                         (- start *locals-reach*))))))))))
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
                   (parse-memory-limit (loop for (s . e) in (layer-work-ranges layer) sum (- e s)))))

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

(defvar *later-syntax* nil
  "While PART-HIGHLIGHTS colours a buffer's text on the editor's thread, its
SYNTAX: the texts in other languages whose trees are not kept are then parsed
in the background (START-INJECTED-PARSE), and shown without their colours
until they are; NIL elsewhere, each such text parsed when asked.")

(define-record (injected-parse (:constructor make-injected-parse (generation grammars keys host)) (:copier nil))
  "Texts in other languages of a buffer parsed in the background for its
colours (START-INJECTED-PARSE): in GRAMMARS, the trees then kept by KEYS for
the buffer's tree of GENERATION. TREES is (TREE WHY) for each once FINISHED,
as PARSE-TEXTS gives them; HOST is woken then; THREAD does the parsing."
  (generation 0 :read-only t :documentation "The generation of the buffer's tree the texts are of.")
  (grammars '() :read-only t :documentation "The grammar of each text.")
  (keys '() :read-only t :documentation "What the tree of each text is kept by, as (NAME RANGES).")
  (host nil :read-only t :documentation "The host woken once the parse is done, or NIL.")
  (thread nil :documentation "The thread parsing the texts.")
  (trees '() :documentation "(TREE WHY) for each text once parsed.")
  (finished nil :documentation "True once the texts are parsed."))

(setf (documentation 'make-injected-parse 'function)
      "An INJECTED-PARSE of texts in GRAMMARS kept by KEYS, for GENERATION, waking HOST.")

(defun start-injected-parse (syntax helper rope layers)
  "Parse in the background, in HELPER, the texts of ROPE that LAYERS, each a
LAYER-WORK with no tree kept, hold, for SYNTAX's tree as it is now: the trees
are kept once the editor takes them in (TAKE-IN-INJECTED-PARSE), and the
editor is woken then. Nothing is started while another such parse of SYNTAX
runs. Returns at once."
  (unless (syntax-injected-parse syntax)
    (let ((parse (make-injected-parse (syntax-generation syntax) (mapcar #'layer-work-grammar layers)
                                      (mapcar #'layer-work-key layers) tuatara.runtime:*host*))
          (parses (loop for layer in layers
                        collect (make-text-parse (layer-work-grammar layer) (layer-work-ranges layer) nil '()
                                                 *injection-time-limit*
                                                 (parse-memory-limit (loop for (s . e) in (layer-work-ranges layer)
                                                                           sum (- e s))))))
          (buffer (syntax-buffer syntax)))
      (setf (syntax-injected-parse syntax) parse
            (injected-parse-thread parse)
            (tuatara.runtime:make-guarded-thread
             (lambda ()
               ;; counted until its trees are handed over and the editor woken
               (tuatara.runtime:counting-pending-work
                 (let ((*helper* helper)
                       (*parsing-buffer* buffer)
                       (trees :none))
                   ;; handed over however the parse ends, a lack of memory too: each text then failed
                   (unwind-protect
                        (setf trees (handler-case (parse-texts rope parses #'identity :helper helper)
                                      (error () :none)))
                     (when (eq trees :none)
                       (setf trees (mapcar (lambda (parse) (declare (ignore parse)) (list nil :failed)) parses)))
                     (let ((current (sb-thread:with-mutex ((syntax-lock syntax))
                                      (setf (injected-parse-trees parse) trees
                                            (injected-parse-finished parse) t)
                                      (sb-thread:condition-broadcast (syntax-done syntax))
                                      (eq (syntax-injected-parse syntax) parse))))
                       (if current
                           (when (injected-parse-host parse)
                             (tuatara.runtime:ignoring-errors-reported ("waking the editor after parsing text in ~a"
                                                                        (tuatara.buffer:buffer-name buffer))
                               (tuatara.runtime:host-wake (injected-parse-host parse))))
                           ;; given up on meanwhile: nobody takes the trees in
                           (loop for (tree) in trees when tree do (free-tree tree))))))))
             :name "tuatara parse of text in another language")))))

(defun take-in-injected-parse (syntax &key (wait 0) (round t))
  "Keep the trees of SYNTAX's texts in other languages parsed in the
background, once that parse is done, waiting at most WAIT seconds for it:
those for its tree as it is now in the table KEEP-INJECTED-TREES gives, the
rest let go, and a text that could not be parsed noted as NOTE-PARSE-FAILURE
notes it. With ROUND, SYNTAX's colours of texts in other languages are worked
out again (SYNTAX-INJECTED-ROUND). True when trees were taken in. On the
editor's thread."
  (let ((parse (syntax-injected-parse syntax)))
    (when parse
      ;; the lock held throughout, a wait that times out too (TUATARA.RUNTIME:WAIT-ON-UNTIL)
      (sb-thread:with-mutex ((syntax-lock syntax))
        (if (tuatara.runtime:wait-on-until (syntax-done syntax) (syntax-lock syntax)
                                           (lambda () (injected-parse-finished parse)) wait)
            (setf (syntax-injected-parse syntax) nil)
            (setf parse nil)))
      (when parse
        (let ((current (= (injected-parse-generation parse) (syntax-generation syntax)))
              (*parsing-buffer* (syntax-buffer syntax)))
          (if current
              (let ((table (keep-injected-trees syntax)))
                (loop for (tree why) in (injected-parse-trees parse)
                      for key in (injected-parse-keys parse)
                      for grammar in (injected-parse-grammars parse)
                      do (note-parse-failure grammar why (syntax-helper syntax))
                         (setf (gethash key table) tree))
                (when round (incf (syntax-injected-round syntax)))
                t)
              (progn (loop for (tree) in (injected-parse-trees parse) when tree do (free-tree tree))
                     nil)))))))

(defun abandon-injected-parse (syntax)
  "Give up on the texts of SYNTAX in other languages being parsed in the
background: their trees are let go once parsed. Returns the thread parsing
them, or NIL."
  (let ((parse nil) (finished nil))
    (sb-thread:with-mutex ((syntax-lock syntax))
      (setf parse (shiftf (syntax-injected-parse syntax) nil)
            finished (and parse (injected-parse-finished parse))))
    (when finished
      (loop for (tree) in (injected-parse-trees parse) when tree do (free-tree tree)))
    (and parse (not finished) (injected-parse-thread parse))))

(defun layers-highlights (resolve layers rope start end depth)
  "The colours of each of LAYERS, (NAME RANGES), the text of ROPE in RANGES
read as the language NAME, as LANGUAGE-HIGHLIGHTS gives them: a list of
them, in the order of LAYERS. Those of one depth are parsed and their rules'
matches found in one request, and the children of the nodes holding text in
yet other languages in them asked for in one more. The colours of a text
worked out before for the same octets (KEPT-LAYER) are given again, the text
not parsed; those of a text are kept only when it, and every text in yet
other languages in it, was parsed or is not to be (its grammar off). As a
second value, true when that holds for all of LAYERS."
  (let* ((helper (current-helper))
         (where (or *parsing-buffer* helper))
         (asked layers))
    (multiple-value-bind (layers settled) (resolve-layers resolve layers helper where rope start end depth)
      ;; on the editor's thread, a text whose tree is not kept is parsed in the background, waited for a moment
      (let ((syntax *later-syntax*)
            (fresh (and *later-syntax* *injected-trees* (= depth 1)
                        (remove-if-not (lambda (layer)
                                         (and layer (not (layer-work-kept layer)) (null (layer-work-tree layer))
                                              (layer-work-key layer)))
                                       layers))))
        (when fresh
          ;; a parse of another buffer's tree, or of an older tree, ended meanwhile: one more for these
          (loop repeat 2
                do (start-injected-parse syntax helper rope fresh)
                   (when (take-in-injected-parse syntax :wait *syntax-wait* :round nil)
                     (return-from layers-highlights (layers-highlights resolve asked rope start end depth)))
                while (null (syntax-injected-parse syntax)))
          ;; shown without their colours, given once parsed (TAKE-IN-INJECTED-PARSE)
          (setf layers (substitute-if nil (lambda (layer) (member layer fresh)) layers)
                settled nil)))
      (let ((wanted (remove-if (lambda (layer) (or (null layer) (layer-work-kept layer))) layers)))
        (flet ((all-colours (results)
                 ;; the colours of each of LAYERS, kept or worked out now, of a list of those worked out
                 (loop for layer in layers
                       collect (cond ((null layer) nil)
                                     ((layer-work-kept layer)
                                      (kept-layer-ranges (layer-work-kept layer) (layer-work-base layer)))
                                     (t (pop results))))))
          (if (null wanted)
              (values (all-colours '()) settled)
              (parse-texts rope
                           (loop for layer in wanted collect (layer-parse layer start end))
                           ;; in HELPER, the current one
                           (lambda (trees)
                             (multiple-value-bind (results settled)
                                 (parsed-layers-highlights resolve wanted trees helper where rope start end depth
                                                           settled)
                               (values (all-colours results) settled))))))))))

(defun layers-within (wanted trees rope start end)
  "For each of WANTED, the layers being worked out, and its tree of TREES,
the layers of the text in yet other languages in it from octet START below
END of ROPE, as INJECTION-TEXTS-LAYERS gives them, NIL for none; the children
of the nodes holding them asked for in one request. NIL when none has any."
  (let* ((from (injection-cut rope (max 0 (- start *injection-reach*))))
         (to (tuatara.text:rope-char-start rope (min (tuatara.text:rope-octet-length rope) (+ end *injection-reach*))))
         (found (loop for layer in wanted
                      for tree in trees
                      collect (let ((inner (layer-work-inner layer)))
                                (and tree inner (find-injection-texts inner tree rope start end from to)))))
         (all (remove nil found)))
    (when all
      (multiple-value-bind (pairs starts)
          (injection-texts-children all (tree-helper (injection-texts-tree (first all))))
        (let ((first 0))
          (loop for texts in found
                collect (when texts
                          (prog1 (injection-texts-layers texts pairs starts first)
                            (incf first (injection-texts-asked texts))))))))))

(defun parsed-layers-highlights (resolve wanted trees helper where rope start end depth settled)
  "The colours of each of WANTED, the layers being worked out, from TREES, as
PARSE-TEXTS gave them parsed in HELPER for WHERE, with those of the text in yet
other languages in them (LAYERS-HIGHLIGHTS at DEPTH one deeper), a list in the
order of WANTED. A tree of a text in another language is kept for it, any
other let go once done, and the colours of a text kept for the same text again
when nothing in it is still to be parsed. As a second value, SETTLED, or NIL
when a text was not parsed and is to be tried again."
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
                           collect (and tree (layer-own-colours layer tree rope start end))))
                (inner-layers (layers-within wanted trees rope start end))
                (inner-settled t)
                (inner (and inner-layers
                            (multiple-value-bind (colours all-settled)
                                (layers-highlights resolve (loop for list in inner-layers append list)
                                                   rope start end (1+ depth))
                              (unless all-settled (setf inner-settled nil settled nil))
                              colours)))
                (results (loop for colours in own
                               for list in (or inner-layers (make-list (length own)))
                               collect (nconc colours (loop repeat (length list) nconc (pop inner))))))
           ;; those of a text parsed kept for the same text again, unless a text in
           ;; yet other languages in it is to be parsed again
           (loop for layer in wanted
                 for tree in trees
                 for colours in results
                 for list in (or inner-layers (make-list (length wanted)))
                 when (and tree (or inner-settled (null list)))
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

(defun injected-highlights (injections tree rope start end &optional (depth 1))
  "The colours of the text in other languages that INJECTIONS finds in TREE (the
tree of ROPE) from octet START below END, as RICH-HIGHLIGHTS gives them, a
name defined earlier in the same text coloured as its definition where the
language has rules for local names. See SYNTAX-HIGHLIGHTS for INJECTIONS."
  (destructuring-bind (query resolve) injections
    (let ((layers (injection-layers query tree rope start end
                                    (injection-cut rope (max 0 (- start *injection-reach*)))
                                    (tuatara.text:rope-char-start rope (min (tuatara.text:rope-octet-length rope)
                                                                             (+ end *injection-reach*))))))
      (and layers
           (loop for colours in (layers-highlights resolve layers rope start end depth)
                 nconc colours)))))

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
     query tree rope from end)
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

(defvar *rules-generation* (list 0)
  "How many times a language's rules for colouring have been compiled, in its
car: colours kept for a text with other languages in it (a Markdown file's
code, an Org note's) are made again when it grows, those made while one of
those languages' rules was not yet at hand among them.")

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
(*COLOURS-KEPT* when not given) kept latest before it, under STORE when given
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
with them instead (MOVED-SLICE-COLOURS), and the lines parsed once it pauses."
  (let* ((version (tuatara.buffer:buffer-version (syntax-buffer syntax)))
         ;; on the stack: a copy is made only to be kept
         (key (list :slice version start end query faces (and injections (first injections))
                    (and injections (car *rules-generation*))))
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
                                  (slice-colours syntax helper (tuatara.text:version-rope version) query faces
                                                 start end injections))))))))))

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

(defun slice-colours (syntax helper rope query faces start end injections)
  "The colours SLICE-HIGHLIGHTS works out for SYNTAX's text ROPE from octet
START below END, parsed in HELPER."
  (let* ((*helper* helper)
         (*parsing-buffer* (syntax-buffer syntax))
         (bytes (tuatara.text:rope-octet-length rope))
         (from (injection-cut rope (max 0 (- start *syntax-slice-reach*))))
         (to (let ((reach (+ end *syntax-slice-reach*)))
               (if (>= reach bytes) bytes (max end (injection-cut rope reach)))))
         (arrived (tuatara.text:rope-arrived-around rope start from to))
         (from (car arrived))
         (to (cdr arrived))
         ;; the slice is parsed as a text of its own, its places then moved to the buffer's
         (slice (and (< from to) (tuatara.text:rope-slice rope from to)))
         (began (get-internal-real-time))
         (tree (when slice
                 (multiple-value-bind (tree why)
                     (parse-ranges (syntax-grammar syntax) slice (list (cons 0 (- to from))))
                   (setf (syntax-slice-cost syntax) (- (get-internal-real-time) began))
                   ;; a text too large to parse whole whose lines are too slow to parse is left uncoloured
                   (when (and why (syntax-too-big syntax))
                     (setf (syntax-broken syntax) why))
                   tree))))
    (when tree
      (unwind-protect
           (let ((low (- start from)) (high (- end from)))
             (loop for (s e face) in (append (rich-highlights query tree slice low high faces)
                                             (and injections
                                                  (let ((*injected-trees* nil))
                                                    (injected-highlights injections tree slice low high))))
                   collect (list (+ s from) (+ e from) face)))
        (free-tree tree)))))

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
or is parsed again, their room then taken by the next colours worked out."
  (let ((tree (syntax-ready-tree syntax)))
    (loop for (start . end) in parts
          for colours = (cond (tree (part-highlights syntax tree query faces start end injections locals))
                              ((not (syntax-broken syntax))
                               (slice-highlights syntax query faces start end injections)))
          when colours collect colours)))

(defun part-highlights (syntax tree query faces start end injections locals)
  "The colours of SYNTAX's text from octet START below END, TREE its tree made
ready, as SYNTAX-HIGHLIGHTS gives those of a part."
  (when injections
    (take-in-injected-parse syntax))
  (let ((key (list (syntax-generation syntax) start end query faces
                   (and injections (first injections)) (and locals (first locals))
                   (and injections (car *rules-generation*)) (and injections (syntax-injected-round syntax)))))
    ;; on the stack: a copy is made only to be kept
    (declare (dynamic-extent key))
    ;; the text edited and not parsed yet: those of before moved with it,
    ;; worked out once the parse is done
    (let ((job (syntax-job syntax)))
      (when (and job (not (parse-job-refresh job)))
        (let ((moved (moved-colours syntax key)))
          (when moved (return-from part-highlights moved)))))
    (kept-colours
     syntax key
     (lambda ()
       (let* ((rope (syntax-rope syntax))
              (*helper* (or (syntax-helper syntax) :none))
              (*parsing-buffer* (syntax-buffer syntax))
              (*injected-trees* (and injections (keep-injected-trees syntax)))
              (*later-syntax* (and injections (not (waiting-allowed-p)) syntax))
              (*injected-colours* (and injections (or (syntax-injected-colours syntax)
                                                      (setf (syntax-injected-colours syntax)
                                                            (make-hash-table)))))
              ;; definitions may begin as early as the top-level form holding START
              (local-from (and locals
                               (let* ((chain (node-ancestry syntax start start))
                                      (from (if (rest chain) (tree-node-start (car (last chain 2))) start)))
                                 (max (min from start) (- start *locals-reach*))))))
         ;; the matches of all three rules asked for at once
         (call-with-prefetched-matches
          (tree-helper tree) (remove nil (list (and locals (list (first locals) tree local-from end))
                                     (list query tree start end)
                                     (and injections (list (first injections) tree start end))))
          (lambda ()
            (multiple-value-bind (local-ranges local-references)
                (and locals (local-highlights (first locals) tree rope local-from start end (second locals)))
              ;; the local names known first, for the rules' #is-not? local
              (nconc (let ((*local-references* local-references))
                       (rich-highlights query tree rope start end faces))
                     local-ranges
                     (and injections (injected-highlights injections tree rope start end)))))))))))
