;;;; src/command/completion.lisp --- Matching in any order, candidate sorting, key-hint entries.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Matching: the input is split into space-separated components that must
;;;; all match somewhere in a candidate, in any order; each component matches
;;;; as a substring, an initialism or, failing those, a flex subsequence. Pure
;;;; functions; the minibuffer's question is in minibuffer.lisp and its panel
;;;; in panel.lisp.

(in-package #:tuatara.command)

(define-record (candidate (:constructor make-candidate (string &key ((:annotation note)) value group columns
                                                                ((:suffix tail)) rank))
                         (:copier nil))
  "One completion candidate. STRING is what is matched, and what is shown
unless COLUMNS says otherwise. SUFFIX is fields shown right after STRING, such
as a command's keys after its name in M-x. ANNOTATION is what is shown beside
it at the right edge (a docstring line, a size and a date). VALUE is what
the caller gets back (STRING when NIL). GROUP is the title of the group it is
listed under, or NIL. COLUMNS, when not NIL, is the fields shown in its place,
each lined up with the same field of the candidates around it. An annotation
is a string or a list of fields. A field is a string, or a list (TEXT FACE
WIDTH CUT). FACE is a face name, or a list of (START END FACE) over TEXT.
WIDTH, when given, is the columns it takes, its text at the left of them, or
at the right for a negative WIDTH, or a fraction, that share of the row. The
text is cut to fit at its end, or in its middle when CUT is :MIDDLE. RANK,
when given, puts it with the entries of a completing read's history, the lower
the sooner: for files, how lately it was chosen. An ANNOTATION or SUFFIX may be
a function of no arguments instead, called when the candidate's row is first
drawn, not before: a list of thousands of candidates then costs only for
the few rows shown."
  (string "" :type string :read-only t :documentation "The text of CANDIDATE.")
  (note nil :type (or null string list function)
        :documentation "The annotation of CANDIDATE as it was given: NIL, text, fields, or the function making them.")
  (value nil :read-only t :documentation "The value CANDIDATE stands for, or NIL to mean its string.")
  (group nil :type (or null string) :read-only t
         :documentation "The title of the group CANDIDATE is listed under, or NIL.")
  (columns nil :type list :read-only t :documentation "The fields CANDIDATE is shown as, or NIL to show its string.")
  (tail nil :type (or list function)
        :documentation "The suffix of CANDIDATE as it was given: NIL, fields, or the function making them.")
  (rank nil :read-only t :documentation "How soon CANDIDATE comes with a read's history (lower sooner), or NIL."))

(setf (documentation 'make-candidate 'function) "Return a CANDIDATE for STRING with the fields
CANDIDATE describes.")

(defmacro made-once (place doing)
  "The value of PLACE. A function there is called the first time and what it
gives kept in its stead; when it fails, that is reported once, DOING saying
what was being done, and NIL kept."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,place))
       (if (functionp ,value)
           (setf ,place (tuatara.runtime:ignoring-errors-reported (,doing) (funcall ,value)))
           ,value))))

(defun candidate-annotation (candidate)
  "The annotation of CANDIDATE, or NIL: a string or a list of fields. A function
given for it is called the first time and its answer kept; when it fails, the
error is reported once and the annotation is NIL."
  (made-once (candidate-note candidate) "annotating a candidate"))

(defun candidate-suffix (candidate)
  "The fields shown right after CANDIDATE's string, or NIL. A function given for
them is called the first time and its answer kept; when it fails, the error is
reported once and there are none."
  (made-once (candidate-tail candidate) "showing what follows a candidate"))

(defun candidate-ranked (candidate rank)
  "A copy of CANDIDATE with RANK as its rank. Its annotation and suffix, if
still to be made, are made for the copy when its row is drawn."
  (make-candidate (candidate-string candidate) :annotation (candidate-note candidate) :value (candidate-value candidate)
                                               :group (candidate-group candidate) :columns (candidate-columns candidate)
                                               :suffix (candidate-tail candidate) :rank rank))

(defun candidate-result (candidate)
  "What choosing CANDIDATE returns: its value, or its string."
  (or (candidate-value candidate) (candidate-string candidate)))

(defun word-separator-p (c)
  "True when C separates the words of a name: - _ / . * or a space."
  (find c "-_/.* "))

(defun word-start-p (c previous)
  "True when C, after the character PREVIOUS (NIL at the start), begins a word:
words are separated by WORD-SEPARATOR-P, or by a change to upper case."
  (and (not (word-separator-p c))
       (or (null previous) (word-separator-p previous)
           (and (lower-case-p previous) (upper-case-p c)))))

(defun fold-component (component case-sensitive)
  "COMPONENT as COMPONENT-WALK takes it: in lower case unless CASE-SENSITIVE."
  (if case-sensitive (coerce component 'simple-string) (string-downcase component)))

(defun component-walk (folded string case-sensitive &optional positions)
  "How FOLDED, a component of what was typed in lower case unless
CASE-SENSITIVE (FOLD-COMPONENT), matches STRING, as four values.
The first is the kind of match: :prefix, :substring, :initialism (its
characters the first characters of STRING's first words, WORD-START-P), :flex
\(its characters in STRING in order, not necessarily adjacent) or NIL. The
second is where a prefix or substring was found. The third is how spread out a
flex match is, found in order from STRING's start. The gaps between its
characters count ten each and the characters skipped inside it one each; it is
0 when they stand together. The fourth, with POSITIONS, is the positions of
STRING it matches, as a list. Each character of STRING is compared once for
each way of matching, and nothing is made but the positions."
  (declare (type simple-string folded) (type string string))
  (macrolet ((same (c k)
               `(let ((c ,c) (d (schar folded ,k)))
                  (or (char= c d) (and (not case-sensitive) (char= (char-downcase c) d)))))
             (walking (type)
               ;; the walk, for a string of TYPE
               `(let ((string string) (n (length folded)) (m (length string)))
                  (declare (type ,type string) (type fixnum n m) (optimize speed))
                  ;; a part of the string
                  (let ((at (loop for start of-type fixnum from 0 to (- m n)
                                  when (loop for k of-type fixnum from 0 below n
                                             always (same (char string (+ start k)) k))
                                    return start)))
                    (when at
                      (return-from component-walk
                        (values (if (zerop at) :prefix :substring) at 0
                                (and positions (loop for i from at below (+ at n) collect i))))))
                  ;; the first characters of the first words
                  (let ((k 0) (previous nil) (found '()))
                    (declare (type fixnum k))
                    (loop for i of-type fixnum from 0 below m
                          for c = (char string i)
                          while (< k n)
                          do (when (word-start-p c previous)
                               (unless (same c k) (return))
                               (when positions (push i found))
                               (incf k))
                             (setf previous c))
                    (when (= k n)
                      (return-from component-walk (values :initialism nil 0 (nreverse found)))))
                  ;; the characters in order
                  (let ((k 0) (first -1) (last -1) (gaps 0) (found '()))
                    (declare (type fixnum k first last gaps))
                    (loop for i of-type fixnum from 0 below m
                          while (< k n)
                          do (when (same (char string i) k)
                               (when (and (>= last 0) (> i (1+ last))) (incf gaps))
                               (when (< first 0) (setf first i))
                               (setf last i)
                               (when positions (push i found))
                               (incf k)))
                    (if (= k n)
                        (values :flex nil (if (>= first 0) (+ (* 10 gaps) (- (1+ last) first n)) 0) (nreverse found))
                        nil)))))
    (typecase string
      ((simple-array character (*)) (walking (simple-array character (*))))
      (simple-base-string (walking simple-base-string))
      (t (walking string)))))

(defun component-match (component string &optional (case-sensitive (not (tuatara.syntax:case-fold-p component))))
  "How COMPONENT matches STRING: :prefix, :substring, :initialism, :flex, or
NIL, and as a second value where it was found for the first two
\(COMPONENT-WALK). Case-insensitive unless CASE-SENSITIVE, true when COMPONENT
contains upper case."
  (multiple-value-bind (kind at) (component-walk (fold-component component case-sensitive) string case-sensitive)
    (values kind at)))

(defparameter *match-scores* '((:prefix . 0) (:substring . 100) (:initialism . 300) (:flex . 400))
  "Rank of each match kind, lower is better: what COMPONENT-SCORE starts from.")

(defun component-score (folded string case-sensitive)
  "How well FOLDED, a component as FOLD-COMPONENT gives it, matches STRING,
lower better, or NIL when it does not: its kind of match (*MATCH-SCORES*,
COMPONENT-WALK), a part of a name found earlier and at a word's start
\(WORD-START-P), or right after what separates words, better, letters in order
less spread out better. The second value says how closely it matches, lower
closer: 0 found at the start of a word, 1 found inside one, 2 the first
letters of its words, 3 its letters apart. The first place a part is found is
the one judged."
  (multiple-value-bind (kind at spread) (component-walk folded string case-sensitive)
    (when kind
      ;; at the start of a word before inside one
      (let ((inside (and (eq kind :substring)
                         (let ((previous (char string (1- at))))
                           (not (or (word-separator-p previous) (word-start-p (char string at) previous)))))))
        (values (+ (cdr (assoc kind *match-scores*))
                   (case kind
                     (:substring (+ (min 49 at) (if inside 50 0)))
                     (:flex (min 99 spread))
                     (t 0)))
                (case kind
                  ((:prefix :substring) (if inside 1 0))
                  (:initialism 2)
                  (t 3)))))))

(defun input-components (input)
  "INPUT's components (TUATARA.TEXT:SPLIT-WORDS), each as (FOLDED . CASE-SENSITIVE),
FOLDED the component in lower case unless it is matched case-sensitively
\(FOLD-COMPONENT)."
  (mapcar (lambda (component)
            (let ((case-sensitive (not (tuatara.syntax:case-fold-p component))))
              (cons (fold-component component case-sensitive) case-sensitive)))
          (tuatara.text:split-words input)))

(defun components-score (components string)
  "The score of STRING against COMPONENTS, as INPUT-COMPONENTS gives them: the
sum of theirs (COMPONENT-SCORE), or NIL when one does not match; the second
value how closely the one matching least closely matches (0 with none)."
  (let ((score 0) (closeness 0))
    (loop for (folded . case-sensitive) in components
          do (multiple-value-bind (one close) (component-score folded string case-sensitive)
               (unless one (return-from components-score nil))
               (incf score one)
               (setf closeness (max closeness close))))
    (values score closeness)))

(defparameter *filter-room-kept* 131072
  "The most candidates FILTER-CANDIDATES keeps room for between one question's
keys and the next: room made for more is let go of once used.")

(defun make-filter-room (size)
  "Room for FILTER-CANDIDATES to sort SIZE candidates in: a list (KEYS ORDER
ITEMS SPARE) of vectors of SIZE, fixnums but ITEMS, which holds candidates."
  (list (make-array size :element-type 'fixnum) (make-array size :element-type 'fixnum)
        (make-array size :initial-element nil) (make-array size :element-type 'fixnum)))

(defvar *filter-rooms*
  (tuatara.runtime:make-spares (lambda () (make-filter-room 64))
                               :keep-p (lambda (room)
                                         (<= (length (the simple-vector (third room))) *filter-room-kept*)))
  "The room FILTER-CANDIDATES sorts in, kept from one call to the next
\(MAKE-FILTER-ROOM), as much as *FILTER-ROOM-KEPT* allows.")

(defmacro with-filter-room ((keys order items spare count) &body body)
  "Run BODY with KEYS, ORDER, ITEMS and SPARE bound to the vectors of room
for COUNT candidates (*FILTER-ROOMS*), grown when too short (to twice its
size at least, up to *FILTER-ROOM-KEPT*), and given back however BODY ends,
the candidates ITEMS held let go of."
  (let ((room (gensym "ROOM")) (n (gensym "COUNT")))
    `(let ((,n ,count))
       (tuatara.runtime:with-spare (,room *filter-rooms*)
         (let ((size (length (the simple-vector (third ,room)))))
           ;; doubled at least, up to what is kept, never grown by a little each time
           (when (< size ,n)
             (replace ,room (make-filter-room (max ,n (min *filter-room-kept* (* 2 size)))))))
         (destructuring-bind (,keys ,order ,items ,spare) ,room
           (declare (type (simple-array fixnum (*)) ,keys ,order ,spare) (type simple-vector ,items)
                    (ignorable ,keys ,order ,spare))
           (unwind-protect (progn ,@body)
             (fill ,items nil :end (min ,n (length ,items)))))))))

(defun candidate-sort-key (exact closeness history-place rank score length)
  "The order of a candidate matching an input, one fixnum, lower first. It is
made of these, in order of weight. EXACT is 0 when it is the input itself,
else 1. CLOSENESS is 0 to 3. Then come entries of the history, by
HISTORY-PLACE, their place in it (NIL when not there), the lower the sooner;
then candidates with a RANK (NIL for none), the lower the sooner; then the
rest. Then come SCORE and LENGTH (the smaller first). Each is kept to the
bits it has, huge values tying."
  (declare (type fixnum exact closeness score length))
  (flet ((capped (value bits) (min (max value 0) (1- (ash 1 bits)))))
    (logior (ash exact 51) (ash (capped closeness 2) 49)
            (ash (cond (history-place 0) (rank 1) (t 2)) 47) (ash (capped (or history-place rank 0) 21) 26)
            (ash (capped score 14) 12) (capped length 12))))

(declaim (inline names-before-p))
(defun names-before-p (a b)
  "True when the string A comes before B by their characters' codes, as
STRING< orders them; quick for the strings candidates usually have."
  (if (and (typep a '(simple-array character (*))) (typep b '(simple-array character (*))))
      (let ((la (length a)) (lb (length b)))
        (declare (type (simple-array character (*)) a b) (type fixnum la lb))
        (loop for i of-type fixnum from 0 below (min la lb)
              do (let ((x (schar a i)) (y (schar b i)))
                   (unless (char= x y) (return-from names-before-p (char< x y)))))
        (< la lb))
      (and (string< a b) t)))

(defun sort-matches (keys order spare items count)
  "Sort the indices 0 below COUNT, put in ORDER, by KEYS (lower first), then
by the strings of the candidates of ITEMS at them, those alike keeping their
order; in place, with SPARE, as long, to merge into, making nothing.
Complexity: O(COUNT log COUNT)."
  (declare (type (simple-array fixnum (*)) keys order spare) (type simple-vector items) (type fixnum count)
           (optimize speed))
  (macrolet ((before (i j)
               `(let ((ki (aref keys ,i)) (kj (aref keys ,j)))
                  (or (< ki kj)
                      (and (= ki kj)
                           (names-before-p (candidate-string (svref items ,i)) (candidate-string (svref items ,j))))))))
    (dotimes (i count) (setf (aref order i) i))
    ;; merged in runs of 1, 2, 4 ... from one vector into the other, a run's
    ;; first taken first when neither comes before the other
    (let ((from order) (to spare) (width 1))
      (declare (type (simple-array fixnum (*)) from to) (type fixnum width))
      (loop while (< width count)
            do (loop for start of-type fixnum from 0 below count by (* 2 width)
                     do (let* ((middle (min count (+ start width))) (end (min count (+ start (* 2 width))))
                               (i start) (j middle) (k start))
                          (declare (type fixnum middle end i j k))
                          (loop while (< k end)
                                do (if (and (< j end) (or (>= i middle) (before (aref from j) (aref from i))))
                                       (progn (setf (aref to k) (aref from j)) (incf j))
                                       (progn (setf (aref to k) (aref from i)) (incf i)))
                                   (incf k))))
               (rotatef from to)
               (setf width (* 2 width)))
      (unless (eq from order) (replace order from :end2 count)))
    order))

(defun filter-candidates (input candidates &key history keep-order)
  "Return the CANDIDATES (a list or a vector) matching INPUT as a
simple-vector sorted best first.
The one whose string is INPUT exactly comes first. Then come those matching
more closely (COMPONENT-SCORE's second value, found at the start of a word
before inside one, before the first letters of words, before letters apart).
Among those matching as closely, entries of HISTORY (a list of strings, most
recent first) come first, by their place in it, then candidates with a RANK,
by it, then the others.
Then come those matching better (COMPONENTS-SCORE: most of the name in one
piece, near its start), then shorter strings, then alphabetical order.
With KEEP-ORDER, those matching are kept in the order of CANDIDATES instead,
the exact one still first. With KEEP-ORDER :UNTIL-TYPED, this holds only while
INPUT has nothing to match. With an empty INPUT every candidate matches.
The second value holds those matching, to filter again for a longer INPUT.
It is in the order of CANDIDATES when that order is kept, else the first value
itself. Sorted, the matches make no garbage but the vector returned
\(SORT-MATCHES)."
  (let ((components (input-components input)))
    (when (if (eq keep-order :until-typed) (null components) keep-order)
      (let ((matching (with-filter-room (keys order items spare (length candidates))
                        (let ((count 0))
                          (declare (type fixnum count))
                          (map nil (lambda (c)
                                     (when (components-score components (candidate-string c))
                                       (setf (svref items count) c)
                                       (incf count)))
                               candidates)
                          (subseq items 0 count)))))
        (return-from filter-candidates
          (let ((exact (and (plusp (length input))
                            (position input matching :key #'candidate-string :test #'string=))))
            (values (if (and exact (plusp exact))
                        (concatenate 'simple-vector (vector (svref matching exact))
                                     (subseq matching 0 exact) (subseq matching (1+ exact)))
                        matching)
                    matching)))))
    (let ((exact (plusp (length input)))
          (places (and history
                       (let ((table (make-hash-table :test 'equal)))
                         (loop for entry in history
                               for i from 0
                               unless (gethash entry table) do (setf (gethash entry table) i))
                         table)))
          (count 0))
      (declare (type fixnum count))
      (with-filter-room (keys order items spare (length candidates))
        (flet ((consider (c)
                 (let ((string (candidate-string c)))
                   (multiple-value-bind (score closeness) (components-score components string)
                     (when score
                       (setf (aref items count) c
                             (aref keys count)
                             (candidate-sort-key (if (and exact (string= input string)) 0 1) closeness
                                                 (and places (gethash string places)) (candidate-rank c)
                                                 score (length string)))
                       (incf count))))))
          (if (listp candidates)
              (dolist (c candidates) (consider c))
              (loop for c across candidates do (consider c))))
        (sort-matches keys order spare items count)
        (let ((sorted (make-array count)))
          (dotimes (i count) (setf (svref sorted i) (svref items (aref order i))))
          (values sorted sorted))))))

;;; Groups, fields and the parts of a candidate that match

(defun group-candidates (candidates)
  "CANDIDATES (a simple-vector) with those of the same group brought together,
the groups in the order their first candidate comes and the candidates of each
in their order: the best match of each group decides where the group comes.
CANDIDATES itself when none has a group."
  (if (notany #'candidate-group candidates)
      candidates
      (let ((order '()) (members (make-hash-table :test 'equal)))
        (loop for c across candidates
              for group = (candidate-group c)
              do (unless (nth-value 1 (gethash group members)) (push group order))
                 (push c (gethash group members)))
        (let ((result (make-array (length candidates))) (i 0))
          (dolist (group (nreverse order) result)
            (dolist (c (reverse (gethash group members)))
              (setf (aref result i) c)
              (incf i)))))))

(defun panel-char-columns (char)
  "The columns CHAR takes in the panel under the prompt: two for a wide
character, four for an octet that is not UTF-8 (written \\xNN), none for a
combining mark or for the marks round a key written into a text (KEY-MARK-P),
one for any other (a control character, a line or paragraph separator, shows
there as a single sign)."
  (let ((code (char-code char)))
    (cond ((key-mark-p char) 0)
          ((tuatara.text:raw-byte-code-p code) 4)
          ((or (< code 160) (<= #xD800 code #xDFFF) (tuatara.display:line-separator-code-p code)) 1)
          (t (tuatara.display:char-columns char)))))

(defun panel-columns (string &key (start 0) (end (length string)))
  "The columns STRING takes in the panel under the prompt (PANEL-CHAR-COLUMNS)."
  (tuatara.display:string-columns string :start start :end end :width #'panel-char-columns))

(defun fit-panel-columns (string spans columns &rest keys)
  "STRING and its SPANS cut to take at most COLUMNS columns of the panel, as
TUATARA.DISPLAY:FIT-COLUMNS cuts them with KEYS (PANEL-CHAR-COLUMNS)."
  (apply #'tuatara.display:fit-columns string spans columns :width #'panel-char-columns keys))

(defun pad-panel-columns (string columns)
  "STRING padded with spaces to take COLUMNS columns of the panel
\(TUATARA.DISPLAY:PAD-COLUMNS, PANEL-CHAR-COLUMNS)."
  (tuatara.display:pad-columns string columns :width #'panel-char-columns))

(defun columns-end (string columns)
  "How many characters of STRING fit in COLUMNS columns (PANEL-COLUMNS)."
  (tuatara.display:chars-in-columns string columns :width #'panel-char-columns))

(defun field-parts (field default-face)
  "FIELD (a string, or a list (TEXT FACE WIDTH CUT)) as its text, face, width
and way of cutting (:MIDDLE, or NIL for the end); a field without a face has
DEFAULT-FACE. Control and invisible characters in the text are written out
\(ESCAPE-CONTROLS), the spans of a FACE that is a list moved to match."
  (if (stringp field)
      (values (escape-controls field) default-face nil nil)
      (destructuring-bind (text &optional (face default-face) width cut) field
        (if (listp face)
            (multiple-value-bind (text face) (escape-controls text face)
              (values text face width cut))
            (values (escape-controls text) face width cut)))))

(defun join-fields (fields &key (separator "  ") (default-face :completion-annotation) (row-width 80))
  "FIELDS, a list of fields (see CANDIDATE), as one string with SEPARATOR
between them and a list of spans (START END FACE) for their faces. A field
with no text and no width is left out. A width that is a fraction (1/2) is
that share of ROW-WIDTH, and the field's text is cut to fit it: at its end,
or in its middle when the field's fourth element is :MIDDLE."
  (let ((out (make-string-output-stream)) (spans '()) (pos 0) (first t))
    (dolist (field fields)
      (multiple-value-bind (text face width cut) (field-parts field default-face)
        (when (and width (not (integerp width)))
          (let ((columns (floor (* (abs width) row-width))))
            (multiple-value-bind (cut cut-spans)
                (fit-panel-columns text (and (listp face) face) columns :middle (eq cut :middle))
              (setf text cut
                    face (if (listp face) cut-spans face)
                    width (if (minusp width) (- columns) columns)))))
        (unless (and (zerop (length text)) (null width))
          (unless first
            (write-string separator out)
            (incf pos (length separator)))
          (setf first nil)
          (let* ((pad (if width (max 0 (- (abs width) (panel-columns text))) 0))
                 (start (if (and width (minusp width)) (+ pos pad) pos)))
            (when (and width (minusp width)) (write-string (tuatara.text:spaces pad) out))
            (write-string text out)
            (cond ((null face))
                  ((listp face) (loop for (s e f) in face do (push (list (+ start s) (+ start e) f) spans)))
                  ((plusp (length text)) (push (list start (+ start (length text)) face) spans)))
            (when (and width (plusp width)) (write-string (tuatara.text:spaces pad) out))
            (incf pos (+ pad (length text)))))))
    (values (get-output-stream-string out) (nreverse spans))))

(defun field-columns (field default-face row-width)
  "The columns FIELD takes when joined (JOIN-FIELDS) in a row ROW-WIDTH wide."
  (multiple-value-bind (text face width) (field-parts field default-face)
    (declare (ignore face))
    (cond ((null width) (panel-columns text))
          ((integerp width) (max (abs width) (panel-columns text)))
          (t (floor (* (abs width) row-width))))))

(defun shown-fields (fields)
  "FIELDS without those JOIN-FIELDS leaves out: no text and no width."
  (remove-if (lambda (field)
               (if (stringp field)
                   (zerop (length field))
                   (and (zerop (length (first field))) (null (third field)))))
             fields))

(defun fields-columns (fields row-width)
  "The columns FIELDS take in full when joined in a row ROW-WIDTH wide."
  (let ((fields (shown-fields fields)))
    (if (null fields)
        0
        (+ (loop for field in fields sum (field-columns field nil row-width))
           (* 2 (1- (length fields)))))))

(defun fit-fields (fields limit &key (row-width limit) (default-face :completion-annotation))
  "FIELDS (see CANDIDATE) as JOIN-FIELDS joins them, made to fit LIMIT columns:
a field whose width is a share of ROW-WIDTH takes no more than the others
leave it (and none, less than eight); then fields give way from the left, the
last one left cut at its end. Returns the string and its spans."
  (let* ((fields (mapcar (lambda (field) (multiple-value-list (field-parts field default-face)))
                         ;; each field's text written out once, for every measure below
                         (shown-fields fields)))
         (share-p (lambda (field) (let ((width (third field))) (and width (not (integerp width))))))
         (fixed (loop for field in fields
                      unless (funcall share-p field) sum (field-columns field default-face row-width)))
         (shares (count-if share-p fields))
         (separators (* 2 (max 0 (1- (length fields))))))
    ;; the shares take what the other fields leave, down to eight columns each
    (when (plusp shares)
      (let ((each (floor (- limit fixed separators) shares)))
        (setf fields
              (loop for field in fields
                    unless (and (funcall share-p field) (< each 8))
                      collect (if (funcall share-p field)
                                  (destructuring-bind (text face width cut) field
                                    (let ((columns (min each (floor (* (abs width) row-width)))))
                                      (list text face (if (minusp width)
                                                          (- (/ columns row-width))
                                                          (/ columns row-width))
                                            cut)))
                                  field)))))
    ;; fields give way from the left while they do not fit
    (loop while (and (rest fields) (> (fields-columns fields row-width) limit))
          do (pop fields))
    (multiple-value-bind (string spans) (join-fields fields :row-width row-width :default-face default-face)
      (fit-panel-columns string spans limit))))

(defun component-positions (component string)
  "The positions of the characters of STRING that COMPONENT matches, as
COMPONENT-MATCH matches it (a substring, the initials of words, or letters in
order), or NIL when it does not match."
  (let ((case-sensitive (not (tuatara.syntax:case-fold-p component))))
    (and (plusp (length component))
         (nth-value 3 (component-walk (fold-component component case-sensitive) string case-sensitive t)))))

(defparameter *match-faces* #(:completion-match-0 :completion-match-1 :completion-match-2 :completion-match-3)
  "The faces of the parts of a candidate the words typed match: the first word's,
the second's, the third's, and the fourth's and those after.")

(defun match-spans (components string)
  "Spans (START END FACE) over STRING for the characters that each of
COMPONENTS (the words typed) matches, each word in its face of *MATCH-FACES*;
a character two words match keeps the first word's face."
  (let ((faces (make-array (length string) :initial-element nil)))
    (loop for component in components
          for k from 0
          do (dolist (p (component-positions component string))
               (unless (aref faces p)
                 (setf (aref faces p) (aref *match-faces* (min k (1- (length *match-faces*))))))))
    (let ((spans '()) (i 0) (n (length string)))
      (loop while (< i n)
            do (let ((face (aref faces i)))
                 (if (null face)
                     (incf i)
                     (let ((start i))
                       (loop while (and (< i n) (eq (aref faces i) face)) do (incf i))
                       (push (list start i face) spans)))))
      (nreverse spans))))

(defun first-sentence (string)
  "The first sentence of STRING, a docstring, on one line: up to its first
full stop followed by a space or a line end, or its first blank line; an empty
string for NIL."
  (if (null string)
      ""
      (let* ((stop (loop for i from 0 below (length string)
                         when (and (char= (char string i) #\.)
                                   (or (= (1+ i) (length string))
                                       (member (char string (1+ i)) '(#\Space #\Newline))))
                           return (1+ i)))
             (blank (search (format nil "~%~%") string))
             (end (min (or stop (length string)) (or blank (length string)))))
        (substitute #\Space #\Newline (string-trim '(#\Space #\Newline) (subseq string 0 end))))))

(defun prefix-bindings (keymaps prefix)
  "What each key typed after the key specs PREFIX does in KEYMAPS, a list
consulted in order: a list of (KEY-SPEC BINDING KEYMAP), BINDING the command or
the nested keymap that typing it reaches (KEYMAPS-LOOKUP), KEYMAP the one it
was found in, for its label (KEY-LABEL). A key that typing cannot reach, or
that was taken away, is left out. The prefix is followed into each keymap and
each of its parents, the nearest first, as a key typed after it is: a mode's g
keys and those its parent mode's g has (g r) are given together.
Complexity: O(keys × depth of the keymaps)."
  (let ((seen (make-hash-table :test 'equal)) (bindings '()))
    (dolist (map keymaps (nreverse bindings))
      (dolist (target (if prefix
                          (loop for ancestor = map then (keymap-parent ancestor)
                                while ancestor
                                for found = (lookup-key ancestor prefix :parents nil)
                                when (keymap-p found) collect found)
                          (list map)))
        (loop for (spec . binding) in (keymap-entries target)
              do (unless (gethash spec seen)
                   (setf (gethash spec seen) t)
                   ;; not what an earlier keymap runs, or takes away, on the prefix or the key
                   (when (and binding (eq binding (keymaps-lookup keymaps (append prefix (list spec)))))
                     (push (list spec binding target) bindings))))))))

(defun prefix-entries (keymaps prefix)
  "For the key specs PREFIX, the entries reachable one key further in KEYMAPS
\(PREFIX-BINDINGS): a list of (KEY-DESCRIPTION . NAME) sorted by key, NAME
being the command name or \"+prefix\" for a nested keymap, or the label the key
was given instead (SET-KEY-LABEL)."
  (sort (loop for (spec binding keymap) in (prefix-bindings keymaps prefix)
              for label = (key-label keymap spec)
              collect (cons (tuatara.frontend:key-description spec)
                            (if (keymap-p binding)
                                (format nil "+~a" (or label (keymap-name binding) "prefix"))
                                (or label (string-downcase (symbol-name binding))))))
        #'string< :key #'car))

(defvar *where-is-tables* '()
  "The tables WHERE-IS-TABLE made lately, each (GENERATION KEYMAPS TABLE), the
newest first; a few kept.")

(defun where-is-table (keymaps)
  "A table from each command bound in KEYMAPS, a list, to the key sequences,
each a list of key specs, that run it there, including through prefix
keymaps, in the order the keymaps are walked, the last first. Made once for
a list of keymaps while no keymap changes (*KEYMAPS-GENERATION*). A key
sequence counts where typing it runs the command (MAP-KEYMAP-BINDINGS).
Complexity: O(1) when made before, else that of MAP-KEYMAP-BINDINGS."
  (let ((generation *keymaps-generation*))
    (or (third (find-if (lambda (kept) (and (eql (first kept) generation) (equal (second kept) keymaps)))
                        *where-is-tables*))
        (let ((table (make-hash-table :test 'eq)))
          (map-keymap-bindings (lambda (keys command) (push keys (gethash command table))) keymaps)
          (setf *where-is-tables*
                (cons (list generation (copy-list keymaps) table)
                      (loop for kept in *where-is-tables*
                            for i below 7
                            when (eql (first kept) generation) collect kept)))
          table))))

(defun where-is (command keymaps)
  "Key descriptions that run COMMAND in KEYMAPS, including through prefix
keymaps, as a list of strings. Complexity: O(its keys) once the keymaps'
table is made (WHERE-IS-TABLE)."
  (mapcar #'tuatara.frontend:key-sequence-description (reverse (gethash command (where-is-table keymaps)))))

