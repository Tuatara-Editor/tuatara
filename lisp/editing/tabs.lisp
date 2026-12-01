;;;; lisp/editing/tabs.lisp --- Tabs: the columns a tab takes, and what TAB puts in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A tab character reaches the next tab stop, the stops being every
;;;; *tab-width* columns. TAB indents the line where the major mode indents
;;;; (Lisp, Rust, C, shell scripts), and completes the name at point when the
;;;; line was indented already (*tab-key-action*); elsewhere, and C-z TAB
;;;; anywhere, it goes on to the next stop, putting spaces in, or a tab
;;;; character where *indent-with-tabs* says so, with 4 and spaces as the
;;;; standard. Each can be set for a major mode and the modes derived from it
;;;; (*tab-width-modes*, *indent-with-tabs-modes*), and M-x
;;;; indent-with-tabs-mode switches one buffer: the buffer's own setting counts
;;;; first, then its mode's, then that of the mode it derives from, and so on,
;;;; then the one for all.

(in-package #:tuatara.defaults)

(define-setting *tab-width* 4
  "The columns from one tab stop to the next: a tab character shows its text
on at the next stop, and \\[indent-for-tab-command] goes on to it. For every
buffer whose major mode has no width of its own (*tab-width-modes*).
- a whole number from 1 to 64: the columns. 4 as standard."
  :values (integer 1 64))

(define-setting *indent-with-tabs* nil
  "Whether indentation puts tab characters in where \\[indent-for-tab-command]
and indentation go on to a tab stop, for every buffer whose major mode says
nothing of its own (*indent-with-tabs-modes*). \\[quoted-insert] \\`TAB' puts a tab
character in whatever this says.
- t: put tabs in.
- nil: put spaces in (the standard)."
  :values boolean)

(define-setting *tab-width-modes* '()
  "The columns from one tab stop to the next for major modes and the modes
made from them, the nearest mode counting first; other buffers have
*tab-width*. For example, in the init file: (setf *tab-width-modes* '((c-mode
. 8) (prog-mode . 2))).
- a list of (MODE . COLUMNS): MODE a mode's name, with or without -mode;
  COLUMNS a whole number from 1 to 64."
  :values (list-of (cons symbol (integer 1 64))))

(define-setting *indent-with-tabs-modes* '()
  "Whether indentation puts tab characters in, for major modes and the modes
made from them, the nearest mode counting first; other buffers have
*indent-with-tabs*. Tab-separated data (tsv-mode) has tabs unless this says
otherwise. For example, in the init file: (setf *indent-with-tabs-modes*
'((makefile . t) (go . t))).
- a list of (MODE . TABS): MODE a mode's name, with or without -mode; TABS t
  for tabs, nil for spaces."
  :values (list-of (cons symbol boolean)))

(defparameter *indent-with-tabs-default-modes* '((tsv-mode . t))
  "The modes indented with tabs where *INDENT-WITH-TABS-MODES* leaves them out:
tabs are what separates the fields of tab-separated data.")

(defun buffer-tab-width (buffer)
  "The columns from one tab stop to the next in BUFFER (see *TAB-WIDTH*): a
whole number from 1 to 64, 4 when the setting is none."
  (tuatara.display:sensible-tab-width
   (buffer-setting buffer :tab-width (setting-in-force '*tab-width-modes*) *tab-width*) 4))

(defun buffer-indent-tabs-p (buffer)
  "True when \\[indent-for-tab-command] and indentation put tab characters in
BUFFER, NIL when they put spaces in (see *INDENT-WITH-TABS*)."
  (and (buffer-setting buffer :indent-with-tabs (setting-in-force '*indent-with-tabs-modes*) *indent-with-tabs*
                       *indent-with-tabs-default-modes*)
       t))

(defmethod tuatara.display:host-tab-width ((host defaults-host) buffer)
  "The columns from one tab stop to the next in BUFFER (BUFFER-TAB-WIDTH)."
  (buffer-tab-width buffer))

(defvar *tab-columns* nil
  "The columns from one tab stop to the next in the text being measured, when
no buffer is at hand: bound to the buffer's by the commands that indent and
fill; NIL means *TAB-WIDTH*.")

(defun tab-columns ()
  "The columns from one tab stop to the next in the text being measured (see *TAB-COLUMNS*)."
  (tuatara.display:sensible-tab-width (or *tab-columns* *tab-width*) 4))

(defun blanks-reach (octets start end width &optional (column most-positive-fixnum))
  "Walk the blanks a line of OCTETS begins with (spaces, tabs and carriage
returns: TUATARA.TEXT:BLANK-LINE-OCTET-P) from START below END, a tab going to
the next of the stops WIDTH columns apart, up to the first octet that is not
one or the first that reaches COLUMN: where the walk stopped and the column
there, as two values."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum start end width column))
  (let ((i start) (at 0))
    (declare (type fixnum i at))
    (loop while (and (< i end) (< at column) (tuatara.text:blank-line-octet-p (aref octets i)))
          do (incf at (tuatara.display:advance-column (aref octets i) at 0 width nil))
             (incf i))
    (values i at)))

(defun line-blanks (octets &optional (width (tab-columns)))
  "The blanks OCTETS, a line without its newline, begins with (spaces, tabs
and carriage returns): how many octets, whether the line holds nothing else,
and the column its text starts at as the screen shows it, a tab going to the
next of the stops WIDTH columns apart, as three values (BLANKS-REACH)."
  (multiple-value-bind (p column) (blanks-reach octets 0 (length octets) width)
    (values p (= p (length octets)) column)))

(defun rope-line-blanks (rope line &optional (width (tab-columns)))
  "What LINE-BLANKS says of the line of ROPE starting at octet LINE, reading
no further than its blanks: how many octets of blanks it begins with, whether
it holds nothing else, and the column its text starts at, as three values."
  (let* ((end (tuatara.text:rope-line-end rope line))
         (p (tuatara.text:rope-skip-octets rope line tuatara.text:*blank-line-octets* :bound end)))
    (multiple-value-bind (count blank column) (line-blanks (tuatara.text:rope-octets rope :start line :end p) width)
      (declare (ignore blank))
      (values count (= p end) column))))

(defun text-columns (text &optional (column 0))
  "The column on the screen after TEXT begun at COLUMN (the start of a line
unless given): a tab to the next tab stop (TAB-COLUMNS), a wide character
two columns, a combining mark none."
  (let ((width (tab-columns)) (before 0))
    (loop for c across text
          do (multiple-value-bind (columns next) (tuatara.display:advance-column (char-code c) column before width nil)
               (incf column columns)
               (setf before next)))
    column))

(defun text-column (rope position moved)
  "The column of POSITION in ROPE, a tab to the next tab stop, its line
taken as indented when MOVED, the table of lines indented before it in the
same pass (or NIL), has it: each line's start to (COLUMN . WIDTH), the column
its text moves to and the octets of blanks it begins with now."
  (let* ((start (tuatara.text:rope-line-start rope position))
         (move (and moved (gethash start moved))))
    (text-columns (tuatara.text:rope-string rope :start (if move (min position (+ start (cdr move))) start)
                                                   :end position)
                   (if move (car move) 0))))

(defun indentation-text (buffer column &key (from 0))
  "The blanks that take a line of BUFFER from column FROM (its start unless
given) to COLUMN: spaces, or where BUFFER wants tabs (BUFFER-INDENT-TABS-P) a
tab to each tab stop up to COLUMN and spaces after them; nothing when FROM is
not before COLUMN."
  (let ((col from) (tabs 0))
    (when (buffer-indent-tabs-p buffer)
      (let ((width (buffer-tab-width buffer)))
        (loop while (<= (next-tab-stop col width) column)
              do (setf col (next-tab-stop col width)) (incf tabs))))
    (concatenate 'string (make-string tabs :initial-element #\Tab) (spaces (max 0 (- column col))))))

;;; Naming a major mode

(defun edit-distance (a b &optional most)
  "How many letters must be put in, taken out, changed or swapped with the one
beside them to make the string A into B (Damerau's distance, each letter
changed once at most), case ignored. With MOST, a number past MOST in place of
any distance greater than MOST, told from the lengths alone when they differ
by more: a long name then costs nothing. Three rows of B's length are made."
  (let ((la (length a)) (lb (length b)))
    (if (and most (> (abs (- la lb)) most))
        (1+ most)
        (let ((before (make-array (1+ lb) :element-type 'fixnum :initial-element 0))
              (above (make-array (1+ lb) :element-type 'fixnum))
              (row (make-array (1+ lb) :element-type 'fixnum)))
          (dotimes (j (1+ lb)) (setf (aref above j) j))
          (loop for i from 1 to la
                do (setf (aref row 0) i)
                   (loop for j from 1 to lb
                         do (let ((cost (if (char-equal (char a (1- i)) (char b (1- j))) 0 1)))
                              (setf (aref row j) (min (1+ (aref above j)) (1+ (aref row (1- j)))
                                                      (+ (aref above (1- j)) cost)))
                              (when (and (> i 1) (> j 1)
                                         (char-equal (char a (1- i)) (char b (- j 2)))
                                         (char-equal (char a (- i 2)) (char b (1- j))))
                                (setf (aref row j) (min (aref row j) (1+ (aref before (- j 2))))))))
                   (when (and most (> (reduce #'min row) most))
                     (return-from edit-distance (1+ most)))
                   (rotatef before above row))
          (aref above lb)))))

(defun name-near-p (given text)
  "True when TEXT is a letter or two from GIVEN, as a mistyping of it would be
(EDIT-DISTANCE): one letter for a GIVEN of four letters or fewer, two for a
longer one; TEXT the same as GIVEN, case ignored, counts too."
  (let ((most (if (<= (length given) 4) 1 2)))
    (<= (edit-distance given text most) most)))

(defun mode-named (name)
  "The major mode NAME stands for, matched by name from any package: the mode
of that name, or the one of that name with -mode after it, as org stands for
org-mode. Signals an error when there is none, naming the few modes whose
names are a letter or two from it (NAME-NEAR-P)."
  (let ((modes (mode-names)))
    (or (find (symbol-name name) modes :key #'symbol-name :test #'string=)
        (find (concatenate 'string (symbol-name name) "-MODE") modes :key #'symbol-name :test #'string=)
        (let* ((given (string-downcase (symbol-name name)))
               (near (loop for mode in modes
                           for text = (string-downcase (symbol-name mode))
                           when (or (name-near-p given text)
                                    (and (uiop:string-suffix-p text "-mode")
                                         (name-near-p given (subseq text 0 (- (length text) 5)))))
                             collect text)))
          (refuse "No major mode called ~a~@[; perhaps ~{~a~^, ~}~]." given (subseq near 0 (min 3 (length near))))))))

;;; Commands

(define-command tab-to-tab-stop ()
  "Go on to the next tab stop, putting spaces in up to it, or a tab character
where the buffer wants tabs (*indent-with-tabs*, *indent-with-tabs-modes*,
\\[indent-with-tabs-mode]); with a count, that many stops. The stops are every
*tab-width* columns (4), or as set for the buffer's major mode
(*tab-width-modes*). \\[tab-to-tab-stop] runs it, and \\[indent-for-tab-command]
where the major mode does not indent; \\[quoted-insert] \\`TAB' puts a tab
character in whatever the settings say."
  (let ((b (current-buffer)) (count (max 1 (insert-count))))
    (if (hex-view-here-p)
        ;; the hex view: from the hex digits to the text, or back
        (hex-switch-column)
        (let* ((p (point))
               (width (buffer-tab-width b))
               (column (tuatara.display:buffer-screen-column b p))
               (goal (+ (next-tab-stop column width) (* width (1- count)))))
          (goto (tuatara.buffer:buffer-insert b p (indentation-text b goal :from column)))))))

(defun plain-key-character (key)
  "The character KEY types when it is pressed without Control or Meta, else NIL."
  (let ((base (tuatara.frontend:key-base key)))
    (and (characterp base) (not (tuatara.frontend:key-ctrl key)) (not (tuatara.frontend:key-meta key)) base)))

(defun key-character (key &key (enter (code-char 13)))
  "The character KEY stands for when typed after \\[quoted-insert]: a key's own
character, a control character for \\`C-a' to \\`C-z' and \\`C-@' to \\`C-_'
(\\`C-?' delete), a tab for \\`TAB', ENTER (a carriage return unless given)
for \\`RET', an escape for \\`ESC'; NIL for any other key, a Meta one among
them."
  (let ((base (tuatara.frontend:key-base key)))
    (cond ((tuatara.frontend:key-meta key) nil)
          ((characterp base)
           (if (tuatara.frontend:key-ctrl key)
               (let ((code (char-code (char-upcase base))))
                 (cond ((<= 64 code 95) (code-char (- code 64)))
                       ((= code 63) (code-char 127))
                       ((= code 32) (code-char 0))
                       (t nil)))
               base))
          (t (case base
               (:tab #\Tab)
               (:enter enter)
               (:escape (code-char 27))
               (:backspace (code-char 127))
               (t nil))))))

(define-setting *tab-key-action* :complete
  "What \\[indent-for-tab-command] does where the major mode indents lines
\(Lisp, Rust, C, shell scripts). Where the mode does not indent (text, Org,
CSV), it goes on to the next tab stop.
- :complete: indent the current line, and when that changes nothing complete
  the name at point, as \\<lisp-mode>\\[completion-at-point] does in Lisp (the
  standard).
- t: only indent it, wherever point is.
- nil: indent it when point is in its leading blanks, else go on to the next
  tab stop."
  :values (member :complete t nil))

(define-command indent-region ()
  "Indent each line the selection touches as its major mode indents it; the
lines inside a comment or a string begun on a line before keep their blanks,
which are text. Without a selection it says so and does nothing."
  (let ((b (current-buffer)))
    (multiple-value-bind (start end) (selected-region-or-say b 'indent-region)
      (when start
        (let ((changed (indent-lines b start end)))
          (setf (tuatara.buffer:buffer-mark-active-p b) nil)
          (case changed
            (:none (message "No indentation rules for ~a" (or (buffer-mode-name b) "this buffer")))
            (:too-large)
            (t (message "Indented ~d line~:p" (or changed 0)))))))))

(define-command indent-for-tab-command ()
  "Indent the current line as its major mode indents it: point in the blanks
the line begins with goes to where its text begins, point in its text stays
with the text. When that changes nothing and *tab-key-action* is :complete
(as standard), complete the name at point instead, as
\\<lisp-mode>\\[completion-at-point] does in Lisp. With the selection active,
indent the lines it touches. Where the mode does not indent (text, Org, CSV),
go on to the next tab stop, as \\[tab-to-tab-stop] (tab-to-tab-stop) does
anywhere. After a snippet's key, the snippet (\\[snippet-insert])."
  (when (hex-view-here-p)
    (return-from indent-for-tab-command (hex-switch-column)))
  ;; after a snippet's key: the snippet
  (when (expand-snippet-at-point)
    (return-from indent-for-tab-command))
  (let* ((b (current-buffer))
         (p (point))
         (line (tuatara.buffer:buffer-line-start b p)))
    (cond ((tuatara.buffer:buffer-mark-active-p b)
           (multiple-value-bind (start end) (tuatara.buffer:buffer-region b)
             (when (eq (indent-lines b start end) :none) (tab-to-tab-stop))))
          (t
           (let ((in-blanks (<= p (+ line (line-indentation b line)))))
             (if (and (null *tab-key-action*) (not in-blanks))
                 (tab-to-tab-stop)
                 (let ((changed (indent-lines b line line :blank-lines t)))
                   (cond ((eq changed :none) (tab-to-tab-stop))
                         (t
                          ;; point in the blanks goes to the text; in the text it moved with it
                          (when in-blanks
                            (let ((line (tuatara.buffer:buffer-line-start b (point))))
                              (goto (+ line (line-indentation b line)))))
                          (when (and (eq *tab-key-action* :complete) (eql changed 0) (= (point) p))
                            (complete-at-point-in b :quiet t)))))))))))

(define-command quoted-insert ()
  "Read the next key and put in the character it stands for, whatever that key
does otherwise: \\[quoted-insert] \\`TAB' a tab character where
\\[indent-for-tab-command] puts spaces in, \\[quoted-insert] \\`C-l' a form
feed, \\[quoted-insert] \\`C-m' a carriage return. With a count, that many. A
digit after \\[quoted-insert] goes in as it is, not as the start of a
character's code."
  (let* ((key (let ((*keys-as-typed* t)) (read-key (substitute-command-keys "\\[quoted-insert]-" :marks t))))
         (char (key-character key)))
    (if (null char)
        (message "~a is no character to put in" (tuatara.frontend:key-description (tuatara.frontend:key-spec key)))
        (let ((text (make-string (max 1 (insert-count)) :initial-element char)))
          (if (hex-view-here-p)
              (hex-overwrite (tuatara.text:string-octets text))
              (goto (tuatara.buffer:buffer-insert (current-buffer) (point) text)))))))

(define-command indent-with-tabs-mode (:cursors :once)
  "Switch the current buffer between tab characters and spaces where
\\[indent-for-tab-command] and indentation go on to a tab stop; with a count,
tabs when it is positive, spaces when it is zero or less. Other buffers keep
what their major modes and *indent-with-tabs* say."
  (let* ((b (current-buffer))
         (tabs (switched-by-count (buffer-indent-tabs-p b))))
    (setf (tuatara.buffer:buffer-local b :indent-with-tabs) tabs)
    (message "Indent with tabs ~:[off~;on~] in this buffer" tabs)))
