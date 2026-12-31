;;;; lisp/org/edit.lisp --- Org's structure edited: subtrees moved and promoted, TODO states, new headlines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The commands that edit an Org document by its structure, as Org's do:
;;;; a subtree moved over its sibling (org-move-subtree-up and -down),
;;;; a headline promoted or demoted alone or with its subtree, the TODO
;;;; keyword cycled through the document's keywords (a task done noted with
;;;; CLOSED: and when, as org-log-done 'time does), a new headline after the
;;;; subtree (M-RET, as Emacs Org's org-insert-heading-respect-content) or a
;;;; new item in a list. Each is one step to undo.

(in-package #:tuatara.defaults)

;;; What is logged

(define-setting *org-log-done* :time
  "What is noted when a task is done.
- :time, as standard: a CLOSED: line with the time, which the agenda's log
  mode lists.
- nil: nothing."
  :values (member :time nil))

(define-setting *org-log-into-drawer* t
  "Where the notes logged of a task go.
The notes are a change of state, a repeat, a reschedule and a note taken.
- t: into the entry's :LOGBOOK: drawer, where they fold with it
  (*ORG-FOLD-METADATA*).
- nil: right after its planning line and properties, outside any drawer."
  :values boolean)

(define-setting *org-log-repeat* :time
  "What Org notes when a task that repeats is done.
- :time: the change of state, and LAST_REPEAT with the time.
- nil: nothing."
  :values (member :time nil))

;;; Where point is in the structure

(defun org-current-headline (tree position)
  "The innermost headline of TREE, the root of a parse, whose subtree holds
the character POSITION (the end of the text the last one's), or NIL: down the
tree, never through every headline."
  (let ((found nil))
    (labels ((holds-p (node)
               (and (<= (org-node-begin node) position)
                    (or (< position (org-node-end node))
                        (and (= position (org-node-end node)) (= position (org-node-end tree))))))
             (walk (node)
               (when (eq (org-node-type node) 'headline) (setf found node))
               (let ((child (find-if (lambda (c) (and (eq (org-node-type c) 'headline) (holds-p c)))
                                     (org-node-children node))))
                 (when child (walk child)))))
      (walk tree))
    found))

(defun org-line-span (text begin)
  "The line of TEXT beginning at the character BEGIN, as (BEGIN . END), END
where it ends, before its newline."
  (cons begin (string-line-end text begin)))

(defmethod mode-section-bounds ((mode org-mode) buffer position)
  "The subtree of the headline POSITION of BUFFER is under, its headline
with it; NIL before the first headline."
  (declare (ignore mode))
  (let* ((parse (org-parse-now buffer))
         (headline (org-current-headline (org-parse-tree parse) (org-parse-char parse position))))
    (when headline
      (values (org-parse-octet parse (org-node-begin headline))
              (org-parse-octet parse (org-node-end headline))))))

(defun org-siblings (headline tree)
  "The headlines beside HEADLINE, under the same parent (TREE's top for the first level), in order."
  (org-child-headlines (or (org-node-parent headline) tree)))

(defun org-line-ends-matched (old text newline crlf)
  "TEXT with the line ends of the lines of OLD, the text it stands in place of, as
ORG-LINE-ENDS-KEPT gives them; NEWLINE ends a new line, and CRLF is true where a carriage
return before a newline belongs to the line's end."
  (let* (;; the lines there as Org reads them, each (TEXT . END): in a CRLF buffer a
         ;; carriage return before a newline belongs to the end, elsewhere to the text
         (old-lines (let ((lines '()) (from 0) (n (length old)))
                      (loop for i from 0 below n
                            do (let ((c (char old i)))
                                 (cond ((char= c #\Newline)
                                        (if (and crlf (> i from) (char= (char old (1- i)) #\Return))
                                            (push (cons (subseq old from (1- i)) tuatara.buffer:+crlf+)
                                                  lines)
                                            (push (cons (subseq old from i) (string #\Newline)) lines))
                                        (setf from (1+ i)))
                                       ((and (char= c #\Return)
                                             (not (and (< (1+ i) n) (char= (char old (1+ i)) #\Newline))))
                                        (push (cons (subseq old from i) (string #\Return)) lines)
                                        (setf from (1+ i))))))
                      (nreverse lines)))
         ;; an empty TEXT is one empty line
         (new-lines (or (uiop:split-string text :separator '(#\Newline)) (list "")))
         (ended (butlast new-lines))
         (same-count (= (length ended) (length old-lines)))
         (by-text (make-hash-table :test 'equal)))
    (loop for (line . ending) in (reverse old-lines) do (push ending (gethash line by-text)))
    ;; lines found again first, each taking an end of its own text in order
    (let ((endings (loop for line in ended
                         collect (let ((queue (gethash line by-text)))
                                   (when queue
                                     (setf (gethash line by-text) (rest queue))
                                     (first queue))))))
      (with-output-to-string (out)
        (loop for line in ended
              for ending in endings
              for (nil . there) in (if same-count old-lines (make-list (length ended)))
              do (if (or ending there)
                     (progn (write-string line out) (write-string (or ending there) out))
                     ;; a new line ends as the buffer's do, a carriage return it came with left out
                     (progn (write-string (string-right-trim '(#\Return) line) out) (write-string newline out))))
        (write-string (car (last new-lines)) out)))))

(defun org-line-ends-kept (buffer start end text)
  "TEXT, Org's text for BUFFER's octets START below END as an edit leaves it,
each newline ending a line, with the line ends BUFFER had there: a line of TEXT
that was a line there ends as it ended (a newline, a carriage return and a
newline, or a carriage return alone), however the lines moved. A line changed
ends as the line in its place ended, when there are as many lines as before. A
new one as BUFFER makes lines (BUFFER-NEWLINE), a carriage return it came with
before its newline left out. So no line end the edit did not make changes, in a
file of one kind of line end or of several."
  (let ((old (tuatara.buffer:buffer-string buffer :start start :end end))
        (newline (tuatara.buffer:buffer-newline buffer)))
    ;; newlines alone, before and after: nothing to look up, however many lines there are
    (if (and (string= newline (string #\Newline)) (not (find #\Return old)) (not (find #\Return text)))
        text
        (org-line-ends-matched old text newline (buffer-crlf-p buffer)))))

(defun org-replace-chars (parse from to text &key point)
  "Put TEXT in place of the characters FROM below TO of PARSE (an ORG-PARSE)
in its buffer, one step to undo, and point at the character POINT (of the
text after) when given. Each line keeps the line end it had
\(ORG-LINE-ENDS-KEPT), a new one taking the buffer's own."
  (let* ((buffer (org-parse-buffer parse))
         (start (org-parse-octet parse from))
         (end (org-parse-octet parse to)))
    (tuatara.buffer:buffer-replace buffer start end (org-line-ends-kept buffer start end text))
    (when point
      (setf (tuatara.buffer:buffer-point buffer) (org-parse-octet parse point)))))

(defmacro with-org-structure ((parse buffer tree text position &key part) &body body)
  "Run BODY with PARSE the ORG-PARSE of the current Org buffer as it is now,
BUFFER that buffer, TREE and TEXT the parse's tree and text and POSITION
point as a character of it. With PART true, for a command that changes only
what is around point, PARSE in a large note is of the part holding point
alone (ORG-PARSE-AT-NOW), so that no parse of the whole note is waited for."
  `(let* ((,parse ,(if part
                       '(org-parse-at-now (current-buffer) (point))
                       '(org-parse-now (current-buffer))))
          (,buffer (org-parse-buffer ,parse))
          (,tree (org-parse-tree ,parse))
          (,text (org-parse-text ,parse))
          (,position (org-parse-point ,parse)))
     (declare (ignorable ,buffer ,tree ,text ,position))
     ,@body))

(defun org-entry-from-lines (headline lines final-newline)
  "The entry made of HEADLINE, its headline's line, and LINES under it, ending
with a newline when FINAL-NEWLINE is true."
  (format nil "~a~{~%~a~}~:[~;~%~]" headline lines final-newline))

;;; Moving subtrees

(defun org-move-subtree (direction)
  "Move the subtree point is in over its sibling in DIRECTION, :up or :down,
point going with it, each kept folded when it was."
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (null headline)
          (message "Not in a subtree")
          (let* ((siblings (org-siblings headline tree))
                 (index (position headline siblings))
                 (other (and index (let ((at (if (eq direction :down) (1+ index) (1- index))))
                                     (and (>= at 0) (nth at siblings))))))
            (if (null other)
                (message "Cannot move past superior level or buffer limit")
                (let* ((first (if (eq direction :down) headline other))
                       (second (if (eq direction :down) other headline))
                       (from (org-node-begin first))
                       (to (org-node-end second))
                       (first-text (subseq text from (org-node-end first)))
                       (second-text (subseq text (org-node-begin second) to))
                       (ended (and (plusp to) (char= (char text (1- to)) #\Newline)))
                       (moved (concatenate 'string (ensure-final-newline second-text)
                                           (ensure-final-newline first-text)))
                       (moved (if ended moved (subseq moved 0 (1- (length moved)))))
                       ;; folded before: folded after, where each went
                       (first-folded (let ((r (org-fold-range first text))) (and r (org-folded-p parse r))))
                       (second-folded (let ((r (org-fold-range second text))) (and r (org-folded-p parse r))))
                       (offset (- position (org-node-begin headline)))
                       ;; after the move, SECOND stands at FROM and FIRST after it
                       (second-at from)
                       (first-at (+ from (length (ensure-final-newline second-text))))
                       (new-begin (if (eq direction :down) first-at second-at)))
                  (org-replace-chars parse from to moved :point (+ new-begin offset))
                  (when (or first-folded second-folded)
                    (let ((after (org-parse-now buffer)))
                      (flet ((refold (begin)
                               (let ((h (org-headline-on-line (org-parse-tree after) (org-parse-text after) begin)))
                                 (when h
                                   (let ((r (org-fold-range h (org-parse-text after))))
                                     (when r (org-fold-chars after (car r) (cdr r))))))))
                        (when first-folded (refold first-at))
                        (when second-folded (refold second-at))))))))))))

(define-command org-move-subtree-down ()
  "Move the subtree point is in down, past its next sibling."
  (org-move-subtree :down))

(define-command org-move-subtree-up ()
  "Move the subtree point is in up, before its sibling above."
  (org-move-subtree :up))

;;; Promoting and demoting

(defun org-change-levels (parse headlines by)
  "Change the levels of HEADLINES of PARSE (an ORG-PARSE) by BY stars, one
step to undo, point staying on its character."
  (let* ((text (org-parse-text parse))
         (position (org-parse-point parse))
         (from (reduce #'min headlines :key #'org-node-begin))
         (to (reduce #'max headlines :key (lambda (h) (+ (org-node-begin h) (org-property h :level)))))
         (shift 0)
         (pieces '())
         (at from))
    (dolist (headline (sort (copy-list headlines) #'< :key #'org-node-begin))
      (let ((begin (org-node-begin headline)) (level (org-property headline :level)))
        (push (subseq text at begin) pieces)
        (push (make-string (+ level by) :initial-element #\*) pieces)
        ;; stars wholly before point move it; point among them stays
        (when (<= (+ begin level) position) (incf shift by))
        (setf at (+ begin level))))
    (push (subseq text at to) pieces)
    (org-replace-chars parse from to (format nil "~{~a~}" (nreverse pieces))
                       :point (max from (+ position shift)))))

(defun org-change-headline-level (subtree by)
  "Change the level of the headline point is in by BY (-1 promotes, 1
demotes), with SUBTREE all the headlines under it too."
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (cond ((null headline) (message "Not in a subtree"))
            ((and (minusp by) (= 1 (org-property headline :level))) (message "Cannot promote to level 0"))
            (t (org-change-levels parse (if subtree (org-headlines headline) (list headline)) by))))))

;;; TODO states

(define-setting *org-todo-keywords-not-cycled* (copy-list *org-cancel-keywords*)
  "The TODO keywords passed over as a task's keyword goes round to the next.
The keyword goes round by \\<org-mode>\\[org-todo], \\[org-next-state] and \\[org-previous-state], by RET on a task's
headline and by the agenda's \\<org-agenda-mode>\\[org-agenda-todo]. With the standard
keywords a task goes TODO, WAIT, DONE and none, never CANCELLED, which
\\<org-mode>\\[org-cancel-task] sets. The keywords of a file's own #+TODO: line are
passed over the same way.
- a list of keywords: those passed over.
- nil: every keyword takes its turn."
  :values (list-of string))

(defun org-keyword-sequence (keywords)
  "The TODO keywords of KEYWORDS in the order they cycle: those not done,
then those done, but for those of *ORG-TODO-KEYWORDS-NOT-CYCLED*. KEYWORDS
is (NOT-DONE . DONE), as ORG-PARSE-TODO-KEYWORDS gives them."
  (destructuring-bind (not-done . done) keywords
    (remove-if (lambda (keyword) (member keyword *org-todo-keywords-not-cycled* :test #'string=))
               (append not-done done))))

(defun org-state-note (new old now)
  "The note Org logs of a change of state from OLD to NEW at the universal time NOW, as
  - State \"DONE\"       from \"TODO\"       [2026-10-01 Thu 18:00]."
  (format nil
          "- State ~12a from ~12a ~a"
          (format nil "\"~a\"" new)
          (format nil "\"~a\"" (or old ""))
          (org-timestamp-text now)))

(defun org-entry-lines-with (lines property value)
  "LINES, those of an entry after its headline, with PROPERTY set to VALUE in
its property drawer, made after its planning line when it has none. A
:PROPERTIES: line with no :END: after it is no drawer, as in Org."
  (let* ((planning (and lines (org-planning-line-p (first lines))))
         (head (if planning (list (first lines)) '()))
         (rest (if planning (rest lines) lines))
         (end (and rest (string-equal (string-trim *org-blanks* (first rest)) ":PROPERTIES:")
                   (position-if (lambda (l) (string-equal (string-trim *org-blanks* l) ":END:")) rest)))
         (drawer '()))
    (if end
        (setf drawer (subseq rest 0 (1+ end))
              rest (subseq rest (1+ end)))
        (setf drawer (list ":PROPERTIES:" ":END:")))
    (let* ((key (format nil ":~a:" property))
           (line (format nil "~10a ~a" key value))
           (at (position-if (lambda (l)
                              (let ((from (or (position-if-not #'space-or-tab-char-p l) (length l))))
                                (and (<= (+ from (length key)) (length l))
                                     (string-equal key l :start2 from :end2 (+ from (length key))))))
                            drawer)))
      (if at
          (setf (nth at drawer) line)
          (setf drawer (append (butlast drawer) (list line) (last drawer)))))
    (append head drawer rest)))

(defun org-line-after (text position)
  "Where the line after the one ending at or after POSITION in TEXT begins."
  (min (length text) (1+ (string-line-end text (max 0 (min position (length text)))))))

(defun org-log-place (owner text)
  "Where what OWNER logs goes in TEXT, OWNER a headline or a list item with a
checkbox, as two values: where a :LOGBOOK: drawer is made for it, or a line goes
with none (the line after a headline's own line, its planning line and its
properties; after an item's first line). And where the line after the first line
of its :LOGBOOK: drawer begins, the first drawer of that name in its own text (a
sub-headline's or a list item's left to them), or NIL when it has none."
  (let* ((*org-text* text)
         (item-p (eq (org-node-type owner) 'item))
         (children (if item-p
                       (org-node-children owner)
                       (let ((section (find 'section (org-node-children owner) :key #'org-node-type)))
                         (and section (org-node-children section)))))
         (place (org-line-after text (org-node-begin owner)))
         (drawer (find-if (lambda (child) (and (eq (org-node-type child) 'drawer)
                                               (string-equal (org-property child :drawer-name) "LOGBOOK")))
                          children)))
    (unless item-p
      (loop for child in children
            while (member (org-node-type child) '(planning property-drawer))
            do (setf place (org-line-after text (max (org-node-begin child) (1- (org-content-end child)))))))
    (values place (and drawer (org-line-after text (org-node-begin drawer))))))

(defun org-log-edit (owner text lines &key (drawer t))
  "The edit, (FROM TO NEW) of TEXT's characters, logging LINES for OWNER, a
headline or a list item with a checkbox, newest first: at the top of its
:LOGBOOK: drawer, one made where ORG-LOG-PLACE says when it has none; with
DRAWER NIL, there with no drawer. An item's lines are set in under it, as far
as the text after its bullet."
  (multiple-value-bind (place logbook) (org-log-place owner text)
    (let* ((indent (if (eq (org-node-type owner) 'item) (org-item-indent owner text) ""))
           (body (format nil "~{~a~a~%~}" (loop for line in lines collect indent collect line))))
      (if (and drawer logbook)
          (list logbook logbook body)
          (let ((new (if drawer (format nil "~a:LOGBOOK:~%~a~a:END:~%" indent body indent) body)))
            (list place place (concatenate 'string (org-text-lead-newline text place) new)))))))

(defun org-entry-with-log (headline text lines drawer)
  "The text of HEADLINE's entry in TEXT (from its line to its first
sub-headline), with LINES logged as ORG-LOG-EDIT logs them (DRAWER as it
takes it); none when LINES is NIL."
  (let ((begin (org-node-begin headline))
        (end (org-entry-end headline text)))
    (if (null lines)
        (subseq text begin end)
        (destructuring-bind (from to new) (org-log-edit headline text lines :drawer drawer)
          (concatenate 'string (subseq text begin from) new (subseq text to end))))))

(defun org-entry-end (headline text)
  "Where the entry of HEADLINE ends in TEXT: at its first sub-headline, else at its end."
  (let ((child (find 'headline (org-node-children headline) :key #'org-node-type)))
    (if child (org-node-begin child) (min (length text) (org-node-end headline)))))

(defun org-keyword-place (text begin level line-end)
  "Where in TEXT the TODO keyword of the headline at BEGIN, LEVEL stars deep,
is or would be put: after its stars and the spaces and tabs after them, at
LINE-END, its line's end, at the latest."
  (or (position-if-not #'space-or-tab-char-p text :start (min line-end (+ begin level)) :end line-end)
      line-end))

(defparameter *org-laid-out-blocks* '("src" "example" "export" "comment")
  "The Org blocks whose contents are not prose; a quote, verse or centred
block is, and so is one of a name of your own (#+begin_note).")

(defun laid-out-block-p (name)
  "True when NAME, the name of a block as #+begin_NAME writes it in lower case,
is of a block whose contents are not prose (*ORG-LAID-OUT-BLOCKS*)."
  (and name (member name *org-laid-out-blocks* :test #'string=) t))

(defparameter *org-block-line-scanner* (cl-ppcre:create-scanner "(?im)^(?:\\*+ |[ \\t]*#\\+(begin|end)_(\\S+))")
  "Finds a headline or a #+begin_ or #+end_ line of Org; its two groups are
which of the two and the block's name.")

(defun org-block-open-after (kind name open)
  "The block of lines kept as written that is open after a line of Org, OPEN
being the one open before it, as the name of the block in lower case, or NIL.
KIND is NIL for a headline, which closes it, else \"begin\" or \"end\" and NAME
the block's name. Only a #+begin_ of a block whose contents are not prose
\(*ORG-LAID-OUT-BLOCKS*) opens one, and only the #+end_ of the same name closes
it: what is between, as a #+begin_quote line in source code, is its text."
  (cond ((null kind) nil)
        (open (if (and (string-equal kind "end") (string= name open)) nil open))
        ((and (string-equal kind "begin") (laid-out-block-p name)) name)))

(defun org-verbatim-after (text open)
  "The block kept as written that is open after TEXT, a line of Org, OPEN
being the one open before it (ORG-BLOCK-OPEN-AFTER); OPEN when the line is
neither a headline nor a #+begin_ or #+end_ line."
  (multiple-value-bind (start end group-starts group-ends) (cl-ppcre:scan *org-block-line-scanner* text)
    (declare (ignore end))
    (if (and start (zerop start))
        (org-block-open-after (and (aref group-starts 0) (subseq text (aref group-starts 0) (aref group-ends 0)))
                              (and (aref group-starts 1)
                                   (string-downcase (subseq text (aref group-starts 1) (aref group-ends 1))))
                              open)
        open)))

(defmethod mode-verbatim-after ((mode org-mode) text verbatim)
  "The block open after TEXT (ORG-VERBATIM-AFTER), VERBATIM the one open before."
  (org-verbatim-after text verbatim))

(defmethod mode-verbatim-line-p ((mode org-mode) buffer line)
  "The block whose contents are not prose that LINE is inside, as its name; the
lines above it read on from the headline above, or as far back as
LINES-ABOVE goes."
  (let ((texts '()) (open nil))
    (lines-above buffer line (lambda (text) (push text texts) (cl-ppcre:scan *org-headline-line-scanner* text)))
    (dolist (text texts open)
      (setf open (org-verbatim-after text open)))))

(defun org-verbatim-lines (lines)
  "For each of LINES, lines of Org, whether it is inside a block whose contents
are not prose (*ORG-LAID-OUT-BLOCKS*), a source or example block, as a list
in their order. A headline ends such a block, as it does in Org."
  (let ((open nil))
    (mapcar (lambda (line)
              (prog1 (and open t)
                (setf open (org-verbatim-after line open))))
            lines)))

(defun org-boxes-cleared (lines)
  "LINES, an entry's, with every list item's checkbox cleared ([X] and [-]
made [ ]) and the counts on the lines of items with checkboxes made nought
\([0/3], [0%]), and whether a checkbox was cleared, as two values. The lines
of source and example blocks are left as they are (ORG-VERBATIM-LINES)."
  (let ((changed nil))
    (values (mapcar (lambda (line verbatim)
                      (multiple-value-bind (start end starts)
                          (and (not verbatim) (cl-ppcre:scan *org-checkbox-line-scanner* line))
                        (declare (ignore end))
                        (if (null start)
                            line
                            (let ((box (aref starts 0)))
                              (unless (char= (char line (1+ box)) #\Space) (setf changed t))
                              (org-cookies-nought
                               (concatenate 'string (subseq line 0 box) "[ ]" (subseq line (+ box 3))))))))
                    lines (org-verbatim-lines lines))
            changed)))

(defun org-cookies-nought (text)
  "TEXT with its statistics cookies made nought: [2/3] [0/3], [66%] [0%]."
  (cl-ppcre:regex-replace-all "\\[[0-9]+%\\]" (cl-ppcre:regex-replace-all "\\[[0-9]+/([0-9]+)\\]" text "[0/\\1]")
                              "[0%]"))

(defun org-cookies-saying (text done total)
  "TEXT with its statistics cookies saying DONE of TOTAL: [2/3], [66%]."
  (cl-ppcre:regex-replace-all "\\[[0-9]*(?:%|/[0-9]*)\\]" text
                              (lambda (cookie) (org-cookie-text cookie done total))
                              :simple-calls t))

(defun org-boxes-ticked (lines)
  "How many of the checkboxes of LINES, an entry's, that are least indented
\(those its headline's counts count) are ticked, and how many there are, as
two values. The lines of source and example blocks are not read."
  (let ((boxes (loop for line in lines
                     for verbatim in (org-verbatim-lines lines)
                     for (start nil starts) = (multiple-value-list
                                               (and (not verbatim) (cl-ppcre:scan *org-checkbox-line-scanner* line)))
                     when start
                       collect (cons (org-leading-blanks line 0) (char= (char line (1+ (aref starts 0))) #\X)))))
    (let ((least (loop for box in boxes minimize (car box))))
      (loop for (indent . ticked) in boxes
            when (= indent least) count ticked into done and count t into total
            finally (return (values done total))))))

(defparameter *org-boxes-ticked-words* '("checkboxes ticked" "sub-tasks done")
  "What the note of a repeating task done says was counted: its checkboxes
ticked, or its sub-tasks done.")

(defun org-boxes-ticked-note (done total subtasks)
  "The line under the note of a repeating task done that says how many of its
checkboxes were ticked then (DONE of TOTAL), or with SUBTASKS of its
sub-tasks done, before they were opened again for the next time."
  (format nil "  ~d of ~d ~a" done total (elt *org-boxes-ticked-words* (if subtasks 1 0))))

(defparameter *org-boxes-ticked-scanner*
  (cl-ppcre:create-scanner (format nil "^[ \\t]+([0-9]+) of ([0-9]+) (?:~{~a~^|~})[ \\t]*$"
                                   (mapcar #'cl-ppcre:quote-meta-chars *org-boxes-ticked-words*)))
  "Reads the line ORG-BOXES-TICKED-NOTE writes, the two counts groups.")

(defun org-subtasks-reopened (lines done-keywords first-todo)
  "LINES, those of the sub-headlines of a repeating task and what is under
them, opened again for its next time: each sub-task with a keyword of
DONE-KEYWORDS made FIRST-TODO, the CLOSED: of its planning line taken out,
checkboxes cleared and counts made nought (ORG-BOXES-CLEARED); and how many
sub-tasks were opened, as a second value."
  (let ((opened 0) (after-opened nil) (out '()))
    (dolist (line (org-boxes-cleared lines))
      (multiple-value-bind (start end) (org-headline-first-word line)
        (cond ((and start (member (subseq line start end) done-keywords :test #'string=))
               (incf opened)
               (setf after-opened t)
               (push (org-cookies-nought (concatenate 'string (subseq line 0 start) first-todo (subseq line end)))
                     out))
              ((and after-opened (cl-ppcre:scan "^[ \\t]*CLOSED: \\[[^]\\n]*\\]" line))
               (setf after-opened nil)
               (let ((rest (org-planning-closed line nil)))
                 (unless (string= (string-trim *org-blanks* rest) "") (push rest out))))
              (t (setf after-opened nil)
                 (push (if (cl-ppcre:scan *org-headline-line-scanner* line) (org-cookies-nought line) line) out)))))
    (values (nreverse out) opened)))

(defun org-keyword-span (text headline old)
  "Where in TEXT the TODO keyword OLD of HEADLINE is, or would be put, as two
values: its start (ORG-KEYWORD-PLACE), and where it ends with the space after
it; both the start for OLD NIL."
  (let* ((begin (org-node-begin headline))
         (line-end (string-line-end text begin))
         (at (org-keyword-place text begin (org-property headline :level) line-end)))
    (values at (if old (min line-end (+ at (length old) 1)) at))))

(defun org-repeat-counts (headline text)
  "What HEADLINE's counts count in TEXT as its task repeats, as a list (DONE
ALL SUB-TASKS-P): its TODO sub-headlines (ORG-COUNTED-TODOS), or with none the
checkboxes of its entry (ORG-BOXES-TICKED)."
  (multiple-value-bind (all finished) (org-counted-todos headline)
    (if (plusp all)
        (list finished all t)
        (let ((line-end (string-line-end text (org-node-begin headline))))
          (append (multiple-value-list (org-boxes-ticked (text-lines (subseq text line-end
                                                                                 (org-entry-end headline text)))))
                  (list nil))))))

(defun org-repeat-log-lines (headline text old done now counts cancelling-time)
  "The lines logged for HEADLINE of TEXT as its task repeats, going from OLD
to DONE at the universal time NOW, COUNTS as ORG-REPEAT-COUNTS gives them: a
cancelled time's note for CANCELLING-TIME, else with *ORG-LOG-REPEAT* the change
of state, how many were ticked or done under it when its headline counts them."
  (cond (cancelling-time (list (org-occurrence-note :cancelled cancelling-time nil now)))
        ((and *org-log-repeat* (plusp (second counts)) (org-cookies-of headline text))
         ;; a note's own words go on the lines after its \\, as Org writes them
         (list (concatenate 'string (org-state-note done old now) " \\\\")
               (org-boxes-ticked-note (first counts) (second counts) (third counts))))
        (*org-log-repeat* (list (org-state-note done old now)))))

(defun org-repeat-message (rule done-for cancelled cancelling-time first-todo boxes-cleared reopened)
  "Say what a repeat did: what it was done or cancelled for (DONE-FOR, the
text of a day; CANCELLING-TIME, an occurrence), the next day of RULE when it
goes by one, CANCELLED the times cancelled before, the keyword FIRST-TODO it
was given again, whether BOXES-CLEARED and how many sub-tasks were REOPENED."
  (let* ((for-day (cond (cancelling-time (car cancelling-time))
                        (done-for (org-ts-day-number (org-read-ts done-for)))))
         (next (and rule for-day
                    (org-rule-next-open rule (1+ for-day)
                                        (if cancelling-time (cons cancelling-time cancelled) cancelled)))))
    (message "~a~@[; next ~a~]: ~a~:[~;, its checkboxes cleared~]~[~:;, ~:*~d sub-task~:p opened again~]"
             (cond (cancelling-time (format nil "Cancelled for ~a" (org-occurrence-words cancelling-time)))
                   (done-for (format nil "Done for ~a" (subseq done-for 1 (1- (length done-for)))))
                   (t "Entry repeats"))
             (and next (format-day "%F %a" next)) first-todo boxes-cleared reopened)))

(defun org-repeated-title (headline-line begin text headline old first-todo)
  "HEADLINE-LINE, the first line of the entry of HEADLINE, which begins at BEGIN of TEXT, with the
keyword FIRST-TODO in place of OLD."
  (multiple-value-bind (keyword-at old-end) (org-keyword-span text headline old)
    (concatenate 'string (subseq headline-line 0 (- keyword-at begin)) first-todo " "
                 (subseq headline-line (- old-end begin)))))

(defun org-repeated-entry-text (title moved now done-for subtree keywords counts)
  "The text of an entry that repeats, for its next time, and of its sub-tasks SUBTREE when any of
them is opened again: TITLE its first line, MOVED the lines under it, their dates moved, or NIL for
none, LAST_REPEAT set for DONE-FOR, the day a rule's task is done for, or NOW, its checkboxes cleared, and
the counts of its title cleared when what they count is (COUNTS, ORG-REPEAT-COUNTS). KEYWORDS are the
note's, as ORG-PARSE-TODO-KEYWORDS gives them. Returns also how many boxes were cleared, how many sub-tasks opened
again, and the title."
  (multiple-value-bind (lines boxes-cleared) (org-boxes-cleared (text-lines (or moved "")))
    (multiple-value-bind (reopened-lines reopened)
        (org-subtasks-reopened (text-lines subtree) (cdr keywords) (first (car keywords)))
      (let* ((title (if (if (third counts) (plusp reopened) boxes-cleared) (org-cookies-nought title) title))
             (last-repeat (or done-for (and *org-log-repeat* (org-timestamp-text now))))
             (lines (if last-repeat (org-entry-lines-with lines "LAST_REPEAT" last-repeat) lines))
             (entry (org-entry-from-lines title lines
                                          (and moved (or (ends-with-newline-p moved) (null lines))))))
        (values (if (plusp reopened)
                    (format nil "~a~{~a~^~%~}~:[~;~%~]" (ensure-final-newline entry)
                            reopened-lines (ends-with-newline-p subtree))
                    entry)
                boxes-cleared reopened title)))))

(defun org-repeat-entry (parse headline position old done now &key cancelling-time)
  "Repeat the task of HEADLINE (of PARSE, an ORG-PARSE), with timestamps
that repeat, as it goes from OLD to the done keyword DONE at the universal
time NOW: those timestamps moved to their next time, its keyword the first of
its sequence again, and with *ORG-LOG-REPEAT* LAST_REPEAT set and the change
of state logged; in one step to undo. A task by rule (ORG-RULE-TIMESTAMP-IN)
keeps its rule, LAST_REPEAT, set whatever *ORG-LOG-REPEAT* says, saying the
day it is done for (ORG-RULE-DONE-TEXT). Its checkboxes are cleared for the
next time (ORG-BOXES-CLEARED), and the counts of its headline with them when
they count checkboxes; its sub-tasks done are opened again
\(ORG-SUBTASKS-REOPENED), and its counts with them when they count those. How
many were ticked or done is said under the note of DONE when its headline
counts them (*ORG-BOXES-TICKED-NOTE*), for the agenda's line of the day it
was done. The times cancelled one at a time \(ORG-OCCURRENCE-NOTES) are
passed over. CANCELLING-TIME, an occurrence, is the time this one is cancelled,
not done: noted as such \(ORG-OCCURRENCE-NOTE), whatever *ORG-LOG-REPEAT* says."
  (let* ((text (org-parse-text parse))
         (keywords (org-parse-todo-keywords parse))
         (begin (org-node-begin headline))
         (line-end (string-line-end text begin))
         (end (org-entry-end headline text))
         (cancelled (org-entry-notes headline text))
         (first-todo (first (car keywords)))
         (subtree-end (max end (min (length text) (org-node-end headline))))
         (counts (org-repeat-counts headline text))
         (entry (org-entry-with-log headline text
                                    (org-repeat-log-lines headline text old done now counts cancelling-time)
                                    *org-log-into-drawer*))
         (line (subseq entry 0 (position #\Newline entry)))
         (passed-over (if cancelling-time (cons cancelling-time cancelled) cancelled))
         ;; a date in the title repeats as one under it does
         (title (org-repeat-timestamps (org-repeated-title line begin text headline old first-todo) now passed-over))
         (moved (and (< (length line) (length entry))
                     (org-repeat-timestamps (subseq entry (1+ (length line))) now passed-over)))
         (rule (org-rule-timestamp-in entry 0 (length entry)))
         (done-for (and rule (org-rule-done-text rule (org-headline-property headline "LAST_REPEAT") now cancelled))))
    (multiple-value-bind (new boxes-cleared reopened title)
        (org-repeated-entry-text title moved now done-for (subseq text end subtree-end) keywords counts)
      (org-replace-chars parse begin (if (plusp reopened) subtree-end end) new
                         :point (if (<= position line-end) (min position (+ begin (length title))) begin))
      (org-repeat-message rule done-for cancelled cancelling-time first-todo boxes-cleared reopened))))

(defun org-change-todo (new-keyword)
  "Set the TODO keyword of the headline point is in to what NEW-KEYWORD, a
function of the document's parse (an ORG-PARSE) and the headline, returns: a
keyword, or NIL for none. As ORG-PUT-TODO sets it."
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (null headline)
          (message "Not in a subtree")
          (org-put-todo parse position headline (funcall new-keyword parse headline))))))

(defun org-set-todo (step)
  "Set the TODO keyword of the headline point is in to the one STEP (1 or -1)
from it in the document's sequence (ORG-KEYWORD-SEQUENCE), none past either
end; from none, or from a keyword the sequence passes over, the first with
STEP 1 and the last with -1. As ORG-PUT-TODO sets it."
  (org-change-todo
   (lambda (parse headline)
     (let* ((sequence (org-keyword-sequence (org-parse-todo-keywords parse)))
            (old (org-property headline :todo-keyword))
            (index (and old (position old sequence :test #'string=))))
       (if index
           (let ((next (+ index step))) (and (< -1 next (length sequence)) (nth next sequence)))
           (if (plusp step) (first sequence) (car (last sequence))))))))

(defun org-set-todo-to (keyword)
  "Set the TODO keyword of the headline point is in to KEYWORD, NIL for none,
as ORG-PUT-TODO sets it."
  (org-change-todo (constantly keyword)))

(defun org-put-todo (parse position headline new &key (repeat t))
  "Make NEW, a TODO keyword or NIL for none, the keyword of HEADLINE of PARSE
\(an ORG-PARSE), POSITION point as a character of it: reaching a done
keyword from one not done notes when (CLOSED:), leaving it takes that away.
A task whose date repeats, made done, is done this time and moves on to its
next date instead, unless REPEAT is NIL."
  (let* ((text (org-parse-text parse))
         (done-keywords (cdr (org-parse-todo-keywords parse)))
         (old (org-property headline :todo-keyword))
         (begin (org-node-begin headline))
         (line-end (string-line-end text begin))
         (inserted (if new (format nil "~a " new) ""))
         (was-done (and old (member old done-keywords :test #'string=)))
         (now-done (and new (member new done-keywords :test #'string=)))
         (now (org-now)))
    (when (and repeat now-done (not was-done)
               (or (org-repeating-timestamp-in-p text begin (org-entry-end headline text))
                   ;; a task by rule with no day after this one is done for good
                   (let ((rule (org-rule-timestamp-in text begin (org-entry-end headline text))))
                     (and rule (org-rule-goes-on-p rule (org-headline-property headline "LAST_REPEAT") now
                                                   (org-entry-notes headline text))))))
      (return-from org-put-todo (org-repeat-entry parse headline position old new now)))
    ;; the planning line under the headline: CLOSED: added or taken away
    (multiple-value-bind (keyword-at old-end) (org-keyword-span text headline old)
      (let* ((next-line (min (length text) (1+ line-end)))
             (planning (and (< next-line (length text))
                            (org-planning-line-p text :start next-line :end (string-line-end text next-line))))
             (planning-end (and planning (string-line-end text next-line)))
             (planning-text (and planning (subseq text next-line planning-end)))
             (new-planning
              (cond ((and now-done (not was-done) (not *org-log-done*)) nil)
                    ((and now-done (not was-done))
                     (if planning (org-planning-closed planning-text (org-timestamp-text now)) :new))
                    ((and was-done (not now-done) planning) (org-planning-closed planning-text nil))
                    (t nil))))
        (let* ((headline-text (concatenate 'string (subseq text begin keyword-at) inserted
                                           (subseq text old-end line-end)))
               (region-end (cond ((null new-planning) line-end)
                                 ((eq new-planning :new) line-end)
                                 (t planning-end)))
               (replacement
                (cond ((null new-planning) headline-text)
                      ((eq new-planning :new)
                       (format nil "~a~%CLOSED: ~a" headline-text (org-timestamp-text now)))
                      ((string= (string-trim *org-blanks* new-planning) "")
                       ;; the planning line emptied: it goes, with its newline
                       (setf region-end (min (length text) (1+ planning-end)))
                       (format nil "~a~%" headline-text))
                      (t (format nil "~a~%~a" headline-text new-planning)))))
          (org-replace-chars parse begin region-end replacement
                             :point (cond ((<= position line-end)
                                           ;; on the headline's line: moved by the keyword's change of length
                                           (if (>= position old-end)
                                               (+ position (- (length inserted) (- old-end keyword-at)))
                                               position))
                                          ;; after what is replaced: moved by its change of length
                                          ((>= position region-end)
                                           (+ position (- (length replacement) (- region-end begin))))
                                          ;; in the planning line changed: kept within it
                                          (t (min position (+ begin (length replacement))))))
          (message "~:[No keyword~;~:*~a~]" new))))))

(defun org-planning-closed (line stamp)
  "LINE, a planning line, with its CLOSED: taken out, and with STAMP, an
inactive timestamp's text, given, CLOSED: STAMP put first: one CLOSED: on the
line at most. Trailing blanks left out."
  (let ((without (string-right-trim *org-blanks* (cl-ppcre:regex-replace-all "CLOSED:[ \\t]*\\[[^]\\n]*\\][ \\t]*"
                                                                             line ""))))
    (if stamp
        (string-right-trim *org-blanks* (cl-ppcre:regex-replace "^([ \\t]*)" without
                                                                (format nil "\\1CLOSED: ~a " stamp)))
        without)))

(define-command org-todo ()
  "Change the TODO keyword of the headline point is in to the next of the
document's (#+TODO:, else TODO, WAIT and DONE), none after the last, those of
*org-todo-keywords-not-cycled* passed over (CANCELLED, which
\\[org-cancel-task] sets); a task done is noted with CLOSED: and when. On a
list item's line with a checkbox, tick it, or clear it, as a task done or
not, logged (*org-log-checkboxes*)."
  (unless (call-on-checkbox-item #'org-toggle-checkbox)
    (org-set-todo 1)
    (org-todo-changed (current-buffer))))

(define-setting *org-return-cycles-todo* t
  "Whether RET on a task's headline in NORMAL state changes its TODO keyword.
- t: \\<normal>\\[tuatara-normal-return] in NORMAL state on a headline's line with a TODO
  keyword changes it to the next, as \\[org-todo] does, but never to none,
  going TODO to WAIT to DONE and round, or round the document's #+TODO: keywords,
  those of *org-todo-keywords-not-cycled* passed over (a link point is on is
  followed first). A task whose date repeats, made done, is done this time
  and goes on to its next. While a checkbox right under it is not ticked or a
  TODO under it not done, the keywords that are done are passed over: TODO to
  NEXT to WAIT and round with #+TODO: TODO NEXT WAIT | DONE; with none other
  to go to, it says what is open, and \\[org-todo] makes it done all the
  same.
- nil: the keyword is left to \\[org-todo]."
  :values boolean)

(defun org-open-under (headline)
  "What keeps HEADLINE from being done: how many of the checkboxes right under
it are not ticked, and how many of its TODO sub-headlines are not done, as
two values."
  (multiple-value-bind (boxes ticked) (org-checkbox-counts headline)
    (multiple-value-bind (tasks done) (org-headline-todo-counts headline)
      (values (- boxes ticked) (- tasks done)))))

(defun org-todo-return (buffer)
  "\\<normal>\\[tuatara-normal-return] in an Org buffer on a headline's line with a TODO
keyword: change it to the next, round to the first after the last
\(*ORG-RETURN-CYCLES-TODO*), the done ones passed over while a checkbox under
it is not ticked or a TODO under it not done; with none other to go to, say
what is open. True when it handled the line."
  ;; the file parsed only for a line that is a headline
  (when (and *org-return-cycles-todo* (typep (buffer-major-mode buffer) 'org-mode)
             (cl-ppcre:scan *org-headline-line-scanner* (buffer-line-head buffer (tuatara.buffer:buffer-point buffer))))
    (let* ((parse (org-parse-now buffer))
           (text (org-parse-text parse))
           (headline (org-headline-on-line (org-parse-tree parse) text (org-parse-point parse)))
           (keyword (and headline (org-property headline :todo-keyword))))
      (when keyword
        (let* ((sequence (org-keyword-sequence (org-parse-todo-keywords parse)))
               (done-keywords (cdr (org-parse-todo-keywords parse)))
               (count (length sequence))
               (index (or (position keyword sequence :test #'string=) -1)))
          (multiple-value-bind (boxes tasks) (org-open-under headline)
            (let* ((open (plusp (+ boxes tasks)))
                   (target (loop for k from 1 to count
                                 for candidate = (nth (mod (+ index k) count) sequence)
                                 unless (and open (member candidate done-keywords :test #'string=))
                                   return candidate)))
              (check-writable buffer)
              (if (or (null target) (string= target keyword))
                  (let ((done (find-if (lambda (k) (member k done-keywords :test #'string=)) sequence)))
                    (message "Not ~a yet: ~@[~a~]~:[~; and ~]~@[~a~] still open; ~a makes it ~a all the same"
                             done
                             (and (plusp boxes) (format nil "~d checkbox~:*~[es~;~:;es~]" boxes))
                             (and (plusp boxes) (plusp tasks))
                             (and (plusp tasks) (format nil "~d task~:p" tasks))
                             (substitute-command-keys "\\<org-mode>\\[org-todo]") done))
                  (progn
                    ;; straight to it: round from the last to the first without passing through none
                    (org-set-todo-to target)
                    (org-todo-changed buffer))))
            t))))))

(define-command org-next-state ()
  "On a headline, its next TODO keyword, as \\[org-todo] does."
  (org-set-todo 1)
  (org-todo-changed (current-buffer)))

(define-command org-previous-state ()
  "On a headline, its TODO keyword before, none before the first."
  (org-set-todo -1)
  (org-todo-changed (current-buffer)))

(defun org-cancel-keyword (keywords)
  "The done keyword of KEYWORDS that cancels a task: CANCELLED, else
CANCELED; NIL when they have neither. KEYWORDS is (NOT-DONE . DONE)."
  (let ((done (cdr keywords)))
    (find-if (lambda (name) (member name done :test #'string=)) *org-cancel-keywords*)))

(defvar *org-agenda-occurrence* nil
  "While the agenda cancels or schedules the entry on its line, the time of
that line, an occurrence (ORG-OCCURRENCE-NOTES); NIL for the entry's time
open now.")
(pushnew '*org-agenda-occurrence* *question-variables*)

(defun org-repeats-in-p (text start end)
  "True when the entry in TEXT from START below END has a date that repeats:
a timestamp with a repeater, or one by rule."
  (or (org-repeating-timestamp-in-p text start end) (org-rule-timestamp-in text start end)))

(defun org-entry-notes (headline text)
  "The times of HEADLINE's entry in TEXT cancelled and moved one at a time,
as two values (ORG-OCCURRENCE-NOTES)."
  (org-occurrence-notes text (string-line-end text (org-node-begin headline)) (org-entry-end headline text)))

(defun org-task-keyword-p (keyword keywords)
  "True when KEYWORD is one of the TODO keywords KEYWORDS not done: the entry
it heads is a task still to do. KEYWORDS is (NOT-DONE . DONE)."
  (and keyword (not (member keyword (cdr keywords) :test #'string=))))

(defun org-occurrence< (a b)
  "True when the occurrence A comes before B: by day, then by time of day,
one of no time first."
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (or (cdr a) -1) (or (cdr b) -1)))))

(defun org-open-occurrence (headline text now task)
  "The time of the repeating entry of HEADLINE in TEXT open at the universal
time NOW, an occurrence, or NIL. Of a TASK, the time it is done for when
marked done: by rule, the day ORG-RULE-DONE-DAY gives; else the earliest of
its timestamps that repeat. Of an entry that is no task, the first of its
times from today on."
  (let* ((start (org-node-begin headline))
         (end (org-entry-end headline text))
         (cancelled (org-entry-notes headline text))
         (today (org-today now))
         (rule (org-rule-timestamp-in text start end)))
    (if rule
        (let ((day (if task
                       (let ((last (org-read-ts (or (org-headline-property headline "LAST_REPEAT") ""))))
                         (org-rule-done-day rule (and last (org-ts-day-number last)) today cancelled))
                       (org-rule-next-open rule today cancelled))))
          (and day (cons day (org-rule-time-of-day rule))))
        (let ((open '()))
          (map-org-dates
           (lambda (s e)
             (let ((ts (org-read-ts (subseq text s e))))
               (when (org-repeating-ts-p ts)
                 (let* ((time (org-ts-time-of-day ts))
                        (repeater (org-ts-repeat-spec ts))
                        (day (if task
                                 (org-ts-day-number ts)
                                 (org-step-past (org-repeat-day repeater today :future)
                                                (lambda (day) (org-repeat-day repeater (1+ day) :future))
                                                (lambda (day) (org-cancelled-p cancelled day time))))))
                   (when day (push (cons day time) open))))))
           *org-active-timestamp-scanner* text start end)
          (first (sort open #'org-occurrence<))))))

(defun org-log-note (parse headline position note)
  "Note NOTE in the log of HEADLINE's entry of PARSE (an ORG-PARSE, POSITION
point as a character of it), point kept on the headline's line, else put at
its start."
  (let ((text (org-parse-text parse))
        (begin (org-node-begin headline)))
    (org-replace-chars parse begin (org-entry-end headline text)
                       (org-entry-with-log headline text (list note) *org-log-into-drawer*)
                       :point (if (<= position (string-line-end text begin)) position begin))))

(defun org-cancel-occurrence (parse headline position occurrence)
  "Cancel one time of the repeating entry of HEADLINE of PARSE (an ORG-PARSE,
POSITION point as a character of it), the rest going on: OCCURRENCE,
or the one open now (ORG-OPEN-OCCURRENCE) when it is NIL, where it was moved
to when it was. Noted in its log (ORG-OCCURRENCE-NOTE), which the agenda and
the repeats read; a task's open time cancelled moves it on to its next, as
done does."
  (let* ((text (org-parse-text parse))
         (now (org-now))
         (keyword (org-property headline :todo-keyword))
         (task (org-task-keyword-p keyword (org-parse-todo-keywords parse)))
         (open (org-open-occurrence headline text now task)))
    (multiple-value-bind (cancelled moved) (org-entry-notes headline text)
      (let ((wanted (let ((at (or occurrence open))) (and at (org-moved-target moved at)))))
        (cond ((null wanted) (message "No time of it is left to cancel"))
              ((org-cancelled-p cancelled (car wanted) (cdr wanted))
               (message "~a is cancelled already" (org-occurrence-words wanted)))
              ;; the time open now, where it is or where it was moved to
              ((and task open (or (= (car wanted) (car open)) (equal wanted (org-moved-target moved open))))
               (org-repeat-entry parse headline position keyword "CANCELLED" now :cancelling-time wanted))
              (t (org-log-note parse headline position (org-occurrence-note :cancelled wanted nil now))
                 (message "Cancelled for ~a; the rest of it goes on" (org-occurrence-words wanted))))))))

(defun org-move-occurrence (parse headline position occurrence to)
  "Move one time of the repeating entry of HEADLINE of PARSE (an ORG-PARSE,
POSITION point as a character of it) to the occurrence TO, its own time of
day kept when TO has none, the rest as it was: OCCURRENCE, or the one open
now (ORG-OPEN-OCCURRENCE) when it is NIL, where it was moved to when it was.
Noted in its log (ORG-OCCURRENCE-NOTE), which the agenda reads: that time
listed on TO's day, and a task done there done for the time it was."
  (let* ((text (org-parse-text parse))
         (now (org-now))
         (task (org-task-keyword-p (org-property headline :todo-keyword) (org-parse-todo-keywords parse))))
    (multiple-value-bind (cancelled moved) (org-entry-notes headline text)
      (let* ((from (let ((at (or occurrence (org-open-occurrence headline text now task))))
                     (and at (org-moved-target moved at))))
             (target (and from (cons (car to) (or (cdr to) (cdr from))))))
        (cond ((null from) (message "No time of it is left to move"))
              ((org-cancelled-p cancelled (car from) (cdr from))
               (message "~a is cancelled already" (org-occurrence-words from)))
              ((equal from target) (message "~a is where it is already" (org-occurrence-words from)))
              (t (org-log-note parse headline position (org-occurrence-note :moved from target now))
                 (message "Moved ~a to ~a; the rest of it goes on"
                          (org-occurrence-words from)
                          (org-occurrence-words target))))))))

(defun org-occurrence-choice (verb)
  "For the headline point is under, whose date repeats, ask as VERB (Cancel,
Schedule) whether to act on one time of it, the agenda's line's
\(*ORG-AGENDA-OCCURRENCE*) or the one open now, or on the whole of it:
:THIS for \\`t', :SERIES for \\`s'; \\`C-g' quits. :SERIES unasked when it
does not repeat."
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (not (and headline
                    (org-repeats-in-p text (org-node-begin headline) (org-entry-end headline text))))
          :series
          (if (equal "t" (read-key-choice (format nil "~a:" verb)
                                          (list (cons "t" (format nil "this time~@[ (~a)~]"
                                                                  (and *org-agenda-occurrence*
                                                                       (org-occurrence-words *org-agenda-occurrence*))))
                                                (cons "s" "the series"))))
              :this
              :series)))))

(defun org-move-asked ()
  "Ask for the day to move one time of the repeating entry point is under to,
its time too if it changes (ORG-ASK-DATE), and move it (ORG-MOVE-OCCURRENCE).
Refused when the headline is gone once the date is given."
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (null headline)
          (message "Not in a subtree")
          (multiple-value-bind (ts parse headline position)
              (org-ask-about-headline parse headline
                                      (lambda () (org-ask-date "Move this time to: " #'identity :repeat nil))
                                      "The headline is no longer there: nothing moved"
                                      :skip (lambda (ts) (not (org-ts-p ts))))
            (if (org-ts-p ts)
                (org-move-occurrence parse headline position *org-agenda-occurrence*
                                     (cons (org-ts-day-number ts) (org-ts-time-of-day ts)))
                (org-no-date)))))))

(defun org-ask-about-headline (parse headline ask refusal &key skip find)
  "Ask by calling ASK (see ORG-ASK-KEEPING-PLACES) about HEADLINE of PARSE, then
find it again where the buffer is now. Four values: the answer; the parse after
asking; the headline found again; point as a character of that parse. When the
headline is gone, the command is refused with the message REFUSAL, unless SKIP,
a function of the answer, is true of it (the answer needs no headline).
FIND, a function of the parse and the character where the headline began,
looks it up in place of ORG-HEADLINE-ON-LINE and returns NIL for none."
  (multiple-value-bind (answer parse places)
      (org-ask-keeping-places parse (list (org-line-span (org-parse-text parse) (org-node-begin headline))) ask)
    (let* ((begin (first places))
           (found (and begin
                       (if find
                           (funcall find parse begin)
                           (org-headline-on-line (org-parse-tree parse) (org-parse-text parse) begin)))))
      (unless (or found (and skip (funcall skip answer)))
        (refuse refusal))
      (values answer parse found (org-parse-point parse)))))

(define-command org-cancel-task ()
  "Cancel the task of the headline point is in: its keyword made CANCELLED, a
done keyword that \\[org-todo] and the other keys that go round the keywords
pass over, noted with CLOSED: and when as a task done is. A file with its
own #+TODO: line uses its done keyword CANCELLED or CANCELED, and says so
when it has neither. An entry whose date repeats asks first: \\`t' cancels
this time alone, the rest going on, noted in its log as cancelled for that
day and passed over by the agenda and its repeats; a task's time open now
cancelled moves on to its next, as done does. \\`s' cancels the series,
ended, not moved on."
  (if (org-checkbox-line-p (buffer-line-head (current-buffer) (point)))
      (message "A list item's checkbox is ticked or cleared, not cancelled: \\<org-mode>\\[org-todo] ticks it")
      (with-org-structure (parse buffer tree text position)
        (let ((headline (org-current-headline tree position)))
          (if (null headline)
              (message "Not in a subtree")
              (multiple-value-bind (choice parse headline position)
                  (org-ask-about-headline parse headline (lambda () (org-occurrence-choice "Cancel"))
                                          "The headline is no longer there: nothing cancelled")
                (let ((keyword (org-cancel-keyword (org-parse-todo-keywords parse))))
                  (cond ((eq choice :this) (org-cancel-occurrence parse headline position *org-agenda-occurrence*))
                        ((null keyword) (message "No CANCELLED among this file's #+TODO: keywords"))
                        (t (org-put-todo parse position headline keyword :repeat nil)
                           (org-todo-changed buffer))))))))))

;;; Tags and notes

(define-setting *org-tags-column* 0
  "Where \\[org-set-tags-command] and \\[org-align-tags] put a headline's tags.
- 0: one space after the headline's text.
- negative: ending at that column, -77 to end at the 77th.
- positive: starting at that column."
  :values integer)

(defun org-tags-from-text (text)
  "The tags TEXT names, each once and in order, as written :work:urgent: or
work urgent or work, urgent. A character no tag of Org's can hold (letters,
digits, _ @ # and % are all it reads) is written _: my-tag is my_tag."
  (remove-duplicates (remove "" (cl-ppcre:split "[:,\\s]+" (cl-ppcre:regex-replace-all "[^\\w@#%:,\\s]" text "_"))
                             :test #'string=)
                     :test #'string= :from-end t))

(defun read-org-tags (buffer &optional old)
  "Ask for tags, OLD, a list, written to begin with, offering the tags used in
BUFFER and the agenda files (ORG-KNOWN-TAGS) for the one being typed after
the last colon, those already written left out; work urgent and
:work:urgent: both taken. Returns the tags, a list."
  (let ((known (org-known-tags buffer)))
    (org-tags-from-text
     (completing-read "Tags: "
                      (lambda (input)
                        (let* ((cut (position #\: input :from-end t))
                               (before (if cut (subseq input 0 (1+ cut)) ""))
                               (written (org-tags-from-text before)))
                          (append
                           ;; nothing begun after the colon: what is written, as it is
                           (when (zerop (length (string-trim " " (subseq input (length before)))))
                             (list (make-candidate "" :value input)))
                           (loop for tag in known
                                 unless (member tag written :test #'string=)
                                   collect (make-candidate tag :value (concatenate 'string before tag ":"))))))
                      :separator #\: :initial (if old (format nil ":~{~a~^:~}:" old) "")))))

(defun org-headline-without-tags (line)
  "LINE, a headline's, without the tags at its end and the blanks after its text."
  (string-right-trim *org-blanks* (subseq line 0 (org-tags-at-end line 0 (length line)))))

(defun org-headline-with-tags (line tags)
  "The headline LINE with its tags TAGS (a list), put at *ORG-TAGS-COLUMN*,
or none."
  (let* ((stripped (org-headline-without-tags line))
         ;; a headline of stars alone keeps the space that makes it one
         (bare (if (every (lambda (c) (char= c #\*)) stripped) (concatenate 'string stripped " ") stripped)))
    (if (null tags)
        bare
        (let* ((text (format nil ":~{~a~^:~}:" tags))
               (used (text-columns bare))
               (column (if (minusp *org-tags-column*)
                           (- (abs *org-tags-column*) (text-columns text))
                           *org-tags-column*)))
          (concatenate 'string bare (spaces (max 1 (- column used))) text)))))

(defun org-put-headline-tags (parse headline position tags)
  "Give HEADLINE of PARSE the tags TAGS, a list, at *ORG-TAGS-COLUMN*, point
POSITION (a character of PARSE) kept in its place, and say what was done."
  (let* ((text (org-parse-text parse))
         (begin (org-node-begin headline))
         (line-end (string-line-end text begin))
         (line (subseq text begin line-end))
         (new (org-headline-with-tags line tags)))
    (if (string= new line)
        (message "Tags as they were")
        (progn (org-replace-chars parse begin line-end new
                                  :point (if (> position line-end)
                                             (+ position (- (length new) (- line-end begin)))
                                             (min position (+ begin (length new)))))
               (message "~:[No tags~;~:*Tags: ~{~a~^ ~}~]" tags)))))

(define-command org-set-tags-command ()
  "Set the tags of the headline point is under
(\\`C-c C-q'): asked for with its tags offered, work urgent or :work:urgent:,
nothing for none. A character Org reads in no tag becomes _, my-tag my_tag.
They go at the end of its line, where *ORG-TAGS-COLUMN* says, by default one
space after its text. With \\[universal-argument], the tags of every headline
of the buffer put there instead (\\[org-align-all-tags])."
  (when (prefix-argument)
    (return-from org-set-tags-command (org-align-all-tags)))
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (null headline)
          (message "Not under a headline")
          (multiple-value-bind (tags parse headline position)
              (org-ask-about-headline parse headline (lambda () (read-org-tags buffer (org-property headline :tags)))
                                      "The headline is no longer there: tags not set")
            (org-put-headline-tags parse headline position tags))))))

(defun org-tags-alignment-edits (headlines text)
  "The edits, (FROM TO NEW) of TEXT's characters, putting the tags of each of
HEADLINES that has any where *ORG-TAGS-COLUMN* says; none for those already there."
  (loop for headline in headlines
        for tags = (org-property headline :tags)
        for begin = (org-node-begin headline)
        for line-end = (string-line-end text begin)
        for line = (subseq text begin line-end)
        for new = (and tags (org-headline-with-tags line tags))
        when (and new (string/= new line))
          collect (list begin line-end new)))

(defun org-align-tags-in (parse headlines position)
  "Put the tags of HEADLINES of PARSE (an ORG-PARSE, point at the character
POSITION) where *ORG-TAGS-COLUMN* says, in one step to undo; point kept by the
text it is in, or by the tags it is in; how many lines changed."
  (let* ((edits (org-tags-alignment-edits headlines (org-parse-text parse)))
         ;; on a line that changes, as far from its end as it was, past the edits before the line
         (inside (find-if (lambda (edit) (<= (first edit) position (second edit))) edits))
         (point (if inside
                    (destructuring-bind (begin line-end new) inside
                      (let ((title-end (length (org-headline-without-tags new)))
                            (before (loop for (start end other) in edits
                                          when (<= end begin) sum (- (length other) (- end start)))))
                        (+ before
                           (if (<= position (+ begin title-end))
                               position
                               (max (+ begin title-end) (- (+ begin (length new)) (- line-end position)))))))
                    position)))
    (when edits
      (check-writable (org-parse-buffer parse))
      (org-apply-edits parse edits :point point :final (and inside t)))
    (length edits)))

(define-command org-align-tags ()
  "Put the tags of the headline point is under where *ORG-TAGS-COLUMN* says:
by default one space after its text. With
\\[universal-argument], the tags of every headline of the buffer
\(\\[org-align-all-tags])."
  (if (prefix-argument)
      (org-align-all-tags)
      (with-org-structure (parse buffer tree text position)
        (let ((headline (org-current-headline tree position)))
          (cond ((null headline) (message "Not under a headline"))
                ((null (org-property headline :tags)) (message "No tags on this headline"))
                ((zerop (org-align-tags-in parse (list headline) position)) (message "Tags in place already"))
                (t (message "Tags put in place")))))))

(define-command org-align-all-tags (:cursors :once)
  "Put the tags of every headline of the buffer where *ORG-TAGS-COLUMN* says:
by default one space after each one's text, in one step to undo."
  (with-org-structure (parse buffer tree text position)
    (let ((count (org-align-tags-in parse (org-headlines tree) position)))
      (message (if (zerop count) "Tags in place already" (format nil "Tags put in place on ~d headline~:p" count))))))

(define-command org-add-note ()
  "Add a note to the entry point is under (\\`C-c C-z'):
the note is asked for, and logged where Org logs notes, at the top of its
:LOGBOOK: drawer with *ORG-LOG-INTO-DRAWER*, else after its planning line and
properties, in the form - Note taken on [2026-10-01 Thu 18:00] \\\\ and the note under it.
On a list item's line with a checkbox, on that item, in a :LOGBOOK: drawer
under it. An empty note is not kept."
  (flet ((owner (parse position)
           ;; the checkbox item whose line point is on, else the headline it is under
           (let ((item (org-checkbox-item-at (org-parse-tree parse) (org-parse-text parse) position)))
             (values (or item (org-current-headline (org-parse-tree parse) position)) item))))
    (with-org-structure (parse buffer tree text position)
      (let ((owner (owner parse position)))
        (if (null owner)
            (message "Not under a headline")
            (let ((item nil))
              (multiple-value-bind (note parse owner position)
                  (org-ask-about-headline parse owner (lambda () (read-string "Note: " :trim t))
                                          "The entry is no longer there: no note taken"
                                          :skip (lambda (note) (zerop (length note)))
                                          :find (lambda (parse begin)
                                                  (multiple-value-bind (found found-item) (owner parse begin)
                                                    (setf item found-item)
                                                    (and found (= (org-node-begin found) begin) found))))
                (if (zerop (length note))
                    (message "No note taken: it was empty")
                    (progn (org-apply-edits parse
                                            (list (org-log-edit owner (org-parse-text parse)
                                                                (list (format nil "- Note taken on ~a \\\\"
                                                                              (org-timestamp-text (org-now)))
                                                                      (format nil "  ~a" note))
                                                                :drawer (or item *org-log-into-drawer*)))
                                            :point position)
                           (message "Note taken"))))))))))

;;; New headlines and items

(defun org-current-item (tree text position)
  "The innermost list item of TREE holding the character POSITION of TEXT, or
NIL; at the very end of a text not ending with a newline, the item of its
last line."
  (org-node-at tree (if (and (= position (length text)) (plusp position) (char/= (char text (1- position)) #\Newline))
                        (1- position)
                        position)
               (lambda (node) (eq (org-node-type node) 'item)) :innermost t))

(defun org-insert-heading (todo)
  "Insert a new headline or item for what point is in: in a list, a new item
after the one point is in and its sub-items, of the same kind (its bullet, the
next number, a checkbox [ ] when it has one, counted at once by the cookies
above). Else a headline of the level point is under after its subtree, with TODO
true a task, its keyword the document's first (#+TODO:, else TODO)."
  (with-org-structure (parse buffer tree text position)
    (let ((item (and (not todo) (org-current-item tree text position)))
          (headline (org-current-headline tree position))
          (todo (and todo (first (car (org-parse-todo-keywords parse))))))
      (cond
        ((and item (not (and headline (= (org-node-begin headline) (string-line-start text position)))))
         (let* ((end (org-last-content-end text (org-node-begin item) (org-node-end item)))
                (bullet (org-property item :bullet))
                (indent (subseq text (org-node-begin item)
                                (+ (org-node-begin item) (org-leading-blanks text (org-node-begin item)))))
                (next (org-bullet-after bullet))
                (new (format nil "~%~a~a ~:[~;[ ] ~]" indent next (org-property item :checkbox)))
                (after (rest (member item (org-node-children (org-node-parent item))))))
           (org-apply-edits parse
                            (append (list (list end end new))
                                    (when (digit-char-p (char next 0))
                                      (loop with n = (parse-integer next :junk-allowed t)
                                            for each in after
                                            when (eq (org-node-type each) 'item)
                                              append (org-renumber-edit
                                                      text each (setf n (org-item-number each (1+ n))))))
                                    (when (org-property item :checkbox)
                                      (org-statistics-edits text (org-node-parent item) :added 1)))
                            :point end)))
        (headline
         (let* ((level (org-property headline :level))
                (content-end (org-last-content-end text (org-node-begin headline) (org-node-end headline)))
                (blank (< (1+ content-end) (org-node-end headline)))
                (new (format nil "~%~:[~;~%~]~a ~@[~a ~]" blank (make-string level :initial-element #\*) todo)))
           (org-replace-chars parse content-end content-end new :point (+ content-end (length new)))))
        (t
         (let* ((line-end (string-line-end text position))
                (new (format nil "~%* ~@[~a ~]" todo)))
           (org-replace-chars parse line-end line-end new :point (+ line-end (length new)))))))))

(defun org-item-number (item number)
  "The number ITEM has in its list where NUMBER comes next: the one its own
counter sets ([@5]), else NUMBER."
  (let ((counter (org-property item :counter)))
    (if (integerp counter) counter number)))

(defun org-renumber-edit (text item number)
  "The edit, a list of one (FROM TO NEW), giving the numbered ITEM of TEXT the
NUMBER, its . or ) kept; NIL for an item with no number."
  (let* ((at (+ (org-node-begin item) (org-leading-blanks text (org-node-begin item))))
         (digits (or (position-if-not #'digit-char-p text :start at) (length text))))
    (when (> digits at)
      (list (list at digits (princ-to-string number))))))

(define-command org-meta-return ()
  "A new item or headline after what point is in and all under it: in a list, an
item of the same kind after the one point is in and all under it (its bullet,
the next number, [ ] when it has a checkbox). Past the list, in a section's text
or on a headline, a headline of the section's level after its subtree."
  (org-insert-heading nil))

(define-command org-insert-todo-heading ()
  "A new task's headline of this level after this subtree, its keyword the
document's first (TODO, or the first of its #+TODO: line)."
  (org-insert-heading t))

(defun install-org-editing ()
  "Bind Org's keys for TODO states and new headlines (M-h M-j M-k M-l, shared
with tables, are bound by INSTALL-ORG-TABLES)."
  (let ((keymap (mode-keymap 'org-mode)))
    (define-keys keymap '(("C-c C-t" org-todo) ("S-<right>" org-next-state) ("S-<left>" org-previous-state)
                          ("C-c X" org-cancel-task)
                          ("C-c C-q" org-set-tags-command) ("C-c C-z" org-add-note) ("C-c C-w" org-refile)
                          ("M-RET" org-meta-return) ("M-S-RET" org-insert-todo-heading)
                          ("C-c C-x C-u" org-dblock-update)
                          ("C-c C-x x" org-dynamic-block-insert-dblock)))
    (label-keys keymap '(("C-c C-x" "clock, blocks and more")))))

;;; Saving a note changed for you

(defun org-saved (buffer)
  "After BUFFER was saved: do what waited for its changes to be on disk
\(ORG-ONCE-SAVED), unless it was changed again meanwhile."
  (unless (tuatara.buffer:buffer-modified-p buffer)
    (mapc #'funcall (reverse (shiftf (tuatara.buffer:buffer-local buffer 'org-once-saved) nil)))))

(defun org-once-saved (buffer function)
  "Call FUNCTION, of no arguments, once BUFFER is saved with all its changes, by
you or for you; not at all while its save fails."
  (push function (tuatara.buffer:buffer-local buffer 'org-once-saved)))

(pushnew 'org-saved *after-save-functions*)

(define-record (org-refiled (:constructor make-org-refiled (text target before place)) (:copier nil))
  "An entry refiled from an Org buffer into another file, not seen on disk there yet."
  (text nil :read-only t :documentation "The text of ORG-REFILED as it was put into its target.")
  (target nil :read-only t :documentation "The buffer ORG-REFILED went into.")
  (before nil
          :documentation "The text of the target before ORG-REFILED was put there, a rope; once the file was looked
at, how many times ORG-REFILED stood in it.")
  (place nil
         :read-only t
         :documentation "Where the buffer ORG-REFILED left stood in its undo history just after
\(TUATARA.BUFFER:MAKE-UNDO-PLACE): undone past it, ORG-REFILED is in that buffer again.")
  (look nil :documentation "The job looking for ORG-REFILED in the file, the last one begun, or NIL.")
  (state :waiting
         :documentation "What is known of ORG-REFILED: :WAITING for its target to be saved, :LOOKED-FOR in the file,
or :MISSING there, when each save of its target has it looked for again."))

(define-record (org-refilings (:constructor make-org-refilings (buffer was-modified)) (:copier nil))
  "The entries refiled from an Org buffer into other files, not seen on disk there
yet: the buffer is not saved without them unless you say so (ORG-NOTE-REFILING)."
  (buffer nil :read-only t :documentation "The buffer ORG-REFILINGS left.")
  (version nil :documentation "The version of the buffer after the last entry of ORG-REFILINGS left it.")
  (was-modified nil :documentation "True when the buffer had changes of your own before the first of ORG-REFILINGS.")
  (all '()
       :documentation "The entries of ORG-REFILINGS not seen on disk yet, each an ORG-REFILED, those undone too, as
they may be done again."))

(defun org-refilings-entries (refilings)
  "The entries of REFILINGS, an ORG-REFILINGS, that are out of the buffer they left:
those a refiling undone put back there are left out."
  (let ((stack (tuatara.buffer:buffer-undo-stack (org-refilings-buffer refilings))))
    (remove-if-not (lambda (entry)
                     (let ((place (car (org-refiled-place entry)))) (or (eq place :let-go) (tailp place stack))))
                   (org-refilings-all refilings))))

(defun org-refilings-of (buffer)
  "The entries refiled from BUFFER not yet seen on disk where they went, as
ORG-REFILINGS, or NIL: none once undoing has put them all back."
  (let ((refilings (tuatara.buffer:buffer-local buffer 'org-refilings)))
    (and refilings (org-refilings-entries refilings) refilings)))

(defun org-forget-refiled (refilings entries)
  "Wait no more for ENTRIES, a list of ORG-REFILED among REFILINGS, an ORG-REFILINGS."
  (let ((buffer (org-refilings-buffer refilings)))
    (dolist (entry entries)
      (tuatara.buffer:forget-undo-place buffer (org-refiled-place entry)))
    (setf (org-refilings-all refilings) (set-difference (org-refilings-all refilings) entries))
    (when (null (org-refilings-all refilings))
      (setf (tuatara.buffer:buffer-local buffer 'org-refilings) nil))))

(defun org-refilings-missing (refilings)
  "Those entries of REFILINGS, an ORG-REFILINGS, found not to be in the files they went to."
  (remove-if-not (lambda (state) (eq state :missing)) (org-refilings-entries refilings) :key #'org-refiled-state))

(defun org-refiled-names (entries)
  "The names of the files ENTRIES, a list of ORG-REFILED, went to, in words, each
as ESCAPE-CONTROLS writes it."
  (format nil "~{~a~^, ~}"
          (remove-duplicates (mapcar (lambda (entry)
                                       (values (escape-controls (tuatara.io:native-file-name
                                                                 (tuatara.buffer:buffer-file
                                                                  (org-refiled-target entry))))))
                                     entries)
                             :test #'string=)))

(defun org-refilings-changed (buffer before)
  "After an entry was filed into BUFFER, its version BEFORE that given: when only
refilings had changed BUFFER, that is still so."
  (let ((refilings (org-refilings-of buffer)))
    (when (and refilings (eq before (org-refilings-version refilings)))
      (setf (org-refilings-version refilings) (tuatara.buffer:buffer-version buffer)))))

(defun org-note-refiling (source target entry &key was-modified version rope)
  "Note that ENTRY, the text as it stands in TARGET, a buffer, went there from the
buffer SOURCE, WAS-MODIFIED true when that had changes not saved, VERSION its version
before, and ROPE the text of TARGET before. Once
TARGET is saved its file is looked at in the background, and when it holds ENTRY once
more than ROPE did, and every other entry refiled from SOURCE is on disk too, SOURCE is
saved (ORG-REFILING-SEEN)."
  (let ((refilings (tuatara.buffer:buffer-local source 'org-refilings))
        (refiled (make-org-refiled entry target rope (tuatara.buffer:make-undo-place source :let-go t))))
    (cond ((null refilings)
           (setf refilings (make-org-refilings source was-modified)
                 (tuatara.buffer:buffer-local source 'org-refilings) refilings))
          ;; those before it all undone
          ((null (org-refilings-entries refilings)) (setf (org-refilings-was-modified refilings) was-modified))
          ;; changed by you since the last one
          ((not (eq version (org-refilings-version refilings))) (setf (org-refilings-was-modified refilings) t)))
    (setf (org-refilings-version refilings) (tuatara.buffer:buffer-version source))
    (push refiled (org-refilings-all refilings))
    (org-once-saved target (lambda () (org-look-for-refiled source refiled)))))

(defun org-look-for-refiled (source refiled)
  "Look in the background whether REFILED, an ORG-REFILED of the buffer SOURCE, is in
its target's file on disk, once a save of it under way has ended, then go on
\(ORG-REFILING-SEEN)."
  (let* ((target (org-refiled-target refiled))
         (save (tuatara.io:save-of target))
         (file (tuatara.buffer:buffer-file target))
         (saved (tuatara.buffer:buffer-text target))
         (refilings (and (live-buffer-p source) (tuatara.buffer:buffer-local source 'org-refilings))))
    (when (and refilings (member refiled (org-refilings-all refilings) :test #'eq))
      (setf (org-refiled-state refiled) :looked-for
            (org-refiled-look refiled)
            (work-later source "looking for the refiled entry on disk"
                        (lambda ()
                          (when save (tuatara.io:await-save save))
                          (multiple-value-list
                           (org-entry-on-disk-p (org-refiled-text refiled) file saved (org-refiled-before refiled))))
                        (lambda (found)
                          (destructuring-bind (there before) found
                            ;; the old text of the target let go of
                            (setf (org-refiled-before refiled) before)
                            (org-refiling-seen source refiled there)))
                        :failed (lambda (words) (declare (ignore words)) (org-refiling-seen source refiled nil)))))))

(defun org-entry-count (entry text)
  "How many times the lines of ENTRY stand in TEXT, whole and one after another, blank
lines at its ends aside. Complexity: O(length of TEXT)."
  (let ((entry (string-trim '(#\Newline #\Return) entry)) (n (length text)) (count 0) (start 0))
    (unless (zerop (length entry))
      (loop
        (let ((at (search entry text :start2 start)))
          (unless at (return))
          (let ((end (+ at (length entry))))
            (when (and (or (zerop at) (char= #\Newline (char text (1- at))))
                       (or (= end n) (find (char text end) '(#\Newline #\Return))))
              (incf count))
            (setf start (or (position #\Newline text :start at) n))))))
    count))

(defun org-entry-on-disk-p (entry file saved before)
  "True when FILE as it is on disk holds the lines of ENTRY once more than BEFORE, the
text it was put into, a rope, or how many times it held them; for an encrypted file,
which says nothing without its key, when SAVED, the text just saved in it, does. A
second value: how many times BEFORE held them."
  (flet ((plain (text) (tuatara.text:lenient-string (tuatara.text:string-octets text))))
    (let* ((entry (plain entry))
           (before (if (integerp before) before (org-entry-count entry (plain (tuatara.text:rope-string before))))))
      (values (> (org-entry-count entry (if (encrypted-file-p file)
                                            (plain (tuatara.text:rope-string saved))
                                            (tuatara.io:file-text file :missing "")))
                 before)
              before))))

(defun org-refiling-seen (source refiled there)
  "What follows the look for REFILED, an ORG-REFILED of the buffer SOURCE, in its
target's file. THERE true, SOURCE is saved as a command's changes are
\(ORG-SAVE-CHANGED), or as you asked meanwhile, once no other entry of it is waited
for; else it is left with its changes not saved, that is said, and REFILED is looked for
again each time its target is saved. One undone in SOURCE is only noted, and a save you
asked for is then made when no other entry is waited for."
  (let* ((refilings (and (live-buffer-p source) (tuatara.buffer:buffer-local source 'org-refilings)))
         (name (tuatara.buffer:buffer-name source))
         (out (and refilings (member refiled (org-refilings-entries refilings) :test #'eq))))
    (when (and refilings (member refiled (org-refilings-all refilings) :test #'eq))
      (cond ((not there)
             (setf (org-refiled-state refiled) :missing)
             (org-once-saved (org-refiled-target refiled) (lambda () (org-look-for-refiled source refiled)))
             (cond (out
                    (give-up-waiting-saves source :which #'own-save-p)
                    (message "~a is not saved: ~a" name (org-refiled-missing-words (list refiled))))
                   ((null (org-refilings-entries refilings)) (org-save-put-off source))))
            (t
             (org-forget-refiled refilings (list refiled))
             (when (null (org-refilings-entries refilings))
               (cond ((org-save-put-off source))
                     ((not out))
                     ;; saved together with where the entry went, or being saved
                     ((not (tuatara.io:changes-unsaved-p source)))
                     ((tuatara.buffer:buffer-local source :new-text-left)
                      (message "~a is not saved: its new text is in ~a" name
                               (abbreviated-path (car (tuatara.buffer:buffer-local source :new-text-left)))))
                     ((and (eq (org-refilings-version refilings) (tuatara.buffer:buffer-version source))
                           (not (org-refilings-was-modified refilings)))
                      (org-save-changed source nil))
                     ;; the changes are your own to save, but for an agenda file
                     (t (org-save-changed source t)
                        (unless (org-agenda-autosave-file-p source)
                          (message "~a has other changes and is not saved: what was refiled to ~a is in both on disk"
                                   name (org-refiled-names (list refiled))))))))))))

(defun org-save-put-off (source)
  "Make the saves of the buffer SOURCE to its own file asked for while entries refiled from
it were waited for (MAKE-WAITING-SAVES). NIL when none was asked for."
  (when (own-save-put-off-p source)
    (make-waiting-saves source)
    t))

(defun org-refiled-missing-words (entries)
  "What is known of ENTRIES, a list of ORG-REFILED looked for and not found: that the
files they went to do not hold them as they were put there."
  (format nil "~a on disk does not hold the entry as it was refiled to it (not saved, or changed there)"
          (org-refiled-names entries)))

(defun org-refiled-unsaved (refilings)
  "Those entries of REFILINGS, an ORG-REFILINGS or NIL, whose targets have them in changes
neither saved nor being saved."
  (and refilings
       (remove-if-not (lambda (entry)
                        (and (eq (org-refiled-state entry) :waiting)
                             (tuatara.buffer:buffer-modified-p (org-refiled-target entry))
                             (null (tuatara.io:save-of (org-refiled-target entry)))))
                      (org-refilings-entries refilings))))

(defun org-refiled-ring (buffer)
  "The buffers to be saved together with BUFFER, itself first, when entries were refiled
round in a ring, each to be on disk elsewhere before it is gone where it was: into it from
a buffer they went on to, straight or by others; NIL when there is no such ring among those
its entries went on to."
  (let ((met '()) (ring nil))
    (labels ((targets (buffer)
               (remove-duplicates (mapcar #'org-refiled-target (org-refiled-unsaved (org-refilings-of buffer)))))
             (follow (buffer path)
               (cond ((member buffer path) (setf ring t))
                     ((member buffer met))
                     (t (setf met (append met (list buffer)))
                        (dolist (target (targets buffer)) (follow target (cons buffer path)))))))
      (follow buffer '()))
    (and ring met)))

(defun org-save-without-refiled-p (buffer quiet)
  "Whether BUFFER, about to be saved, may be. One that entries were refiled from which
are not on disk where they went asks first: to save the files they went to before it, or
all of them together when entries went round between them (ORG-REFILED-RING), or, when
those were saved or closed without them, to save it all the same. Asks nothing with QUIET,
which counts as no, and says when it is not saved."
  (let ((refilings (org-refilings-of buffer)) (name (escape-controls (tuatara.buffer:buffer-name buffer))))
    (if (null refilings)
        t
        (let* ((missing (org-refilings-missing refilings))
               (unsaved (org-refiled-unsaved refilings))
               (ring (org-refiled-ring buffer))
               (names (org-refiled-names (or missing unsaved (org-refilings-entries refilings)))))
          (cond (missing
                 (let ((words (org-refiled-missing-words missing)))
                   (cond ((and (not quiet)
                               (yes-or-no-p* (format nil "Save ~a without what was refiled?" name)
                                             :details (format nil "~a: once ~a is saved, it may be nowhere on disk. ~
                                                                   Undoing the refiling in ~a brings it back."
                                                              words name name)))
                          (org-forget-refiled refilings missing)
                          (org-save-without-refiled-p buffer quiet))
                         (t (message "~a is not saved: ~a" name words) nil))))
                ((member buffer *saved-together*) t)
                (ring (org-save-ring-p ring quiet))
                ((and (null unsaved) (not quiet)) t)
                ;; answered when it was asked for: it waits still, and is made only once they are seen on disk
                ((and *ending-under-way* (every #'save-put-off-p (mapcar #'org-refiled-target unsaved))) t)
                ;; a yes holds until the save is made or given up, however often it is put off
                ((save-question buffer (tuatara.buffer:buffer-file buffer) nil quiet #'y-or-n-p*
                                (format nil "Save ~a first?" names)
                                (format nil "It holds what was refiled from ~a and is not saved. ~a is saved after it."
                                        name name))
                 t)
                (t (message "~a is not saved: what was refiled to ~a is not on disk there yet" name names) nil))))))

(defun org-save-ring-p (ring quiet)
  "Whether RING, buffers entries were refiled between (ORG-REFILED-RING), are to be saved
together: asked once, also when a command saves each of them in turn or one of them has to
be made ready first, and not at all with QUIET, which counts as no. Says once that none is
saved when they are not to be."
  (let* ((key (sort (mapcar #'tuatara.buffer:buffer-name ring) #'string<))
         (answered (if (joint-save-of ring) '(:yes . t) (assoc key (rest *saving-in-turn*) :test #'equal))))
    (if answered
        (cdr answered)
        (let* ((names (names-shown ring :name-of #'tuatara.buffer:buffer-name :separator :words))
               (yes (and (not quiet)
                         (y-or-n-p* (format nil "Save ~a together?" names)
                                    :details (format nil "Entries were refiled from one to another and back, and ~
                                                          none is saved. All are written, or none is, so that each ~
                                                          entry is on disk all the while.")))))
          (when *saving-in-turn* (push (cons key yes) (rest *saving-in-turn*)))
          (if yes
              (agree-to-joint-save ring)
              (message "~a are not saved: what was refiled between them is not on disk where it went yet"
                       (buffers-told-to-all ring)))
          yes))))

(defun org-refiled-before-save (buffer)
  "Before BUFFER is saved, when entries refiled from it are not seen on disk yet: have
the files they went to saved, and return :LATER, BUFFER saved once they are seen there;
those entries went round between, all at once (SAVE-BUFFERS-TOGETHER). When one of those
is not saved, by a no, an error or \\`C-g', neither is BUFFER, which is said: :REFUSED."
  (let ((refilings (and (not (save-as-p buffer (save-target buffer *save-path*)))
                        (not (member buffer *saved-together*)) (org-refilings-of buffer)))
        (name (tuatara.buffer:buffer-name buffer)))
    (when refilings
      (handler-case
          (let ((ring (org-refiled-ring buffer)))
            (cond ((null ring) (org-save-refiled-targets buffer refilings))
                  ((save-buffers-together ring :agreed (list buffer)
                                               :then (and *save-then* (list (cons buffer *save-then*))))
                   :later)
                  (t :refused)))
        (error (e)
          (give-up-waiting-saves buffer :which #'own-save-p)
          (let ((words (format nil "~a is not saved: ~a" name (tuatara.runtime:failure-words e :said t))))
            (when (typep e 'quit) (tuatara.runtime:quit-saying e words))
            (message "~a" words)
            :refused))))))

(defun org-save-refiled-targets (buffer refilings)
  "Save the files the entries of REFILINGS, the ORG-REFILINGS of BUFFER, went to and are
not on disk in yet, before BUFFER, whose save is asked for. :LATER, or :REFUSED when one of
them is not saved."
  ;; before they are saved: they may be seen on disk at once
  (put-off-save buffer)
  (dolist (entry (org-refilings-entries refilings) :later)
    (let ((target (org-refiled-target entry)))
      (cond ((or (not (eq (org-refiled-state entry) :waiting)) (tuatara.io:save-of target)))
            ;; undone there, or saved already: its file says which
            ((not (tuatara.buffer:buffer-modified-p target)) (org-look-for-refiled buffer entry))
            ;; said by ORG-REFILED-SAVE-GIVEN-UP
            ((not (save-buffer-with-care target)) (return :refused))))))

(defun org-refiled-save-given-up (target)
  "When a save of TARGET is not made after all: the buffers waiting for it to be saved
themselves, as entries went from them to it, are not saved either, which is said."
  (dolist (buffer tuatara.buffer:*buffers*)
    ;; also when the refiling was undone since
    (let ((refilings (tuatara.buffer:buffer-local buffer 'org-refilings)))
      (when (and refilings (not (tuatara.io:saving-p target))
                 (find target (org-refilings-all refilings) :key #'org-refiled-target)
                 ;; nor is what was to follow it done, nor those waiting for it in turn saved
                 (give-up-waiting-saves buffer :which #'own-save-p))
        (message "~a is not saved: ~a, with what was refiled from it, was not"
                 (tuatara.buffer:buffer-name buffer) (tuatara.buffer:buffer-name target))))))

(defun org-refiled-target-killed (buffer)
  "When BUFFER is killed with entries refiled into it not seen on disk: look for them in
its file, so that the buffers they came from are saved, or said not to be."
  (dolist (source tuatara.buffer:*buffers*)
    (let ((refilings (and (not (eq source buffer)) (org-refilings-of source))))
      (when refilings
        (dolist (entry (org-refilings-entries refilings))
          (when (and (eq (org-refiled-target entry) buffer) (eq (org-refiled-state entry) :waiting))
            (org-look-for-refiled source entry)))))))

(defun org-save-to-come (buffer)
  "The job looking on disk for an entry refiled from BUFFER, after which it is saved, or
NIL (*SAVES-TO-COME*)."
  (let ((refilings (org-refilings-of buffer)))
    (and refilings
         (some (lambda (entry) (find (org-refiled-look entry) tuatara.runtime:*jobs*))
               (org-refilings-entries refilings)))))

(pushnew 'org-save-to-come *saves-to-come*)
(pushnew 'org-save-without-refiled-p *save-agreements*)
(pushnew 'org-refiled-before-save *before-save-functions*)
(pushnew 'org-refiled-save-given-up *save-given-up-functions*)
(pushnew 'org-refiled-target-killed tuatara.buffer:*kill-buffer-functions*)

(defun org-save-changed (buffer was-modified &key existing)
  "Save BUFFER after a command changed it for you (an entry filed into it or
taken out, a clock's line): an agenda file as the agenda saves one
\(*ORG-AGENDA-AUTOSAVE-FILES*), any other file when it had no changes of its own
before (WAS-MODIFIED false, TUATARA.IO:CHANGES-UNSAVED-P, since a change a save
under way writes is not your own). Once that save is done (AGAIN, as
SAVE-BUFFER-WITH-CARE has it). With EXISTING, only while its file is still there:
one taken away meanwhile is not made again. A file entries were refiled from is
not saved before they are on disk where they went (ORG-NOTE-REFILING), which is
said."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (cond ((null file))
          ((org-refilings-of buffer)
           (let ((missing (org-refilings-missing (org-refilings-of buffer))))
             (message "~a is ~:[saved once ~a on disk holds what was refiled from it~;not saved: ~a~]"
                      (tuatara.buffer:buffer-name buffer) missing
                      (if missing
                          (org-refiled-missing-words missing)
                          (org-refiled-names (org-refilings-entries (org-refilings-of buffer)))))))
          ((and existing (not (eq (tuatara.io:path-kind file) :regular))))
          ((org-agenda-autosave-file-p buffer) (org-agenda-autosave buffer))
          ((not was-modified) (save-buffer-with-care buffer :again t)))))

(defun save-org-buffers-where (test words)
  "Save each Org buffer visiting a file with changes not saved that TEST, a
function of the buffer, is true of, and say WORDS of them once they are
saved (SAVE-BUFFERS-WHERE); how many are saved or being saved."
  (save-buffers-where (lambda (buffer) (and (typep (buffer-major-mode buffer) 'org-mode) (funcall test buffer)))
                      words))

(define-command org-save-all-org-buffers (:cursors :once)
  "Save every Org buffer with changes not saved:
those the agenda changed among them, and any other. \\<org-agenda-mode>\\[org-agenda-save-all-buffers]
saves only the agenda files."
  (save-org-buffers-where (constantly t) "~[No Org buffer to save~;Saved 1 Org buffer~:;Saved ~:*~d Org buffers~]"))
