;;;; lisp/org/items.lisp --- Org's list items: checkboxes and their statistics, C-c C-c, C-c -, levels.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-c C-c does what Org's does where point is: on an item with a checkbox
;;;; it ticks it or clears it, the statistics cookies above ([1/3], [33%]) and
;;;; the checkbox of the item above ([-] when some of its items are ticked)
;;;; brought up to date; on a cookie it brings that one up to date. (The <s
;;;; TAB templates are snippets, fold.lisp.) Items are set in and out a level
;;;; as Org's org-indent-item and org-outdent-item set them, by M-l and M-h
;;;; (tables.lisp), and by TAB on an empty item; M-j and M-k move an item
;;;; past its siblings.

(in-package #:tuatara.defaults)

;;; Checkboxes and statistics

(defun org-checkbox-position (item text)
  "Where ITEM's checkbox is in TEXT: the [ of its [ ], [X] or [-] after the bullet and its counter, or NIL."
  (when (org-property item :checkbox)
    (let* ((begin (org-node-begin item))
           (line (subseq text begin (string-line-end text begin)))
           (starts (nth-value 2 (cl-ppcre:scan *org-checkbox-line-scanner* line))))
      (when starts (+ begin (svref starts 0))))))

(defun org-child-items (node)
  "The items right under NODE: those of the plain lists it holds (an item's own, or a section's)."
  (loop for child in (org-node-children node)
        when (eq (org-node-type child) 'plain-list)
          append (org-children-of child 'item)
        when (eq (org-node-type child) 'section)
          append (org-child-items child)))

(defun org-checkbox-state (item &optional states)
  "The state of ITEM's checkbox, OFF, TRANS or ON, or NIL when it has none: as
STATES gives it when it names ITEM, else as the parse read it. STATES is an
alist from items to the states an edit about to be made gives them."
  (let ((given (assoc item states :test #'eq)))
    (if given (cdr given) (org-property item :checkbox))))

(defun org-checkbox-text (state)
  "The checkbox STATE, OFF, TRANS or ON, as written: [ ], [-] or [X]."
  (ecase state (off "[ ]") (trans "[-]") (on "[X]")))

(defun org-checkbox-counts (node &key (state #'org-checkbox-state) (under #'org-child-items) recursive)
  "How many of the items right under NODE have a checkbox, how many of those are ticked, and how
many half done, as three values; with RECURSIVE, of all the items under it, however deep. STATE, a
function of an item, gives the state of its checkbox (ORG-CHECKBOX-STATE), and UNDER, a function of
a node, the items right under it, for counting as things stand after an edit."
  (let ((boxes 0) (ticked 0) (half 0))
    (labels ((count-under (node)
               (dolist (item (funcall under node))
                 (let ((state (funcall state item)))
                   (when state (incf boxes))
                   (case state (on (incf ticked)) (trans (incf half))))
                 (when recursive (count-under item)))))
      (count-under node))
    (values boxes ticked half)))

(defun org-headline-todo-counts (headline &key recursive)
  "How many of the headlines right under HEADLINE have a TODO keyword, and how
many of those are done, as two values; with RECURSIVE, of all under it."
  (let ((total 0) (done 0))
    (labels ((count-under (headline)
               (dolist (child (org-node-children headline))
                 (when (eq (org-node-type child) 'headline)
                   (when (org-property child :todo-keyword)
                     (incf total)
                     (when (eq (org-property child :todo-type) 'done) (incf done)))
                   (when recursive (count-under child))))))
      (count-under headline))
    (values total done)))

(defun org-cookie-data (headline &key inherit)
  "What the property COOKIE_DATA of HEADLINE says its statistics cookies and those of its items
count, a list of the words of it in small letters: \"todo\", \"checkbox\", \"recursive\". With
INHERIT, that of the nearest headline above when it has none itself, else the file's
\(#+PROPERTY:); the headline it stands under is a second value."
  (loop for node = headline then (org-node-parent node)
        for above = node then (or node above)
        for value = (and node (eq (org-node-type node) 'headline) (org-headline-property node "COOKIE_DATA"))
        when (or value (null node) (not inherit))
          return (values (cl-ppcre:all-matches-as-strings
                          "\\w+" (string-downcase (or value (and (null node) above
                                                                 (org-file-properties above "COOKIE_DATA"))
                                                      "")))
                         (and value node))))

(defun org-counted-todos (headline)
  "How many TODO headlines the statistics cookies of HEADLINE count, and how many of those are done,
as two values: those right under it, or all under it when COOKIE_DATA, its own or inherited, says
recursive; none when its own says checkbox."
  (if (member "checkbox" (org-cookie-data headline) :test #'string=)
      (values 0 0)
      (org-headline-todo-counts
       headline :recursive (member "recursive" (org-cookie-data headline :inherit t) :test #'string=))))

(defun org-cookie-counts (node &key (added 0) (state #'org-checkbox-state) (under #'org-child-items))
  "What the statistics cookies of NODE, an item or a headline, count, as two
values, all and done: a headline's TODO sub-headlines (ORG-COUNTED-TODOS), or with
none, the checkboxes right under it; an item's checkboxes right under it. The
property COOKIE_DATA of the headline NODE is, or is under, says otherwise as in
Org: checkbox, boxes though there are TODO sub-headlines; recursive, all under
NODE; todo, sub-headlines alone, so that NIL is returned, the cookies being left
as they are, for an item and for a headline with none. ADDED checkboxes, not
ticked, are counted beside those there, for an item being put in; STATE and
UNDER are as in ORG-CHECKBOX-COUNTS."
  (let* ((headline (loop for above = node then (org-node-parent above)
                         while above when (eq (org-node-type above) 'headline) return above))
         (words (and headline (org-cookie-data headline))))
    (flet ((says-p (word) (member word words :test #'string=)))
      (multiple-value-bind (total done) (if (eq node headline) (org-counted-todos node) (values 0 0))
        (cond ((plusp total) (values total done))
              ((says-p "todo") nil)
              (t (multiple-value-bind (boxes ticked)
                     (org-checkbox-counts node :state state :under under :recursive (says-p "recursive"))
                   (values (+ boxes added) ticked))))))))

(defun org-cookie-text (value done total)
  "A statistics cookie written as VALUE is, a share ([66%]) or a count
\([2/3]), for DONE of TOTAL."
  (if (find #\% value)
      (format nil "[~d%]" (if (zerop total) 0 (floor (* 100 done) total)))
      (format nil "[~d/~d]" done total)))

(defun org-cookies-of (node text)
  "The statistics cookies on NODE's own line (a headline's title, an item's
first line), TEXT the text NODE was parsed of."
  (let ((objects (if (eq (org-node-type node) 'headline)
                     (org-property node :title)
                     (let ((paragraph (first (org-node-children node))))
                       (and paragraph (eq (org-node-type paragraph) 'paragraph)
                            (let ((line-end (string-line-end text (org-node-begin node))))
                              (remove-if (lambda (o) (>= (org-node-begin o) line-end))
                                         (org-node-children paragraph))))))))
    (remove-if-not (lambda (object) (eq (org-node-type object) 'statistics-cookie)) objects)))

(defun org-cookie-edits (node text done total)
  "The edits, as a list of (FROM TO NEW), that make the statistics cookies of
NODE, of TEXT, say DONE of TOTAL, leaving out those that already do."
  (loop for cookie in (org-cookies-of node text)
        for value = (org-property cookie :value)
        for new = (org-cookie-text value done total)
        unless (string= new value)
          collect (list (org-node-begin cookie) (+ (org-node-begin cookie) (length value)) new)))

(defun org-state-by-boxes (boxes ticked half)
  "The state of an item's checkbox by the BOXES checkboxes right under it, TICKED of them ticked and
HALF half done, as Org gives it: ON when all are ticked, OFF when all are clear, else TRANS; NIL,
the state being its own, when BOXES is 0."
  (cond ((zerop boxes) nil)
        ((= ticked boxes) 'on)
        ((and (zerop ticked) (zerop half)) 'off)
        (t 'trans)))

(defun org-count-edits (node text &key (added 0) (state #'org-checkbox-state) (under #'org-child-items))
  "The edits, (FROM TO NEW) of TEXT, that make the cookies of NODE, an item or a
headline, say what they count (ORG-COOKIE-COUNTS with ADDED, STATE and UNDER), and an
item's own checkbox, if it has one, follow those right under it
\(ORG-STATE-BY-BOXES); and the state they give that checkbox, or NIL."
  (let ((edits (multiple-value-bind (total done) (org-cookie-counts node :added added :state state :under under)
                 (and total (org-cookie-edits node text done total))))
        (at (and (eq (org-node-type node) 'item) (funcall state node) (org-checkbox-position node text))))
    (multiple-value-bind (boxes ticked half)
        (if at (org-checkbox-counts node :state state :under under) (values 0 0 0))
      (let ((new (org-state-by-boxes (if at (+ boxes added) 0) ticked half)))
        (if new
            (values (cons (list at (+ at 3) (org-checkbox-text new)) edits) new)
            edits)))))

(defun org-statistics-edits (text start &key (added 0) states)
  "The edits that bring up to date the cookies and checkbox of START, a node
of TEXT, and of each item and the headline above it, as a list of (FROM TO
NEW), characters of TEXT. ADDED checkboxes, not ticked, are counted under the
first item or headline met, for items being put in there. STATES, from items
to the checkbox states the edit gives them (ORG-CHECKBOX-STATE), are counted
in place of those read; with the states these edits give the items above, they
are the second value. The parse is left as it was read."
  (let ((edits '()))
    (loop for node = start then (org-node-parent node)
          while node
          when (member (org-node-type node) '(item headline))
            do (multiple-value-bind (more state)
                   (org-count-edits node text :added added :state (lambda (item) (org-checkbox-state item states)))
                 (setf added 0 edits (append more edits))
                 (when state (push (cons node state) states)))
          when (eq (org-node-type node) 'headline) do (loop-finish))
    (values edits states)))

(defun org-apply-edits (parse edits &key point final)
  "Make EDITS, (FROM TO NEW) of the characters of PARSE (an ORG-PARSE), in its
buffer in one step to undo, each its own edit of the text, so that what stands
between them (folds, the clock's line, the windows' points) stays where it is.
Then point at the character POINT, moved past the edits before it, or, with
FINAL, taken as it is in the text after. In a buffer whose lines end with a
carriage return and a newline, each newline put in goes in as both."
  (let ((edits (stable-sort (remove-if (lambda (edit)
                                         (and (= (first edit) (second edit)) (zerop (length (third edit))))) edits)
                            #'< :key #'first)))
    (when edits
      (let ((buffer (org-parse-buffer parse))
            (shift 0))
        (when (and point (not final))
          (dolist (edit edits)
            (destructuring-bind (start end new) edit
              (when (<= end point) (incf shift (- (length new) (- end start)))))))
        (tuatara.buffer:buffer-edit
         buffer
         (coerce (loop for (start end new) in edits
                       collect (let ((octets (tuatara.text:string-octets (text-for-buffer new buffer))))
                                 (tuatara.text:make-edit (org-parse-octet parse start) (org-parse-octet parse end)
                                                         (if (plusp (length octets)) octets nil))))
                 'vector))
        (when point
          (setf (tuatara.buffer:buffer-point buffer) (org-parse-octet parse (+ point shift))))))))

(defun org-set-checkbox (parse position item state)
  "Set ITEM's checkbox, of PARSE (an ORG-PARSE, POSITION point as a character
of it), to STATE, OFF, TRANS or ON, written [ ], [-] or [X], and bring up to
date what depends on it: the counts above, the boxes of the items around and
the task's keyword. The parse is left as it was read, the edit refused or not.
What depends on it is told from this parse, so that nothing is parsed again
unless the keyword changes, or PARSE is of a part of a large note and the
headline there counts headlines under it."
  (let* ((text (org-parse-text parse)) (buffer (org-parse-buffer parse))
         (at (org-checkbox-position item text))
         (headline (org-current-headline (org-parse-tree parse) (org-node-begin item)))
         (begin (and headline (org-parse-octet parse (org-node-begin headline))))
         (part (and headline (org-parse-view parse) (org-cookies-of headline text)
                    (org-sub-headlines-p buffer begin))))
    (multiple-value-bind (edits states)
        (org-statistics-edits text (org-node-parent item) :states (list (cons item state)))
      (let ((keyword (and headline (not part) (org-property headline :todo-keyword)
                          (multiple-value-bind (total done)
                              (org-cookie-counts headline :state (lambda (item) (org-checkbox-state item states)))
                            (org-keyword-by-counts parse headline total done)))))
        (org-apply-edits parse (append (list (list at (+ at 3) (org-checkbox-text state)))
                                       edits
                                       (org-checkbox-state-edits item text (org-property item :checkbox) state))
                         :point position)
        (cond (part (org-summary-todo buffer begin))
              (keyword (org-headline-follows buffer begin keyword)))))))

(defun org-toggle-checkbox (parse position item)
  "Tick ITEM's checkbox, of PARSE (POSITION point as a character of it), or
clear it, and bring up to date what depends on it."
  (org-set-checkbox parse position item (if (eq (org-property item :checkbox) 'on) 'off 'on)))

(define-setting *org-return-cycles-checkboxes* t
  "Whether RET on a list item's line in NORMAL state cycles its checkbox.
- t: \\<normal>\\[tuatara-normal-return] in NORMAL state anywhere on a list item's line
  with a checkbox cycles it, [ ] to [-] to [X] and round, the counts above
  brought up to date (a link point is on is followed first).
- nil: the checkbox is left to \\[org-act-here]."
  :values boolean)

(defparameter *org-checkbox-cycle* '((off . trans) (trans . on) (on . off))
  "How \\<normal>\\[tuatara-normal-return] cycles a checkbox: for each state, the state after it.")

(defun org-cycle-checkbox (parse position item)
  "Turn ITEM's checkbox, of PARSE (POSITION point as a character of it), to the
next of *ORG-CHECKBOX-CYCLE*, and bring up to date what depends on it."
  (org-set-checkbox parse position item (cdr (assoc (org-property item :checkbox) *org-checkbox-cycle*))))

(defun org-checkbox-return (buffer)
  "\\<normal>\\[tuatara-normal-return] in an Org buffer on a list item's line with a checkbox:
cycle it (*ORG-RETURN-CYCLES-CHECKBOXES*); true when it did."
  ;; the file parsed only for a line that holds a checkbox
  (when (and *org-return-cycles-checkboxes* (typep (buffer-major-mode buffer) 'org-mode)
             (org-checkbox-line-p (buffer-line-head buffer (tuatara.buffer:buffer-point buffer))))
    (check-writable buffer)
    (let* ((parse (org-parse-now buffer))
           (position (and parse (org-parse-point parse)))
           (item (and parse (org-item-on-line (org-parse-tree parse)
                                              (string-line-start (org-parse-text parse) position)))))
      (when (and item (org-property item :checkbox))
        (org-cycle-checkbox parse position item)
        t))))

(define-command org-rule-or-bullet ()
  "Do what Org's C-c - does where point is: in a table, a rule line below the
row (org-table-insert-hline); in a list, the next kind of bullet
\(org-cycle-list-bullet)."
  (let ((line (buffer-line-head (current-buffer) (point))))
    (if (uiop:string-prefix-p "|" (string-left-trim *org-blanks* line))
        (org-table-insert-hline)
        (org-cycle-list-bullet))))

(defparameter *org-list-bullet-cycle* '("-" "+" "*" "1." "1)")
  "The bullets \\[org-cycle-list-bullet] goes through, in order: a * only for a
list set in from the margin, where it cannot be a headline.")

(define-command org-cycle-list-bullet ()
  "Give the list point is in its next kind of bullet (\\`C-c -'): - to + to *
to 1. to 1) and round, every item of the list at once, numbered items counted
from 1; * is passed over for a list at the margin. Checkboxes and text are
kept."
  (with-org-structure (parse buffer tree text position)
    (let* ((item (org-current-item tree text position))
           (list (and item (org-node-parent item))))
      (if (null list)
          (message "Not in a list")
          (let* ((items (org-children-of list 'item))
                 (indent (org-leading-blanks text (org-node-begin (first items))))
                 (current (org-item-bullet (first items)))
                 (kind (cond ((cl-ppcre:scan "^[0-9]+\\.$" current) "1.")
                             ((cl-ppcre:scan "^[0-9]+\\)$" current) "1)")
                             (t current)))
                 (choices (if (zerop indent)
                              (remove "*" *org-list-bullet-cycle* :test #'string=)
                              *org-list-bullet-cycle*))
                 (next (or (second (member kind choices :test #'string=)) (first choices))))
            (org-apply-edits
             parse
             (loop for each in items
                   for n from 1
                   for begin = (org-node-begin each)
                   for at = (+ begin (org-leading-blanks text begin))
                   for old = (org-item-bullet each)
                   collect (list at (+ at (length old))
                                 (if (digit-char-p (char next 0)) (format nil "~d~a" n (subseq next 1)) next)))
             :point position)
            (message "Bullets: ~a" next))))))

;;; Items set in and out

(defun org-bullet-after (bullet)
  "The bullet of the item after one whose bullet is BULLET, blanks trimmed:
the next number for a numbered one, its . or ) kept; BULLET itself otherwise,
and for a number of more than nine digits."
  (cl-ppcre:regex-replace "^(\\d+)" (string-trim *org-blanks* bullet)
                          (lambda (match number)
                            (let ((n (whole-number number :most-digits 9)))
                              (if n (princ-to-string (1+ n)) match)))
                          :simple-calls t))

(defun org-outermost-list (item)
  "The plain list holding ITEM that no item holds: the whole list ITEM is in,
its sub-lists with it."
  (let ((list (org-node-parent item)))
    (loop for above = (org-node-parent list)
          while (and above (eq (org-node-type above) 'item))
          do (setf list (org-node-parent above)))
    list))

(defun org-list-entries (items &optional parent)
  "ITEMS and every item under them, in order, each as (ITEM . PARENT): PARENT
the item it is right under, PARENT for those of ITEMS."
  (loop for item in items
        collect (cons item parent)
        append (org-list-entries (org-child-items item) item)))

(defun org-list-new-parents (entries targets by)
  "Where each item of ENTRIES (ORG-LIST-ENTRIES of a whole list) stands when
the items TARGETS holds (a hash table) are set in a level, BY 1, or out, BY
-1: a hash table of each item's new parent, NIL at the top.
Set in, an item goes under the sibling before it that is not moved, the items
right under it staying at their depth. Set out, it goes beside its parent,
the siblings after it going under it. A string saying why when they cannot
move."
  (let ((old (make-hash-table :test 'eq))
        (new (make-hash-table :test 'eq))
        (children (make-hash-table :test 'eq))
        ;; the item last met under each parent that is not moved, and the parents an item is set out of
        (still (make-hash-table :test 'eq))
        (left (make-hash-table :test 'eq)))
    (loop for (item . parent) in entries
          do (setf (gethash item old) parent (gethash item new) parent)
             (push item (gethash (or parent :top) children)))
    (maphash (lambda (parent items) (setf (gethash parent children) (nreverse items))) children)
    (loop for (item . parent) in entries
          unless (gethash item targets)
            do (setf (gethash (or parent :top) still) item)
          when (and (gethash item targets) (not (and parent (gethash parent targets))))
            do (if (plusp by)
                   (let ((before (gethash (or parent :top) still)))
                     (unless before
                       (return-from org-list-new-parents "Cannot indent the first item of a list"))
                     (setf (gethash item new) before)
                     (dolist (child (gethash item children))
                       (unless (gethash child targets) (setf (gethash child new) before))))
                   (progn
                     (when (find-if-not (lambda (child) (gethash child targets)) (gethash item children))
                       (return-from org-list-new-parents "Cannot outdent an item without its children"))
                     (unless parent
                       (return-from org-list-new-parents "Cannot outdent top-level items"))
                     (setf (gethash item new) (gethash parent old))
                     (setf (gethash parent left) t))))
    ;; the siblings after an item set out go under it
    (loop for parent being the hash-keys of left
          do (let ((out nil))
               (dolist (sibling (gethash parent children))
                 (cond ((not (eq (gethash sibling new) parent)) (setf out sibling))
                       (out (setf (gethash sibling new) out))))))
    new))

(defun org-list-new-bullets (entries parents)
  "The bullets of the items of ENTRIES (ORG-LIST-ENTRIES) once each stands
under its parent of PARENTS (ORG-LIST-NEW-PARENTS), as a hash table: in each
list whose items changed, the first numbered from 1 and each after it the
bullet of the one before it, a counter ([@5]) kept to (ORG-ITEM-NUMBER);
elsewhere the bullets they have."
  (let ((old (make-hash-table :test 'eq))
        (new (make-hash-table :test 'eq))
        (bullets (make-hash-table :test 'eq)))
    (loop for (item . parent) in entries
          do (push item (gethash (or parent :top) old))
             (push item (gethash (or (gethash item parents) :top) new))
             (setf (gethash item bullets) (org-item-bullet item)))
    (maphash (lambda (parent items)
               (let ((items (reverse items)))
                 (unless (equal items (reverse (gethash parent old)))
                   (loop for (item . more) on items
                         for next = (cl-ppcre:regex-replace "^\\d+" (gethash item bullets) "1")
                           then (org-bullet-after bullet)
                         for number = (parse-integer next :junk-allowed t)
                         for bullet = (if number
                                          (cl-ppcre:regex-replace "^\\d+" next
                                                                  (princ-to-string (org-item-number item number)))
                                          next)
                         do (setf (gethash item bullets) bullet)))))
             new)
    bullets))

(defun org-item-lines (item text)
  "The lines of ITEM's own text under its first that are not blank, in TEXT, as
two values: those of its text, each where it begins, and those inside its source
and example blocks, a list of such places for each block, in order."
  (let ((end (org-item-own-end item)) (plain '()) (blocks '()) (inside '()) (open nil))
    (loop for line = (1+ (string-line-end text (org-node-begin item))) then (1+ line-end)
          while (< line end)
          for line-end = (string-line-end text line)
          for now = (org-verbatim-after (subseq text line line-end) open)
          do (unless (= line-end (or (position-if-not #'space-or-tab-char-p text :start line :end line-end) line-end))
               ;; the line that begins a block and the one that ends it are the item's
               (if (and open now) (push line inside) (push line plain)))
             (when (and inside (null now)) (push (nreverse (shiftf inside '())) blocks))
             (setf open now))
    (when inside (push (nreverse inside) blocks))
    (values (nreverse plain) (nreverse blocks))))

(defun org-lines-moved-edits (text lines by)
  "The edits, (FROM TO NEW) of TEXT, moving LINES, where the lines of a block
begin, BY columns in, or out below 0, all by as much: spaces put at or taken
from their start alone, the rest of each line, tabs too, left as written. Out
they go no further than the spaces all of them begin with."
  (if (plusp by)
      (loop for line in lines collect (list line line (spaces by)))
      (let ((out (loop for line in lines
                       minimize (- (or (position #\Space text :start line :test #'char/=) (length text)) line)
                         into least
                       finally (return (min (- by) (or least 0))))))
        (when (plusp out)
          (loop for line in lines collect (list line (+ line out) ""))))))

(defun org-list-edits (entries text columns bullets)
  "The edits, (FROM TO NEW) of TEXT, giving each item of ENTRIES
\(ORG-LIST-ENTRIES) the column COLUMNS has for it and the bullet BULLETS has
\(hash tables), and moving the lines of its own text as far as its text
moved, the lines of a source or example block all by as much
\(ORG-LINES-MOVED-EDITS); at the margin a * bullet, which would make a headline,
becomes -."
  (loop for (item) in entries
        for begin = (org-node-begin item)
        for old-column = (org-blank-columns text begin)
        for old-bullet = (org-item-bullet item)
        for column = (gethash item columns old-column)
        for bullet = (let ((bullet (gethash item bullets old-bullet)))
                       (if (and (zerop column) (string= bullet "*")) "-" bullet))
        for by = (- (+ column (length bullet)) (+ old-column (length old-bullet)))
        unless (and (= column old-column) (string= bullet old-bullet))
          collect (list begin (org-item-after-bullet item text) (concatenate 'string (spaces column) bullet))
        unless (zerop by)
          append (multiple-value-bind (plain blocks) (org-item-lines item text)
                   (append (loop for line in plain
                                 collect (multiple-value-bind (blanks after) (org-blank-columns text line)
                                           (list line after (spaces (max 0 (+ blanks by))))))
                           (loop for lines in blocks append (org-lines-moved-edits text lines by))))))

(defun org-list-statistics-edits (text entries parents)
  "The edits, (FROM TO NEW) of TEXT, that bring up to date the cookies and
checkboxes of the items of a whole list, ENTRIES (ORG-LIST-ENTRIES), and the
cookies of the headline above it, when each item stands under the one PARENTS, a
hash table, gives (ORG-LIST-NEW-PARENTS): those of the items another item left or
came under, and of the items above them."
  (let ((under (make-hash-table :test 'eq)) (changed (make-hash-table :test 'eq))
        (headline (loop for node = (org-node-parent (car (first entries))) then (org-node-parent node)
                        while node
                        when (eq (org-node-type node) 'headline) return node))
        (states (make-hash-table :test 'eq)) (edits '()))
    (loop for (item . old) in entries
          for new = (gethash item parents)
          do (push item (gethash new under))
             (unless (eq new old)
               (dolist (parent (list old new))
                 (loop for node = parent then (gethash node parents)
                       do (setf (gethash node changed) t)
                       while node))))
    (let ((beside (and headline (org-child-items headline))))
      (flet ((more-edits (node)
               (org-count-edits
                node text
                :state (lambda (item) (or (gethash item states) (org-checkbox-state item)))
                :under (lambda (node)
                         (cond ((eq node headline)
                                ;; and the items of the other lists under the headline
                                (append (gethash nil under)
                                        (remove-if (lambda (item) (nth-value 1 (gethash item parents))) beside)))
                               ((nth-value 1 (gethash node parents)) (gethash node under))
                               (t (org-child-items node)))))))
        ;; an item stands after the one it is under: the last first, each box is known before the one above it
        (loop for (item) in (reverse entries)
              when (gethash item changed)
                do (multiple-value-bind (more state) (more-edits item)
                     (setf edits (append more edits))
                     (when state (setf (gethash item states) state))))
        (when (and (gethash nil changed) (member (car (first entries)) beside))
          (setf edits (append (more-edits headline) edits)))))
    edits))

(defun org-list-shift-edits (text entries targets by)
  "The edits, (FROM TO NEW) of TEXT, setting the items TARGETS holds (a hash
table) of the whole list whose items are ENTRIES (ORG-LIST-ENTRIES) in a
level, BY 1, or out, BY -1. Each item that
moves, and each whose place changed with it, goes to the column of the item
before it in its new list, or, the first there, where the text of the item it
stands under begins; the counts and checkboxes that depend on them are brought
up to date (ORG-LIST-STATISTICS-EDITS). A string saying why when they cannot move."
  (let ((parents (org-list-new-parents entries targets by)))
    (if (stringp parents)
        parents
        (let ((bullets (org-list-new-bullets entries parents))
              (columns (make-hash-table :test 'eq))
              (moved (make-hash-table :test 'eq))
              (last-under (make-hash-table :test 'eq))
              (top (org-blank-columns text (org-node-begin (car (first entries))))))
          (loop for (item . old) in entries
                for parent = (gethash item parents)
                for before = (gethash (or parent :top) last-under)
                for old-column = (org-blank-columns text (org-node-begin item))
                for column = (cond ((not (or (gethash item targets) (not (eq parent old))
                                             (and parent (gethash parent moved))))
                                    old-column)
                                   (before (gethash before columns))
                                   (parent (+ (gethash parent columns) (length (gethash parent bullets)) 1))
                                   (t top))
                do (setf (gethash item columns) column
                         (gethash (or parent :top) last-under) item)
                   (unless (and (= column old-column) (= (length (gethash item bullets))
                                                         (length (org-item-bullet item))))
                     (setf (gethash item moved) t)))
          (append (org-list-edits entries text columns bullets)
                  (org-list-statistics-edits text entries parents))))))

(defun org-list-moved-whole-edits (text entries by)
  "The edits, (FROM TO NEW) of TEXT, moving the whole list whose items are
ENTRIES (ORG-LIST-ENTRIES) a column in, BY 1, or out, BY -1, all its lines
with it; a string saying why when it is at the margin already."
  (if (and (minusp by) (zerop (org-blank-columns text (org-node-begin (car (first entries))))))
      "Cannot outdent beyond margin"
      (let ((columns (make-hash-table :test 'eq)))
        (loop for (item) in entries
              do (setf (gethash item columns) (max 0 (+ (org-blank-columns text (org-node-begin item)) by))))
        (org-list-edits entries text columns (make-hash-table :test 'eq)))))

(defun org-items-to-shift (parse)
  "The list items of PARSE that \\[org-demote] and the like move, as a list,
and whether they were selected as a second value: those whose first line is
among the selection's lines; else the innermost item point is in. NIL when
the selection begins on a headline or none is there."
  (let* ((buffer (org-parse-buffer parse))
         (tree (org-parse-tree parse))
         (text (org-parse-text parse))
         (region (selected-region buffer)))
    (if region
        (let ((from (string-line-start text (org-parse-char parse (first region))))
              (to (org-parse-char parse (second region)))
              (found '()))
          (labels ((walk (node)
                     (when (and (eq (org-node-type node) 'item) (<= from (org-node-begin node)))
                       (push node found))
                     (org-children-in-range node from to #'walk)))
            (unless (org-headline-on-line tree text from)
              (walk tree)))
          (values (nreverse found) t))
        (let ((item (org-current-item tree text (org-parse-point parse))))
          (and item (list item))))))

(defun org-shift-items (by subtree)
  "Set the list item point is in a level in, BY 1, or out, BY -1, or every
item the selection's lines begin; with SUBTREE, the items under each with
it. At the first item of a list, with SUBTREE the whole list moves a column.
True when there were items to move, whether they moved or why not was said;
NIL elsewhere, for a headline's command to run."
  (let ((parse (org-parse-now (current-buffer))))
    (multiple-value-bind (items selected) (and parse (org-items-to-shift parse))
      (when items
        (check-writable (current-buffer))
        (let ((text (org-parse-text parse))
              (targets (make-hash-table :test 'eq))
              (edits '()))
          (dolist (item (if subtree (mapcar #'car (org-list-entries items)) items))
            (setf (gethash item targets) t))
          (dolist (list (remove-duplicates (mapcar #'org-outermost-list items)))
            (let* ((entries (org-list-entries (org-children-of list 'item)))
                   (first-p (and (not selected) (eq (first items) (car (first entries)))))
                   (found (cond ((and first-p subtree) (org-list-moved-whole-edits text entries by))
                                (first-p (concatenate 'string "At first item: use \\[org-demote-subtree] or "
                                                      "\\[org-promote-subtree] to move the whole list"))
                                (t (org-list-shift-edits text entries targets by)))))
              (when (stringp found)
                (message found)
                (return-from org-shift-items t))
              (setf edits (append found edits))))
          (org-apply-edits parse edits :point (org-parse-point parse))
          t)))))

(defun org-move-item (direction)
  "Move the list item point is in, with the items under it, over its sibling
in DIRECTION, :up or :down, point going with it; numbered, the two keep the
numbers of their places. True when point was in an item, whether it moved or
why not was said; NIL elsewhere, for a headline's command to run."
  (let* ((parse (org-parse-now (current-buffer)))
         (text (and parse (org-parse-text parse)))
         (item (and parse (org-current-item (org-parse-tree parse) text (org-parse-point parse)))))
    (when item
      (let* ((siblings (org-children-of (org-node-parent item) 'item))
             (index (position item siblings))
             (other (if (eq direction :down) (nth (1+ index) siblings) (and (plusp index) (nth (1- index) siblings)))))
        (if (null other)
            (message "Cannot move past the ~:[first~;last~] item of the list" (eq direction :down))
            (let* ((first (if (eq direction :down) item other))
                   (second (if (eq direction :down) other item))
                   (numbered (every (lambda (node) (digit-char-p (char (org-item-bullet node) 0)))
                                    (list first second))))
              (labels ((end (node) (org-last-content-end text (org-node-begin node) (org-node-end node)))
                       (written (node bullet)
                         ;; NODE's text, its bullet BULLET when numbered
                         (let* ((begin (org-node-begin node))
                                (at (+ begin (org-leading-blanks text begin))))
                           (concatenate 'string (subseq text begin at)
                                        (if numbered bullet (org-item-bullet node))
                                        (subseq text (+ at (length (org-item-bullet node))) (end node))))))
                (check-writable (current-buffer))
                (let* ((ahead (written second (org-item-bullet first)))
                       (gap (subseq text (end first) (org-node-begin second)))
                       (from (org-node-begin first))
                       (offset (- (org-parse-point parse) (org-node-begin item))))
                  (org-apply-edits parse
                                   (list (list from (end second)
                                               (concatenate 'string ahead gap
                                                            (written first (org-item-bullet second)))))
                                   :point (+ (if (eq item first) (+ from (length ahead) (length gap)) from) offset)
                                   :final t)))))
        t))))

(defun org-item-may-go-out-p (item)
  "True when \\`TAB' may set the empty list ITEM out a level: it stands under
an item, the last of its list, with no item under it."
  (let ((above (org-node-parent (org-node-parent item))))
    (and above (eq (org-node-type above) 'item)
         (eq item (car (last (org-children-of (org-node-parent item) 'item))))
         (null (org-child-items item)))))

(defun org-shift-item (parse item by)
  "Set ITEM of PARSE (an ORG-PARSE) alone a level in, BY 1, or out, BY -1, in
one step to undo, point kept on its character; true when it could move."
  (let ((targets (make-hash-table :test 'eq)))
    (setf (gethash item targets) t)
    (let ((edits (org-list-shift-edits (org-parse-text parse)
                                       (org-list-entries (org-children-of (org-outermost-list item) 'item))
                                       targets by)))
      (unless (stringp edits)
        (org-apply-edits parse edits :point (org-parse-point parse))
        t))))

(defun org-cycle-item-indentation (parse)
  "\\`TAB' on an empty list item of PARSE, one with nothing after its bullet
and its checkbox: set it in a level, then on each \\`TAB' after it further in
while it can go, then out a level at a time, and then back where it was.
True when point was on such an item."
  (let* ((buffer (org-parse-buffer parse))
         (text (org-parse-text parse))
         (start (string-line-start text (org-parse-point parse)))
         (end (string-line-end text start))
         (item (org-item-on-line (org-parse-tree parse) start))
         (taken nil))
    (with-last-run (began buffer 'org-cycle)
      (when (and item (or began (and (cl-ppcre:scan *org-empty-item-scanner* text :start start :end end)
                                     (string= "" (string-trim '(#\Space #\Tab #\Newline)
                                                              (subseq text end (org-node-end item)))))))
        (setf taken t)
        (check-writable buffer)
        ;; BEGAN, the column the item was at before the first TAB, is what is kept for the next
        (let ((column (org-blank-columns text start))
              (first-p (eq item (first (org-children-of (org-node-parent item) 'item)))))
          (cond ((not began)
                 (cond ((not first-p) (org-shift-item parse item 1) column)
                       ((org-item-may-go-out-p item) (org-shift-item parse item -1) column)
                       (t (message "Cannot move item") nil)))
                ((and (> column began) (not first-p)) (org-shift-item parse item 1) began)
                ((and (< column began) (org-item-may-go-out-p item)) (org-shift-item parse item -1) began)
                (t
                 ;; back where it began a level at a time, the list numbered again; from there out a level
                 ;; when it was going in, else the cycle is over
                 (loop repeat 16
                       for now = parse then (org-parse-now buffer)
                       for here = (org-item-on-line (org-parse-tree now) start)
                       for at = (org-blank-columns (org-parse-text now) start)
                       while (and here (/= at began) (org-shift-item now here (if (> at began) -1 1))))
                 (let* ((again (and (> column began) (org-parse-now buffer)))
                        (back (and again (org-item-on-line (org-parse-tree again) start))))
                   (when (and back (org-item-may-go-out-p back))
                     (org-shift-item again back -1)
                     began)))))))
    taken))

(defun org-update-cookie (parse position cookie)
  "Bring COOKIE, of PARSE (an ORG-PARSE), up to date with what the item or
headline it is on counts (ORG-COOKIE-COUNTS), point left at POSITION."
  (let ((owner (loop for node = (org-node-parent cookie) then (org-node-parent node)
                     while node
                     when (member (org-node-type node) '(item headline)) return node)))
    (when owner
      (multiple-value-bind (total done) (org-cookie-counts owner)
        (if total
            (let ((value (org-property cookie :value)))
              (org-apply-edits parse (list (list (org-node-begin cookie) (+ (org-node-begin cookie) (length value))
                                                 (org-cookie-text value done total)))
                               :point position))
            (message "COOKIE_DATA says to count TODO headlines, and there are none under this"))))))

(define-command org-act-here ()
  "Do what Org's C-c C-c does where point is: on a dynamic block's #+BEGIN:
line, make the block again (\\[org-dblock-update]). On an item with a checkbox,
tick it or clear it, the counts above brought up to date. On a statistics
cookie, bring it up to date. In a table, align it. On its #+TBLFM: line, work
its formulas out. On a CLOCK: line, write its duration again."
  (with-org-structure (parse buffer tree text position :part t)
    (let ((cookie (org-node-of-type-at tree position 'statistics-cookie :titles t))
          (item (org-current-item tree text position)))
      (cond ((when (dblock-first-line-p text position)
               ;; on a dynamic block's #+BEGIN: line: the block made again, from the whole note
               (let* ((whole (org-whole-parse parse))
                      (block (dblock-at (org-parse-tree whole) (org-parse-text whole) (org-parse-point whole))))
                 (when block
                   (check-writable buffer)
                   (dblock-update whole block)
                   t))))
            ((org-recalculate-from-tblfm parse position))
            ((org-update-clock-line parse position))
            ((org-table-at tree text position) (org-table-align))
            (cookie (org-update-cookie parse position cookie))
            ((and item (org-property item :checkbox)) (org-toggle-checkbox parse position item))
            (item (message "This item has no checkbox: \\<org-mode>\\[org-act-here] ticks one ([ ])"))
            (t (message "Nothing for \\<org-mode>\\[org-act-here] to do here"))))))

;;; What C-c's key hints show first

(defun org-context-keys (editor prefix)
  "For \\`C-c' in an Org buffer: what the cursor is on, as
*KEY-HINT-FOCUS-FUNCTIONS* has it, the keys that act on it first, be it a link,
a table, a source block, a list item or a heading; nothing while the parse
of the part point is in is behind its text."
  (declare (ignore editor))
  (let ((buffer (current-buffer)))
    (when (and (equalp prefix (tuatara.frontend:parse-key-sequence "C-c"))
               (typep (buffer-major-mode buffer) 'org-mode))
      ;; hints from a parse of the text as it is now, of the part point is in in a large note, never waited for
      (let ((parse (or (org-part-parse-at buffer (point))
                       (and (or (<= (tuatara.buffer:buffer-size buffer) *org-parse-at-once*)
                                (org-parse-current-p buffer))
                            (org-buffer-parse buffer)))))
        (when (and parse (or (org-parse-view parse) (org-parse-current-p buffer)))
          (let* ((tree (org-parse-tree parse))
                 (text (org-parse-text parse))
                 (position (org-parse-point parse))
                 (line-start (string-line-start text position)))
            (cond ((org-node-of-type-at tree position 'link :titles t) '("link at point" "C-o" "C-l"))
                  ((org-table-at tree text position) '("table at point" "C-c" "*" "=" "-"))
                  ((org-node-of-type-at tree position 'src-block) '("source block at point" "C-v" "C-c"))
                  ((org-current-item tree text position) '("list item at point" "C-c" "-"))
                  ((and (< line-start (length text)) (char= (char text line-start) #\*)
                        (cl-ppcre:scan *org-headline-line-scanner* text :start line-start))
                   '("heading at point" "C-t" "C-q" "C-s" "C-d" "C-w" "C-z" "C-x")))))))))

(define-setting *org-complete-checkboxes* t
  "Whether [ typed right after a list item's bullet makes a checkbox.
- t: [ typed after the bullet and its space (- [) makes it a checkbox at
  once, - [ ] with point after the space, ready for the item's text.
- nil: [ is typed as anywhere else."
  :values boolean)

(defun org-checkbox-typed (buffer char)
  "After CHAR was typed into BUFFER: when it is [ right after a list item's
bullet and space in an Org buffer, nothing after it but the ] that closing
pairs writes, make it the checkbox [ ] and a space, point after them
\(*ORG-COMPLETE-CHECKBOXES*)."
  (when (and *org-complete-checkboxes* (eql char #\[) (typep (buffer-major-mode buffer) 'org-mode))
    (let* ((p (point))
           (line (tuatara.buffer:buffer-line-start buffer p))
           (end (tuatara.buffer:buffer-line-end buffer p))
           ;; told from the sizes first, so that a [ typed in a long line copies none of it
           (near (and (<= (- end p) 1) (<= (- p line) 256)))
           (before (and near (tuatara.buffer:buffer-string buffer :start line :end p)))
           (after (and near (tuatara.buffer:buffer-string buffer :start p :end end))))
      (when (and near
                 (member after '("" "]") :test #'string=)
                 (cl-ppcre:scan (load-time-value (cl-ppcre:create-scanner (format nil "^~a \\[$" *org-bullet-re*)))
                                before))
        (tuatara.buffer:buffer-edit buffer
                                    (vector (tuatara.text:make-edit (1- p) end (tuatara.text:string-octets "[ ] ")))
                                    :group t)
        (goto (+ p 3))))))

(defun install-org-items ()
  "Bind C-c C-c in Org buffers, have C-c's key hints show first the keys for
what point is on (ORG-CONTEXT-KEYS), have typing - [ make a checkbox and RET
in NORMAL state on its line cycle it, and on a headline's line with a TODO
keyword change that (ORG-TODO-RETURN)."
  (define-key (mode-keymap 'org-mode) "C-c C-c" 'org-act-here)
  (pushnew 'org-context-keys *key-hint-focus-functions*)
  ;; after closing pairs, whose ] it takes in
  (setf *post-self-insert-functions*
        (append (remove 'org-checkbox-typed *post-self-insert-functions*) (list 'org-checkbox-typed)))
  ;; after following a link point is on
  (setf *enter-dwim-functions*
        (append (remove-if (lambda (f) (member f '(org-checkbox-return org-todo-return))) *enter-dwim-functions*)
                (list 'org-checkbox-return 'org-todo-return))))

;;; Cookies kept up to date as checkbox items are killed

(defun org-killed-checkbox-items (tree start end)
  "The items with a checkbox of TREE that hold a character from START below
END, each before the items under it."
  (let ((found '()))
    (labels ((walk (node)
               (org-children-in-range node start end
                                      (lambda (child)
                                        (when (and (eq (org-node-type child) 'item) (org-property child :checkbox))
                                          (push child found))
                                        (walk child)))))
      (walk tree))
    (nreverse found)))

(defmethod mode-kill-follow-up ((mode org-mode) buffer start end)
  "Once checkbox items are killed in an Org buffer, the statistics cookies and
checkboxes above them count without them. Done only when the buffer's parse of
its text as it is now is at hand, never waited for."
  (let ((parse (and (or (<= (tuatara.buffer:buffer-size buffer) *org-parse-at-once*) (org-parse-current-p buffer))
                    (org-parse-now buffer))))
    (when parse
      (let* ((text (org-parse-text parse))
             (from (org-parse-char parse start))
             (to (org-parse-char parse end))
             (killed (remove-if-not (lambda (item)
                                      (let ((at (org-checkbox-position item text)))
                                        (and at (< at to) (> (+ at 3) from))))
                                    (org-killed-checkbox-items (org-parse-tree parse) from to)))
             (states (mapcar (lambda (item) (cons item nil)) killed))
             (counted (make-hash-table :test 'eq))
             (edits (make-hash-table)))
        ;; the counts made as if the items were gone, each list once; those under first, so that an item above
        ;; counts the boxes below it as they will be
        (dolist (item (reverse killed))
          (let ((parent (org-node-parent item)))
            (unless (gethash parent counted)
              (setf (gethash parent counted) t)
              (multiple-value-bind (found after) (org-statistics-edits text parent :states states)
                (setf states after)
                (dolist (edit found)
                  (unless (and (< (first edit) to) (> (second edit) from))
                    (setf (gethash (first edit) edits) edit)))))))
        (when (plusp (hash-table-count edits))
          (let ((edits (loop for edit being the hash-values of edits collect edit)))
            (lambda () (org-apply-edits parse edits))))))))
