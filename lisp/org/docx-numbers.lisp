;;;; lisp/org/docx-numbers.lisp --- The numbers a Word document's numbered paragraphs show.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Word keeps no number in the text: each numbered paragraph names a list and
;;;; a level of it, and the numbers are counted when the document is shown.
;;;; They are counted here as ISO/IEC 29500-1 says, part 17.9: a level begins at
;;;; its w:start, 0 where it has none, at a list's own w:startOverride, and again
;;;; when the level its w:lvlRestart names is used, or the one above it. A level
;;;; is used by its own paragraphs alone: one before the first of the level above
;;;; shows the number that one begins at, and does not count for it. Where the
;;;; standard leaves something open, or what is shown depends on whether changes
;;;; and hidden text are, the numbers are counted for each answer, and for each
;;;; with those to every other such question: all that come out different are
;;;; given, so that a number not certain is never read as if it were.

(in-package #:tuatara.defaults)

(define-record (docx-level (:copier nil))
  "What a Word document says of one level of a list."
  (format "decimal"
          :documentation "The form of the numbers of a level of a Word document's list: decimal, lowerLetter, bullet.")
  (pieces '()
          :documentation "What stands before an item of a level of a Word document's list: words, and for each number
in it the level it is of, from 0.")
  (start 0 :documentation "The number a level of a Word document's list begins at.")
  (override nil
            :documentation "The number a list of a document begins a level at in place of the level's own, or NIL.")
  (shared nil
          :documentation "The number the level that lists of a Word document share begins at, where a list has one of
its own in place of it; else NIL.")
  (restart nil
           :documentation "The level, from 1, whose use begins a level of a Word document's list again, 0 for none; NIL
where it is not said.")
  (legal nil :documentation "True when the numbers of the levels above are written in digits whatever their form."))

(define-record (docx-list (:copier nil))
  "A list of a Word document: its levels, and which lists it counts on with."
  (levels (make-array 9 :initial-element nil)
          :documentation "The levels of a list of a Word document, each a DOCX-LEVEL, or NIL where nothing is said.")
  (series nil :documentation "What the lists of a Word document that count on together share.")
  (named nil :documentation "What a list of a Word document names itself as its definition, which may only point at
another by a style."))

(define-record (docx-count (:copier nil))
  "The numbers counted so far in a part of a Word document, for one answer to
each question met of what is not certain of them (*DOCX-NUMBER-QUESTIONS*)."
  (asked '() :documentation "The questions of *DOCX-NUMBER-QUESTIONS* a count of a Word document's numbers has met.")
  (yes '() :documentation "Those of the questions a count of a Word document's numbers has answered that it answered
with yes.")
  (series (make-hash-table :test 'equal)
          :documentation "By series of lists of a Word document, a vector of the last number of each level, then of
when each was last used, NIL for a level not used.")
  (begun (make-hash-table :test 'equal)
         :documentation "The levels of each list of a Word document used so far, each (LIST . LEVEL).")
  (time 0 :documentation "How many times a level of a list of a Word document was used so far."))

(define-record (docx-number (:copier nil))
  "The number of a paragraph of a Word document."
  (level 0 :documentation "The level of a numbered paragraph of a Word document, from 0.")
  (count nil :documentation "How far its level of the list had counted at a paragraph of a Word document, or NIL for
one with a bullet or with no number.")
  (labels '() :documentation "What a Word document shows before a numbered paragraph, 1.2 or (a); more than one where
which it shows is not certain.")
  (form nil :documentation "The form of number, as Word names it, that a paragraph of a Word document has and that is
written in digits here, or NIL."))

(defparameter *docx-number-questions*
  '((:deleted . "whether a paragraph whose end a tracked change deleted is left out of the count")
    (:hidden . "whether a hidden paragraph is left out of the count")
    (:merged . "whether a paragraph in a cell that the merged cell above covers is left out of the count")
    (:own-start . "whether a list with a level of its own, or one that says nothing of where it begins, begins it anew")
    (:linked . "whether a list whose definition points at another by a style counts apart from the lists of that one")
    (:story . "whether a header, a footer, a note, a comment or a text box counts on from the one before it")
    (:above . "what a level counts from when it is not used in order: the number it begins at is given here"))
  "What is not certain of the numbers a Word document shows, each question with
its words. The number given first takes no for each answer; each number that
another set of answers gives is given beside it, but for :ABOVE, whose number the
standard's words give, a level's number being the one it begins at.")

(defparameter *docx-most-numbers* 3
  "The most numbers given for one paragraph of a Word document whose number is
not certain; where more are possible, that it is not certain is all that is said.")

(defvar *docx-counts* '()
  "The counts of the numbered paragraphs of the part of a Word document being
read, a DOCX-COUNT for each set of answers to the questions met so far, that of no
to all of them the first.")

(defun docx-ask-number (question)
  "Have each of *DOCX-COUNTS* that has not answered QUESTION count on twice, once
for each answer to it. Complexity: O(what they have counted), once a question."
  (let ((others '()))
    (dolist (count *docx-counts*)
      (unless (member question (docx-count-asked count))
        (push question (docx-count-asked count))
        (let ((series (make-hash-table :test 'equal)))
          (maphash (lambda (key state) (setf (gethash key series) (copy-seq state))) (docx-count-series count))
          (push (make-docx-count :asked (docx-count-asked count) :yes (cons question (docx-count-yes count))
                                 :series series :begun (alexandria:copy-hash-table (docx-count-begun count))
                                 :time (docx-count-time count))
                others))))
    (when others (setf *docx-counts* (append *docx-counts* (nreverse others))))))

(defun docx-counted-story (kind table function)
  "Call FUNCTION, of no arguments, as a part of a Word document of KIND, :HEADER,
:FOOTNOTE or another, is read, its numbered paragraphs counted from their
beginning and on from the parts of KIND read before, whose counts TABLE keeps."
  (let* ((before (gethash kind table))
         (*docx-counts* (cons (make-docx-count :asked (and before '(:story))) before)))
    (multiple-value-prog1 (funcall function)
      (let ((counted (remove-if (lambda (count)
                                  (or (zerop (hash-table-count (docx-count-series count)))
                                      (and before (not (member :story (docx-count-yes count))))))
                                *docx-counts*)))
        (dolist (count counted)
          (pushnew :story (docx-count-asked count))
          (pushnew :story (docx-count-yes count)))
        (when counted (setf (gethash kind table) counted))))))

;;; What the document says of its lists

(defun docx-label-pieces (text)
  "TEXT, what a Word document writes before the items of a level (%1.%2), as the
pieces of a DOCX-LEVEL: (0 \".\" 1). No more of it than a value is shown of."
  (mapcar (lambda (piece) (if (cl-ppcre:scan "\\A%[1-9]\\z" piece) (1- (digit-char-p (char piece 1))) piece))
          (cl-ppcre:all-matches-as-strings "%[1-9]|%|[^%]+" text
                                           :end (min (length text) *office-value-length-limit*))))

(defun docx-level-begins (lvl)
  "The number LVL, a w:lvl of a Word document, begins at: 0 where it does not say."
  (or (xml-number (xml-child lvl "w:start") "w:val") 0))

(defun docx-level-of (lvl &key override shared)
  "The DOCX-LEVEL that LVL, a w:lvl of a Word document, describes, begun at
OVERRIDE when that is a number, SHARED its slot."
  (make-docx-level :format (or (xml-attribute (xml-child lvl "w:numFmt") "w:val") "decimal")
                   :pieces (docx-label-pieces (or (xml-attribute (xml-child lvl "w:lvlText") "w:val") ""))
                   :start (docx-level-begins lvl)
                   :override override :shared shared
                   :restart (xml-number (xml-child lvl "w:lvlRestart") "w:val")
                   :legal (docx-read-on-p (xml-child lvl "w:isLgl"))))

(defun docx-read-lists (numbering style-list)
  "The lists NUMBERING, the numbering part of a Word document, defines, as two
tables: a DOCX-LIST by its number, and by (LIST . STYLE) the level that
paragraphs of the style STYLE have in the list. STYLE-LIST, a function, gives
the number of the list a style names. Complexity: O(NUMBERING)."
  (let ((abstracts (make-hash-table :test 'equal)) (abstract-of (make-hash-table :test 'equal))
        (linked (make-hash-table :test 'equal))
        (lists (make-hash-table :test 'equal)) (style-levels (make-hash-table :test 'equal))
        (nums (xml-find-all numbering "w:num")))
    (dolist (abstract (xml-find-all numbering "w:abstractNum"))
      (let ((id (xml-attribute abstract "w:abstractNumId"))
            (style (xml-attribute (xml-child abstract "w:styleLink") "w:val")))
        (setf (gethash id abstracts) abstract)
        (when style (setf (gethash style linked) id))))
    (dolist (num nums)
      (setf (gethash (xml-attribute num "w:numId") abstract-of)
            (xml-attribute (xml-child num "w:abstractNumId") "w:val")))
    (flet ((underlying (id)
             ;; the definition ID points at by a style: by the list that style names, else by the one that says
             ;; it is that style's
             (loop repeat 9
                   for style = (xml-attribute (xml-child (gethash id abstracts) "w:numStyleLink") "w:val")
                   for next = (and style (or (let ((list (funcall style-list style)))
                                               (and list (gethash list abstract-of)))
                                             (gethash style linked)))
                   while (and next (not (equal next id)))
                   do (setf id next))
             id))
      (dolist (num nums)
        (let* ((id (xml-attribute num "w:numId"))
               (named (gethash id abstract-of)) (series (underlying named))
               (list (make-docx-list :series series :named named))
               (levels (docx-list-levels list)) (elements (make-array 9 :initial-element nil))
               (overrides (make-array 9 :initial-element nil)) (shared (make-array 9 :initial-element nil)))
          (flet ((level-number (element)
                   (let ((level (xml-number element "w:ilvl"))) (and level (<= 0 level 8) level))))
            (dolist (lvl (xml-children (gethash series abstracts)))
              (when (and (equal (xml-name lvl) "w:lvl") (level-number lvl))
                (setf (svref elements (level-number lvl)) lvl)))
            (dolist (override (xml-children num))
              (let ((level (and (equal (xml-name override) "w:lvlOverride") (level-number override))))
                (when level
                  (let ((lvl (xml-child override "w:lvl")))
                    (when lvl
                      (setf (svref shared level) (docx-level-begins (svref elements level))
                            (svref elements level) lvl)))
                  (setf (svref overrides level) (xml-number (xml-child override "w:startOverride") "w:val"))))))
          (dotimes (level 9)
            (let ((element (svref elements level)))
              (when element
                (let ((style (xml-attribute (xml-child element "w:pStyle") "w:val")))
                  (when style (setf (gethash (cons id style) style-levels) level)))
                (setf (svref levels level)
                      (docx-level-of element :override (svref overrides level) :shared (svref shared level))))))
          (setf (gethash id lists) list))))
    (values lists style-levels)))

;;; Counting

(defun docx-number-in-form (number form)
  "NUMBER in FORM, a form of number as Word names it: 3 as c in lowerLetter, iii
in lowerRoman, 03 in decimalZero, nothing in none; past z, aa, bb and so on.
Second value true when it is written so here: any other form, and a number past
those the form has, are written in digits."
  (flet ((letters () (make-string (1+ (floor (1- number) 26)) :initial-element
                                  (code-char (+ (char-code #\a) (mod (1- number) 26)))))
         (roman () (string-downcase (format nil "~@r" number))))
    (cond ((string= form "none") (values "" t))
          ((string= form "decimal") (values (format nil "~d" number) t))
          ((string= form "decimalZero") (values (format nil "~:[~;0~]~d" (<= 1 number 9) number) t))
          ((and (string= form "lowerLetter") (<= 1 number 780)) (values (letters) t))
          ((and (string= form "upperLetter") (<= 1 number 780)) (values (string-upcase (letters)) t))
          ((and (string= form "lowerRoman") (<= 1 number 3999)) (values (roman) t))
          ((and (string= form "upperRoman") (<= 1 number 3999)) (values (string-upcase (roman)) t))
          (t (values (format nil "~d" number) nil)))))

(defun docx-count-item (count list id level)
  "Count in COUNT an item of LEVEL of LIST, a DOCX-LIST numbered ID, and return a
vector of the number of each level it stands at, from 0 to LEVEL, the levels
above it that were not used since they began, and whether it is not used in order:
one below it was used before it was, since it began, or the list begins again at a
sub-item. A level begins anew when one its restart names, or
one above that, was used since. O(1)."
  (let* ((series (if (member :linked (docx-count-yes count)) (docx-list-named list) (docx-list-series list)))
         (state (or (gethash series (docx-count-series count))
                    (setf (gethash series (docx-count-series count)) (make-array 18 :initial-element nil))))
         (levels (docx-list-levels list))
         (numbers (make-array (1+ level))) (unused '()) (late nil))
    (labels ((used (l) (svref state (+ 9 l)))
             (begins (l)
               (let ((known (svref levels l)))
                 (if known (or (docx-level-override known) (docx-level-start known)) 1)))
             (counting-p (l)
               ;; the last number of level L counts still: no level that begins it again was used after it
               (and (used l)
                    (let* ((restart (and (svref levels l) (docx-level-restart (svref levels l))))
                           ;; one named at or below the level itself is passed over
                           (above (if (and restart (<= restart l)) restart l)))
                      (loop for upper from 0 below above
                            never (and (used upper) (> (used upper) (used l)))))))
             (take (l number)
               (setf (svref state (+ 9 l)) (incf (docx-count-time count))
                     (svref state l) number)))
      (dotimes (l level)
        (setf (svref numbers l)
              (cond ((counting-p l) (svref state l))
                    (t (push l unused) (begins l)))))
      (let* ((known (svref levels level)) (key (cons id level))
             (first (not (gethash key (docx-count-begun count))))
             (began (loop for upper from 0 below level maximize (or (used upper) 0))))
        (flet ((begun-p (l) (gethash (cons id l) (docx-count-begun count))))
          (setf late (if (counting-p level)
                         ;; begun again after another list used the level: at one below it before, or here at a sub-item
                         (and first known (docx-level-override known)
                              (or (loop for below from (1+ level) below 9 thereis (begun-p below))
                                  (and (plusp level) (loop for upper from 0 below level never (begun-p upper)))))
                         (loop for below from (1+ level) below 9
                               thereis (and (used below) (> (used below) began))))))
        (setf (gethash key (docx-count-begun count)) t)
        (setf (svref numbers level)
              (take level
                    (cond ((not (counting-p level)) (begins level))
                          ((and first known (docx-level-override known)))
                          ((and first known (docx-level-shared known) (member :own-start (docx-count-yes count)))
                           (docx-level-start known))
                          (t (1+ (svref state level))))))))
    (values numbers unused late)))

(defun docx-number-label (list level numbers)
  "What stands before an item of LEVEL of LIST, a DOCX-LIST, when the levels it
stands at have NUMBERS: 1.2 or (a), ? for a number of a level that has none.
Second value the name of a form of number written in digits instead, or NIL."
  (let ((known (svref (docx-list-levels list) level)) (form nil))
    (values (with-output-to-string (out)
              (dolist (piece (docx-level-pieces known))
                (let ((of (and (integerp piece) (<= piece level) (svref (docx-list-levels list) piece))))
                  (cond ((stringp piece) (write-string piece out))
                        ;; a level with a bullet has no number to give another
                        ((or (null of) (string= (docx-level-format of) "bullet")) (write-char #\? out))
                        (t (let ((written (if (and (docx-level-legal known) (string/= (docx-level-format of) "none"))
                                              "decimal"
                                              (docx-level-format of))))
                             (multiple-value-bind (words said) (docx-number-in-form (svref numbers piece) written)
                               (unless said (setf form written))
                               (write-string words out))))))))
            form)))

(defun docx-next-number (lists id level &key doubts)
  "The DOCX-NUMBER of the next item met of LEVEL, from 0, of the list numbered ID
of LISTS (DOCX-READ-LISTS), counted on from those met before in *DOCX-COUNTS*; NIL
when there is no such list. DOUBTS are those of :DELETED, :HIDDEN and :MERGED
the item's paragraph is. Its labels are all those that the answers to
*DOCX-NUMBER-QUESTIONS* give, that of no to each first. O(1) for each set of
answers to the questions the document raises."
  (let ((list (gethash id lists)))
    (when list
      (let* ((known (svref (docx-list-levels list) level))
             (shown-p (and known (string/= (docx-level-format known) "bullet")))
             (number (make-docx-number :level level))
             (labels '()) (differing '()))
        (mapc #'docx-ask-number doubts)
        (unless (equal (docx-list-named list) (docx-list-series list)) (docx-ask-number :linked))
        (when (and known (docx-level-shared known)) (docx-ask-number :own-start))
        (dolist (count *docx-counts*)
          (let ((yes (docx-count-yes count)))
            ;; where the item itself is left out there is no number of it to give
            (unless (intersection doubts yes)
              (multiple-value-bind (numbers unused late) (docx-count-item count list id level)
                (when shown-p
                  (multiple-value-bind (label form) (docx-number-label list level numbers)
                    (when form (setf (docx-number-form number) form))
                    (when (eq count (first *docx-counts*))
                      (setf (docx-number-count number) (svref numbers level))
                      (when (or late (intersection unused (docx-level-pieces known)))
                        (docx-note-questions '((:above)))))
                    (when (and labels (string/= label (first (last labels)))) (push yes differing))
                    ;; the last of them that of no to each
                    (unless (member label labels :test #'string=) (push label labels))))))))
        (when differing (docx-note-questions differing))
        (setf (docx-number-labels number)
              (cond ((null known) '("?"))
                    (shown-p (nreverse labels))))
        ;; a level with nothing to show has no number to say
        (when (equal (docx-number-labels number) '(""))
          (setf (docx-number-count number) nil (docx-number-labels number) '()))
        number))))

(defun docx-number-said (number)
  "The words for what a Word document shows before the paragraph of NUMBER, a
DOCX-NUMBER, as Org text: [no. 1.2]; [no. 3. or 4.] where which of them is not
certain, [no. uncertain] where it may be one of more than *DOCX-MOST-NUMBERS*,
\[no. ?] where it is not known; NIL where it shows nothing."
  (let ((labels (docx-number-labels number)))
    (cond ((null labels) nil)
          ((nthcdr *docx-most-numbers* labels) "[no. uncertain]")
          (t (format nil "[no. ~{~a~^ or ~}~@[, in the form ~a~]]"
                     (mapcar (lambda (label) (if (plusp (length label)) (office-line (string-trim " " label)) "none"))
                             labels)
                     (and (docx-number-form number) (office-line (docx-number-form number))))))))

(defun docx-item-mark (number)
  "How an item of NUMBER, a DOCX-NUMBER, begins in a note, as Org text: its count
and a full stop or a bracket where that is what the document shows, else with
what it shows after it (DOCX-NUMBER-SAID): 2. [no. 1.2]; - for one with no
number."
  (let* ((count (docx-number-count number)) (labels (docx-number-labels number))
         (shown (and count (null (rest labels)) (null (docx-number-form number)) (first labels)))
         (mark (if count (format nil "~d." count) "-")))
    (cond ((null labels) mark)
          ((and shown (equal shown mark)) mark)
          ((and shown (equal shown (format nil "~d)" count))) shown)
          (t (format nil "~a ~a" mark (docx-number-said number))))))
