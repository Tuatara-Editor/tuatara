;;;; lisp/org/checklist.lisp --- List items with a checkbox kept as tasks: ticked, clocked and logged.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An item with a checkbox, - [ ] call Anna Raglan, is a task as a TODO
;;;; headline is: the agenda lists it (an open box TODO, a ticked one DONE), and
;;;; C-c C-t ticks it, C-c C-x I clocks in on it and C-c C-z notes on it, on
;;;; its line in the file or on its line in the agenda. What is logged of it
;;;; goes into a :LOGBOOK: drawer of its own, set in under it, newest first, as
;;;; Org lets a drawer stand in an item; Emacs keeps those lines, and counts
;;;; their time towards the headline the item is under.

(in-package #:tuatara.defaults)

(define-setting *org-log-checkboxes* t
  "Whether ticking or clearing a list item's checkbox is logged.
- t: logged in a :LOGBOOK: drawer under the item, - State \"DONE\" from
  \"TODO\" and the time, as a TODO headline's change of state is logged.
- nil: nothing logged."
  :values boolean)

(defun org-checkbox-item-at (tree text position)
  "The list item with a checkbox whose first line holds the character POSITION of TEXT, or NIL."
  (let ((item (org-item-on-line tree (string-line-start text position))))
    (and item (org-property item :checkbox) item)))

(defun org-checkbox-title (item text)
  "ITEM's text on its first line after its bullet and checkbox: what it is about."
  (let* ((line (org-line-at text (org-node-begin item)))
         (end (nth-value 1 (cl-ppcre:scan *org-checkbox-line-scanner* line))))
    (string-trim *org-blanks* (if end (subseq line end) line))))

(defun org-item-indent (item text)
  "The spaces lines under ITEM begin with: as far in as the text after its bullet."
  (spaces (1+ (- (org-item-after-bullet item text) (org-node-begin item)))))

(defun org-item-own-end (item)
  "Where ITEM's own text ends: at its first sub-item, else at its end."
  (let ((children (org-child-items item)))
    (if children (org-node-begin (first children)) (org-node-end item))))

(defun org-tick-taken-back-edit (item text)
  "The edit taking away the note of ITEM's tick when it is the newest of its
:LOGBOOK: drawer and was made this minute, the drawer too when nothing else
is in it; NIL otherwise."
  (let ((logbook (nth-value 1 (org-log-place item text))))
    (when logbook
      (let* ((line-end (string-line-end text logbook))
             (next (min (length text) (1+ line-end))))
        (when (string= (string-trim *org-blanks* (subseq text logbook line-end))
                       (org-state-note "DONE" "TODO" (org-now)))
          (if (string-equal (string-trim *org-blanks* (subseq text next (string-line-end text next))) ":END:")
              (list (string-line-start text (1- logbook)) (min (length text) (1+ (string-line-end text next))) "")
              (list logbook next "")))))))

(defun org-checkbox-state-edits (item text old new)
  "What logging ITEM's checkbox turned from the state OLD to NEW (OFF, TRANS,
ON) adds (*ORG-LOG-CHECKBOXES*): a note of DONE when it is ticked, of TODO
when a tick is taken away; NIL otherwise. A tick taken back the minute it
was made, as cycling the checkbox round does, takes its note away instead,
so that the log and the agenda's log mode keep no tick that did not stay."
  (when (and *org-log-checkboxes* (not (eq (eq old 'on) (eq new 'on))))
    (let ((taken-back (and (eq old 'on) (org-tick-taken-back-edit item text))))
      (list (or taken-back
                (org-log-edit item text (list (if (eq new 'on)
                                                  (org-state-note "DONE" "TODO" (org-now))
                                                  (org-state-note "TODO" "DONE" (org-now))))))))))

(defun call-on-checkbox-item (function)
  "When point is on the first line of a list item with a checkbox in the
current Org buffer, call FUNCTION with its ORG-PARSE, point as a character of
it and the item, and return true; else NIL."
  (let ((buffer (current-buffer)))
    (when (org-checkbox-line-p (buffer-line-head buffer (point)))
      (let* ((parse (org-parse-now buffer))
             (position (org-parse-point parse))
             (item (org-checkbox-item-at (org-parse-tree parse) (org-parse-text parse) position)))
        (when item
          (funcall function parse position item)
          t)))))

(define-setting *org-todo-follows-checkboxes* t
  "Whether a TODO headline with a statistics cookie becomes done by itself.
A statistics cookie is [2/3] or [66%]; the cookies are kept up to date either
way.
- t: the headline becomes done, with CLOSED: and the time, once all it counts
  are done (its TODO sub-headlines or, with none, the checkboxes right under
  it), and not done again when one is not yet done; up the tree, a headline
  above with a cookie follows in turn. A task whose keyword the TODO keys pass
  over (*org-todo-keywords-not-cycled*), such as one CANCELLED, is left as it
  is.
- nil: the keyword is left to you."
  :values boolean)

(defun org-keyword-by-counts (parse headline total done)
  "The TODO keyword HEADLINE of PARSE (an ORG-PARSE) takes by itself, DONE of the TOTAL its statistics
cookies count being done: the first that is done once all are, the first that is not when one no
longer is. NIL when it keeps the one it has: it has no cookie or no keyword, there is nothing to
count (TOTAL is 0 or NIL), its keyword is one the TODO keys pass over, or
*ORG-TODO-FOLLOWS-CHECKBOXES* is off."
  (let* ((keyword (org-property headline :todo-keyword))
         (keywords (org-parse-todo-keywords parse))
         (sequence (org-keyword-sequence keywords)))
    (flet ((done-p (keyword) (member keyword (cdr keywords) :test #'string=)))
      (and *org-todo-follows-checkboxes* keyword total (plusp total)
           (member keyword sequence :test #'string=)
           (org-cookies-of headline (org-parse-text parse))
           (cond ((and (= done total) (not (done-p keyword))) (find-if #'done-p sequence))
                 ((and (< done total) (done-p keyword)) (find-if-not #'done-p sequence)))))))

(defun org-headline-follows (buffer octet keyword)
  "Give the headline that begins at OCTET of BUFFER the TODO keyword KEYWORD, as all it counts are done
or not \(ORG-KEYWORD-BY-COUNTS), a done one noted with CLOSED: and when, whatever *ORG-LOG-DONE*
says; then bring the headlines above it up to date. Point kept where it is."
  (let ((point (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer)
                                         (tuatara.buffer:buffer-point buffer) :bias :before)))
    (setf (tuatara.buffer:buffer-point buffer) octet)
    (let ((*org-log-done* :time) (*current-buffer* buffer))
      (org-set-todo-to keyword))
    (setf (tuatara.buffer:buffer-point buffer)
          (tuatara.text:anchor-position point (tuatara.buffer:buffer-version buffer)))
    (org-todo-changed buffer octet)))

(defun org-update-headlines (parse headlines)
  "Bring HEADLINES of PARSE (an ORG-PARSE of the whole buffer as it is now), each under the next, up to
date, all of them from this one parse and in one edit: the cookies of those that count TODO
sub-headlines, and their keywords (ORG-KEYWORD-BY-COUNTS). One whose keyword changes has those above
it brought up to date after it, from a parse made then."
  (let ((text (org-parse-text parse)) (buffer (org-parse-buffer parse)) (edits '()))
    (flet ((write-cookies ()
             (when edits (org-apply-edits parse edits :point (org-parse-point parse)))))
      (dolist (headline headlines (write-cookies))
        (when (org-cookies-of headline text)
          (multiple-value-bind (total done) (org-counted-todos headline)
            (if (plusp total)
                (setf edits (append (org-cookie-edits headline text done total) edits))
                (setf (values total done) (org-cookie-counts headline)))
            (let ((keyword (org-keyword-by-counts parse headline total done))
                  ;; no edit is above the headline's line: it begins where it did
                  (octet (org-parse-octet parse (org-node-begin headline))))
              (when keyword
                (write-cookies)
                (return (org-headline-follows buffer octet keyword))))))))))

(defun org-summary-todo (buffer octet)
  "Bring the headline OCTET of BUFFER is under up to date with what it counts, its TODO sub-headlines or
else its checkboxes: its cookies, when it counts sub-headlines, and its keyword, made done, with
CLOSED:, or not, as all are done or not \(*ORG-TODO-FOLLOWS-CHECKBOXES*); then the headlines above
when that changed. Point kept where it is."
  (let* ((parse (org-parse-now buffer))
         (headline (org-current-headline (org-parse-tree parse) (org-parse-char parse octet))))
    (when headline (org-update-headlines parse (list headline)))))

(defun org-todo-changed (buffer &optional (octet (tuatara.buffer:buffer-point buffer)))
  "After the TODO keyword of the headline OCTET is in (point unless given)
changed in BUFFER: the headline above it brought up to date, its cookies and its
keyword, and where COOKIE_DATA says to count recursively, those above that one,
up to the one that says it."
  (let* ((parse (org-parse-now buffer))
         (headline (org-current-headline (org-parse-tree parse) (org-parse-char parse octet)))
         (parent (and headline (org-node-parent headline))))
    (when (and parent (eq (org-node-type parent) 'headline))
      (multiple-value-bind (words says) (org-cookie-data parent :inherit t)
        (let ((last (if (member "recursive" words :test #'string=) says parent)))
          (org-update-headlines parse (loop for node = parent then (org-node-parent node)
                                            while (and node (eq (org-node-type node) 'headline))
                                            collect node
                                            until (eq node last))))))))
