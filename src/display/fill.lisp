;;;; src/display/fill.lisp --- Words filled into lines, and docstrings cut into paragraphs.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.display)

(defun join-space-runs (parts)
  "PARTS, a text split at single spaces, as words that give it back when joined by
single spaces: each empty part adds a space to the front of the word after it, or
to the end of the last word. NIL for an empty text. Complexity: O(n), n the
characters of PARTS."
  (let ((words '()) (spaces 0))
    (dolist (part parts)
      (if (string= part "")
          (incf spaces)
          (progn (push (concatenate 'string (make-string spaces :initial-element #\Space) part) words)
                 (setf spaces 0))))
    (cond ((zerop spaces) (nreverse words))
          (words (setf (first words) (concatenate 'string (first words) (make-string spaces :initial-element #\Space)))
                 (nreverse words))
          ((> spaces 1) (list (make-string (1- spaces) :initial-element #\Space))))))

(defun fill-words (words column &key (start 0) (indent 0) (width #'char-columns) cut keep-spaces)
  "WORDS, a list of strings, filled into lines that reach no further than COLUMN
columns, a space between each two words of a line, WIDTH giving each
character's columns (CHAR-COLUMNS unless given; STRING-COLUMNS): the first
line follows START columns already taken, each later one is set in by INDENT
\(not part of the lines returned). An empty word is left out, unless
KEEP-SPACES is true: then WORDS are a text split at single spaces (for example
by UIOP:SPLIT-STRING), and each empty word stands for one more space of a run,
kept at the front of the word after it (at the end of the last word for a run
ending the text), so that the lines joined by single spaces give the text
back, as text quoted from a file must be shown. A word too long for a line of
its own (for the first line, what START leaves of it) has one to itself, or
with CUT is cut into pieces that fit, never inside a grapheme cluster: the
first to the room START leaves, or to the later lines' room where it leaves
none, each later one to what INDENT leaves; a word is not cut where INDENT
leaves no room, and stands whole on a line of its own; a character wider
than the columns left still takes a piece of its own, which then reaches past
COLUMN. Returns the lines, NIL for no words. Nothing in the words is looked up
or changed, but for where CUT cuts them: a text from a file is filled as it
is. Complexity: O(n), n the characters of WORDS."
  (let ((lines '()) (line '()) (used start)
        (words (if keep-spaces (join-space-runs words) words)))
    (flet ((end-line ()
             (when line
               (push (format nil "~{~a~^ ~}" (reverse line)) lines)
               (setf line '()))))
      (dolist (word words)
        (when (plusp (length word))
          (let ((wide (string-columns word :width width)))
            (when cut
              (let ((from 0))
                ;; a first line START leaves no room on is cut as the later lines are; where INDENT leaves
                ;; them none, the word stands whole
                (loop for room = (let ((room (- column (if (or line lines) indent start))))
                                   (if (plusp room) room (- column indent)))
                      while (and (plusp room) (> wide room))
                      do (let* ((piece (max 1 (chars-in-columns word room :start from :width width)))
                                (to (+ from piece)))
                           (end-line)
                           (push (subseq word from to) lines)
                           (decf wide (string-columns word :start from :end to :width width))
                           (setf from to)))
                (when (plusp from)
                  (setf word (subseq word from)))))
            ;; nothing is left of a word whose last piece was cut off
            (cond ((zerop (length word)))
                  ((null line) (push word line) (setf used (+ (if lines indent start) wide)))
                  ((<= (+ used 1 wide) column) (push word line) (incf used (1+ wide)))
                  (t (end-line) (push word line) (setf used (+ indent wide)))))))
      (end-line))
    (nreverse lines)))

(defun list-item-head (line)
  "The length of what begins LINE as an item of a list, - or * or a number and
a full stop, with the blanks after it; NIL when LINE begins no item."
  (let* ((n (length line))
         (after (cond ((zerop n) nil)
                      ((find (char line 0) "-*") 1)
                      (t (let ((digits (or (position-if-not #'digit-char-p line) n)))
                           (and (plusp digits) (< digits n) (char= (char line digits) #\.) (1+ digits))))))
         (words (and after (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))) line
                                            :start after))))
    (and after (> (or words n) after) (or words n))))

(defun docstring-paragraphs (doc)
  "DOC, a docstring, cut into its parts in order, for its text to be filled
and the rest kept as written. The parts are (:BLANK) for a blank line,
\(:AS-IS LINE) for a line set in (a table, an example; under an item of a list,
set in further than its words), and (:FILLED HEAD INDENT WORDS LINES) for
lines whose words are filled. HEAD is what begins them (an item's - or * or
number and full stop with the blanks after it, else \"\"). INDENT is the
columns the lines after the first are set in by. WORDS is their words, a list,
and LINES the lines they were written in. An item's lines go on until a blank
line or the next item. Any other lines run on into one paragraph."
  (let ((parts '()) (head nil) (indent 0) (words '()) (lines '()))
    (flet ((flush ()
             (when head
               (push (list :filled head indent (reverse words) (reverse lines)) parts))
             (setf head nil words '() lines '()))
           (add (line from)
             (setf words (revappend (tuatara.text:split-words (subseq line from)) words))
             (push line lines)))
      (dolist (line (uiop:split-string doc :separator '(#\Newline)))
        (let ((item (list-item-head line)))
          (cond ((tuatara.text:blank-text-p line)
                 (flush) (push (list :blank) parts))
                (item (flush)
                      (setf head (subseq line 0 item) indent item)
                      (add line item))
                ((and head (plusp indent) (<= (or (position #\Space line :test-not #'char=) 0) indent))
                 (add line 0))
                ((char= (char line 0) #\Space)
                 (flush) (push (list :as-is line) parts))
                (t (unless head (setf head "" indent 0))
                   (add line 0)))))
      (flush))
    (nreverse parts)))
