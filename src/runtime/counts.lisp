;;;; src/runtime/counts.lisp --- Where the line and column numbers a person sees start.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Inside, lines and columns count from 0, as Lisp does. Every number a
;;;; person reads or types as a line or a column goes through one pair:
;;;; USER-COUNT-NUMBER turns an index into the number shown, and
;;;; USER-COUNT-INDEX turns a number typed back into an index. Each count
;;;; starts where the person set it, at 0 or at 1. Numbers another program
;;;; writes (a compiler's error, grep -n) are read in that program's own
;;;; count and only shown through the pair.

(in-package #:tuatara.runtime)

(define-setting *line-number-start* 1
  "What the first line of a buffer is called wherever a line number is shown
or typed: the mode line's L, the line numbers beside the text, \\[goto-line],
a +LINE before a file on the command line, the lines in help, lists and
messages. Numbers another program writes, a compiler's errors or grep's, are
read as that program counts and shown as this says.
- 1: the first line is line 1 (the standard).
- 0: the first line is line 0."
  :values (member 0 1))

(define-setting *column-number-start* 1
  "What the first column of a line is called wherever a column number is
shown or typed: the mode line's C, the column of a +LINE:COLUMN on the command
line, the columns in help, lists and messages, a CSV file's columns ($1 or $0
the first) in the mode line and in questions. Numbers another program writes
are read as that program counts and shown as this says.
- 1: the first column is column 1 (the standard).
- 0: the first column is column 0."
  :values (member 0 1))

(define-setting *line-col-count-dwim* t
  "What a line or column number below the first is taken as when it comes
from a command or a package that counts from 0 while *LINE-NUMBER-START* or
*COLUMN-NUMBER-START* is 1 (a CSV package's $0, its first column). Numbers
from the first up are always read as the settings count.
- t: it is read as that command counts: $0 is the first column (the standard).
- nil: it is refused, with a message saying why; it is never taken as
  anything else."
  :values boolean)

(declaim (inline count-start))
(defun count-start (kind)
  "Where the count KIND, :line or :column, starts as a person sees it, 0 or 1
\(*LINE-NUMBER-START*, *COLUMN-NUMBER-START*); 1 for any value but 0.
Complexity: O(1)."
  (if (eql 0 (ecase kind (:line *line-number-start*) (:column *column-number-start*))) 0 1))

(declaim (inline user-count-number))
(defun user-count-number (index kind)
  "The number a person sees for INDEX, a line or a column counted from 0 as
Lisp counts, KIND saying which (:line or :column): INDEX itself when its count
starts at 0, else one more (*LINE-NUMBER-START*, *COLUMN-NUMBER-START*). A
package counts lines and columns from 0 and shows each through this.
Complexity: O(1)."
  (+ index (count-start kind)))

(defun user-count-index (number kind &key (from (count-start kind)) below)
  "The index from 0, as Lisp counts, of NUMBER, a line or a column number a
person typed or a command gave, KIND saying which (:line or :column). NUMBER
is read as the person's count (*LINE-NUMBER-START*, *COLUMN-NUMBER-START*).
FROM is where the count of the command or program NUMBER comes from starts,
the person's by default: a number below the person's first that is one in
FROM's count (0, while lines or columns start at 1) is read in FROM's count
when *LINE-COL-COUNT-DWIM* is true, else refused saying why. Refused too for
a number below both firsts and, with BELOW, for an index of BELOW or more,
BELOW being how many lines or columns there are. A package reads every line
or column number through this. Complexity: O(1)."
  (let ((start (count-start kind))
        (noun (string-downcase (symbol-name kind))))
    (cond ((not (integerp number)) (refuse "Not a ~a number: ~a" noun number))
          ((>= number start)
           (let ((index (- number start)))
             (when (and below (>= index below))
               (refuse "No ~a ~:d: the last is ~:d" noun number (user-count-number (max 0 (1- below)) kind)))
             index))
          ((and (<= from number) *line-col-count-dwim*) (user-count-index (+ start (- number from)) kind :below below))
          ((<= from number)
           (refuse "~@(~a~) ~:d counts from ~d, as the command does; ~as here count from ~d (*~a-number-start*), ~
                    and *line-col-count-dwim* is nil, so it is not read as ~a ~:d"
                   noun number from noun start noun noun (+ start (- number from))))
          (t (refuse "No ~a ~:d: ~as count from ~d (*~a-number-start*)" noun number noun start noun)))))
