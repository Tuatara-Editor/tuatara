;;;; lisp/search/replace.lisp --- Applying replacements: all at once, or asking at each.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The two ways a replacement typed at the search prompt is carried out
;;;; (substitute.lisp): every match as one edit batch, or match by
;;;; match with y n ! . q. The replace commands (M-%, C-z r q, NORMAL state's
;;;; r q and r r, replace-regexp and the rest) open the search prompt set up for
;;;; replacing; what is typed there is carried out here.

(in-package #:tuatara.defaults)

(defun replaced-words (count &optional lines)
  "How a replacement says what it did: Replaced 43,501 occurrences, on 2 lines
when LINES is given, the numbers grouped in thousands."
  (format nil "Replaced ~:d occurrence~:p~@[ on ~:d line~:p~]" count lines))

(defun matches-on-lines-words (matches lines)
  "How a count of matches says what it found: 43,501 matches on 2 lines, the
numbers grouped in thousands."
  (format nil "~:d ~:*~[matches~;match~:;matches~] on ~:d line~:p" matches lines))

(defun replace-matches (buffer matches replacement-for)
  "Replace MATCHES, a list of (START END ...) in order, with what REPLACEMENT-FOR
(a function of the match) returns, as one edit batch. A match in folded text
is replaced too, its fold kept folded and what replaces it hidden with it
\(TUATARA.DISPLAY:HOLD-FOLDS). Returns the count."
  (let ((edits (map 'simple-vector
                    (lambda (m) (tuatara.text:make-edit (first m) (second m)
                                                        (let ((r (funcall replacement-for m)))
                                                          (and (plusp (length r)) (tuatara.text:string-octets r)))))
                    matches)))
    (when (plusp (length edits))
      (let ((held (tuatara.display:hold-folds buffer matches)))
        (unwind-protect (tuatara.buffer:buffer-edit buffer edits)
          (tuatara.display:release-folds buffer held))))
    (length edits)))

(define-condition stopped-halfway (tuatara.runtime:refusal) ()
  (:documentation "Signalled where an error ended a replacement that had replaced some of its matches, saying
how many stand, that the rest was left, and why (TELLING-WHAT-STANDS)."))

(defmacro telling-what-stands ((standing) &body body)
  "Run BODY, a step of a replacement that has replaced some of its matches;
when an error ends it, the words of STANDING, evaluated then, say what of the
replacement stands (3 replaced), and with them it is said that the rest was
left, and why (STOPPED-HALFWAY-WORDS), as an error in its place, a
STOPPED-HALFWAY. Without STANDING, for \\`C-g', and for an error that says so
already, it is left as it is."
  `(call-telling-what-stands (lambda () ,standing) (lambda () ,@body)))

(defun call-telling-what-stands (standing function)
  "TELLING-WHAT-STANDS's work: FUNCTION called, STANDING giving the words."
  (handling-errors-reported ("replacing the matches left")
      (funcall function)
    (error (condition)
      (let ((words (and (not (typep condition '(or quit stopped-halfway))) (funcall standing))))
        (if words
            (error 'stopped-halfway
                   :format-control "~a"
                   :format-arguments (list (stopped-halfway-words
                                            words (tuatara.runtime:failure-words condition :said t))))
            (error condition))))))

(defvar *asked-match* nil
  "While a replacement asks at a match, the match as (BUFFER START END).")
(pushnew '*asked-match* *question-variables*)

(defun asked-match-highlights (editor window rows)
  "Highlight function: the match a replacement asks at (*ASKED-MATCH*) in
:search-current, in the windows showing its buffer."
  (declare (ignore editor rows))
  (let ((asked *asked-match*))
    (when (and asked (eq (tuatara.display:window-buffer window) (first asked)))
      (list (list (second asked) (third asked) :search-current)))))

(defun query-replace-loop (buffer next-match replacement-for from-description to-description rest)
  "Walk the matches from point: NEXT-MATCH (a function of a byte offset and a
HALT, asked whether to give way) returns the next (START END ...) or NIL; it is
waited for however long it takes (LOOKED-FOR-WAITING), and \\`C-g' then ends
the walk, saying so; REPLACEMENT-FOR gives each match's replacement text. At
each match, lit in :search-current with point after it, ask \\`y' or \\`SPC'
\(replace), \\`n' or \\`DEL' (skip), \\`!' (replace all remaining as one
batch), \\`.' (replace and stop), \\`q' or \\`RET' (stop), the pattern and
replacement shortened on the question's line; \\`C-g' gives up as with any
question, what was replaced kept. REST gathers all the remaining matches for
\\`!', given the start of the match asked at and how many were replaced by
answering, as three values: the list, NIL or a reason it gave up (:STOPPED,
:OVER, or :BACKGROUND when it handed them to a job of their own, which reports
them with those answered) and a count. A match in folded text is asked at too:
its fold is opened first, so that it is seen, the other folds left as they are;
\\`!' replaces those still folded with their folds kept. An error on the way, a
pattern too deep for the text say, tells how many stand replaced
\(TELLING-WHAT-STANDS). What is said at the end says too when matches may have
been missed (CUT-SHORT-WORDS). Returns the number replaced."
  (let ((pos (point)) (replaced 0) (*asked-match* nil) (tuatara.syntax:*scan-cut-short* (list nil)))
    (add-highlight-function 'asked-match-highlights :current)
    (unwind-protect
        (flet ((past (m at)
                 ;; after an empty match (^, $) the next is looked for a character on, never met again,
                 ;; past the end after one there; after a match with text, from its end, where an empty
                 ;; match may follow
                 (cond ((/= (first m) (second m)) at)
                       ((>= at (tuatara.buffer:buffer-size buffer)) (1+ at))
                       (t (tuatara.buffer:buffer-forward-char buffer at 1)))))
          (telling-what-stands ((and (plusp replaced) (format nil "~:d replaced" replaced)))
            (loop
              (multiple-value-bind (m stopped)
                  (and (<= pos (tuatara.buffer:buffer-size buffer))
                       (looked-for-waiting (lambda (halt) (funcall next-match pos halt)) "Looking for the next match"))
                (when stopped
                  (message "Stopped looking for the next match: ~:d replaced" replaced)
                  (return-from query-replace-loop replaced))
                (unless m (return))
                (let ((folds (tuatara.display:folds-now buffer)))
                  (when (and folds (tuatara.display:folds-hiding folds (first m) (second m)))
                    (tuatara.display:unfold-region buffer (first m) (second m))))
                (goto (second m))
                (setf *asked-match* (list buffer (first m) (second m)))
                (let ((choice (read-key-choice (format nil "Query replacing ~a with ~a:"
                                                       (tuatara.display:shorten-string from-description 24 :one-line t)
                                                       (tuatara.display:shorten-string to-description 24 :one-line t))
                                               '(("y" . "replace this one") ("n" . "skip this one")
                                                 ("!" . "replace this one and all after it")
                                                 ("." . "replace this one and stop") ("q" . "stop"))
                                               :aliases '(("SPC" . "y") ("DEL" . "n") ("RET" . "q")))))
                  (setf *asked-match* nil)
                  (case (char choice 0)
                    (#\y
                     (let ((after (tuatara.buffer:buffer-replace buffer (first m) (second m)
                                                                 (funcall replacement-for m))))
                       (incf replaced) (goto after)
                       (setf pos (past m after))))
                    (#\n (setf pos (past m (second m))))
                    (#\!
                     (multiple-value-bind (remaining status count) (funcall rest (first m) replaced)
                       (when status
                         ;; :background, the rest gone to a job of their own, which says how it ends
                         (unless (eq status :background)
                           (message "~:[Stopped~;Too many to replace in memory~] after ~:d more; ~
~:d replaced, the rest unchanged"
                                    (eq status :over) (or count 0) replaced))
                         (return-from query-replace-loop replaced))
                       (incf replaced (replace-matches buffer remaining replacement-for))
                       (return)))
                    (#\.
                     (tuatara.buffer:buffer-replace buffer (first m) (second m) (funcall replacement-for m))
                     (incf replaced) (return))
                    (t (return))))))))
      (remove-highlight-function 'asked-match-highlights))
    (message "~a~a" (replaced-words replaced) (cut-short-words tuatara.syntax:*scan-cut-short*))
    replaced))
