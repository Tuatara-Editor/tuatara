;;;; lisp/search/search-edits.lisp --- A search kept right while the text it searches is edited.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; While a search's question is open its text may still change: a job ends, a
;;;; file followed grows, a program writes. The places the search keeps are
;;;; carried through each edit, and what a search in the background found in the
;;;; text before is taken in only where no edit can have changed it.

(in-package #:tuatara.defaults)

(defparameter *search-edit-margin* (* 8 1024 1024)
  "How many octets before an edit, and after one for a search going back, are
searched again once a search in the background is done, beside those its
pattern may look over (SEARCH-AFTER-EDITS): more than a scan takes at a time.")

(defun carried-range (range from to)
  "RANGE, (START . END) in the version FROM of a text, in its later version TO;
text put in at either edge is not in it."
  (let ((start (tuatara.text:map-forward (car range) from to :after)))
    (cons start (max start (tuatara.text:map-forward (cdr range) from to :before)))))

(defun search-work-from (work)
  "Where WORK, a search in the background or NIL for none, began, in the current
buffer's text as it is now, and which way it goes, as (FROM . FORWARD), or NIL."
  (when work
    (destructuring-bind (from forward version) (tuatara.runtime:background-work-key work)
      (cons (tuatara.text:map-forward from version (tuatara.buffer:buffer-version (current-buffer)) :before)
            forward))))

(defun range-edited-p (range changes margin)
  "True when one of CHANGES (TUATARA.TEXT:CHANGED-STRETCHES) takes from or puts
into RANGE, (START . END), touches it, or lies within MARGIN octets of it."
  (or (eq changes :whole)
      (loop for (start end) in changes
              thereis (and (<= start (+ (cdr range) margin)) (>= end (- (car range) margin))))))

(defun search-stands-p (state match)
  "True when STATE's pattern matches MATCH, (START . END), in the current buffer
as it is now: a match just there and as long. NIL too when telling takes longer
than a moment (WITHIN-SEARCH-BUDGET)."
  (let ((rope (tuatara.buffer:buffer-text (current-buffer))) (bound (nth-value 1 (search-bounds state))))
    (within-search-budget
     (lambda (halt)
       (multiple-value-bind (start end)
           (matcher-search rope (search-matcher state) (car match)
                           (min bound (max (cdr match) (tuatara.text:rope-next-boundary rope (car match))))
                           :bound bound :stop halt)
         (and (eql start (car match)) (eql end (cdr match))))))))

(defun search-go-on (state searched match then &optional past)
  "Search again for STATE's pattern after edits, from where they may have changed
what the last search found (SEARCH-AFTER-EDITS). That one began at SEARCHED,
\(FROM . FORWARD) in the version THEN of the current buffer's text, and found
MATCH, or NIL for none. PAST is true when it had failed past an empty match at
the very place it began, which is then not found again."
  (if (search-replacing-p state)
      (search-again state)
      (destructuring-bind (from . forward) searched
        (let ((again (search-after-edits state from forward then (car match) (cdr match)))
              (begun (car (search-state-searched state))))
          (when (and past again)
            (let ((next (tuatara.text:rope-next-boundary (tuatara.buffer:buffer-text (current-buffer)) again)))
              ;; nothing after it yet: the search still fails
              (setf again (and (> next again) next)
                    begun (or again begun))))
          (when (or again match)
            (search-toward state (or again begun) forward begun))))))

(defun search-keep-up (state)
  "Carry the places STATE keeps through the edits made to the current buffer
since it last did: where it began, the region and the scope it is limited to,
its match, and those of its earlier states. A match with an edit so near that
its pattern may have looked there (*REGEX-LONGEST-MATCH*, or for literal text
one that touches it) is tried again. It is kept while it is one, though one
before it may have come. When it is one no longer, or the search had failed, the
search goes on from where the text changed (SEARCH-GO-ON). Nothing for a search
that narrows a list. O(edits) with places to carry, else O(1)."
  (let* ((b (current-buffer)) (now (tuatara.buffer:buffer-version b)) (then (search-state-version state)))
    (when (and then (not (eq then now)) (null (search-state-filtering state)))
      (let ((changes (tuatara.text:changed-stretches then now))
            (match (search-state-match state)) (searched (search-state-searched state))
            (selected (getf (search-state-preset state) :selected)))
        (labels ((at (position) (tuatara.text:map-forward position then now :before))
                 (begun (place) (and place (cons (at (car place)) (cdr place))))
                 (near-p (match found-for)
                   ;; an edit where the pattern the match was found for may have looked
                   (range-edited-p match changes (if (second found-for) tuatara.syntax:*regex-longest-match* 0)))
                 (carried (match found-for)
                   (and match (not (near-p match found-for)) (carried-range match then now))))
          (when changes
            (setf (search-state-origin state) (at (search-state-origin state))
                  (search-state-region state) (and (search-state-region state)
                                                   (carried-range (search-state-region state) then now))
                  (search-state-stopped state) (begun (search-state-stopped state))
                  (search-state-searched state) (begun searched)
                  (search-state-history state)
                  (loop for (string regex direction match found-for failing wrapped stopped point searched)
                          in (search-state-history state)
                        for kept = (carried match found-for)
                        collect (list string regex direction kept found-for failing wrapped
                                      ;; what an edit may have changed is searched for again when gone back to
                                      (cond (stopped (begun stopped))
                                            ((or failing (and match (null kept))) (begun searched)))
                                      (at point) (begun searched)))))
          (when (and changes selected)
            (let ((preset (copy-list (search-state-preset state))))
              (setf (getf preset :selected)
                    (scope-at selected (loop for (position . bias) in (scope-positions selected)
                                             collect (tuatara.text:map-forward position then now bias)))
                    (search-state-preset state) preset)))
          (setf (search-state-version state) now)
          (when changes
            (let* ((found-for (search-state-found-for state)) (failing (search-state-failing state))
                   (near (and match (near-p match found-for)))
                   (moved (and match (carried-range match then now)))
                   ;; of the pattern as it is now, no key being typed on it, nor a search under way
                   (own (and (null (search-state-background state)) (not (search-problem state))
                             (equal found-for (search-key state)))))
              (setf (search-state-match state) (and (or (not near)
                                                        (and own (not failing)
                                                             (not (range-edited-p match changes 0))
                                                             (search-stands-p state moved)))
                                                    moved))
              (unless (or (null searched) (search-state-background state) (search-state-stopped state)
                          (search-problem state))
                (cond (failing (search-go-on state searched nil then
                                             (and match (= (car match) (cdr match))
                                                  (equal searched (cons (car match) t)))))
                      ((and match (null (search-state-match state)))
                       (search-go-on state searched match then)))))))))))

(defun search-after-edits (state from forward version start end)
  "What STATE's search from FROM, going FORWARD or back, in VERSION of the current
buffer's text found, START and END of a match or NIL, comes to in the text as it
is now, as three values. When no edit since can have changed it, NIL and where
the match starts and ends now, or NIL and NIL for none. Else where to search
from again: no match is before there, on the way the search goes. So a file
that grows while it is searched is not searched afresh each time. O(edits)."
  (let* ((now (tuatara.buffer:buffer-version (current-buffer)))
         (changes (if (eq version now) '() (tuatara.text:changed-stretches version now)))
         (matcher (search-matcher state))
         (margin (+ *search-edit-margin*
                    (if (eq (matcher-kind matcher) :literal) 0 (tuatara.syntax:regex-reach (matcher-scanner matcher)))))
         ;; the first edit on the way that the pattern may have looked at
         (edit (cond ((eq changes :whole) :whole)
                     (forward (find-if (lambda (change) (>= (second change) (- from margin))) changes))
                     (t (find-if (lambda (change) (<= (first change) (+ from margin))) changes :from-end t)))))
    (flet ((at (position bias) (tuatara.text:map-forward position version now bias))
           (boundary (position) (tuatara.text:rope-char-start (tuatara.buffer:buffer-text (current-buffer)) position)))
      (cond ((or (null edit)
                 (and start (not (eq edit :whole))
                      (if forward (< (+ end margin) (first edit)) (> (- start margin) (second edit)))))
             (values nil (and start (at start :after)) (and start (at end :before))))
            ((eq edit :whole) (at from :before))
            (forward (boundary (at (max from (min (- (first edit) margin) (or start most-positive-fixnum))) :before)))
            (t (let ((past (max (+ (second edit) margin) (or end 0))))
                 (if (< past from)
                     (min (at from :before) (boundary (at past :after)))
                     (at from :before))))))))
