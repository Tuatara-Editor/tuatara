;;;; lisp/search/incremental.lisp --- Incremental search, regex by default, with match highlighting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-s and C-r search as you type for a regular expression, the pattern
;;;; typed in the minibuffer; M-r switches to literal text and back. The
;;;; prompt says what runs, as in "Regex search forward: ". Everything typed
;;;; is the pattern, and a region active as the search begins limits it to
;;;; itself. M-%, C-z r q and NORMAL state's r q and r r open this same prompt
;;;; set up for replacing: typed there as pattern/replacement/flags, it
;;;; replaces on RET (substitute.lisp), the matches it will replace being the
;;;; ones highlighted. On a file of many gigabytes a search runs in parallel
;;;; and gives way as soon as another key is typed.

(in-package #:tuatara.defaults)

(defvar *search-keymap* (make-keymap :name "search")
  "The keys of an incremental search, before the minibuffer's: every other
key edits the text typed as in any question there.")

(define-record (search-state (:constructor make-search-state (origin direction regex &optional region preset filtering))
                            (:copier nil))
  "State of an incremental search. STRING is what has been typed so far.
DIRECTION is true when forward. REGEX is true when the pattern is a regular
expression rather than literal text. ORIGIN is where point was when it started.
REGION is the active region then as (START . END), or NIL. PRESET, for a prompt
opened for replacing (\\[query-replace]), is a plist whose :FLAGS apply as
though typed. Its :SELECTED-SCOPE, true for \\[replace-regexp], takes the scope
from what is selected, as \\<normal>\\[split-selection] does, flags refused.
PRESET is NIL otherwise. MATCH is the current (START . END) or NIL. FAILING is
true when the last search found nothing. WRAPPED is true after continuing from
the other end. STOPPED is (FROM . FORWARD) of a search the next key cut short,
where it began and whether it went forward, or NIL. BACKGROUND, while a search
goes on on a thread of its own, is that work (TUATARA.RUNTIME:BACKGROUND-WORK),
its key (FROM FORWARD VERSION), VERSION the text it searches. EXIT-WHEN-FOUND is
true when the search is to end once that thread has found its match. SLOW is
true when the pattern was found so slow on this text that one line held the
search up. The search then goes on in the background and lights no other
matches. HISTORY is the earlier states, newest first, gone back to as what was
typed is taken back. FILTERING is, for a search that narrows a list
\(SEARCH-FILTER-REGEX), that list. For the matches of a list's filters lit
elsewhere (LIGHT-SEARCH-FILTERS), it is the buffer they are lit in, its string
then all pattern, a slash in it standing for itself. COUNT is how many matches
there are and which the current one is, a SEARCH-COUNT. COUNTING, while they are
counted on a thread of its own, is that work (TUATARA.RUNTIME:BACKGROUND-WORK).
COUNT-WORDS is what the prompt last said of the count. TALLY is, for a
replacement, its count of the matches it replaces (a PATTERN-COUNT). FOUND-FOR
is what MATCH was found for (SEARCH-KEY). SEARCHED is (FROM . FORWARD) of the
last search made, where it began and which way it went. VERSION is the version
of the buffer's text that ORIGIN, REGION, MATCH, STOPPED, SEARCHED and HISTORY
are places in, which edits made meanwhile are carried through (SEARCH-KEEP-UP).
THOROUGH is true when every match of up to a megabyte is found whole, as
TUATARA.SYNTAX:*REGEX-THOROUGH* said when the search began: so it goes on once
its prompt has closed. The last slots are caches of the parsed string and its
compiled pattern."
  (string "" :type string :documentation "The search string typed so far.")
  (direction t :documentation "True when searching forward.")
  (regex t :documentation "True when the pattern is a regular expression, NIL for literal text.")
  (origin 0 :type fixnum :documentation "Point when the search started.")
  (region nil :documentation "The region active when the search started, as (START . END), or NIL.")
  (preset nil :documentation "For a prompt opened for replacing, a plist with the :FLAGS that apply; else NIL.")
  (match nil :documentation "The current match as (START . END), or NIL.")
  (failing nil :documentation "True when the last search found nothing: T, or what to say, as MESSAGE takes it, in
place of that there is no match, as whether there is one was not found out.")
  (wrapped nil :documentation "True once the search continued from the other end.")
  (stopped nil :documentation "Where a search that gave way to the next key began and which way it went, as
\(FROM . FORWARD), or NIL.")
  (background nil :documentation "While the search goes on in the background, the work searching; else NIL.")
  (steps 0 :documentation "How many more matches on to go once the search under way has ended,
\\<search>\\[search-repeat-forward] typed again before it had.")
  (exit-when-found nil :documentation "True when the search ends once its search in the background is done.")
  (slow nil
        :documentation "True when the pattern was found too slow on this text to search for on the editor's thread.")
  (history '() :documentation "Earlier states, gone back to as what was typed is taken back.")
  (filtering nil :documentation "For a search that narrows a list, that list (or where its filters are lit); else NIL.")
  (count nil :documentation "The matches counted, a SEARCH-COUNT, or NIL.")
  (counting nil :documentation "While the matches are counted in the background, the work counting; else NIL.")
  (count-words nil :documentation "What the prompt last said of the count, kept while the matches are counted again.")
  (tally nil :documentation "For a replacement, its count of the matches it replaces (a PATTERN-COUNT), or NIL.")
  (found-for nil :documentation "What the current match was found for (SEARCH-KEY), or NIL.")
  (searched nil
            :documentation "Where the last search made began and whether it went forward, (FROM . FORWARD), or NIL.")
  (version nil :documentation "The version of the buffer's text the search's places are in (SEARCH-KEEP-UP), or NIL.")
  (thorough tuatara.syntax:*regex-thorough*
            :read-only t :documentation "True when long matches are found whole, as the search began.")
  (parsed nil :documentation "Cache: (KEY . SEARCH-LINE) for the string last parsed.")
  (compiled nil :documentation "Cache: the patterns last compiled, the newest first, at most two, each
\(KEY . (MATCHER PROBLEM))."))

(setf (documentation 'make-search-state 'function)
      "Return a fresh search state starting at ORIGIN; DIRECTION true means forward, REGEX true a regular
expression; REGION the active region or NIL.")

(defvar *search* nil "The active incremental search, or NIL.")
(defvar *search-foreground-seconds* 1/100
  "Seconds a search runs on the editor's thread before it goes on in the
background, the editor answering keys and drawing meanwhile. While recorded
keys are played a search runs on the editor's thread until it ends or
\\`C-g' is typed.")

(define-setting *typing-pause* 1/2
  "The seconds without a key typed before work over a text too large to go
through at each key starts.
It applies while a pattern is typed: the count of a search's matches
\(\\[regex-search-forward]) and a filter being typed (\\[search-filter-regex]),
its lines in the window shown at once. Typing so stays quick on a text of
gigabytes, the count and the rest coming a moment after the last key; on a
smaller text they come as each key is typed. How large is too large the
editor finds out from the counts it made (COUNT-TIMED). A buffer's changes
are sent to its language servers that long after typing in it stops, and what
they find brought up to date then.
- a time: seconds, or words such as \"500ms\" or \"2s\"; 1/2 as standard."
  :values (seconds 0 *))

(defvar *count-at-once-seconds* 1/100
  "The longest a count of a pattern's matches may be expected to take and still
be made as each key of the pattern is typed; a count expected to take longer
waits for typing to pause (*TYPING-PAUSE*).")

(defvar *count-at-once-least* (* 1024 1024)
  "The octets of text always counted as each key of a pattern is typed, however
the counts before went; their counts are not timed (COUNT-TIMED), the cost of
starting one, and of the machine's other work, weighing too much in them.")

(sb-ext:defglobal **count-rate** (* 64 1024 1024 100)
  "The octets a second counts of a pattern's matches are expected to go through,
as the counts made so far went (COUNT-TIMED); before any, the rate that has a
text of 64 MB counted at each key.")

(defun count-timed (octets cancel function)
  "Call FUNCTION, a count of a pattern's matches over OCTETS of text, and return
what it returns, noting how fast it went for the counts after it. A count slower
than *COUNT-AT-ONCE-SECONDS* gives the rate, and a quicker one only raises it.
One stopped (CANCEL, a cell, turned true) after that long lowers it to the rate
that would have finished by then. A count of no more than *COUNT-AT-ONCE-LEAST*
octets is not timed. Nor is one that did not go through its text: FUNCTION
returning NIL or (:ERROR ...), or leaving otherwise, not stopped."
  (let ((start (get-internal-real-time)) (result nil) (whole nil))
    (unwind-protect (progn (setf result (funcall function)
                                 whole (not (or (null result) (and (consp result) (eq (car result) :error)))))
                           result)
      (let ((seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (when (and (> octets *count-at-once-least*) (plusp seconds))
          (let ((rate (floor octets seconds)) (slow (> seconds *count-at-once-seconds*)))
            (cond ((car cancel) (when slow (setf **count-rate** (min rate **count-rate**))))
                  ((not whole))
                  (slow (setf **count-rate** rate))
                  (t (setf **count-rate** (max rate **count-rate**))))))))))

(defun typing-pause-left (octets)
  "Seconds still to wait, since the text of a pattern's question last changed,
before work over OCTETS of text starts (*TYPING-PAUSE*); NIL once that is
over, or at once for a text counted within *COUNT-AT-ONCE-SECONDS* at the
rate counts went so far (COUNT-TIMED), or of no more than
*COUNT-AT-ONCE-LEAST* octets."
  (let ((left (- (* *typing-pause* internal-time-units-per-second) (- (get-internal-real-time) *last-typed*))))
    (and (> octets (max *count-at-once-least* (* **count-rate** *count-at-once-seconds*)))
         (plusp left)
         (/ left internal-time-units-per-second))))

(defun count-figures (total short)
  "TOTAL, how many a pattern matches, as a question shows it before its prompt:
\"12\", or \"12…\" when SHORT is true, there being a match longer than was
looked for perhaps (TUATARA.SYNTAX:*SCAN-CUT-SHORT*)."
  (format nil "~d~:[~;…~]" total short))

(define-record (pattern-count (:constructor make-pattern-count ()) (:copier nil))
  "How many matches a pattern being typed has, counted in the background: KEY,
what was counted for, and TOTAL, how many, SHORT true when a match longer than
looked for may be missing; JOB, while counting, its
TUATARA.RUNTIME:BACKGROUND-WORK; WORDS, what was shown last; FILTER, the
pattern last typed, what it was typed as and its filter, (TEXT REGEX FILTER),
made once (STRETCH-PATTERN-COUNT)."
  (key nil :documentation "What a PATTERN-COUNT counted for, or NIL.")
  (total nil :documentation "How many matches a PATTERN-COUNT found for its KEY; NIL before any, or when it failed.")
  (short nil :documentation "True when a PATTERN-COUNT's total may miss a match longer than looked for.")
  (job nil :documentation "While a PATTERN-COUNT counts, the work counting (its key what is counted); else NIL.")
  (words nil :documentation "What a PATTERN-COUNT showed last, kept while it counts again.")
  (filter nil :documentation "The pattern a PATTERN-COUNT last counted, as (TEXT REGEX FILTER)."))

(setf (documentation 'make-pattern-count 'function) "Return a PATTERN-COUNT that has counted nothing yet.")

(defun pattern-count-update (counter key octets count)
  "Keep COUNTER's count for KEY up to date while a pattern is typed. KEY says
what is counted (the pattern, the text, the scope), NIL for nothing. COUNT, a
function of a function telling it to stop, is run on a thread of its own over
OCTETS of text, and returns how many (NIL when stopped). Over a large text it
starts once typing pauses (TYPING-PAUSE-LEFT). Two values come back, as a
question's UPDATE takes them. The first is true while it counts, or the seconds
still to wait. The second is what to show before the prompt: such as \"12\", or
\"12…\" when a longer match may be missing (COUNT-FIGURES), what it showed last
until the new count comes, or \"\" before any or with nothing to count. A count
that fails is said so once, shows \"\", and is not tried again for the same
KEY."
  (let* ((job (pattern-count-job counter))
         (result (tuatara.runtime:background-work-value job)))
    (when result
      (setf (pattern-count-job counter) nil)
      (let ((failed (eq (first result) :error)))
        (when failed (message "The matches could not be counted: ~a" (second result)))
        (when (or failed (integerp (first result)))
          (setf (pattern-count-key counter) (tuatara.runtime:background-work-key job)
                (pattern-count-total counter) (if failed nil (first result))
                (pattern-count-short counter) (and (not failed) (second result)))))))
  (flet ((shown () (or (pattern-count-words counter) "")))
    (cond ((null key) (tuatara.runtime:stop-background-work (pattern-count-job counter)) (values nil ""))
          ((equal key (pattern-count-key counter))
           (tuatara.runtime:stop-background-work (pattern-count-job counter))
           (values nil (setf (pattern-count-words counter)
                             (if (pattern-count-total counter)
                                 (count-figures (pattern-count-total counter) (pattern-count-short counter))
                                 ""))))
          ((and (pattern-count-job counter)
                (equal key (tuatara.runtime:background-work-key (pattern-count-job counter))))
           (values t (shown)))
          ((typing-pause-left octets)
           (tuatara.runtime:stop-background-work (pattern-count-job counter))
           (values (typing-pause-left octets) (shown)))
          (t (tuatara.runtime:stop-background-work (pattern-count-job counter))
             (setf (pattern-count-job counter)
                   (tuatara.runtime:start-background-work
                    key
                    (lambda (cancel)
                      (let ((tuatara.syntax:*scan-cut-short* (list nil)) (tuatara.syntax:*looks-bounded* t))
                        (list (count-timed octets cancel (lambda () (funcall count (lambda () (car cancel)))))
                              (car tuatara.syntax:*scan-cut-short*))))
                    "tuatara pattern count" (editor-job-waker)))
             (values t (shown))))))

(defun count-in-stretches (rope matcher stretches &key stop)
  "How many matches of MATCHER ROPE has in STRETCHES, (START . END) each
\(COUNT-LINE-MATCHES); NIL once STOP answers true."
  (loop for (start . end) in stretches
        sum (multiple-value-bind (count status) (count-line-matches rope matcher start end :stop stop)
              (if status (return nil) count))))

(defun stretch-pattern-count (counter buffer stretches text regex &key every ends)
  "STRETCH-COUNT of TEXT in STRETCHES of BUFFER as it is typed at a question,
kept up to date by COUNTER as PATTERN-COUNT-UPDATE counts: its two values,
for READ-PATTERN's COUNT. REGEX tells whether TEXT is a regular expression.
Nothing is counted for a pattern that cannot be used; a pattern is
compiled once, however often it is asked about."
  (let ((filter (let ((last (pattern-count-filter counter)))
                  (if (and last (string= (first last) text) (eq (second last) regex))
                      (third last)
                      (third (setf (pattern-count-filter counter)
                                   (list text regex (and (plusp (length text))
                                                         (make-search-filter text :regex regex)))))))))
    (pattern-count-update counter (and filter (list text regex every stretches
                                                    (tuatara.buffer:buffer-text buffer)))
                          (tuatara.text:ranges-octets stretches)
                          (lambda (stop) (stretch-count buffer stretches filter :every every :ends ends :stop stop)))))

(defvar *search-in-loop* nil
  "True while the search's question reads keys, which takes in what a search
in the background finds; a search outside it (the next match after it ended)
is finished at once.")
(pushnew '*search-in-loop* *question-variables*)

(defvar *search-notice-delay* 1/10
  "Seconds a search runs before [searching] is added to its prompt;
shorter searches finish without it, so typing does not flicker.")
(defvar *search-echo* nil
  "The text a search last put in the echo area, outside its question (going
on through the matches after it, replacing), so that what comes after clears
it but keeps a message such as a count of replacements.")
(defvar *search-finished* nil
  "The last search ended with \\<search>\\[search-exit] at a match, a SEARCH-STATE:
right after it, \\[regex-search-forward] and \\[regex-search-backward] go through its
matches (SEARCH-NEXT-MATCH).")

(defvar *search-repeat-map* nil
  "The keys that go on through the matches of a search just ended with
\\<search>\\[search-exit], \\[search-repeat-forward] and \\[search-repeat-backward], while no other key is pressed.")

(defun search-line-of (state)
  "STATE's string as a SEARCH-LINE, cached: all pattern for a search or a
filter, read as pattern/replacement (PARSE-SEARCH-LINE) for a prompt opened
for replacing."
  (let ((key (list (search-state-string state) (search-state-regex state) *last-search*))
        (cache (search-state-parsed state)))
    (if (and cache (equal (car cache) key))
        (cdr cache)
        (cdr (setf (search-state-parsed state)
                   (cons key (let ((string (search-state-string state)) (regex (search-state-regex state)))
                               (if (search-state-preset state)
                                   (parse-search-line string regex)
                                   (make-search-line :pattern string)))))))))

(defconstant +search-light-reach+ (* 64 1024)
  "The most octets past the rows in sight that a look for the matches lit in a
frame may read (SEARCH-MATCHER with LIGHT, MATCHES-IN-VIEW): some milliseconds.")

(defun search-thorough-p (state)
  "True when STATE's matches are found as thoroughly as those replaced
\(TUATARA.SYNTAX:*REGEX-THOROUGH*): as its search began, once a replacement is
typed after its pattern, or when it narrows a list or a file of records."
  (and (or (search-state-thorough state) (search-state-filtering state)
           (search-line-replacement (search-line-of state)))
       t))

(defun search-matcher (state &key light)
  "How to find STATE's pattern, as SEARCH-LINE-MATCHER returns it (a MATCHER,
or NIL and why the pattern does not compile), compiled once per pattern and
reach: once a replacement is typed after it, the matches counted are found as
thoroughly as those replaced. With LIGHT, the matcher for the matches lit in
a frame and the replacements shown beside them: the thorough one where it
reads no more than +SEARCH-LIGHT-REACH+ past the rows
\(TUATARA.SYNTAX:REGEX-REACH), else the quicker one, which differs only for
a match running more than some 4 KB past the rows' stretch."
  (let* ((line (search-line-of state))
         (thorough (search-thorough-p state)))
    (flet ((compiled (thorough)
             ;; the last two kept: lighting and counting each ask for theirs every frame
             (let* ((key (list (search-line-pattern line)
                               (search-state-regex state)
                               (search-line-fold line (search-state-regex state))
                               thorough))
                    (kept (search-state-compiled state))
                    (found (assoc key kept :test #'equal)))
               (cdr (or found
                        (first (setf (search-state-compiled state)
                                     (list (cons key (multiple-value-list
                                                      (search-line-matcher line (search-state-regex state) nil
                                                                           thorough)))
                                           (first kept)))))))))
      (let ((made (compiled thorough)))
        (values-list
         (if (and light thorough (first made) (eq (matcher-kind (first made)) :regex)
                  (> (tuatara.syntax:regex-reach (matcher-scanner (first made))) +search-light-reach+))
             (compiled nil)
             made))))))

(defun search-problem (state)
  "Why STATE's string cannot be searched for or carried out yet, or NIL."
  (let ((line (search-line-of state)))
    (or (search-line-problem line)
        (and (getf (search-state-preset state) :selected-scope)
             (plusp (length (search-line-flags line)))
             "no flags here: \\/ for a slash")
        (and (plusp (length (search-line-pattern line)))
             (multiple-value-bind (matcher problem) (search-matcher state)
               (and (null matcher) problem))))))

(defun search-region (state)
  "The region active as STATE began, as (START . END), when it holds some text;
NIL when there was none or it was empty, as right after the mark is set."
  (let ((region (search-state-region state)))
    (and region (< (car region) (cdr region)) region)))

(defun search-replacing-p (state)
  "True when STATE replaces rather than searches: its prompt was opened for
replacing (\\[replace-regexp], \\[query-replace-regexp], \\[query-replace])."
  (and (search-state-preset state) t))

(defun search-flags (state)
  "The flags in force for STATE: those typed after the second / and those of the
command that opened the prompt."
  (concatenate 'string (search-line-flags (search-line-of state)) (or (getf (search-state-preset state) :flags) "")))

(defun search-scope (state)
  "Values: where the text a replacement applies to starts and ends, words for
it, when it is made of several stretches, those, (START . END) in order, and
when it is a large rectangle, its BLOCK-SCOPE, the rows then the lines between
the start and the end.
For \\[replace-regexp] and \\[query-replace-regexp] (:SELECTED-SCOPE) what was
selected as the prompt opened, as \\<normal>\\[split-selection] takes it
\(SELECTED-RANGES: the cursors, a block, banked lines, the selection), else the
line at point, its newline included, and from where the search began on when it
asks at each match. For the others the region when one was active as the search
began, else the whole buffer. Of a narrowed buffer the whole buffer is the part
shown, and nothing reaches past it."
  (let* ((b (current-buffer))
         (whole (if (tuatara.buffer:buffer-narrowed-p b) "in the part shown" "in the buffer"))
         (region (search-region state))
         (preset (search-state-preset state)))
    (flet ((line-scope (from-origin)
             ;; the line the search began on, or the rest of it from there
             (let ((origin (search-place b (search-state-origin state))))
               (multiple-value-bind (start end) (line-with-its-end b origin)
                 (values (if from-origin origin start) end "on this line")))))
      (multiple-value-bind (low high) (tuatara.buffer:buffer-bounds b)
        (cond ((getf preset :selected-scope)
               (let ((selected (getf preset :selected)))
                 (cond ((block-scope-p selected)
                        (destructuring-bind (top high) (mapcar #'car (scope-positions selected))
                          (values (search-place b top) (search-place b high)
                                  (format nil "in ~a" (getf preset :selected-words)) nil selected)))
                       (selected
                        (values (search-place b (car (first selected))) (search-place b (cdr (car (last selected))))
                                (format nil "in ~a" (getf preset :selected-words))
                                (and (rest selected) selected)))
                       (t (line-scope (asking-flags-p (search-flags state)))))))
              (region (values (search-place b (car region)) (search-place b (cdr region)) "in the region"))
              (t (values low high whole)))))))

(defun line-with-its-end (buffer position)
  "Two values: where the line of BUFFER holding POSITION starts, and where it
ends with its line end, the newline included, both within the part shown
\(SEARCH-PLACE). The scope of a replacement and of
\\<normal>\\[split-selection] with nothing selected, so that \\n in a pattern
reaches the line's end."
  (let ((rope (tuatara.buffer:buffer-text buffer)))
    (values (search-place buffer (tuatara.text:rope-line-start rope position))
            (search-place buffer (1+ (tuatara.text:rope-line-end rope position))))))

(defun search-place (buffer position)
  "POSITION, a place a search kept, within BUFFER's text as it is now: no
further than its end, and within the part shown when it is narrowed."
  (tuatara.buffer:within-narrowing buffer (min position (tuatara.buffer:buffer-size buffer))))

(defun search-bounds (state &optional (buffer (current-buffer)))
  "Values: the start and end of the text STATE searches in BUFFER, the current
one unless given, and words for them when they are not the whole buffer, namely the
scope of a replacement; for a search, the region active as it began; of a
narrowed buffer, within the part shown."
  (let ((region (search-region state)))
    (cond ((search-replacing-p state) (search-scope state))
          (region (values (search-place buffer (car region)) (search-place buffer (cdr region)) "in the region"))
          (t (multiple-value-call #'values (tuatara.buffer:buffer-bounds buffer) nil)))))

(defun search-pieces (state)
  "The stretches, (START . END) in order, that STATE's replacement is limited
to when it is made of several (SEARCH-SCOPE); NIL for one. Complexity: O(1)."
  (let* ((preset (search-state-preset state))
         (selected (getf preset :selected)))
    (and (getf preset :selected-scope) (consp selected) (rest selected) selected)))

(defun search-block (state)
  "The large rectangle STATE's replacement is limited to, a BLOCK-SCOPE, or NIL:
one selected as the prompt opened. Its rows are read only as the replacement
comes to them: nothing in it is counted, lit or gone to while the pattern is
typed."
  (let ((selected (getf (search-state-preset state) :selected)))
    (and (block-scope-p selected)
         selected)))

(defun search-keeps-region-p (state)
  "True when the region active as STATE began stays live: a search begun right
after the mark was set, the region empty, extends it to the match, so that a
search selects the text up to what it finds. A search or replacement limited
to the region shows it as its scope instead."
  (and (search-state-region state)
       (not (search-replacing-p state))
       (null (search-region state))))

(defun search-prompt (state &optional doing)
  "The prompt of STATE's question: what the search does, then, in brackets,
what it is DOING (searching, replacing), or else any problem with its string,
that a slow pattern is still being searched for, or why a filter could not be
worked out (FILTERING-PROBLEM); which match is current
and how many there are shows before it (SEARCH-COUNT-WORDS)."
  (let* ((replacing (search-replacing-p state))
         (flags (search-flags state))
         (words (append (when (and (search-state-failing state) (not (search-count-shown-p state))) '("failing"))
                        (when (and (search-state-wrapped state) (not replacing)) '("wrapped"))
                        (list (pattern-kind-words (search-state-regex state)))
                        (if replacing
                            (list (if (counting-flags-p flags) "count" "replace") (nth-value 2 (search-scope state)))
                            (let ((scope (nth-value 2 (search-bounds state))))
                              (list* "search" (if (search-state-direction state) "forward" "backward")
                                     (and scope (list scope)))))))
         (asking (and replacing (asking-flags-p flags))))
    (when (search-state-filtering state)
      (setf words (list (pattern-kind-words (search-state-regex state)) "filter")))
    (format nil "~@(~{~a~^ ~}~)~:[~;, asking at each~]~@[ [~a]~]: "
            words asking
            (or doing
                (search-problem state)
                (and (search-state-background state)
                     (or (search-state-slow state)
                         (search-state-exit-when-found state)
                         (not (search-count-shown-p state)))
                     (format nil "~:[~;slow pattern: still ~]~:[searching~;searching, then done~]"
                             (search-state-slow state) (search-state-exit-when-found state)))
                (and (search-state-filtering state)
                     (or (and (filtering-slowly-p (search-state-filtering state)) "slow pattern: still filtering")
                         (and (plusp (length (search-state-string state)))
                              (filtering-problem (search-state-filtering state)))))))))

(defun search-count-shown-p (state)
  "True when STATE's question shows its count before its prompt, which then
says that it fails (0/12 past the last of 12, 0/0 with none, 0 for a
replacement), in place of Failing and of searching in brackets."
  (and *show-completion-count* *search-in-loop* (eq state *search*)))

(defun show-search-prompt (state &optional doing)
  "Show STATE's prompt (SEARCH-PROMPT) with what it is DOING: in its
question while that is open, else in the echo area with its string."
  (let ((editor *editor*))
    (if (and (eq state *search*) (editor-minibuffer-active editor))
        (setf (editor-minibuffer-prompt editor) (search-prompt state doing))
        (setf *search-echo* (concatenate 'string (search-prompt state doing) (search-state-string state))
              (editor-message editor) *search-echo*))))

(defun search-stopper (state &optional (doing "searching") budget (keys t))
  "A function for the search engine's STOP argument: once the work has run
*SEARCH-NOTICE-DELAY* seconds it shows that it is DOING it, when DOING is
given and there is an editor to show it in; each call answers whether a key is
waiting (never with KEYS false, so that the work is finished before a key typed
after it is read), or with BUDGET, seconds, whether they have passed, :BUDGET
then. While recorded keys play only \\`C-g' stops it, which stops the play too,
other keys waiting till the play is over (QUIT-WHILE-PLAYING-P)."
  (let ((editor *editor*) (shown nil)
        (show-at (tuatara.runtime:deadline-in *search-notice-delay*))
        (until (and budget (tuatara.runtime:deadline-in budget))))
    (lambda ()
      (when (and doing editor (not shown) (tuatara.runtime:deadline-passed-p show-at))
        (setf shown t)
        (show-search-prompt state doing)
        (redisplay-or-say editor))
      (if (keys-playing-p)
          (quit-while-playing-p)
          (or (and keys (key-waiting-p))
              (and until (tuatara.runtime:deadline-passed-p until) :budget))))))

(defun cancel-background-search (state)
  "Stop STATE's search in the background, when one goes on; what it finds is
not taken in."
  (when (search-state-background state)
    (tuatara.runtime:stop-background-work (search-state-background state))
    (setf (search-state-exit-when-found state) nil)))

(defun search-in-background (state from &optional (reached from))
  "Go on with STATE's search, begun from FROM in STATE's direction as it is now,
on a thread of its own (SEARCH-FINDER); the editor woken when it is done, and
the match taken in by SEARCH-TAKE-IN. REACHED is how far it has come already,
no match between."
  (cancel-background-search state)
  (let ((find (search-finder state reached)))
    (setf (search-state-background state)
          (tuatara.runtime:start-background-work
           (list from (search-state-direction state) (tuatara.buffer:buffer-version (current-buffer)))
           (lambda (cancel)
             (multiple-value-bind (start end) (funcall find (lambda () (car cancel)))
               (list :done start end)))
           "tuatara search" (editor-job-waker)))))

(defun search-stand-at (state start end forward)
  "Have STATE's search stand at the match from START to END, found going FORWARD
or back: point after it, or at its start."
  (setf (search-state-match state) (cons start end)
        (search-state-failing state) nil
        (search-state-found-for state) (search-key state))
  (goto (if forward end start)))

(defun search-failed-words (why)
  "What is said, as MESSAGE takes it, of a search that an error ended, WHY in
words."
  (list "Search failed: ~a" why))

(defun say-search-failed (state)
  "Say why whether STATE's search has a match was not found out (FAILING in
words): a pattern too deep for the text, or text not looked at. True when it
said so, NIL when there is no match."
  (when (consp (search-state-failing state))
    (apply #'message (search-state-failing state))
    t))

(defun search-take-in (state)
  "Take in what STATE's search in the background found, once it is done: the
match, point moved to it as a search that way moves it, or the search failing.
Where the text was edited meanwhile the match is taken in where it is now, or
the part the edits may have changed is searched again (SEARCH-AFTER-EDITS). True
when it was taken in."
  (let* ((work (search-state-background state))
         (found (tuatara.runtime:background-work-value work)))
    (when found
      (destructuring-bind (from forward version) (tuatara.runtime:background-work-key work)
        (destructuring-bind (kind start &optional end) found
          (setf (search-state-background state) nil)
          (if (eq kind :error)
              (progn (setf (search-state-failing state) (search-failed-words start)) (say-search-failed state) t)
              (multiple-value-bind (again start at)
                  (search-after-edits state from forward version start (and start end))
                (cond (again
                       (let ((own (shiftf (search-state-direction state) forward)))
                         (search-in-background state (car (search-work-from work)) again)
                         (setf (search-state-direction state) own))
                       nil)
                      (start (search-stand-at state start at forward) t)
                      (t (setf (search-state-failing state) (or end t)))))))))))

(define-record (search-count (:constructor make-search-count (for total anchor through &optional short))
                             (:copier nil))
  "The matches of a search counted FOR what SEARCH-COUNT-KEY gives: TOTAL, how
many one scan of the text searched finds, and THROUGH, how many of them start
at or before ANCHOR, where the match the search stands at starts. That is
the place of that match among them; of a match the scan does not find, one
found from where the search began and lying across two of the scan's, the
place of the scan's match it begins in. So the place is never past TOTAL. A
count that failed has the TOTAL NIL: it is not made again for the same FOR."
  (for nil :read-only t :documentation "What the matches of a SEARCH-COUNT were counted for (SEARCH-COUNT-KEY).")
  (total 0 :read-only t :documentation "How many matches a SEARCH-COUNT found; NIL when the count failed.")
  (short nil :read-only t :documentation "True when a match longer than looked for may be missing from a SEARCH-COUNT.")
  (anchor nil :read-only t :documentation "Where the match a SEARCH-COUNT tells the place of starts, or NIL.")
  (through 0 :read-only t :documentation "How many matches start at or before a SEARCH-COUNT's ANCHOR."))

(defun search-count-hidden (count)
  "What of the text search filters hid when COUNT, a SEARCH-COUNT, was counted."
  (third (search-count-for count)))

(defun search-count-key (state)
  "What STATE's matches are counted for: the pattern as it is read, the text
searched and what of it search filters hide, and which text it is, an edit
making it another."
  (list (search-key state) (multiple-value-list (search-bounds state))
        (tuatara.display:hidden-bounds (current-buffer))
        (tuatara.buffer:buffer-content-number (current-buffer))))

(defvar *search-count-near* (* 256 1024)
  "Octets between the match last counted for and the current one within which
the place of the current match is counted at once, on the editor's thread;
farther apart, it is counted again in the background.")

(defun search-pause-left (state)
  "Seconds still to wait before STATE's matches are counted (TYPING-PAUSE-LEFT
for the text it searches), or NIL."
  (multiple-value-bind (low high) (search-bounds state)
    (typing-pause-left (- high low))))

(defun search-count-place (state)
  "Which match STATE's search is at, from its count (SEARCH-STATE-COUNT), or NIL
when that is to be counted again or could not be counted: the place of the
match last counted for moved by the matches counted between the two, while
they stand within *SEARCH-COUNT-NEAR* of each other. NIL too when counting those
takes longer than a moment (WITHIN-SEARCH-BUDGET), as a slow pattern does: they
are counted in the background then, and not here again meanwhile. Never less
than 1 nor more than the count's total."
  (let ((count (search-state-count state))
        (start (car (search-state-match state))))
    (when (and count (search-count-total count) (equal (search-count-for count) (search-count-key state)))
      (let ((anchor (search-count-anchor count)) (through (search-count-through count)))
        (flet ((place (through) (min (search-count-total count) (max 1 through))))
          (cond ((null anchor) nil)
                ((= start anchor) (place through))
                ((and (<= (abs (- start anchor)) *search-count-near*)
                      (not (search-state-slow state))
                      (not (search-counting-p state (search-count-for count) start)))
                 (let* ((rope (tuatara.buffer:buffer-text (current-buffer)))
                        (bound (nth-value 1 (search-bounds state)))
                        (from (min start anchor))
                        ;; from the earlier of the two through the later: the scan finds the earlier first
                        (to (min bound (tuatara.text:rope-next-boundary rope (max start anchor))))
                        (between (within-search-budget
                                  (lambda (halt)
                                    (multiple-value-bind (count status)
                                        (count-line-matches rope (search-matcher state) from to
                                                            :bound bound :hidden (search-count-hidden count)
                                                            :stop halt)
                                      (and (null status) count))))))
                   (when between
                     (let ((through (if (> start anchor) (+ through (1- between)) (- through (1- between)))))
                       ;; a count of its own: an earlier state keeps the one it had
                       (setf (search-state-count state)
                             (make-search-count (search-count-for count) (search-count-total count) start through
                                                (search-count-short count)))
                       (place through)))))))))))

(defun search-counting-p (state key start)
  "True while STATE's matches are counted in the background for KEY
\(SEARCH-COUNT-KEY) and the match starting at START, or NIL for none."
  (let ((counting (search-state-counting state)))
    (and counting (equal (list key start) (tuatara.runtime:background-work-key counting)))))

(defun update-search-count (state)
  "Keep STATE's count of matches (SEARCH-STATE-COUNT) up to date while it is a
search standing at a match, or failing (how many there are then, wherever they
stand). It takes in a count done in the background. It starts one, on a thread
of its own, when the pattern or the text searched has changed since, or the
match is far from the one counted for (SEARCH-COUNT-PLACE). Going from match to
match counts only the matches between. Nothing is kept for each match, so
millions of them take no memory. A count of a pattern changed waits till typing
pauses (*TYPING-PAUSE*). One that fails is said so and not started again for
the same. True while one goes on, or the seconds still to wait."
  (when (search-replacing-p state)
    (return-from update-search-count (update-replace-count state)))
  (let* ((counting (search-state-counting state))
         (result (tuatara.runtime:background-work-value counting)))
    (when result
      (setf (search-state-counting state) nil)
      (let ((for (first (tuatara.runtime:background-work-key counting))))
        (if (eq (first result) :error)
            (progn (message "The matches could not be counted: ~a" (second result))
                   (setf (search-state-count state) (make-search-count for nil nil 0)))
            (destructuring-bind (total anchor through short) result
              (let ((before (search-state-count state)))
                (setf (search-state-count state)
                      (make-search-count for (or total (search-count-total before)) anchor through
                                         ;; with the total as it stands, what was noted of it stands too
                                         (or short (and (null total) (search-count-short before)))))))))))
  (let ((match (search-state-match state))
        (failing (search-state-failing state)))
    (if (or (search-replacing-p state) (search-state-filtering state) (search-state-background state)
            (search-problem state) (and (null match) (not failing)))
        (progn (tuatara.runtime:stop-background-work (search-state-counting state)) nil)
        (let* ((key (search-count-key state))
               (start (and (not failing) (car match)))
               (known (and (search-state-count state) (equal key (search-count-for (search-state-count state))))))
          (cond ((and known (or failing (null (search-count-total (search-state-count state)))
                                (search-count-place state)))
                 nil)
                ((search-counting-p state key start) t)
                ((and (not known) (search-pause-left state))
                 (tuatara.runtime:stop-background-work (search-state-counting state))
                 (search-pause-left state))
                (t (tuatara.runtime:stop-background-work (search-state-counting state))
                   (let ((rope (tuatara.buffer:buffer-text (current-buffer)))
                         (matcher (search-matcher state))
                         (hidden (third key)))
                     (multiple-value-bind (low high) (search-bounds state)
                       (setf (search-state-counting state)
                             (tuatara.runtime:start-background-work
                              (list key start)
                              (lambda (cancel)
                                (count-timed
                                 (+ (if known 0 (- high low)) (if start (- start low) 0))
                                 cancel
                                 (lambda ()
                                   (block counting
                                     (let ((tuatara.syntax:*scan-cut-short* (list nil))
                                           (tuatara.syntax:*looks-bounded* t))
                                       (flet ((count-to (to)
                                                ;; the matches of one scan from LOW to HIGH that start before TO
                                                (multiple-value-bind (count status)
                                                    (count-line-matches rope matcher low to
                                                                        :bound high :hidden hidden
                                                                        :stop (lambda () (car cancel)))
                                                  (if status (return-from counting (list :error status)) count))))
                                         ;; the total stands while only the match moved
                                         (let* ((total (and (not (and known start)) (count-to high)))
                                                (short (car tuatara.syntax:*scan-cut-short*)))
                                           ;; and the scan's matches up to the one at hand, that one counted
                                           (list total start
                                                 (and start (count-to (min high (tuatara.text:rope-next-boundary
                                                                                 rope start))))
                                                 short))))))))
                              "tuatara search count" (editor-job-waker)))))
                   t))))))

(defun update-replace-count (state)
  "Keep the count of the matches STATE's replacement replaces up to date
\(PATTERN-COUNT-UPDATE): every match in its scope. True while it counts, or
the seconds still to wait."
  (let ((counter (or (search-state-tally state) (setf (search-state-tally state) (make-pattern-count)))))
    (multiple-value-bind (low high words pieces block) (search-scope state)
      (declare (ignore words))
      (let* ((matcher (and (not block) (not (search-problem state))
                           (plusp (length (search-line-pattern (search-line-of state))))
                           (search-matcher state)))
             (stretches (or pieces (list (cons low high))))
             (rope (tuatara.buffer:buffer-text (current-buffer))))
        (multiple-value-bind (going words)
            (pattern-count-update counter (and matcher (list (search-key state) stretches rope))
                                  (tuatara.text:ranges-octets stretches)
                                  (lambda (stop) (count-in-stretches rope matcher stretches :stop stop)))
          (setf (search-state-count-words state) words)
          going)))))

(defun search-count-words (state)
  "What STATE's question shows before its prompt, as a completing read shows
its count. For a search it is which match it is at and how many there are,
\"3/12\" (0/12 past the last, 0/0 with none), or \"3/12…\" when a match longer
than it looks for may be missing (COUNT-FIGURES). For a filter it is what it
leaves of the list or file, \"100/300\" (FILTER-COUNT-FIGURES). For a
replacement it is how many matches it replaces, \"12\" (UPDATE-REPLACE-COUNT).
Until they are counted again it is what it showed last. It is \"\" while there
is none to show, or when they could not be counted, keeping its place."
  (let ((count (search-state-count state))
        (match (search-state-match state))
        (filtering (search-state-filtering state)))
    (if (search-replacing-p state)
        (search-state-count-words state)
        (setf (search-state-count-words state)
              (if filtering
                  (cond ((zerop (length (search-state-string state))) "")
                        ((filter-count-figures filtering))
                        (t (or (search-state-count-words state) "")))
                  (let ((place (and match (not (search-state-failing state)) (search-count-place state))))
                    (cond ((or (search-problem state)
                               (and count (null (search-count-total count))
                                    (equal (search-count-for count) (search-count-key state))))
                           "")
                          ((search-state-failing state)
                           ;; past the last match, or none at all: how many there are
                           (if (and count (equal (search-count-for count) (search-count-key state)))
                               (format nil "0/~a" (count-figures (search-count-total count) (search-count-short count)))
                               ""))
                          ((null match) "")
                          (place (format nil "~d/~a" place
                                         (count-figures (search-count-total count) (search-count-short count))))
                          (t (or (search-state-count-words state) "")))))))))

(defun shown-match-search (hidden rope matcher from limit &rest keys &key (forward t) &allow-other-keys)
  "MATCHER-SEARCH in ROPE, passing over the matches in the lines search
filters hide, HIDDEN (TUATARA.DISPLAY:HIDDEN-BOUNDS of the buffer whose text
ROPE is, NIL when they hide none): the search goes on past each stretch hidden
that a match starts in."
  (loop
    (multiple-value-bind (start end) (apply #'matcher-search rope matcher from limit keys)
      (let ((stretch (and hidden (integerp start) (tuatara.display:hidden-stretch-at hidden start))))
        (cond ((null stretch) (return (values start end)))
              ((if forward (< (cdr stretch) limit) (> (car stretch) limit))
               (setf from (if forward (cdr stretch) (car stretch))))
              (t (return (values nil nil))))))))

(defun pieces-search (pieces hidden rope matcher from limit forward bound stop)
  "SHOWN-MATCH-SEARCH from FROM towards LIMIT, the pattern seeing no text past
BOUND; with PIECES, the stretches a replacement is limited to (SEARCH-PIECES),
each searched on its own as the replacement searches it, the pattern seeing
no text past the piece's end, so that the matches gone to are those it
replaces. Two values as MATCHER-SEARCH gives them."
  (if (null pieces)
      (shown-match-search hidden rope matcher from limit :forward forward :bound bound :stop stop)
      (dolist (piece (if forward pieces (reverse pieces)) (values nil nil))
        (destructuring-bind (start . end) piece
          (when (if forward (and (<= from end) (< start limit)) (and (> from start) (> end limit)))
            (multiple-value-bind (s e)
                (shown-match-search hidden rope matcher
                                    (if forward (max from start) from)
                                    (if forward (min limit end) (max limit start))
                                    :forward forward :bound end :stop stop)
              (when (or s (keywordp e))
                (return (values s e)))))))))

(defun none-found-words (short thorough forward)
  "What is said, as MESSAGE takes it, of a search going FORWARD or back that
found no match, SHORT what its scan noted (LONGEST-MATCH-WORDS); NIL when SHORT
is, there being none. One not THOROUGH looks less far, and names the command
that looks as far as any."
  (cond ((null short) nil)
        ((or thorough (eq short :given-up)) (list "No match found; ~a" (longest-match-words short)))
        (forward (list "No match found, but a long one may be missed: \\[regex-search-forward-thorough] finds it"))
        (t (list "No match found, but a long one may be missed: \\[regex-search-backward-thorough] finds it"))))

(defun search-finder (state from)
  "A function that finds STATE's match from byte FROM in its direction, within a
replacement's scope when there is one, in the current buffer's text as it is
now, and gives it as MATCHER-SEARCH does; when it finds none though one may be
longer than is looked for, NIL and what to say then (NONE-FOUND-WORDS). It
takes a function to ask now and then whether to give way (SEARCH-STOPPER), and
reads only what does not change, so that it runs on any thread."
  (let* ((b (current-buffer))
         (rope (tuatara.buffer:buffer-text b))
         (matcher (search-matcher state))
         (forward (search-state-direction state))
         (thorough (search-state-thorough state))
         (pieces (search-pieces state))
         (hidden (tuatara.display:hidden-bounds b)))
    (multiple-value-bind (low high) (search-bounds state)
      (let ((from (max low (min from high))))
        (lambda (stop)
          (let ((tuatara.syntax:*scan-cut-short* (list nil)))
            (multiple-value-bind (start end)
                (pieces-search pieces hidden rope matcher from (if forward high low) forward high stop)
              (values start (or end
                                (none-found-words (car tuatara.syntax:*scan-cut-short*) thorough forward))))))))))

(defun search-find (state from &optional begun)
  "Search for STATE's pattern from byte FROM in its direction, no match lying
between BEGUN and FROM when BEGUN is given, within a replacement's scope when
there is one; update the match and failing flag and move point to the match. A
search that gave way to a waiting key changes nothing but STOPPED. A pattern
that does not compile keeps the last match. A search longer than a moment, or
held up by one line longer than TUATARA.RUNTIME:*SLOW-CALL-SECONDS* (a slow
pattern, SLOW then), goes on in the background while the question is open;
while recorded keys play it is waited for to its end, \\`C-g' stopping it and
the play."
  (setf (search-state-stopped state) nil
        (search-state-searched state) (cons (or begun from) (search-state-direction state)))
  (cancel-background-search state)
  (cond ((search-state-filtering state) (filter-list-as-typed state))
        ((search-problem state) nil)
        ((or (zerop (length (search-line-pattern (search-line-of state)))) (search-block state))
         (setf (search-state-match state) nil (search-state-failing state) nil))
        (t
         (let ((forward (search-state-direction state)) (find (search-finder state from)))
           (multiple-value-bind (start end)
               (handler-bind ((tuatara.runtime:too-deep
                                ;; while recorded keys play: they end with it, and the question may go on
                                (lambda (why)
                                  (setf (search-state-failing state)
                                        (search-failed-words (tuatara.runtime:failure-words why :said t))))))
                 (if (keys-playing-p)
                     (looked-for-waiting find "Searching")
                     (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
                       (funcall find (search-stopper state (and (not (search-count-shown-p state)) "searching")
                                                     (and *search-in-loop* *search-foreground-seconds*))))))
             (setf (search-state-slow state) (eq end :slow))
             (cond ((and (member end '(:stopped :slow)) *search-in-loop* (not (key-waiting-p)) (not (keys-playing-p)))
                    ;; longer than a moment, no key waiting: on in the background
                    (search-in-background state (or begun from) from))
                   ((and (eq end :slow) (not *search-in-loop*))
                    (message "The pattern is slow here: ~
\\[regex-search-forward] searches for it in the background"))
                   ((member end '(:stopped :slow))
                    ;; stopped while recorded keys play, the rest of them go with it
                    (quit-play)
                    (setf (search-state-stopped state) (cons from forward)))
                   (start (search-stand-at state start end forward))
                   (t (setf (search-state-failing state) (or end t)))))))))

(defun search-start-offset (state &optional (forward (search-state-direction state)))
  "Where STATE's search begins while it has no match, going FORWARD or back, its
own direction unless given: the origin; for a search limited to the region, the
region's start going forward and its end going back."
  (if (and (search-region state) (not (search-replacing-p state)) (not (search-keeps-region-p state)))
      (multiple-value-bind (low high) (search-bounds state)
        (if forward low high))
      (search-state-origin state)))

(defun search-again (state)
  "Search after STATE's string changed: from the current match's start (going
forward) or end (going backward, past the start of an empty one, so that one
starting there is found, but never from after where the match was searched for
from), or when there is none from where the search begins
\(SEARCH-START-OFFSET). No match of the longer string can start between that end
and there: one of the string before would, and would have been found. For a
replacement, from the origin within its scope, then from the scope's other end."
  (let ((match (search-state-match state)))
    (cond ((search-replacing-p state)
           (setf (search-state-wrapped state) nil)
           (search-find state (search-state-origin state))
           (when (and (search-state-failing state) (not (search-state-stopped state)))
             (multiple-value-bind (low high) (search-bounds state)
               (search-find state (if (search-state-direction state) low high)))))
          ((null match) (search-find state (search-start-offset state)))
          (t
           (let* ((forward (search-state-direction state)) (searched (search-state-searched state))
                  (begun (and searched (eq (cdr searched) forward) (car searched)))
                  (past (if (= (car match) (cdr match))
                            (tuatara.text:rope-next-boundary (tuatara.buffer:buffer-text (current-buffer)) (cdr match))
                            (cdr match))))
             (search-find state (cond (forward (car match)) (begun (min begun past)) (t past)) begun))))))

(defun search-key (state)
  "What decides where STATE's matches are: the pattern, how it is read, the
scope, the case flags and how thoroughly they are looked for
\(SEARCH-THOROUGH-P). Typing into the replacement changes none of it."
  (let ((line (search-line-of state)))
    (list (search-line-pattern line) (search-state-regex state)
          (search-replacing-p state)
          (search-line-fold line (search-state-regex state))
          (search-thorough-p state))))

(defvar *search-lit* nil
  "The last search that ended at a match, whose matches stay lit after
\\<search>\\[search-exit] while *SEARCH-LIT-SHOWN*: (STATE . BUFFER), or NIL.")

(defvar *search-lit-shown* nil
  "True while the matches of the last search (*SEARCH-LIT*) are lit: from its
\\<search>\\[search-exit] till \\[keyboard-quit]; \\[search-toggle-highlight] turns it.")

(defun search-highlights (editor window rows)
  "Highlight function: while a search runs, its matches in ROWS (SEARCH-RANGES),
the current one too. Only windows showing the buffer searched show them; what
lies outside a limited scope is faded by SEARCH-SHOW-SCOPE."
  (declare (ignore editor))
  (let ((state *search*))
    (when (and state (plusp (length rows)) (eq (tuatara.display:window-buffer window) (current-buffer)))
      (search-ranges state window rows :current t))))

(defun lit-search-highlights (editor window rows)
  "Highlight function: after a search ended at a match, its matches in ROWS
of the windows showing its buffer stay lit (*SEARCH-LIT*) until
\\[keyboard-quit]; while \\[regex-search-forward] and \\[regex-search-backward] go on through them, the
match they are on as the current one."
  (let ((lit *search-lit*))
    (when (and lit *search-lit-shown* (null *search*) (plusp (length rows))
               (eq (tuatara.display:window-buffer window) (cdr lit)))
      (search-ranges (car lit) window rows :current (going-through-lit-search-p editor)))))

(defun going-through-lit-search-p (editor)
  "True while \\[regex-search-forward] and \\[regex-search-backward] go on through the matches of the
last search, still lit, right after it ended (*SEARCH-FINISHED*)."
  (let ((lit *search-lit*))
    (and lit *search-lit-shown* (eq *search-finished* (car lit))
         (eq (editor-repeat-map editor) *search-repeat-map*))))

(defun search-cursor-colour (editor)
  "The cursor's colour while it stands on the current match of a search one
character long, as \\[regex-search-backward] leaves it on a match's first character, where it
would hide all of it: the ground of :search-current; else NIL, a longer
match showing beside the cursor."
  (let* ((state (cond (*search*)
                      ((and (going-through-lit-search-p editor) (eq (cdr *search-lit*) (current-buffer)))
                       (car *search-lit*))))
         (match (and state (search-state-match state))))
    (when (and match (= (point) (car match)) (< (car match) (cdr match))
               (= (cdr match) (tuatara.buffer:buffer-forward-char (current-buffer) (car match) 1)))
      (tuatara.display:face-ground :search-current))))

(defun forget-lit-search-of (buffer)
  "Forget the last search when it was in BUFFER, which is being killed, so that
its text is let go."
  (when (and *search-lit* (eq (cdr *search-lit*) buffer))
    (setf *search-lit* nil *search-lit-shown* nil)))

(defun unlight-search ()
  "Let the matches of the last search go unlit, \\[search-toggle-highlight] lighting them again."
  (setf *search-lit-shown* nil))

(define-command search-toggle-highlight (:cursors :once)
  "Light the matches of the last search that ended at a match again, in its
buffer, or take them away when they are lit, as \\[keyboard-quit] does."
  (cond ((null *search-lit*) (message "No search to light the matches of"))
        ((not (live-buffer-p (cdr *search-lit*)))
         (setf *search-lit* nil)
         (message "The buffer of the last search is gone"))
        (t (setf *search-lit-shown* (not *search-lit-shown*))
           (message "Matches of ~a ~:[unlit~;lit~]~@[ in ~a~]"
                    (search-state-string (car *search-lit*)) *search-lit-shown*
                    (unless (eq (cdr *search-lit*) (current-buffer))
                      (tuatara.buffer:buffer-name (cdr *search-lit*)))))))

(defun matches-in-view (state rope matcher stretches high &key texts (low 0))
  "STATE's matches of MATCHER in ROPE that start within STRETCHES, (START .
END) in order, and end by HIGH, as lists (START END TEXT GROUPS), in order,
TEXT and GROUPS only with TEXTS. They are those of a scan from LOW, never one
begun in the middle of a match that starts above the rows (MATCHER-CHAIN-START),
as far as reading +SEARCH-LIGHT-REACH+ octets above them tells; a stretch it
does not tell for has none. For a replacement, only those it replaces
\(CHANGES-IN-VIEW): within its pieces, each searched as the replacement
searches it. As a second value :SLOW, the matches NIL, when the pattern is
too slow on this text to find them in a moment. The one way the matches lit on
screen and the replacements shown beside them are found: no more than
+SEARCH-LIGHT-REACH+ octets past the rows are read, so that a match longer than
that is lit only as the current one, once the search has found it."
  ;; a large rectangle's rows are read only as the replacement comes to them
  (when (search-block state) (return-from matches-in-view nil))
  (let* ((pieces (scope-pieces-vector (search-pieces state)))
         (n (length pieces))
         (tuatara.syntax:*regex-reach-most* +search-light-reach+))
    (flet ((first-piece (position)
             ;; the index of the first piece ending after POSITION
             (tuatara.runtime:bisect (mid 0 n) (<= (cdr (svref pieces mid)) position))))
      (changes-in-view rope
                       (lambda (function from to)
                         (destructuring-bind (floor . bound)
                             (if (plusp n) (svref pieces (first-piece from)) (cons low high))
                           (multiple-value-bind (start told)
                               (matcher-chain-start rope matcher from floor bound +search-light-reach+)
                             (when told
                               (stretch-matches (lambda (s e m g) (when (>= s from) (funcall function s e m g)) nil)
                                                rope matcher start to (= to bound) texts nil bound)))))
                       (if (plusp n)
                           ;; the stretches cut to the pieces, each piece searched on its own
                           (loop for (start . end) in stretches
                                 nconc (loop for i from (first-piece start) below n
                                             for (p-start . p-end) = (svref pieces i)
                                             while (< p-start end)
                                             when (< (max start p-start) (min end p-end))
                                               collect (cons (max start p-start) (min end p-end))))
                           stretches)
                       :keep #'list))))

(defun search-ranges (state window rows &key current)
  "STATE's matches in ROWS of WINDOW as highlight ranges: with CURRENT its
current match with :search-current, the others with :search-other. For a
replacement, only the matches it will replace: those in its scope; while its
question is open (REPLACE-GOING-P), with :replace-going, what takes their place
shown beside them once the replacement is typed (SHOW-REPLACE-PREVIEW), the one
asked at first still :search-current when each is asked at."
  (let* ((rope (tuatara.buffer:buffer-text (tuatara.display:window-buffer window)))
         (line (search-line-of state))
         (from (tuatara.display:row-start (aref rows 0)))
         (match (and current (search-state-match state)))
         (preview (replace-going-p state))
         (ranges '()))
    ;; while the pattern does not compile (a bracket still open) the last match stays lit;
    ;; a pattern too slow for this text lights the current match alone
    (when (and (not (search-problem state)) (not (search-state-slow state)) (plusp (length (search-line-pattern line))))
      (let ((buffer (tuatara.display:window-buffer window)))
        (multiple-value-bind (low high) (search-bounds state buffer)
          ;; only what the rows show: a line of megabytes cut short on screen, the part of it shown
          (multiple-value-bind (found cut)
              (matches-in-view state rope (search-matcher state :light t)
                               (loop for (shown-start . shown-end) in (tuatara.display:shown-ranges rows :buffer buffer)
                                     for start = (max low shown-start)
                                     for end = (min high shown-end)
                                     when (< start end) collect (cons start end))
                               high :low low)
            ;; too slow on the lines shown: the current match alone is lit from now on
            (when (eq cut :slow) (setf (search-state-slow state) t))
            (dolist (m found)
              ;; nor one within the current match, which may start further up than was looked
              (unless (or (<= (second m) from)
                          (and match (or (= (first m) (car match)) (< (car match) (first m) (cdr match)))))
                (push (list (first m) (second m) (if preview :replace-going :search-other)) ranges)))))))
    (when match
      (push (list (car match)
                  (cdr match)
                  (if (and preview (not (find #\c (search-flags state)))) :replace-going :search-current))
            ranges))
    ranges))

(defun replace-going-p (state)
  "True while STATE's question for replacing is open, its pattern usable: its
matches show as what the replacement takes away (:replace-going), from the
first key of the pattern on."
  (let ((line (search-line-of state)))
    (and (search-replacing-p state) (editor-minibuffer-active *editor*)
         (plusp (length (search-line-pattern line)))
         (not (search-problem state)))))

(defun replace-preview-p (state)
  "True when STATE's replacement is being typed (REPLACE-GOING-P), its pattern
quick enough here to show beside each match what takes its place
\(REPLACE-PREVIEW-TEXTS)."
  (and (replace-going-p state) (search-line-replacement (search-line-of state))
       (not (search-state-slow state))))

(defun replace-preview-texts (state buffer start end)
  "What STATE's replacement puts in place of each of its matches in BUFFER
from START to END, shown beside the match as no text of the buffer: each
(AT AT TEXT :REPLACE-COMING), AT the match's end, in order, as a
replacements function gives them (TUATARA.DISPLAY:ADD-REPLACEMENTS).
A line break in it shows as ⏎."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (line (search-line-of state))
         (regex (search-state-regex state))
         (matcher (search-matcher state :light t))
         (replacement-for (replacement-function (search-line-replacement line) regex matcher
                                               (tuatara.buffer:buffer-newline buffer))))
    (multiple-value-bind (low high) (search-bounds state buffer)
      (let ((from (max low start)) (to (min high end)))
        (when (< from to)
          (multiple-value-bind (found status) (matches-in-view state rope matcher (list (cons from to)) high
                                                               :low low :texts (or regex (matcher-fold matcher)))
            (if (eq status :slow)
                (progn (setf (search-state-slow state) t) '())
                (loop for m in found
                      when (and (>= (second m) start) (<= (second m) end))
                        collect (list (second m) (second m)
                                      (substitute #\⏎ #\Newline (funcall replacement-for m))
                                      :replace-coming)))))))))

(defun show-replace-preview (state buffer)
  "Have BUFFER's display show, while STATE's replacement is typed, what takes
the place of each match beside it (REPLACE-PREVIEW-TEXTS), as well as what its
mode shows otherwise; returns a function that puts the display back."
  (let ((key (list :replace-preview)))
    (tuatara.display:add-replacements buffer key
                                      (lambda (b start end)
                                        (and (eq *search* state) (replace-preview-p state)
                                             (replace-preview-texts state b start end))))
    (lambda () (tuatara.display:remove-replacements buffer key))))

(defun search-push-history (state)
  "Remember the state before a change, to go back to as what was typed is taken
back; a search still going on in the background as one cut short, to be made
again then. Matches still to go on by are forgotten."
  (setf (search-state-steps state) 0)
  (push (list (search-state-string state) (search-state-regex state) (search-state-direction state)
              (search-state-match state) (search-state-found-for state) (search-state-failing state)
              (search-state-wrapped state)
              (or (search-state-stopped state) (search-work-from (search-state-background state)))
              (point) (search-state-searched state))
        (search-state-history state)))

(defun search-afresh (state)
  "Have STATE's next search begin where the search began, its match and its
going round the end forgotten."
  (setf (search-state-match state) nil (search-state-wrapped state) nil))

(defun search-narrows-p (state)
  "True when every match of STATE's pattern starts where one of the pattern its
match was found for does, so that a search goes on from that match. That is so
when it is that pattern with characters after it that stand for themselves, read
as that one was. Any other change may match before: a regular expression told
apart so (TUATARA.SYNTAX:PATTERN-GOES-ON-P) begins where the search did."
  (let ((old (search-state-found-for state)) (new (search-key state)))
    (and old
         ;; all but the pattern: the kind, the scope, the case and how thoroughly
         (equal (rest old) (rest new))
         (if (search-state-regex state)
             (tuatara.syntax:pattern-goes-on-p (first old) (first new))
             (eql 0 (search (first old) (first new)))))))

(defun search-set-string (state string)
  "Make STRING STATE's string and search again, unless only the replacement
\(once there is one) or the flags other than i and I changed: on from its match
where STRING only narrows what matched there (SEARCH-NARROWS-P), else from where
the search began. A string that cannot be searched for yet keeps the match."
  (search-push-history state)
  (let ((before (search-key state)))
    (setf (search-state-string state) string)
    (unless (and (equal before (search-key state)) (not (search-state-stopped state)))
      (unless (or (search-problem state) (search-narrows-p state))
        (search-afresh state))
      (search-again state))))

(defun search-text-changed (state text)
  "The text typed in STATE's question is now TEXT: taken back to a string the
search had before, the search goes back to that state, its match and point;
else it searches for TEXT (SEARCH-SET-STRING)."
  (setf *last-typed* (get-internal-real-time))
  (search-keep-up state)
  (let ((old (search-state-string state)))
    (if (and (< (length text) (length old)) (string= text old :end2 (length text))
             (find text (search-state-history state) :key #'first :test #'string=))
        (loop until (string= (search-state-string state) text)
              do (search-step-back state))
        (search-set-string state text))))

(defun search-type (text)
  "Add TEXT to the end of what is typed in the search's question, as though
typed there."
  (setf (editor-minibuffer-point *editor*) (length (editor-minibuffer-text *editor*)))
  (minibuffer-insert text))

(defun search-toward (state from forward &optional begun)
  "SEARCH-FIND from FROM, and BEGUN, in the direction FORWARD, STATE keeping its
own for what is typed after."
  (let ((own (search-state-direction state)))
    (setf (search-state-direction state) forward)
    (unwind-protect (search-find state from begun)
      (setf (search-state-direction state) own))))

(defun search-under-way-p (state forward)
  "True while STATE's search in the direction FORWARD has not ended: it goes on
in the background, or gave way to a key and is to go on."
  (let ((work (or (search-state-stopped state) (search-work-from (search-state-background state)))))
    (and work (not (search-state-filtering state)) (eq (cdr work) forward))))

(defun search-go-steps (state forward)
  "Go on from the match STATE's search FORWARD ended at, or round the end when
it found none, by as many matches as it was asked for while it was under way
\(STEPS), as far as that takes no waiting."
  (loop while (and (plusp (search-state-steps state)) (not (search-under-way-p state forward)))
        do (decf (search-state-steps state))
           (search-repeat state forward :remember nil)))

(defun search-repeat (state forward &key (remember t))
  "Go to the next match in direction FORWARD from beyond the current one, the
search keeping its own direction for what is typed after; with an empty string,
search again for the last search (*LAST-SEARCH*), of the kind it was, written
as STATE's question reads it (PATTERN-AS-ASKED); when failing, wrap around to
the other end (of a replacement's scope, when there is one). While the search
that way is still under way, it goes on, and one match more once it has ended
\(SEARCH-GO-STEPS). With REMEMBER true, the default, the state before is kept
in STATE's history, to go back to as what was typed is taken back; NIL for a
search whose question is closed."
  (search-keep-up state)
  (when (and remember (search-under-way-p state forward))
    (incf (search-state-steps state))
    (return-from search-repeat nil))
  (when remember (search-push-history state))
  (when (and (zerop (length (search-state-string state))) *last-search*)
    (let* ((regex (pattern-entry-regex *last-search*))
           (string (apply #'pattern-as-asked *last-search* :regex regex (search-asked-keys state))))
      (setf (search-state-regex state) regex
            (search-state-string state) string)
      ;; shown in its question, to be edited there
      (when (and (eq state *search*) (editor-minibuffer-active *editor*))
        (setf (editor-minibuffer-text *editor*) (copy-seq string)
              (editor-minibuffer-point *editor*) (length string)))))
  (let ((match (search-state-match state)))
    (multiple-value-bind (low high) (search-bounds state)
      (cond ((search-state-failing state)
             (setf (search-state-wrapped state) t)
             (search-toward state (if forward low high) forward))
            ((and match forward (= (car match) (cdr match)))
             ;; from an empty match, on from the character after it: never the same one again
             (let ((next (tuatara.buffer:buffer-forward-char (current-buffer) (cdr match) 1)))
               (if (and (> next (cdr match)) (<= next high))
                   (search-toward state next forward)
                   ;; what is looked for from here on begins past it, when text comes there
                   (setf (search-state-failing state) t (search-state-searched state) (cons next forward)))))
            (match (search-toward state (if forward (cdr match) (car match)) forward))
            (t (search-toward state (search-start-offset state forward) forward))))))

(defun search-step-back (state)
  "Undo the last change to the search, back to the state before it. The search
going on in the background is stopped, and a state whose own search the next
key cut short, or came before the end of, is searched again. A list being narrowed
is narrowed again by the shorter pattern, point staying on its entry: the
list's text has changed since, so where point was then means nothing now."
  (let ((previous (pop (search-state-history state))))
    (when previous
      (setf (search-state-steps state) 0)
      (cancel-background-search state)
      (destructuring-bind (string regex direction match found-for failing wrapped stopped point searched) previous
        (setf (search-state-string state) string (search-state-regex state) regex
              (search-state-direction state) direction (search-state-match state) match
              (search-state-found-for state) found-for
              (search-state-failing state) failing (search-state-wrapped state) wrapped
              (search-state-stopped state) nil (search-state-searched state) searched)
        (cond ((search-state-filtering state) (filter-list-as-typed state))
              (t (goto point)
                 (when stopped (search-toward state (car stopped) (cdr stopped)))))))))

(defun search-toggle (state)
  "Switch STATE between a regular expression and literal text, and search again
from as far before its match as the pattern is long, never from before where
the search began: read the other way, the pattern may match a little earlier,
and a match further on stays the one found. Without a match, the search starts
again from where it began."
  (search-keep-up state)
  (search-push-history state)
  (setf (search-state-regex state) (not (search-state-regex state)))
  (let ((match (search-state-match state)))
    (if (or (null match) (search-replacing-p state))
        (progn (search-afresh state)
               (search-again state))
        (let ((b (current-buffer))
              (reach (length (search-line-pattern (search-line-of state))))
              (start (search-start-offset state))
              (wrapped (search-state-wrapped state)))
          (multiple-value-bind (low high) (search-bounds state)
            (search-find state (if (search-state-direction state)
                                   (max (if wrapped low start)
                                        (tuatara.buffer:buffer-forward-char b (car match) (- reach)))
                                   (min (if wrapped high start)
                                        (tuatara.buffer:buffer-forward-char b (cdr match) reach)))))))))

(defun search-remember (state)
  "Keep what STATE searched for, when it has a pattern, as the last search
\(*LAST-SEARCH*): \\[regex-search-forward] \\<search>\\[search-repeat-forward]
and /new."
  (let ((line (search-line-of state)))
    (when (plusp (length (search-line-pattern line)))
      (setf *last-search* (search-line-entry line (search-state-regex state))))))

(defun search-show-match (state)
  "Open the folds that hide any of STATE's match, so that it and point are
seen; the other folds stay as they are."
  (let ((match (search-state-match state))
        (folds (tuatara.display:folds-now (current-buffer))))
    (when (and match folds (tuatara.display:folds-hiding folds (car match) (max (cdr match) (1+ (car match)))))
      (tuatara.display:unfold-region (current-buffer) (car match) (max (cdr match) (1+ (car match)))))))

(defun search-ready-to-end-p (state)
  "Whether \\<search>\\[search-exit] ends STATE's question now. Opened for
replacing with only a pattern typed, it types the / before the replacement
instead. A search, filter, count or replacement whose pattern cannot be used
goes on, its prompt saying why. A search still going on in the background
ends once it has found its match. One cut short by this key is finished
first."
  (search-keep-up state)
  (let ((line (search-line-of state)))
    (cond ((search-problem state) nil)
          ((search-state-filtering state) t)
          ((and (search-state-preset state) (null (search-line-replacement line)))
           (search-type "/")
           nil)
          ((search-line-replacement line) t)
          ((search-state-background state)
           (setf (search-state-exit-when-found state) t)
           nil)
          ((search-state-stopped state)
           (destructuring-bind (from . forward) (search-state-stopped state)
             (search-toward state from forward)
             (search-go-steps state forward))
           (cond ((search-state-background state) (setf (search-state-exit-when-found state) t) nil)
                 ((search-state-stopped state) nil)
                 (t t)))
          (t t))))

(defun search-carry-out (state)
  "Finish STATE once its question has ended with \\<search>\\[search-exit]
\(SEARCH-READY-TO-END-P): a filter is kept on its list; a replacement is
carried out (RUN-SUBSTITUTION); a search ends at its match, a fold hiding it
opened, or says it found nothing, or again why it failed."
  (let ((line (search-line-of state)))
    (cond ((search-state-filtering state)
           (search-remember state)
           (keep-typed-filter (search-state-filtering state)))
          ((search-line-replacement line)
           (multiple-value-bind (low high words pieces block) (search-scope state)
             (search-remember state)
             ;; the edits move text under the last match; the preview of what is left stays lit
             (setf (search-state-match state) nil)
             (run-substitution (current-buffer) line (search-state-regex state) low high words
                               (search-state-origin state) :flags (search-flags state)
                               :pieces pieces :block block
                               :stop (search-stopper state "replacing"))))
          (t (search-remember state)
             (search-show-match state)
             ;; the mark goes where the search began when it moved, unless it holds the far
             ;; end of a selection the search extended; the mark before on the mark ring
             (unless (or (search-keeps-region-p state) (= (point) (search-state-origin state)))
               (push-mark :position (search-state-origin state) :quiet t)
               (message "Mark saved where search started"))
             (let ((scope (nth-value 2 (search-bounds state))))
               (cond ((or (not (search-state-failing state)) (say-search-failed state)))
                     (scope (message "No match for ~a ~a" (search-state-string state) scope))
                     (t (message (if (search-state-direction state)
                                     "No match for ~a after point: ~
\\<search>\\[search-repeat-forward] in the search goes on from the start"
                                     "No match for ~a before point: ~
\\<search>\\[search-repeat-backward] in the search goes on from the end")
                                 (search-state-string state))))
               (when (search-state-failing state) (note-command-failed)))
             ;; its matches stay lit till C-g; C-s and C-r right after go on through them (SEARCH-NEXT-MATCH)
             (when (and (search-state-match state) (not (search-state-failing state)))
               (setf *search-lit* (cons state (current-buffer)) *search-lit-shown* t))
             (when (and (search-state-match state) *search-repeat-map*)
               (setf *search-finished* state
                     (editor-repeat-map *editor*) *search-repeat-map*))))))

(defun search-question-update (state)
  "Before STATE's question is drawn, and whenever the editor is woken: take in
what the search in the background found, ending the question when
\\<search>\\[search-exit] waits for it; go on with one that gave way to a key
once none waits, and by the matches asked for meanwhile (SEARCH-GO-STEPS); show
a region the search is limited to as its scope; take in what a list narrowed in
the background left; keep the count of matches up to date
\(UPDATE-SEARCH-COUNT). Three values, as READ-STRING's UPDATE gives them: true
while work for it goes on in the background, its prompt saying how things
stand, and which match is current and how many there are (SEARCH-COUNT-WORDS)."
  (search-keep-up state)
  (let* ((stopped (search-state-stopped state))
         (forward (cdr (or stopped (search-work-from (search-state-background state)))))
         (ended (search-take-in state)))
    ;; a search that gave way to a key that was not for it, such as one typed in another frame, goes on;
    ;; not one C-g stopped while recorded keys play, which end with it
    (when (and stopped (not (key-waiting-p)) (not (keys-playing-p)))
      (search-toward state (car stopped) forward (car (search-state-searched state)))
      (setf ended (not (search-under-way-p state forward))))
    (when ended (search-go-steps state forward))
    (when (and ended (search-state-exit-when-found state) (not (search-under-way-p state forward)))
      (setf (search-state-exit-when-found state) nil)
      (finish-minibuffer)))
  ;; a region the search is limited to shows as its scope, not as a
  ;; selection that moving point would reshape
  (when (search-state-region state)
    (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) (search-keeps-region-p state)))
  (search-show-scope state)
  (let ((filtering (and (search-state-filtering state) (take-in-filter-jobs (search-state-filtering state))))
        (counting (update-search-count state)))
    (values (or (search-state-background state) filtering counting) (search-prompt state) (search-count-words state))))

(defun search-show-scope (state)
  "Show what STATE's search or replacement is limited to as what its question
acts on (SHOW-ASKED-SCOPE): the line, the region or what was selected as it
began, the rest faded and its rows marked; nothing when it is the whole
buffer, or the part shown of a narrowed one. Complexity: O(1) while the
scope stays the same."
  (let ((b (current-buffer)))
    (show-asked-scope b (or (search-block state)
                            (search-pieces state)
                            (multiple-value-bind (low high) (search-bounds state b)
                              (multiple-value-bind (start end) (tuatara.buffer:buffer-bounds b)
                                (and (not (and (= low start) (= high end)))
                                     (list (cons low high)))))))))

(defun search-loop (state &optional offered)
  "Run the incremental search: its string is typed in the minibuffer, OFFERED
there first, selected, when given, and searched for at once; the
buffer searched (or the list narrowed) at each change of it, the keys of
*SEARCH-KEYMAP* before the minibuffer's, the patterns typed before
\(*PATTERN-HISTORY*) brought back with \\<minibuffer>\\[minibuffer-previous-history] and \\[minibuffer-next-history].
\\<search>\\[search-exit] carries it out (SEARCH-CARRY-OUT); \\[search-abort]
goes back to where it began; what was typed is kept in the history either way."
  (let* ((editor *editor*) (*search-in-loop* t) (*asked-scope* nil)
         (filtering (search-state-filtering state))
         (unpreview (and (search-replacing-p state) (show-replace-preview state (current-buffer)))))
    (setf *search* state *search-lit-shown* nil
          (search-state-version state) (tuatara.buffer:buffer-version (current-buffer)))
    (add-highlight-function 'search-highlights :matches)
    (unwind-protect
         (handler-case
             (progn
               (read-string (search-prompt state)
                            :initial (or offered "") :select-initial t
                            :changed (lambda (text) (search-text-changed state text))
                            :update (lambda ()
                                      ;; the pattern offered is searched for once the question is open,
                                      ;; unless keys typed already took its place
                                      (let ((text (shiftf offered nil)))
                                        (when (and text (string= text (editor-minibuffer-text editor)))
                                          (search-text-changed state text)))
                                      (search-question-update state))
                            :keymap *search-keymap*
                            :history (lambda () (search-patterns-as-asked state)))
               (search-carry-out state))
           (quit ()
             (search-go-back state)
             (message "Quit")))
      (cancel-background-search state)
      (tuatara.runtime:stop-background-work (search-state-counting state))
      (when (search-state-tally state)
        (tuatara.runtime:stop-background-work (pattern-count-job (search-state-tally state))))
      (when unpreview (funcall unpreview))
      (keep-searched-pattern state)
      ;; however it ended, a filter still being typed goes
      (when filtering (drop-typed-filter filtering))
      ;; a prompt left in the echo area goes; a message, such as a count of replacements, stays
      (when (eq (editor-message editor) *search-echo*) (setf (editor-message editor) nil))
      (setf *search* nil *search-echo* nil)
      (remove-highlight-function 'search-highlights))
    nil))

(defun search-asked-keys (state)
  "How STATE's prompt reads what is typed, as PATTERN-AS-ASKED takes it: the
keys PARSED and FLAGS, a replacement and flags read when it was opened for
replacing and reads them."
  (let ((preset (search-state-preset state)))
    (list :parsed (and preset t)
          :flags (and preset (not (getf preset :selected-scope))))))

(defun search-patterns-as-asked (state)
  "The patterns typed before as STATE's prompt reads them now
\(PATTERNS-AS-ASKED): a regular expression or plain text as it stands, with a
replacement when it was opened for replacing and reads it."
  (apply #'patterns-as-asked :regex (search-state-regex state) (search-asked-keys state)))

(defun keep-searched-pattern (state)
  "Keep what was typed at STATE's prompt among the patterns typed before
\(KEEP-TYPED-PATTERN), as its line was read: pattern, replacement and flags."
  (when (plusp (length (search-state-string state)))
    (keep-typed-pattern (search-line-entry (search-line-of state) (search-state-regex state)))))

(defun search-go-back (state)
  "\\<search>\\[search-abort]: return to where STATE began, with the region
active again if it was; a list it narrowed shows again what the filters kept
before it leave."
  (when (search-state-filtering state) (drop-typed-filter (search-state-filtering state)))
  (search-keep-up state)
  (goto (search-state-origin state))
  (when (search-state-region state)
    (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) t)))

(defparameter *symbol-search-reach* (* 64 1024)
  "The most octets either side of point the symbol a search suggests is looked
for over (SYMBOL-SEARCH-TEXT): one running further is not suggested, never cut.")

(defun symbol-search-text (position regex &key (parsed t))
  "The symbol at POSITION in the current buffer, written for the search's
prompt (SEARCH-QUOTE), whole symbols only when REGEX; PARSED true when the
prompt reads a pattern and a replacement. NIL when there is no symbol there.
Looked for no further than *SYMBOL-SEARCH-REACH* octets either way
\(WORD-BOUNDS-AT): one running further is never cut short, which would search
for what is not there; NIL then, and why, in words, as a second value."
  (let* ((buffer (current-buffer))
         (reach *symbol-search-reach*)
         (size (tuatara.buffer:buffer-size buffer)))
    (multiple-value-bind (start end)
        (word-bounds-at buffer position (lambda (c) (symbol-char-p c buffer)) reach)
      (cond ((>= start end) nil)
            ;; the run reaches the edge of what was looked at, a character's octets aside: it goes on
            ((or (and (> (- position reach) 0) (<= start (+ (- position reach) 4)))
                 (and (< (+ position reach) size) (>= end (- (+ position reach) 4))))
             (values nil (format nil "The symbol at point runs past ~a either way: not suggested"
                                 (octets-words reach))))
            (t (search-quote (tuatara.buffer:buffer-string buffer :start start :end end) regex
                             :whole t :parsed parsed))))))

(defun search-insert-symbol-text (state)
  "The symbol where STATE began, written for its prompt (SYMBOL-SEARCH-TEXT)
to go after what is typed there; NIL, and why when it runs too far, as
SYMBOL-SEARCH-TEXT gives them."
  (symbol-search-text (search-state-origin state) (search-state-regex state)
                      :parsed (search-replacing-p state)))

(defun search-start (forward regex &key preset filtering suggest)
  "Begin an incremental search from point in direction FORWARD, for a regular
expression when REGEX is true, else for literal text. PRESET opens the prompt
for replacing (see SEARCH-STATE). With FILTERING, or in a list whose
searches filter it (SET-SEARCH-FILTERING), what is typed narrows the list to
the entries it matches instead (SEARCH-FILTER-REGEX). With SUGGEST and no
region active, the symbol at point is offered as the pattern, selected, so
that typing takes its place (SYMBOL-SEARCH-TEXT). A search, neither replacing
nor filtering, from cursors lets them go first, their selections too, and
begins at the real one."
  (let* ((b (current-buffer))
         (filtering (or filtering (and (not preset) (search-filters-list-p b :searches) b))))
    (unless (or preset filtering)
      (let-cursors-go b))
    (let* ((region (when (and (not filtering) (tuatara.buffer:buffer-mark-active-p b))
                     (multiple-value-bind (start end) (tuatara.buffer:buffer-region b)
                       (and start (cons start end)))))
           (offered (and suggest (not region)
                         (multiple-value-bind (text why) (symbol-search-text (point) regex :parsed (and preset t))
                           (when why (message "~a" why))
                           text))))
      (if (getf preset :selected-scope)
          ;; what s acts on, kept for the scope: the cursors, a block, banked lines, the selection
          (multiple-value-bind (ranges words) (selected-ranges (prefix-argument))
            (search-loop (make-search-state (point) forward regex region
                                            (list* :selected ranges :selected-words words preset)
                                            filtering)
                         (and (null ranges) offered)))
          (search-loop (make-search-state (point) forward regex region preset filtering) offered)))))

(define-command regex-search-forward (:cursors :once)
  "Search forward as you type for a regular expression (Perl-compatible regular
expression (PCRE) syntax); a pattern without upper-case letters ignores case,
unless it names a case: [[:upper:]], [[:lower:]], \\p{Lu}, \\p{Ll} and \\p{Lt}
heed it, as a capital letter does.
\\xNN from 80 to FF finds the octet NN where it stands on its own, not inside
a character (shown as \\xNN), and \\x{E9} the character of that code; where
lines end with a carriage return and a newline, $ matches before the carriage
return and . matches neither.
A set may hold POSIX classes, [[:alpha:]_], of ASCII characters only.
\\p{L} and \\P{L} match by a Unicode property or script (\\p{Lu}, \\p{Greek}).
A named group, (?<year>...), is numbered as any other, \\k<year>
matching it again. \\Q...\\E is literal text. \\h and \\v match horizontal and
vertical space, \\R any line break. The forms a++, a*+, a?+ and a{2,5}+ repeat
possessively, taking as much as they can and never giving it back, as (?>a+)
does. An escape this search lacks, as \\K or \\G, is refused in the prompt as not
supported, never read as a letter.
A pattern that cannot be used shows why in the prompt, and \\<search>\\[search-exit] waits
for it to be mended. A pattern so slow on some line (a nested repeat such as
(a+)+ on a line that almost matches) that it holds the search up goes on in
the background, the prompt saying slow pattern, and keys are answered
meanwhile; the next key, or \\[search-abort], stops it.
The pattern is typed in the minibuffer, and edited there as any answer is
(\\<minibuffer>\\[minibuffer-backward-delete-char], \\[minibuffer-beginning], \\[minibuffer-end], the arrows), the
buffer searched again at each change: taking back what was typed goes back
to where the search was for the shorter text.
\\<search>\\[search-repeat-forward] goes to the next match,
\\[search-repeat-backward] turns around, \\[search-toggle-regex] switches to
literal text, \\[search-exit] stops at
the match and \\[search-abort] goes back to where the search began. After
\\[search-exit], \\[search-repeat-forward] and \\[search-repeat-backward] pressed right away go to the next and the
previous match without the prompt (search-next-match), till another key.
\\[search-insert-symbol] puts the symbol at point into the search.
\\<minibuffer>\\[minibuffer-previous-history] brings back the pattern typed before, in this or any question
that takes one, and again the one before that. \\[minibuffer-next-history] goes forward again
\(*PATTERN-HISTORY*, kept while the editor runs).\\<search> With a region
holding text the search stays within it; a search right after the mark is
set extends the region to the match instead. Everything typed is the
pattern, a / or a % too. The prompt says which match the search is at and how
many there are before it, 3/12, counted in the background on a large text.
Replacing is \\[replace-regexp] and \\[query-replace-regexp].
A match of more than 4 KB (4,096 characters of ASCII) that runs across lines
and needs text further on, as BEGIN[\\s\\S]*?END around a large block, can be
missed where the search starts far from it: going on to the next match, or
replacing from the start. \\[regex-search-forward-thorough] finds every match
of up to a megabyte. From cursors, a search lets them go first, their
selections too, and searches from the real one."
  (search-start t t))

(define-command regex-search-backward (:cursors :once)
  "Search backward as you type for a regular expression; keys, replacing, the
limit on matches of more than 4 KB and the cursors let go as in
regex-search-forward.
\\[regex-search-backward-thorough] finds every match of up to a megabyte."
  (search-start nil t))

(define-command literal-search-forward (:cursors :once)
  "Search forward as you type for literal text: keys and the cursors let go as
in regex-search-forward, nothing typed special. The key again goes to the next
match, as \\<search>\\[search-repeat-forward] does, in any search, which stays of
its kind. \\[query-replace] replaces literal text."
  (search-start t nil))

(define-command literal-search-backward (:cursors :once)
  "Search backward as you type for literal text; see literal-search-forward. The
key again goes to the match before."
  (search-start nil nil))

(define-command search-repeat-forward ()
  "During a search: the next match forward (with an empty string, the last search string)."
  (when *search* (search-repeat *search* t)))

(define-command search-repeat-backward ()
  "During a search: the next match backward."
  (when *search* (search-repeat *search* nil)))

(defun search-jump (forward)
  "Go to the next match of the search just ended (*SEARCH-FINISHED*) in
direction FORWARD, past the last from the other end, saying so; a fold
hiding it is opened."
  (let ((state *search-finished*))
    (if (or (null state) (not (eq (cdr *search-lit*) (current-buffer))))
        (message "No search to go on with")
        (progn
          (setf (search-state-failing state) nil)
          (search-repeat state forward :remember nil)
          (when (search-state-failing state)
            ;; no more that way, or none found: from the other end
            (let ((why (search-state-failing state)))
              (search-repeat state forward :remember nil)
              (if (search-state-failing state)
                  (progn (unless (say-search-failed state) (message "No match for ~a" (search-state-string state)))
                         (note-command-failed))
                  (destructuring-bind (&optional (control "") &rest arguments) (and (consp why) why)
                    ;; where the search came from, a match may have been missed
                    (apply #'message (format nil "~a~@[. ~*~]Wrapped to the ~:[end~;start~]"
                                             control (consp why) forward)
                           arguments)))))
          (unless (search-state-failing state) (search-show-match state))))))

(define-command search-next-match ()
  "Go to the next match of the search just ended with \\<search>\\[search-exit], without its
prompt: \\[search-repeat-forward] right after the search does, again and again, the last
match followed by the first. Any other key ends that; \\[regex-search-forward] then
begins a new search."
  (search-jump t))

(define-command search-previous-match ()
  "Go to the previous match of the search just ended with \\<search>\\[search-exit], without
its prompt: \\[search-repeat-backward] right after the search does, again and again, the
first match followed by the last. Any other key ends that."
  (search-jump nil))

(define-command search-toggle-regex (:cursors :once)
  "During a search, or a search of files (\\[search-in-files]): switch between a
regular expression and literal text."
  (cond (*search* (search-toggle *search*))
        (*toggle-pattern-kind* (funcall *toggle-pattern-kind*))))

(define-command search-insert-symbol ()
  "During a search: add the symbol at point where the search began to the
search string, in a regular expression as a whole symbol, never found inside
a longer one."
  (when *search*
    (multiple-value-bind (text why) (search-insert-symbol-text *search*)
      (if text (search-type text) (message "~a" (or why "No symbol at point"))))))

(define-command query-replace (:cursors :once)
  "Replace literal text, asking at each match: \\`y' replaces, \\`n' skips, \\`!'
replaces all the rest, \\`.' replaces and stops, \\`q' stops. Opens the search
prompt set up for replacing, at every match in the region when one is active,
else in the whole buffer: type the text, \\<search>\\[search-exit] (or /), the
replacement, \\[search-exit]. Everything before the / is the text. Flags
after a second /: n counts, i and I ignore and heed case.
\\[search-toggle-regex] switches to a regular expression. A match in folded
text is asked at too: its fold is opened first, so that it is seen, and the
other folds stay as they are."
  (search-start t nil :preset '(:flags "c")))

(define-command query-replace-regexp (:cursors :once)
  "Replace a regular expression as \\[replace-regexp] does, asking at each
match: \\`y' replaces, \\`n' leaves it and goes to the next, \\`!' replaces all
the rest, \\`.' replaces and stops, \\`q' stops. It asks at every match on the
line at point from point on, or in what is selected, as
\\<normal>\\[split-selection] takes it: a rectangle's block, banked lines, the
selection, each cursor's selection or line; \\[select-whole-buffer] first for
the whole buffer. No flags, a / in the pattern or the replacement written
\\/; the word or symbol at point offered as the pattern, selected. & and \\1
in the replacement stand for the match and its first group. How many matches
there are to ask at shows before the prompt as the pattern is typed. A match
in folded text is asked at too, its fold opened first. Every match of up to
a megabyte is found, however many lines it runs across, as
\\[regex-search-forward-thorough] finds them: a search may miss a long match,
a replacement does not."
  (search-start t t :preset '(:flags "c" :selected-scope t) :suggest t))

(define-command replace-regexp (:cursors :once)
  "Replace a regular expression, as one edit: pattern/replacement, typed on
one line or in two parts, as \\<search>\\[search-exit] after the pattern types the /
before the replacement. Every match is replaced on the line at point, its
newline included (so \\n in the pattern joins it to the next), or in what is
selected, as \\<normal>\\[split-selection] takes it: a rectangle's block,
banked lines, the selection, each cursor's selection or line;
\\[select-whole-buffer] first for the whole buffer. It takes no flags, a / in
the pattern or the replacement written \\/: \\[query-replace-regexp] asks at
each match, and \\[query-replace] counts with text//n. & and \\1 in the
replacement stand for the match and its first group. How many matches it
replaces shows before the prompt as the pattern is typed, and each is lit.
On a word or symbol, with no region, it is offered as the pattern (as whole
words), selected: \\<search>\\[search-exit] takes it, typing takes its place. The
matches in folded text are replaced too, the folds kept folded. Every match
of up to a megabyte is found, however many lines it runs across, as
\\[regex-search-forward-thorough] finds them: a search may miss a long match,
a replacement does not."
  (search-start t t :preset '(:flags "" :selected-scope t) :suggest t))

;;; Thorough: every match of up to a megabyte found whole

(defmacro define-thorough-command (name plain doc &key cursors)
  "Define the command NAME, documented by DOC, as the command PLAIN with every
match of up to a megabyte found whole (TUATARA.SYNTAX:*REGEX-THOROUGH*).
CURSORS is as DEFINE-COMMAND takes it, PLAIN's."
  `(define-command ,name (:cursors ,cursors)
     ,doc
     (let ((tuatara.syntax:*regex-thorough* t))
       (,plain))))

(define-thorough-command regex-search-forward-thorough regex-search-forward
  "Search forward as regex-search-forward does, finding every match of up to a
megabyte (about a million characters of ASCII) whole however many lines it
spans, where regex-search-forward may miss one of more than 4 KB that runs
across lines and needs text further on (a block of lines matched by
BEGIN[\\s\\S]*?END, say). A match of more than a megabyte is still cut short,
or missed when it needs text further on. As quick as regex-search-forward for
a pattern kept within a line or no longer than 4 KB; about twice as slow for
one that may run on across lines without end. The prompt says thorough. In
its place, in the init file: (bind-key \"C-s\" 'regex-search-forward-thorough)."
  :cursors :once)

(define-thorough-command regex-search-backward-thorough regex-search-backward
  "Search backward as regex-search-backward does, finding every match of up to a
megabyte whole however many lines it spans, with the cost and the limit of
regex-search-forward-thorough: a match of more than a megabyte is still cut
short, or missed when it needs text further on."
  :cursors :once)

(define-command-alias 'query-replace-regexp-thorough 'query-replace-regexp :obsolete "1.0")
(define-command-alias 'replace-regexp-thorough 'replace-regexp :obsolete "1.0")

(define-command search-exit ()
  "End the search, leaving point at the match and the mark where the search
began; when the string holds a replacement, carry it out; for a search
filter, keep it on the list. Opened for replacing with only a pattern typed,
type the / before the replacement instead (SEARCH-READY-TO-END-P)."
  (when (and *search* (search-ready-to-end-p *search*))
    (finish-minibuffer)))

(define-command search-abort ()
  "Cancel the search and return to where it began; a search filter being
typed goes, the list shown as the filters kept leave it."
  (when *search* (keyboard-quit-signal)))

(defun install-search-keys ()
  "Bind the keys of the search's question and a search filter's, and those that go on through the matches
of a search just ended (*SEARCH-REPEAT-MAP*)."
  (define-keys *search-keymap* '(("C-s" search-repeat-forward) ("C-r" search-repeat-backward)
                                 ;; the keys that begin a search for literal text go on in one as well
                                 ("C-M-s" search-repeat-forward) ("C-M-r" search-repeat-backward)
                                 ("<down>" minibuffer-next-history) ("<up>" minibuffer-previous-history)
                                 ("M-r" search-toggle-regex) ("M-." search-insert-symbol)
                                 ("RET" search-exit) ("C-g" search-abort) ("ESC" search-abort)))
  (setf *search-repeat-map* (define-repeat-keys '(("C-s" search-next-match) ("C-r" search-previous-match))))
  (add-highlight-function 'lit-search-highlights :matches)
  (pushnew 'unlight-search *keyboard-quit-functions*)
  (pushnew 'forget-lit-search-of tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'search-cursor-colour *cursor-colour-functions*))
