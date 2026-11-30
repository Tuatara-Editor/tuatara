;;;; lisp/search/incremental.lisp --- Incremental search, regex by default, with match highlighting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-s and C-r search as you type for a regular expression, the pattern
;;;; typed in the minibuffer; M-r switches to literal text and back. The
;;;; prompt says what runs, as in "Regex search forward: ". Typed as
;;;; pattern/replacement/flags, it replaces on RET instead (substitute.lisp);
;;;; the matches it will replace are the ones highlighted. A region limits a
;;;; search to itself unless the string starts with %; M-%, C-z r q and NORMAL
;;;; state's r q and r r open this same prompt set up for replacing. On a file
;;;; of many gigabytes a search runs in parallel and gives way as soon as
;;;; another key is typed.

(in-package #:tuatara.defaults)

(defvar *search-keymap* (make-keymap :name "search")
  "The keys of an incremental search, before the minibuffer's: every other
key edits the text typed as in any question there.")

(define-record (search-state (:constructor make-search-state (origin direction regex &optional region preset filtering))
                            (:copier nil))
  "State of an incremental search. STRING is what has been typed so far.
DIRECTION is true when forward. REGEX is true when the pattern is a regular
expression rather than literal text. ORIGIN is where point was when it
started. REGION is the active region then as (START . END), or NIL. PRESET,
for a prompt opened for replacing (\\[query-replace]), is a plist whose :FLAGS
apply as though typed. Its :EVERY, true for \\[query-replace], replaces every
match and reads no prefix, a - or % at the start being part of the pattern.
Its :EVERY-AFTER-PERCENT, true for \\[replace-regexp], takes the scope from
what is selected, as f does, flags refused. PRESET is NIL otherwise. MATCH is
the current (START . END) or NIL. FAILING is true when the last search found
nothing. WRAPPED is true after continuing from the other end. STOPPED is the
offset a search began from when the next key cut it short, or NIL. BACKGROUND,
while a search goes on on a thread of its own, is (RESULT CANCEL): RESULT is a
cons whose car it fills, and CANCEL one whose car stops it. EXIT-WHEN-FOUND is
true when the search is to end once that thread has found its match. SLOW is
true when the pattern was found so slow on this text that one line held the
search up. The search then goes on in the background and lights no other
matches. HISTORY is the earlier
states, newest first, gone back to as what was typed is taken back. FILTERING
is, for a search that narrows a list (SEARCH-FILTER-REGEX), that list. For the
matches of a list's filters lit elsewhere (LIGHT-SEARCH-FILTERS), it is the
buffer they are lit in, its string then all pattern, a slash or a leading % in
it standing for itself. COUNT is how many matches there are and which the
current one is, as (KEY TOTAL ANCHOR BEFORE). KEY is what they were counted
for, and BEFORE how many come before the match starting at ANCHOR. COUNTING,
while they are counted on a thread of its own, is (KEY RESULT CANCEL).
COUNT-WORDS is what the prompt last said of the count. TALLY is, for a
replacement, its count of the matches it replaces (a PATTERN-COUNT). The last
slots are caches of the parsed string and its compiled pattern."
  (string "" :type string :documentation "The search string typed so far.")
  (direction t :documentation "True when searching forward.")
  (regex t :documentation "True when the pattern is a regular expression, NIL for literal text.")
  (origin 0 :type fixnum :documentation "Point when the search started.")
  (region nil :documentation "The region active when the search started, as (START . END), or NIL.")
  (preset nil :documentation "For a prompt opened for replacing, a plist with the :FLAGS that apply; else NIL.")
  (match nil :documentation "The current match as (START . END), or NIL.")
  (failing nil :documentation "True when the last search found nothing.")
  (wrapped nil :documentation "True once the search continued from the other end.")
  (stopped nil :documentation "Where a search that gave way to the next key began, or NIL.")
  (background nil :documentation "While the search goes on in the background, the work searching; else NIL.")
  (exit-when-found nil :documentation "True when the search ends once its search in the background is done.")
  (slow nil
        :documentation "True when the pattern was found too slow on this text to search for on the editor's thread.")
  (history '() :documentation "Earlier states, gone back to as what was typed is taken back.")
  (filtering nil :documentation "For a search that narrows a list, that list (or where its filters are lit); else NIL.")
  (count nil :documentation "The matches counted, a SEARCH-COUNT, or NIL.")
  (counting nil :documentation "While the matches are counted in the background, the work counting; else NIL.")
  (count-words nil :documentation "What the prompt last said of the count, kept while the matches are counted again.")
  (tally nil :documentation "For a replacement, its count of the matches it replaces (a PATTERN-COUNT), or NIL.")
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

(define-record (pattern-count (:constructor make-pattern-count ()) (:copier nil))
  "How many matches a pattern being typed has, counted in the background:
KEY, what was counted for, and TOTAL, how many; JOB, while counting, its
TUATARA.RUNTIME:BACKGROUND-WORK; WORDS, what was shown last; FILTER, the pattern last typed,
what it was typed as and its filter, (TEXT REGEX FILTER), made once
\(STRETCH-PATTERN-COUNT)."
  (key nil :documentation "What a PATTERN-COUNT counted for, or NIL.")
  (total nil :documentation "How many matches a PATTERN-COUNT found for its KEY, or NIL.")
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
still to wait. The second is what to show before the prompt: such as \"12\",
what it showed last until the new count comes, or \"\" before any or with
nothing to count."
  (let* ((job (pattern-count-job counter))
         (result (tuatara.runtime:background-work-value job)))
    (when result
      (setf (pattern-count-job counter) nil)
      (when (integerp (first result))
        (setf (pattern-count-key counter) (tuatara.runtime:background-work-key job)
              (pattern-count-total counter) (first result)))))
  (flet ((shown () (or (pattern-count-words counter) "")))
    (cond ((null key) (tuatara.runtime:stop-background-work (pattern-count-job counter)) (values nil ""))
          ((and (equal key (pattern-count-key counter)) (pattern-count-total counter))
           (tuatara.runtime:stop-background-work (pattern-count-job counter))
           (values nil (setf (pattern-count-words counter) (format nil "~d" (pattern-count-total counter)))))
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
                      (list (count-timed octets cancel (lambda () (funcall count (lambda () (car cancel)))))))
                    "tuatara pattern count" (editor-job-waker)))
             (values t (shown))))))

(defun count-in-stretches (rope matcher stretches &key every stop)
  "How many matches of MATCHER ROPE has in STRETCHES, (START . END) each: every
one (COUNT-LINE-MATCHES), or without EVERY the first on each line
\(COUNT-FIRST-PER-LINE); NIL once STOP answers true."
  (loop for (start . end) in stretches
        sum (multiple-value-bind (count status)
                (if every
                    (count-line-matches rope matcher start end :stop stop)
                    (count-first-per-line rope matcher start end :stop stop))
              (if status (return nil) count))))

(defun stretch-pattern-count (counter buffer stretches text regex &key every ends first-only)
  "STRETCH-COUNT of TEXT in STRETCHES of BUFFER as it is typed at a question,
or with FIRST-ONLY the first match on each line of them (COUNT-IN-STRETCHES),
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
    (pattern-count-update counter (and filter (list text regex every first-only stretches
                                                    (tuatara.buffer:buffer-text buffer)))
                          (loop for (start . end) in stretches sum (- end start))
                          (lambda (stop)
                            (if first-only
                                ;; SEARCH-FILTER is defined in a later file: called, not inlined
                                (count-in-stretches (tuatara.buffer:buffer-text buffer)
                                                    (locally (declare (notinline search-filter-matcher))
                                                      (search-filter-matcher filter))
                                                    stretches :stop stop)
                                (stretch-count buffer stretches filter :every every :ends ends :stop stop))))))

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
                                   (parse-search-line string regex
                                                      :prefix (not (getf (search-state-preset state) :every)))
                                   (make-search-line :pattern string)))))))))

(defconstant +search-light-reach+ (* 64 1024)
  "The most octets past the rows in sight that a look for the matches lit in a
frame may read (SEARCH-MATCHER with LIGHT): some milliseconds.")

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
         (thorough (or tuatara.syntax:*regex-thorough* (and (search-line-replacement line) t))))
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
        (and (getf (search-state-preset state) :every-after-percent)
             (plusp (length (search-line-flags line)))
             "no flags here")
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

(defun search-every-p (state)
  "True when STATE's replacement replaces every match in its scope, not only
the first on each line: for a command that replaces every match (:EVERY,
\\[query-replace]), or after - or % in front (PATTERN-PREFIX)."
  (or (getf (search-state-preset state) :every)
      (and (search-line-reach (search-line-of state)) t)))

(defun search-scope (state)
  "Values: where the text a replacement applies to starts and ends, words for
it, when it is made of several stretches, those, (START . END) in order, and
when it is a large rectangle, its BLOCK-SCOPE, the rows then the lines between
the start and the end.
For \\[replace-regexp] and \\[query-replace-regexp] (:EVERY-AFTER-PERCENT)
the whole buffer after a leading %, else what was selected as the prompt
opened, as f takes it (SELECTED-RANGES: the cursors, a block, banked lines,
the selection), else the line at point, its newline included. For the others
the region when one was active as the search began, else the whole buffer. Of
a narrowed buffer the whole buffer is the part shown, and nothing reaches past
it."
  (let* ((b (current-buffer))
         (whole (if (tuatara.buffer:buffer-narrowed-p b) "in the part shown" "in the buffer"))
         (region (search-region state))
         (preset (search-state-preset state)))
    (flet ((line-scope ()
             ;; the line the search began on
             (multiple-value-bind (start end) (line-with-its-end b (search-place b (search-state-origin state)))
               (values start end "on this line"))))
      (multiple-value-bind (low high) (tuatara.buffer:buffer-bounds b)
        (cond ((getf preset :every-after-percent)
               (let ((selected (getf preset :selected)))
                 (cond ((eq (search-line-reach (search-line-of state)) :buffer) (values low high whole))
                       ((locally (declare (notinline block-scope-p)) (block-scope-p selected))
                        (destructuring-bind (top high) (mapcar #'car (scope-positions selected))
                          (values (search-place b top) (search-place b high)
                                  (format nil "in ~a" (getf preset :selected-words)) nil selected)))
                       (selected
                        (values (search-place b (car (first selected))) (search-place b (cdr (car (last selected))))
                                (format nil "in ~a" (getf preset :selected-words))
                                (and (rest selected) selected)))
                       (t (line-scope)))))
              (region (values (search-place b (car region)) (search-place b (cdr region)) "in the region"))
              ((search-state-preset state) (values low high whole))
              (t (line-scope)))))))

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
to when it is made of several (SEARCH-SCOPE); NIL for one."
  (and (search-replacing-p state) (nth-value 3 (search-scope state))))

(defun search-block (state)
  "The large rectangle STATE's replacement is limited to, a BLOCK-SCOPE, or
NIL: one selected as the prompt opened, unless a leading % takes the buffer.
Its rows are read only as the replacement comes to them: nothing in it is
counted, lit or gone to while the pattern is typed."
  (let ((selected (getf (search-state-preset state) :selected)))
    (and (locally (declare (notinline block-scope-p)) (block-scope-p selected))
         (not (eq (search-line-reach (search-line-of state)) :buffer))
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
or that a slow pattern is still being searched for; which match is current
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
                (and (search-state-filtering state) (filtering-slowly-p (search-state-filtering state))
                     "slow pattern: still filtering")))))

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
given; each call answers whether a key is waiting (never with KEYS false, so
that the work is finished before a key typed after it is read), or with
BUDGET, seconds, whether they have passed, :BUDGET then.
While recorded keys play only \\`C-g' stops it, which stops the play too,
other keys waiting till the play is over (QUIT-WHILE-PLAYING-P)."
  (let ((editor *editor*) (shown nil)
        (show-at (tuatara.runtime:deadline-in *search-notice-delay*))
        (until (and budget (tuatara.runtime:deadline-in budget))))
    (lambda ()
      (when (and doing (not shown) (tuatara.runtime:deadline-passed-p show-at))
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

(defun search-in-background (state find)
  "Go on with STATE's search on a thread of its own: FIND, a function of a
function to ask now and then whether to give way, gives the match as
MATCHER-SEARCH does; the editor woken when it is done, and the match taken in
by SEARCH-TAKE-IN. FIND reads only what does not change while it runs."
  (cancel-background-search state)
  (setf (search-state-background state)
        (tuatara.runtime:start-background-work
         nil
         (lambda (cancel)
           (multiple-value-bind (start end) (funcall find (lambda () (car cancel)))
             (list :done start end)))
         "tuatara search" (editor-job-waker))))

(defun search-take-in (state)
  "Take in what STATE's search in the background found, once it is done: the
match, point moved to it, or the search failing. True when it was taken in."
  (let ((found (tuatara.runtime:background-work-value (search-state-background state))))
    (when found
      (setf (search-state-background state) nil)
      (destructuring-bind (kind start &optional end) found
        (cond ((eq kind :error) (message "Search failed: ~a" start) (setf (search-state-failing state) t))
              (start (setf (search-state-match state) (cons start end) (search-state-failing state) nil)
                     (goto (if (search-state-direction state) end start)))
              (t (setf (search-state-failing state) t))))
      t)))

(define-record (search-count (:constructor make-search-count (for total anchor through)) (:copier nil))
  "The matches of a search counted FOR what SEARCH-COUNT-KEY gives: TOTAL, how
many one scan of the text searched finds, and THROUGH, how many of them start
at or before ANCHOR, where the match the search stands at starts. That is
the place of that match among them; of a match the scan does not find, one
found from where the search began and lying across two of the scan's, the
place of the scan's match it begins in. So the place is never past TOTAL."
  (for nil :read-only t :documentation "What the matches of a SEARCH-COUNT were counted for (SEARCH-COUNT-KEY).")
  (total 0 :read-only t :documentation "How many matches a SEARCH-COUNT found.")
  (anchor nil :read-only t :documentation "Where the match a SEARCH-COUNT tells the place of starts, or NIL.")
  (through 0 :read-only t :documentation "How many matches start at or before a SEARCH-COUNT's ANCHOR."))

(defun search-count-hidden (count)
  "What of the text search filters hid when COUNT, a SEARCH-COUNT, was counted."
  (third (search-count-for count)))

(defun search-count-key (state)
  "What STATE's matches are counted for: the pattern as it is read, the text
searched and what of it search filters hide."
  (list (search-key state) (multiple-value-list (search-bounds state))
        (tuatara.display:hidden-bounds (current-buffer))))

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
  "Which match STATE's search is at, from its count (SEARCH-STATE-COUNT), or
NIL when that is to be counted again: the place of the match last counted
for moved by the matches counted between the two, while they stand within
*SEARCH-COUNT-NEAR* of each other. Never less than 1 nor more than the
count's total."
  (let ((count (search-state-count state))
        (start (car (search-state-match state))))
    (when (and count (equal (search-count-for count) (search-count-key state)))
      (let ((anchor (search-count-anchor count)) (through (search-count-through count)))
        (flet ((place (through) (min (search-count-total count) (max 1 through))))
          (cond ((null anchor) nil)
                ((= start anchor) (place through))
                ((<= (abs (- start anchor)) *search-count-near*)
                 (let* ((rope (tuatara.buffer:buffer-text (current-buffer)))
                        (bound (nth-value 1 (search-bounds state)))
                        (from (min start anchor))
                        ;; from the earlier of the two through the later: the scan finds the earlier first
                        (between (count-line-matches rope (search-matcher state) from
                                                     (min bound (tuatara.text:rope-next-boundary
                                                                 rope (max start anchor)))
                                                     :bound bound :hidden (search-count-hidden count)))
                        (through (if (> start anchor) (+ through (1- between)) (- through (1- between)))))
                   ;; a count of its own: an earlier state keeps the one it had
                   (setf (search-state-count state)
                         (make-search-count (search-count-for count) (search-count-total count) start through))
                   (place through)))))))))

(defun update-search-count (state)
  "Keep STATE's count of matches (SEARCH-STATE-COUNT) up to date while it is a
search standing at a match, or failing (how many there are then, wherever they
stand). It takes in a count done in the background. It starts one, on a thread
of its own, when the pattern or the text searched has changed since, or the
match is far from the one counted for (SEARCH-COUNT-PLACE). Going from match to
match counts only the matches between. Nothing is kept for each match, so
millions of them take no memory. A count of a pattern changed waits till typing
pauses (*TYPING-PAUSE*). True while one goes on, or the seconds still to wait."
  (when (search-replacing-p state)
    (return-from update-search-count (update-replace-count state)))
  (let* ((counting (search-state-counting state))
         (result (tuatara.runtime:background-work-value counting)))
    (when result
      (setf (search-state-counting state) nil)
      (unless (eq (first result) :error)
        (destructuring-bind (total anchor through) result
          (setf (search-state-count state)
                (make-search-count (first (tuatara.runtime:background-work-key counting))
                                   (or total (search-count-total (search-state-count state))) anchor through))))))
  (let ((match (search-state-match state))
        (failing (search-state-failing state)))
    (if (or (search-replacing-p state) (search-state-filtering state) (search-state-background state)
            (search-problem state) (and (null match) (not failing)))
        (progn (tuatara.runtime:stop-background-work (search-state-counting state)) nil)
        (let* ((key (search-count-key state))
               (start (and (not failing) (car match)))
               (known (and (search-state-count state) (equal key (search-count-for (search-state-count state))))))
          (cond ((and known (or failing (search-count-place state))) nil)
                ((and (search-state-counting state)
                      (equal (list key start) (tuatara.runtime:background-work-key (search-state-counting state))))
                 t)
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
                                     (flet ((count-to (to)
                                              ;; the matches of one scan from LOW to HIGH that start before TO
                                              (multiple-value-bind (count status)
                                                  (count-line-matches rope matcher low to
                                                                      :bound high :hidden hidden
                                                                      :stop (lambda () (car cancel)))
                                                (if status (return-from counting (list :error status)) count))))
                                       (if (null start)
                                           (list (count-to high) nil nil)
                                           ;; the total stands while only the match moved; the scan's
                                           ;; matches up to the one at hand, that one counted
                                           (list (and (not known) (count-to high)) start
                                                 (count-to (min high (tuatara.text:rope-next-boundary
                                                                      rope start))))))))))
                              "tuatara search count" (editor-job-waker)))))
                   t))))))

(defun update-replace-count (state)
  "Keep the count of the matches STATE's replacement replaces up to date
\(PATTERN-COUNT-UPDATE): every match in its scope when it replaces every one
\(SEARCH-EVERY-P), else the first on each line. True while it counts,
or the seconds still to wait."
  (let ((counter (or (search-state-tally state) (setf (search-state-tally state) (make-pattern-count)))))
    (multiple-value-bind (low high words pieces block) (search-scope state)
      (declare (ignore words))
      (let* ((matcher (and (not block) (not (search-problem state))
                           (plusp (length (search-line-pattern (search-line-of state))))
                           (search-matcher state)))
             (every (search-every-p state))
             (stretches (or pieces (list (cons low high))))
             (rope (tuatara.buffer:buffer-text (current-buffer))))
        (multiple-value-bind (going words)
            (pattern-count-update counter (and matcher (list (search-key state) stretches every rope))
                                  (loop for (a . z) in stretches sum (- z a))
                                  (lambda (stop) (count-in-stretches rope matcher stretches :every every :stop stop)))
          (setf (search-state-count-words state) words)
          going)))))

(defun search-count-words (state)
  "What STATE's question shows before its prompt, as a completing read shows its
count. For a search it is which match it is at and how many there are, \"3/12\"
\(0/12 past the last, 0/0 with none). For a filter it is what it leaves of the
list or file, \"100/300\" (FILTER-COUNT-FIGURES). For a replacement it is how
many matches it replaces, \"12\" (UPDATE-REPLACE-COUNT). Until they are counted
again it is what it showed last. It is \"\" while there is none to show, keeping
its place."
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
                    (cond ((search-problem state) "")
                          ((search-state-failing state)
                           ;; past the last match, or none at all: how many there are
                           (if (and count (equal (search-count-for count) (search-count-key state)))
                               (format nil "0/~d" (search-count-total count))
                               ""))
                          ((null match) "")
                          (place (format nil "~d/~d" place (search-count-total count)))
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

(defun search-find (state from)
  "Search for STATE's pattern from byte FROM in its direction, within a
replacement's scope when there is one; update the match and failing flag and
move point to the match. A search that gave way to a waiting key changes
nothing but STOPPED. A pattern that does not compile keeps the last match. A
search longer than a moment, or held up by one line longer than
TUATARA.RUNTIME:*SLOW-CALL-SECONDS* (a slow pattern, SLOW then), goes on in
the background while the question is open; while recorded keys play it runs
here to its end, \\`C-g' stopping it and the play."
  (let* ((b (current-buffer)) (rope (tuatara.buffer:buffer-text b)) (line (search-line-of state)))
    (setf (search-state-stopped state) nil)
    (cancel-background-search state)
    (cond ((search-state-filtering state) (filter-list-as-typed state))
          ((search-problem state) nil)
          ((or (zerop (length (search-line-pattern line))) (search-block state))
           (setf (search-state-match state) nil (search-state-failing state) nil))
          (t
           (let ((matcher (search-matcher state)))
             (multiple-value-bind (low high) (search-bounds state)
               (let* ((from (max low (min from high)))
                      (forward (search-state-direction state))
                      (pieces (search-pieces state))
                      (hidden (tuatara.display:hidden-bounds b)))
                 (flet ((find-match (stop)
                          (pieces-search pieces hidden rope matcher from (if forward high low) forward high stop)))
                   (multiple-value-bind (start end)
                       (tuatara.runtime:stoppable-work ((list nil) :slow (and (not (keys-playing-p))
                                                                              tuatara.runtime:*slow-call-seconds*))
                         (find-match (search-stopper state (and (not (search-count-shown-p state)) "searching")
                                                     (and *search-in-loop* (not (keys-playing-p))
                                                          *search-foreground-seconds*))))
                     (setf (search-state-slow state) (eq end :slow))
                     (cond ((and (member end '(:stopped :slow)) *search-in-loop*
                                 (not (key-waiting-p)) (not (keys-playing-p)))
                            ;; longer than a moment, no key waiting: on in the background
                            (search-in-background state #'find-match))
                           ((and (eq end :slow) (not *search-in-loop*))
                            (message "The pattern is slow here: ~
\\[regex-search-forward] searches for it in the background"))
                           ((member end '(:stopped :slow)) (setf (search-state-stopped state) from))
                           (start (setf (search-state-match state) (cons start end) (search-state-failing state) nil)
                                  (goto (if forward end start)))
                           (t (setf (search-state-failing state) t))))))))))))

(defun search-start-offset (state)
  "Where STATE's search begins while it has no match: the origin; for a search
limited to the region, the region's start going forward and its end going back."
  (if (and (search-region state) (not (search-replacing-p state)) (not (search-keeps-region-p state)))
      (multiple-value-bind (low high) (search-bounds state)
        (if (search-state-direction state) low high))
      (search-state-origin state)))

(defun search-again (state)
  "Search after STATE's string changed: from the current match's start (going
forward) or end (going backward), or when there is none from where the search
begins (SEARCH-START-OFFSET). For a replacement, from the origin within its
scope, then from the scope's other end."
  (let ((match (search-state-match state)))
    (cond ((search-replacing-p state)
           (setf (search-state-wrapped state) nil)
           (search-find state (search-state-origin state))
           (when (and (search-state-failing state) (not (search-state-stopped state)))
             (multiple-value-bind (low high) (search-bounds state)
               (search-find state (if (search-state-direction state) low high)))))
          ((null match) (search-find state (search-start-offset state)))
          ((search-state-direction state) (search-find state (car match)))
          (t (search-find state (cdr match))))))

(defun search-key (state)
  "What decides where STATE's matches are: the pattern, how it is read, the
scope and the case flags. Typing into the replacement changes none of it."
  (let ((line (search-line-of state)))
    (list (search-line-pattern line) (search-state-regex state)
          (and (search-replacing-p state) t) (search-line-reach line)
          (search-line-fold line (search-state-regex state)))))

(defvar *search-lit* nil
  "The last search that ended at a match, whose matches stay lit after
\\<search>\\[search-exit] while *SEARCH-LIT-SHOWN*: (STATE . BUFFER), or NIL.")

(defvar *search-lit-shown* nil
  "True while the matches of the last search (*SEARCH-LIT*) are lit: from its
\\<search>\\[search-exit] till \\[keyboard-quit]; \\[search-toggle-highlight] turns it.")

(defun search-highlights (editor window rows)
  "Highlight function: while a search runs, its matches in ROWS (SEARCH-RANGES),
the current one too, and outside its scope dimmed. Only windows showing the
buffer searched show them."
  (declare (ignore editor))
  (let ((state *search*))
    (when (and state (plusp (length rows)) (eq (tuatara.display:window-buffer window) (current-buffer)))
      (search-ranges state window rows :current t :scope t))))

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

(define-command search-toggle-highlight ()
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

(defun matches-in-view (state rope matcher stretches low high &key texts)
  "STATE's matches of MATCHER in ROPE that start within STRETCHES, (START .
END) in order, and end by HIGH, as lists (START END TEXT GROUPS), in order,
TEXT and GROUPS only with TEXTS. For a replacement, only those it replaces
\(CHANGES-IN-VIEW): within its pieces, each searched as the replacement
searches it, and the first on each line unless it replaces every one, each
stretch then looked through from its line's start, not before LOW or its
piece's start. As a second value :SLOW, the matches NIL, when the pattern is
too slow on this text to find them in a moment. The one way the matches lit on
screen and the replacements shown beside them are found."
  ;; a large rectangle's rows are read only as the replacement comes to them
  (when (search-block state) (return-from matches-in-view nil))
  (let* ((all (or (not (search-replacing-p state)) (search-every-p state)))
         (pieces (coerce (search-pieces state) 'simple-vector))
         (n (length pieces)))
    (flet ((first-piece (position)
             ;; the index of the first piece ending after POSITION
             (tuatara.runtime:bisect (mid 0 n) (<= (cdr (svref pieces mid)) position))))
      (changes-in-view rope
                       (lambda (function from to)
                         (let ((bound (if (plusp n) (cdr (svref pieces (first-piece from))) high)))
                           (stretch-matches (lambda (s e m g) (funcall function s e m g) nil)
                                            rope matcher from to (= to bound) texts nil bound)))
                       (if (plusp n)
                           ;; the stretches cut to the pieces, each piece searched on its own
                           (loop for (start . end) in stretches
                                 nconc (loop for i from (first-piece start) below n
                                             for (p-start . p-end) = (svref pieces i)
                                             while (< p-start end)
                                             when (< (max start p-start) (min end p-end))
                                               collect (cons (max start p-start) (min end p-end))))
                           stretches)
                       all
                       :low (if (plusp n) (lambda (start) (car (svref pieces (first-piece start)))) low)
                       :keep #'list))))

(defun search-ranges (state window rows &key current scope)
  "STATE's matches in ROWS of WINDOW as highlight ranges: with CURRENT its
current match with :search-current, the others with :search-other. For a
replacement, only the matches it will replace: those in its scope, and
without - or % in front the first on each line; while its question is open
\(REPLACE-GOING-P), with :replace-going, what takes their place shown beside
them once the replacement is typed (SHOW-REPLACE-PREVIEW), the one asked at
first still :search-current when each is asked at. With SCOPE, when the search
or replacement is limited to a line or the region, the text outside it is
shown with :search-outside-scope."
  (let* ((rope (tuatara.buffer:buffer-text (tuatara.display:window-buffer window)))
         (line (search-line-of state))
         (from (tuatara.display:row-start (aref rows 0)))
         (to (tuatara.display:row-end (aref rows (1- (length rows)))))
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
                               low high)
            ;; too slow on the lines shown: the current match alone is lit from now on
            (when (eq cut :slow) (setf (search-state-slow state) t))
            (dolist (m found)
              (unless (or (<= (second m) from) (and match (= (first m) (car match))))
                (push (list (first m) (second m) (if preview :replace-going :search-other)) ranges)))))))
    (when match
      (push (list (car match)
                  (cdr match)
                  (if (and preview (not (find #\c (search-flags state)))) :replace-going :search-current))
            ranges))
    ;; dim what lies outside a limited scope; first in the list, so matches win
    (when scope
      (multiple-value-bind (low high) (search-bounds state (tuatara.display:window-buffer window))
        (when (< high to) (push (list (max from high) to :search-outside-scope) ranges))
        (when (< from low) (push (list from (min low to) :search-outside-scope) ranges))
        (loop for (a b) on (search-pieces state)
              when (and b (< (cdr a) (car b)) (< (cdr a) to) (> (car b) from))
                do (push (list (max from (cdr a)) (min to (car b)) :search-outside-scope) ranges))))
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
          (multiple-value-bind (found status) (matches-in-view state rope matcher (list (cons from to)) low high
                                                               :texts (or regex (matcher-fold matcher)))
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
  "Remember the state before a change, to go back to as what was typed is taken back."
  (push (list (search-state-string state) (search-state-regex state) (search-state-direction state)
              (search-state-match state) (search-state-failing state) (search-state-wrapped state)
              (search-state-stopped state) (point))
        (search-state-history state)))

(defun search-afresh (state)
  "Have STATE's next search begin where the search began, its match and its
going round the end forgotten."
  (setf (search-state-match state) nil (search-state-wrapped state) nil))

(defun search-set-string (state string &key afresh)
  "Make STRING STATE's string and search again, unless only the replacement
or the flags other than i and I changed; AFRESH, from where the search
began rather than from its match."
  (search-push-history state)
  (let ((before (search-key state)))
    (when afresh
      (search-afresh state))
    (setf (search-state-string state) string)
    (unless (and (equal before (search-key state)) (not (search-state-stopped state)))
      (search-again state))))

(defun search-text-changed (state text)
  "The text typed in STATE's question is now TEXT: taken back to a string the
search had before, the search goes back to that state, its match and point;
added to at its end, the search goes on from its match; changed elsewhere,
it searches for TEXT from where it began (SEARCH-SET-STRING)."
  (setf *last-typed* (get-internal-real-time))
  (let ((old (search-state-string state)))
    (cond ((and (< (length text) (length old)) (string= text old :end2 (length text))
                (find text (search-state-history state) :key #'first :test #'string=))
           (loop until (string= (search-state-string state) text)
                 do (search-step-back state)))
          ((and (<= (length old) (length text)) (string= old text :end2 (length old)))
           (search-set-string state text))
          (t (search-set-string state text :afresh t)))))

(defun search-type (text)
  "Add TEXT to the end of what is typed in the search's question, as though
typed there."
  (setf (editor-minibuffer-point *editor*) (length (editor-minibuffer-text *editor*)))
  (minibuffer-insert text))

(defun search-repeat (state forward)
  "Go to the next match in direction FORWARD from beyond the current one, the
search keeping its own direction for what is typed after; with an empty
string, search again for the last search (*LAST-SEARCH*), of the kind it was,
written as STATE's question reads it (PATTERN-AS-ASKED); when failing, wrap
around to the other end (of a replacement's scope, when there is one)."
  (search-push-history state)
  (when (and (zerop (length (search-state-string state))) *last-search*)
    (let* ((regex (pattern-entry-regex *last-search*))
           (string (apply #'pattern-as-asked *last-search* :regex regex (search-asked-keys state))))
      (setf (search-state-regex state) regex
            (search-state-string state) string)
      ;; shown in its question, to be edited there
      (when (and (eq state *search*) (editor-minibuffer-active *editor*))
        (setf (editor-minibuffer-text *editor*) (copy-seq string)
              (editor-minibuffer-point *editor*) (length string)))))
  (let ((match (search-state-match state))
        (own (search-state-direction state)))
    (setf (search-state-direction state) forward)
    (unwind-protect
         (multiple-value-bind (low high) (search-bounds state)
           (cond ((search-state-failing state)
                  (setf (search-state-wrapped state) t)
                  (search-find state (if forward low high)))
                 ((and match forward (= (car match) (cdr match)))
                  ;; from an empty match, on from the character after it: never the same one again
                  (let ((next (tuatara.buffer:buffer-forward-char (current-buffer) (cdr match) 1)))
                    (if (and (> next (cdr match)) (<= next high))
                        (search-find state next)
                        (setf (search-state-failing state) t))))
                 (match (search-find state (if forward (cdr match) (car match))))
                 (t (search-find state (search-start-offset state)))))
      (setf (search-state-direction state) own))))

(defun search-step-back (state)
  "Undo the last change to the search, back to the state before it. A state
whose search the next key cut short is searched again. A list being narrowed
is narrowed again by the shorter pattern, point staying on its entry: the
list's text has changed since, so where point was then means nothing now."
  (let ((previous (pop (search-state-history state))))
    (when previous
      (destructuring-bind (string regex direction match failing wrapped stopped point) previous
        (setf (search-state-string state) string (search-state-regex state) regex
              (search-state-direction state) direction (search-state-match state) match
              (search-state-failing state) failing (search-state-wrapped state) wrapped
              (search-state-stopped state) nil)
        (cond ((search-state-filtering state) (filter-list-as-typed state))
              (t (goto point)
                 (when stopped (search-find state stopped))))))))

(defun search-toggle (state)
  "Switch STATE between a regular expression and literal text, and search again
from as far before its match as the pattern is long, never from before where
the search began: read the other way, the pattern may match a little earlier,
and a match further on stays the one found. Without a match, the search starts
again from where it began."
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
           (search-find state (search-state-stopped state))
           (cond ((search-state-background state) (setf (search-state-exit-when-found state) t) nil)
                 ((search-state-stopped state) nil)
                 (t t)))
          (t t))))

(defun search-carry-out (state)
  "Finish STATE once its question has ended with \\<search>\\[search-exit]
\(SEARCH-READY-TO-END-P): a filter is kept on its list; a replacement is
carried out (RUN-SUBSTITUTION); a search ends at its match, a fold hiding it
opened, or says it found nothing."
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
                               (search-state-origin state) :flags (search-flags state) :all (search-every-p state)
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
               (cond ((not (search-state-failing state)))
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
  "Before STATE's question is drawn, and whenever the editor is woken: take
in what the search in the background found, ending the question when
\\<search>\\[search-exit] waits for it; show a region the search is limited to as
its scope; take in what a list narrowed in the background left; keep the
count of matches up to date (UPDATE-SEARCH-COUNT). Three values, as
READ-STRING's UPDATE gives them: true while work for it goes on in the
background, its prompt saying how things stand, and which match is current
and how many there are (SEARCH-COUNT-WORDS)."
  (when (and (search-take-in state) (search-state-exit-when-found state))
    (setf (search-state-exit-when-found state) nil)
    (finish-minibuffer))
  ;; a region the search is limited to shows as its scope, not as a
  ;; selection that moving point would reshape
  (when (search-state-region state)
    (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) (search-keeps-region-p state)))
  (let ((filtering (and (search-state-filtering state) (take-in-filter-jobs (search-state-filtering state))))
        (counting (update-search-count state)))
    (values (or (search-state-background state) filtering counting) (search-prompt state) (search-count-words state))))

(defun search-loop (state &optional offered)
  "Run the incremental search: its string is typed in the minibuffer, OFFERED
there first, selected, when given, and searched for at once; the
buffer searched (or the list narrowed) at each change of it, the keys of
*SEARCH-KEYMAP* before the minibuffer's, the patterns typed before
\(*PATTERN-HISTORY*) brought back with \\<minibuffer>\\[minibuffer-previous-history] and \\[minibuffer-next-history].
\\<search>\\[search-exit] carries it out (SEARCH-CARRY-OUT); \\[search-abort]
goes back to where it began; what was typed is kept in the history either way."
  (let* ((editor *editor*) (*search-in-loop* t)
         (filtering (search-state-filtering state))
         (unpreview (and (search-replacing-p state) (show-replace-preview state (current-buffer)))))
    (setf *search* state *search-lit-shown* nil)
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
keys PREFIX, PARSED and FLAGS, a prefix, a replacement and flags read when it
was opened for replacing and reads them."
  (let ((preset (search-state-preset state)))
    (list :prefix (and preset (not (getf preset :every)))
          :parsed (and preset t)
          :flags (and preset (not (getf preset :every-after-percent))))))

(defun search-patterns-as-asked (state)
  "The patterns typed before as STATE's prompt reads them now
\(PATTERNS-AS-ASKED): a regular expression or plain text as it stands, with a
prefix and a replacement when it was opened for replacing and reads them."
  (apply #'patterns-as-asked :regex (search-state-regex state) (search-asked-keys state)))

(defun keep-searched-pattern (state)
  "Keep what was typed at STATE's prompt among the patterns typed before
\(KEEP-TYPED-PATTERN), as its line was read: prefix, pattern, replacement and
flags."
  (when (plusp (length (search-state-string state)))
    (keep-typed-pattern (search-line-entry (search-line-of state) (search-state-regex state)))))

(defun search-go-back (state)
  "\\<search>\\[search-abort]: return to where STATE began, with the region
active again if it was; a list it narrowed shows again what the filters kept
before it leave."
  (when (search-state-filtering state) (drop-typed-filter (search-state-filtering state)))
  (goto (search-state-origin state))
  (when (search-state-region state)
    (setf (tuatara.buffer:buffer-mark-active-p (current-buffer)) t)))

(defparameter *symbol-search-reach* (* 64 1024)
  "The most octets either side of point the symbol a search suggests is looked
for over (SYMBOL-SEARCH-TEXT): one running further is not suggested, never cut.")

(defun symbol-search-text (position regex &key (parsed t) prefix)
  "The symbol at POSITION in the current buffer, written for the search's
prompt (SEARCH-QUOTE), whole symbols only when REGEX; PARSED true when the
prompt reads a pattern and a replacement, PREFIX when it reads a prefix and
the symbol goes at its start. NIL when there is no symbol there.
Looked for no further than *SYMBOL-SEARCH-REACH* octets either way
\(WORD-BOUNDS-AT): one running further is never cut short, which would search
for what is not there; NIL then, and said so."
  (let* ((buffer (current-buffer))
         (reach *symbol-search-reach*)
         (size (tuatara.buffer:buffer-size buffer)))
    (multiple-value-bind (start end)
        (word-bounds-at buffer position (lambda (c) (symbol-char-p c buffer)) reach)
      (cond ((>= start end) nil)
            ;; the run reaches the edge of what was looked at, a character's octets aside: it goes on
            ((or (and (> (- position reach) 0) (<= start (+ (- position reach) 4)))
                 (and (< (+ position reach) size) (>= end (- (+ position reach) 4))))
             (message "The symbol at point runs past ~a either way: not suggested" (octets-words reach))
             nil)
            (t (search-quote (tuatara.buffer:buffer-string buffer :start start :end end) regex
                             :whole t :parsed parsed :prefix prefix))))))

(defun search-insert-symbol-text (state)
  "The symbol where STATE began, written for its prompt (SYMBOL-SEARCH-TEXT)
to go after what is typed there."
  (symbol-search-text (search-state-origin state) (search-state-regex state)
                      :parsed (search-replacing-p state)
                      :prefix (and (getf (search-asked-keys state) :prefix)
                                   (zerop (length (search-state-string state))))))

(defun search-start (forward regex &key preset filtering suggest)
  "Begin an incremental search from point in direction FORWARD, for a regular
expression when REGEX is true, else for literal text. PRESET opens the prompt
for replacing (see SEARCH-STATE). With FILTERING, or in a list whose
searches filter it (SET-SEARCH-FILTERING), what is typed narrows the list to
the entries it matches instead (SEARCH-FILTER-REGEX). With SUGGEST and no
region active, the symbol at point is offered as the pattern, selected, so
that typing takes its place (SYMBOL-SEARCH-TEXT)."
  (let* ((b (current-buffer))
         (filtering (or filtering (and (not preset) (search-filters-list-p b :searches) b)))
         (region (when (and (not filtering) (tuatara.buffer:buffer-mark-active-p b))
                   (multiple-value-bind (start end) (tuatara.buffer:buffer-region b)
                     (and start (cons start end)))))
         (offered (and suggest (not region)
                       (symbol-search-text (point) regex :parsed (and preset t)
                                                         :prefix (and preset (not (getf preset :every)))))))
    (if (getf preset :every-after-percent)
        ;; what f would act on, kept for the scope: the cursors, a block, banked lines, the selection
        (multiple-value-bind (ranges words) (selected-ranges (prefix-argument))
          (search-loop (make-search-state (point) forward regex region
                                          (list* :selected ranges :selected-words words preset)
                                          filtering)
                       (and (null ranges) offered)))
        (search-loop (make-search-state (point) forward regex region preset filtering) offered))))

(define-command regex-search-forward ()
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
of up to a megabyte."
  (search-start t t))

(define-command regex-search-backward ()
  "Search backward as you type for a regular expression; keys, replacing and
the limit on matches of more than 4 KB as in regex-search-forward.
\\[regex-search-backward-thorough] finds every match of up to a megabyte."
  (search-start nil t))

(define-command literal-search-forward ()
  "Search forward as you type for literal text: keys as in regex-search-forward,
nothing typed special. \\[query-replace] replaces literal text."
  (search-start t nil))

(define-command literal-search-backward ()
  "Search backward as you type for literal text; see literal-search-forward."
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
    (if (null state)
        (message "No search to go on with")
        (progn
          (setf (search-state-failing state) nil)
          (search-repeat state forward)
          (when (search-state-failing state)
            ;; no more that way: from the other end
            (search-repeat state forward)
            (if (search-state-failing state)
                (progn (message "No match for ~a" (search-state-string state))
                       (note-command-failed))
                (message "Wrapped to the ~:[end~;start~]" forward)))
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

(define-command search-toggle-regex ()
  "During a search, or a search of files (\\[search-in-files]): switch between a
regular expression and literal text."
  (cond (*search* (search-toggle *search*))
        (*toggle-pattern-kind* (funcall *toggle-pattern-kind*))))

(define-command search-insert-symbol ()
  "During a search: add the symbol at point where the search began to the
search string, in a regular expression as a whole symbol, never found inside
a longer one."
  (when *search*
    (let ((text (search-insert-symbol-text *search*)))
      (if text (search-type text) (message "No symbol at point")))))

(define-command query-replace ()
  "Replace literal text, asking at each match: \\`y' replaces, \\`n' skips, \\`!'
replaces all the rest, \\`.' replaces and stops, \\`q' stops. Opens the search
prompt set up for replacing, at every match in the region when one is active,
else in the whole buffer: type the text, \\<search>\\[search-exit] (or /), the
replacement, \\[search-exit]. Everything before the / is the text, a - or %
at its start too. Flags after a second /: n counts, i and I ignore and heed case.
\\[search-toggle-regex] switches to a regular expression. A match in folded
text is asked at too: its fold is opened first, so that it is seen, and the
other folds stay as they are."
  (search-start t nil :preset '(:flags "c" :every t)))

(define-command query-replace-regexp ()
  "Replace a regular expression as \\[replace-regexp] does, asking at each
match: \\`y' replaces, \\`n' leaves it and goes to the next, \\`!' replaces all
the rest, \\`.' replaces and stops, \\`q' stops. What is asked at follows the
first character of the pattern: without a prefix the first match on the
line at point, or on each selected line; with - in front, -pattern/replacement,
every match on the line or in the selected text; with % in front, every match
in the whole buffer, whatever is selected. \\- and \\% at the start
stand for a - and a % themselves. No flags, a / in the pattern or the
replacement written \\/; the word or symbol at point offered as the pattern,
selected. & and \\1 in the replacement stand for the match and its first
group. How many matches there are to ask at shows before the prompt as the
pattern is typed. A match in folded text is asked at too, its fold opened
first. Every match of up to a megabyte is found, however many lines it runs
across, as \\[regex-search-forward-thorough] finds them: a search may miss a
long match, a replacement does not."
  (search-start t t :preset '(:flags "c" :every-after-percent t) :suggest t))

(define-command replace-regexp ()
  "Replace a regular expression, as one edit: pattern/replacement, typed on
one line or in two parts, as \\<search>\\[search-exit] after the pattern types the /
before the replacement. What is replaced follows the first character of the
pattern, as \\<normal>\\[split-selection] takes it: without a prefix the first
match on the line at point, its newline included (so \\n in the pattern joins
it to the next), or on each selected line; with - in front,
-pattern/replacement, every match on the line or in the selected text; with
% in front, %pattern/replacement, every match in the whole buffer, whatever is
selected. \\- and \\% at the start stand for a - and a
% themselves. It takes no flags, a / in the pattern or the replacement
written \\/: \\[query-replace-regexp] asks at each match, and \\[query-replace]
counts with text//n. & and \\1 in the replacement stand for the match and its
first group. How many matches it replaces shows before the prompt as the
pattern is typed.
On a word or symbol, with no region, it is offered as the pattern (as whole
words), selected: \\<search>\\[search-exit] takes it, typing takes its place. The
matches in folded text are replaced too, the folds kept folded. Every match
of up to a megabyte is found, however many lines it runs across, as
\\[regex-search-forward-thorough] finds them: a search may miss a long match,
a replacement does not."
  (search-start t t :preset '(:flags "" :every-after-percent t) :suggest t))

;;; Thorough: every match of up to a megabyte found whole

(defmacro define-thorough-command (name plain doc)
  "Define the command NAME, documented by DOC, as the command PLAIN with every
match of up to a megabyte found whole (TUATARA.SYNTAX:*REGEX-THOROUGH*)."
  `(define-command ,name ()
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
its place, in the init file: (bind-key \"C-s\" 'regex-search-forward-thorough).")

(define-thorough-command regex-search-backward-thorough regex-search-backward
  "Search backward as regex-search-backward does, finding every match of up to a
megabyte whole however many lines it spans, with the cost and the limit of
regex-search-forward-thorough: a match of more than a megabyte is still cut
short, or missed when it needs text further on.")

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
                                 ("<down>" minibuffer-next-history) ("<up>" minibuffer-previous-history)
                                 ("M-r" search-toggle-regex) ("M-." search-insert-symbol)
                                 ("RET" search-exit) ("C-g" search-abort) ("ESC" search-abort)))
  (setf *search-repeat-map* (define-repeat-keys '(("C-s" search-next-match) ("C-r" search-previous-match))))
  (add-highlight-function 'lit-search-highlights :matches)
  (pushnew 'unlight-search *keyboard-quit-functions*)
  (pushnew 'forget-lit-search-of tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'search-cursor-colour *cursor-colour-functions*))
