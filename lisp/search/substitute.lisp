;;;; lisp/search/substitute.lisp --- Replacing from the search prompt: pattern/replacement/flags.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A prompt opened for replacing reads what is typed as
;;;; pattern/replacement[/flags], and every match in the scope is replaced: what
;;;; is selected, or the line at point. A match that folded text hides is
;;;; replaced too, the fold kept; asked at, its fold is opened first. Every
;;;; replacement is one edit batch, so one undo takes it back. When the pattern
;;;; ignored case, each replacement takes the letter case of what it replaces.

(in-package #:tuatara.defaults)

(defvar *last-search* nil
  "The most recent search or replacement, a PATTERN-ENTRY, or NIL before the
first: an empty \\[regex-search-forward] \\<search>\\[search-repeat-forward]
searches for it again, and a replacement typed with an empty pattern, /new,
uses its pattern.")

(define-record (search-line (:constructor make-search-line (&key pattern replacement flags problem))
                           (:copier nil))
  "A search string read as pattern[/replacement[/flags]]: the PATTERN, the
REPLACEMENT after an unescaped / (NIL when there is none, for a plain
search), the FLAGS after a second /, and PROBLEM, the reason the string
cannot be used yet, or NIL."
  (pattern "" :type string :documentation "The pattern of a search line.")
  (replacement nil :documentation "The replacement of a search line, or NIL for a plain search.")
  (flags "" :type string :documentation "The flags of a search line, a string of c, n, i and I.")
  (problem nil :documentation "Why a search line cannot be used yet, or NIL."))

(setf (documentation 'make-search-line 'function) "Return a search line with the given parts.")

(defun counting-flags-p (flags)
  "True when FLAGS, a search line's (SEARCH-LINE-FLAGS), say to count the
matches only, replacing none (n)."
  (and (find #\n flags) t))

(defun asking-flags-p (flags)
  "True when FLAGS, a search line's (SEARCH-LINE-FLAGS), say to ask before
each replacement (c), when they do not say to count only (n)."
  (and (find #\c flags) (not (counting-flags-p flags))))

(defun pattern-run-end (pattern i)
  "Where the set ([...]) or the quoted text (\\Q...\\E) that starts at I of
PATTERN, a regular expression, ends; NIL when neither starts there. Nothing in
either is special: a slash or a back reference there is itself."
  (cond ((char= (char pattern i) #\[) (values (tuatara.syntax:bracket-end pattern i)))
        ((and (char= (char pattern i) #\\) (< (1+ i) (length pattern)) (char= (char pattern (1+ i)) #\Q))
         (tuatara.syntax:quoted-end pattern i))))

(defun split-search-line (string regex)
  "Split STRING at the slashes that separate a pattern, a replacement and flags,
into a list of one to three strings; the third takes the rest of STRING. A
slash does not count after a backslash, nor, when REGEX is true, inside a
set of the pattern such as [,/] or quoted text \\Q.../...\\E."
  (let ((parts '()) (start 0) (i 0) (n (length string)))
    (loop while (and (< i n) (< (length parts) 2))
          do (let ((c (char string i))
                   (run (and regex (null parts) (pattern-run-end string i))))
               (cond (run (setf i run))
                     ((char= c #\\) (incf i 2))
                     ((char= c #\/)
                      (push (subseq string start i) parts)
                      (setf start (1+ i) i (1+ i)))
                     (t (incf i)))))
    (push (subseq string (min start n)) parts)
    (nreverse parts)))

(defun unescape-literal (text)
  "TEXT typed as literal text: \\/ stands for a slash and \\\\ for one
backslash; any other backslash is itself (UNESCAPE-WITH)."
  (unescape-with text '((#\/ . #\/) (#\\ . #\\))))

(defun parse-search-line (string regex &key (replacing t))
  "Read STRING, the text typed at the search prompt, as a search or a
replacement: pattern[/replacement[/flags]]. REGEX tells whether the pattern is
a regular expression (brackets then hide slashes) or literal text (where \\/
and \\\\ stand for a slash and a backslash). With REPLACING false the question
takes no replacement (\\<normal>\\[split-selection]): all of it is the
pattern, a slash no separator. An empty pattern before a replacement reuses
the last search's (*LAST-SEARCH*) with the meaning it was typed with: literal
text quoted for a regular expression, and a regular expression refused where
literal text is read. Flags: c n i I. Returns a SEARCH-LINE."
  (let* ((parts (if replacing (split-search-line string regex) (list string)))
         (pattern (first parts))
         (replacement (second parts))
         (flags (or (third parts) ""))
         (problem nil))
    (unless regex
      (setf pattern (unescape-literal pattern)))
    (when (and replacement (zerop (length pattern)))
      (let ((last (and *last-search* (pattern-as-asked *last-search* :regex regex))))
        (cond (last (setf pattern last))
              (*last-search* (setf problem "the last pattern was a regex"))
              (t (setf problem "no previous pattern")))))
    (let ((bad (find-if-not (lambda (c) (find c "cniI")) flags)))
      (when bad
        (setf problem (format nil "unknown flag ~a" bad))))
    (make-search-line :pattern pattern :replacement replacement :flags flags :problem problem)))

(defun typed-pattern (text regex)
  "The pattern TEXT, typed at a question that reads a search line's pattern
and takes no replacement (\\<normal>\\[split-selection]), means, read as a
replacement's pattern is (PARSE-SEARCH-LINE): a regular expression as it is
when REGEX is true, else literal text in which \\/ is a slash and \\\\ a
backslash."
  (search-line-pattern (parse-search-line text regex :replacing nil)))

(defun search-line-entry (line regex)
  "LINE, a SEARCH-LINE, as a PATTERN-ENTRY, kept as what it means: its
pattern, a regular expression when REGEX is true, its replacement and flags."
  (make-pattern-entry (search-line-pattern line) regex :replacement (search-line-replacement line)
                                                       :flags (search-line-flags line)))

(defun search-line-fold (line regex)
  "True when LINE's pattern is matched ignoring case: flag i says so and I says
not, the later of them winning; otherwise when the pattern has no upper-case
letter (outside an escape such as \\W, for a regular expression; REGEX tells),
and a regular expression names no case ([[:upper:]], \\p{Lu})."
  (let ((flag (find-if (lambda (c) (find c "iI")) (search-line-flags line) :from-end t)))
    (cond ((eql flag #\i) t)
          ((eql flag #\I) nil)
          (regex (tuatara.syntax:regex-case-fold-p (search-line-pattern line)))
          (t (tuatara.syntax:case-fold-p (search-line-pattern line))))))

(defun search-line-matcher (line regex &optional compiled
                                                (thorough (or tuatara.syntax:*regex-thorough*
                                                              (and (search-line-replacement line) t))))
  "How to find LINE's pattern (MAKE-PATTERN-MATCHER): a MATCHER, or NIL and
the reason the pattern does not compile. REGEX tells whether it is a regular
expression; case is ignored as its flags say (SEARCH-LINE-FOLD). COMPILED has
it compiled whatever it is, as a rectangle's rows need it. THOROUGH, by
default true for a line with a replacement, to replace or to count, finds
every match of up to TUATARA.SYNTAX:*REGEX-LONGEST-MATCH* octets whole,
however many lines it runs across (TUATARA.SYNTAX:*REGEX-THOROUGH*): what is
replaced and counted leaves no match out for being long. A plain search
keeps the shorter reach, which is quicker as it is typed."
  (let ((tuatara.syntax:*regex-thorough* thorough))
    (make-pattern-matcher (search-line-pattern line) :regex regex :fold (search-line-fold line regex)
                                                     :compiled compiled)))

(defun replacement-escape (char newline)
  "What a backslash before CHAR stands for in any replacement, literal or for
a regular expression, or NIL: \\n and \\r a line break, NEWLINE (the
buffer's, BUFFER-NEWLINE), \\t a tab."
  (case char
    ((#\n #\r) newline)
    (#\t #.(string #\Tab))))

(defun replacement-parts (replacement &optional (newline (string #\Newline)))
  "REPLACEMENT, read in a regular expression, as a vector of its parts in
order: a string, written as it is; a number, the text of that group, 0 the
whole match; :UPPER-ONCE or :LOWER-ONCE, the next character upper or lower
case; :UPPER, :LOWER or NIL, all that follows so until the next of these. &
and \\0 stand for the whole match and \\1 to \\9 for a group. \\n and
\\r stand for a line break, NEWLINE (the buffer's, BUFFER-NEWLINE), and \\t
for a tab. \\u and \\l make the next character upper or lower case, \\U and
\\L all that follows until \\E or \\e. Any other escaped character, such as
\\& \\/ or \\\\, stands for itself. Read once for all the matches."
  (let ((parts '()) (text (make-string-output-stream)) (i 0) (n (length replacement)))
    (flet ((part (part)
             (let ((written (get-output-stream-string text)))
               (when (plusp (length written)) (push written parts)))
             (push part parts)))
      (loop while (< i n)
            do (let ((c (char replacement i)))
                 (cond ((char= c #\&) (part 0) (incf i))
                       ((and (char= c #\\) (< (1+ i) n))
                        (let ((d (char replacement (1+ i))))
                          (incf i 2)
                          (case d
                            ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) (part (digit-char-p d)))
                            ((#\n #\r #\t) (write-string (replacement-escape d newline) text))
                            (#\u (part :upper-once))
                            (#\l (part :lower-once))
                            (#\U (part :upper))
                            (#\L (part :lower))
                            ((#\E #\e) (part nil))
                            (t (write-char d text)))))
                       (t (write-char c text) (incf i)))))
      (part nil)
      (coerce (nreverse (rest parts)) 'simple-vector))))

(defun replacement-from-parts (parts matched groups)
  "The text PARTS (REPLACEMENT-PARTS) produce for a match of the text MATCHED
whose groups matched GROUPS (a vector, or NIL), a group that took no part
giving nothing. Makes the text only."
  (declare (type simple-vector parts))
  (flet ((part-text (part)
           (cond ((stringp part) part)
                 ((eql part 0) matched)
                 ((numberp part) (let ((k (1- part)))
                                   (and groups (< k (length groups)) (aref groups k)))))))
    (let ((out (make-string (loop for part across parts
                                  sum (length (or (part-text part) "")))))
          (at 0) (mode nil) (once nil))
      (declare (type fixnum at))
      (loop for part across parts
            do (case part
                 ((:upper-once :lower-once) (setf once part))
                 ((:upper :lower nil) (setf mode part))
                 (t (let ((text (part-text part)))
                      (when text
                        (loop for c across (the string text)
                              do (setf (char out at)
                                       (cond (once (prog1 (if (eq once :upper-once) (char-upcase c) (char-downcase c))
                                                     (setf once nil)))
                                             ((eq mode :upper) (char-upcase c))
                                             ((eq mode :lower) (char-downcase c))
                                             (t c)))
                                 (incf at)))))))
      out)))

(defun expand-replacement (replacement matched groups &optional (newline (string #\Newline)))
  "The text REPLACEMENT produces for a match of the text MATCHED whose groups
matched GROUPS (a vector, or NIL), read as REPLACEMENT-PARTS reads it."
  (replacement-from-parts (replacement-parts replacement newline) matched groups))

(defun literal-replacement (replacement &optional (newline (string #\Newline)))
  "REPLACEMENT taken as literal text: \\n, \\r and \\t stand for what they do
in any replacement (REPLACEMENT-ESCAPE), \\/ and \\\\ for a slash and a
backslash; everything else is itself (UNESCAPE-WITH)."
  (unescape-with replacement (list* (cons #\/ #\/) (cons #\\ #\\)
                                    (map 'list (lambda (c) (cons c (replacement-escape c newline))) "nrt"))))

(defun matched-lines (rope matches)
  "How many lines of ROPE MATCHES, sorted lists (START END ...), start on."
  (let ((line-end -1) (lines 0))
    (dolist (m matches lines)
      (when (> (first m) line-end)
        (incf lines)
        (setf line-end (tuatara.text:rope-line-end rope (first m)))))))

(defun match-case-kind (matched &optional (from 0) (to (length matched)))
  "The letter case of MATCHED, from FROM below TO, for a replacement to
follow: :UPPER when it has no small letter and a word of two letters or more
\(FOX); :WORDS when every word starts with a capital (Fox, FOx, A); NIL
otherwise, or with no letters. A word starts where a letter or digit
follows another character or the start of MATCHED; one starting with a digit
starts with no capital. Makes nothing, so that it costs nothing for each of a
great many matches, read where they are."
  (let ((lower nil) (upper nil) (multiletter nil) (small-initial nil) (after-word nil))
    (loop for i from from below to
          for c = (char matched i)
          do (cond ((lower-case-p c)
                    (setf lower t)
                    (if after-word (setf multiletter t) (setf small-initial t)))
                   ((upper-case-p c)
                    (setf upper t)
                    (when after-word (setf multiletter t)))
                   ((and (word-char-p c) (not after-word)) (setf small-initial t)))
             (setf after-word (word-goes-on-p c after-word)))
    (cond ((and (not lower) multiletter) :upper)
          ((and (not small-initial) upper) :words))))

(defun case-like (text kind)
  "TEXT in the letter case KIND (MATCH-CASE-KIND) says: all capitals for
:UPPER, a capital at the start of each word for :WORDS, else as it is."
  (case kind
    (:upper (string-upcase text))
    (:words (let ((start t))
              (map 'string (lambda (c)
                             (prog1 (if (and start (word-char-p c)) (char-upcase c) c)
                               (setf start (not (word-goes-on-p c (not start))))))
                   text)))
    (t text)))

(defvar *replacement-budget* nil
  "Octets of heap a replacement may plan to use, or NIL for a quarter of what is
free when it starts. Matches beyond it are not collected, so a replacement too
large to hold in memory is refused before the heap runs out.")

(defun replacement-budget ()
  "The octets a replacement may plan to use now (*REPLACEMENT-BUDGET*)."
  (heap-budget *replacement-budget*))

(defun line-matches (rope matcher regex low high &key stop count-only (bound high))
  "Every match of MATCHER in ROPE starting at or after LOW and ending by HIGH,
found in parallel within the replacement budget (TUATARA.SYNTAX:COLLECT-MATCHES).
Three values: the matches as sorted lists (START END TEXT GROUPS), NIL or
:STOPPED or :OVER, and how many were found. TEXT is NIL for a literal search
(REGEX false) that matched case exactly, whose replacement needs nothing from
the match; and with COUNT-ONLY, which also keeps the estimate to the matches
alone. With BOUND past HIGH, the matches that start before HIGH in a scan of
the text up to BOUND, as COUNT-LINE-MATCHES counts them: the pattern sees the
text up to BOUND, and a match may end there."
  (let ((texts (and (not count-only) (or regex (matcher-fold matcher)))))
    (tuatara.syntax:collect-matches
     (lambda (function from to halt)
       ;; empty matches too (^, $), and the one at the very end of the scope
       (stretch-matches function rope matcher from to (and (eql to high) (eql high bound)) texts halt bound))
     low high :stop stop :cost-limit (replacement-budget)
              :match-cost (if count-only 96 400) :block-size (if count-only 1 16384))))

(defun count-line-matches (rope matcher low high &key stop (bound high) hidden)
  "How many matches LINE-MATCHES finds in ROPE from LOW to HIGH, counted in
parallel without keeping any, so that a count of millions takes no memory:
two values, the count and NIL, or what was counted and :STOPPED once STOP
answered true. With BOUND past HIGH, the matches that start before HIGH in
a scan of the text up to BOUND: those of a count to BOUND that come before
HIGH. With HIDDEN, the stretches search filters hide as
TUATARA.DISPLAY:HIDDEN-BOUNDS gives them, the matches starting in them are not
counted, as a search passes over them."
  (multiple-value-bind (found status count)
      (tuatara.syntax:collect-matches
       (lambda (function from to halt)
         (stretch-matches (if hidden
                              (lambda (s e m g)
                                (unless (tuatara.display:hidden-stretch-at hidden s) (funcall function s e m g)))
                              function)
                          rope matcher from to (and (eql to high) (eql high bound)) nil halt bound))
       low high :stop stop :keep nil)
    (declare (ignore found))
    (values count status)))

(defun replacement-sets-case-p (replacement)
  "True when REPLACEMENT, read in a regular expression, says the case it
writes: \\u, \\U, \\l or \\L in it (EXPAND-REPLACEMENT)."
  (loop with i = 0
        while (< i (1- (length replacement)))
        do (if (char= (char replacement i) #\\)
               (if (find (char replacement (1+ i)) "uUlL")
                   (return t)
                   (incf i 2))
               (incf i))))

(defun replacement-text-function (replacement regex fold &optional (newline (string #\Newline)))
  "A function of a match's TEXT and GROUPS giving the text REPLACEMENT puts in
its place: & and \\1 read in a regular expression (REGEX,
EXPAND-REPLACEMENT), plain text otherwise (LITERAL-REPLACEMENT); the case of
what it replaces followed when FOLD, its pattern ignoring case (CASE-LIKE),
unless REPLACEMENT says the case itself (REPLACEMENT-SETS-CASE-P). A
replacement the match does not enter is made once for each case, and the
same text given again, so that a great many matches make nothing. What it
needs of a match as a second value: NIL, nothing (TEXT is not looked at);
:CASE, only its letter case, given as TEXT (MATCH-CASE-KIND); :TEXT, the
text itself. A line break written in REPLACEMENT is NEWLINE, the buffer's."
  (let* ((follow (and fold (not (and regex (replacement-sets-case-p replacement)))))
         (constant (or (not regex) (notany (lambda (c) (find c "&\\")) replacement)))
         (expand (if regex
                     (let ((parts (replacement-parts replacement newline)))
                       (lambda (m g) (replacement-from-parts parts m g)))
                     (let ((text (literal-replacement replacement newline)))
                       (lambda (m g) (declare (ignore m g)) text)))))
    (cond ((and constant follow)
           (let* ((base (funcall expand "" nil))
                  (upper (case-like base :upper))
                  (words (case-like base :words)))
             (values (lambda (kind g)
                       (declare (ignore g))
                       (case kind (:upper upper) (:words words) (t base)))
                     :case)))
          (constant (let ((base (funcall expand "" nil)))
                      (values (lambda (m g) (declare (ignore m g)) base) nil)))
          (follow (values (lambda (m g) (case-like (funcall expand m g) (match-case-kind m))) :text))
          (t (values expand :text)))))

(defun replacement-function (replacement regex matcher &optional (newline (string #\Newline)))
  "A function of a match (START END TEXT GROUPS) giving the text REPLACEMENT
puts in its place, as REPLACEMENT-TEXT-FUNCTION makes it for MATCHER, case
followed when MATCHER ignores case, a line break in it NEWLINE."
  (multiple-value-bind (text-of needs) (replacement-text-function replacement regex (matcher-fold matcher) newline)
    (if (eq needs :case)
        (lambda (m) (funcall text-of (match-case-kind (third m)) (fourth m)))
        (lambda (m) (funcall text-of (third m) (fourth m))))))

(defun pieces-line-matches (rope matcher regex pieces &key stop count-only bound)
  "LINE-MATCHES over each of PIECES, (START . END) in order, the matches of all
together. Three values as LINE-MATCHES gives them, gathering stopped at the
first piece that could not be finished. With BOUND, each piece's matches are
those that start in it in a scan of the text up to BOUND, not of the piece
alone."
  (let ((runs '()) (counted 0))
    (flet ((found () (loop for run in (reverse runs) append run)))
      (dolist (piece pieces (values (found) nil counted))
        (multiple-value-bind (these status count)
            (line-matches rope matcher regex (car piece) (cdr piece) :stop stop :count-only count-only
                                                                     :bound (or bound (cdr piece)))
          (incf counted count)
          (when status (return (values (found) status counted)))
          (push these runs))))))

(defun match-moved (match shift)
  "MATCH, (START END ...), SHIFT octets further on: a new list unless SHIFT is 0."
  (if (zerop shift) match (list* (+ (first match) shift) (+ (second match) shift) (cddr match))))

(defun asked-where-it-stands (buffer next rest)
  "Two functions for QUERY-REPLACE-LOOP made of NEXT and REST, which walk
BUFFER's text as it is now, before any match is replaced: NEXT, from an offset
there, gives the next match (START END ...), NIL or :STOPPED; REST, from an
offset there, gives the matches left as its first value, and other values; both
take a HALT after the offset, asked whether to give way. The functions made
take an offset in the text as the replacements made since leave it, all of them
before the offset, and tell each match where it stands there; after REST's
other values comes how far the text from the offset on has moved. So the
matches asked at are the ones a replacement made at once replaces, and what a
replacement wrote, or uncovered, is never matched again."
  (let ((size (tuatara.buffer:buffer-size buffer)))
    (values
     (lambda (pos halt)
       (let* ((shift (- (tuatara.buffer:buffer-size buffer) size))
              (m (funcall next (- pos shift) halt)))
         (if (consp m) (match-moved m shift) m)))
     (lambda (pos halt)
       (let ((shift (- (tuatara.buffer:buffer-size buffer) size)))
         (destructuring-bind (found &rest others) (multiple-value-list (funcall rest (- pos shift) halt))
           (apply #'values (if (zerop shift) found (mapcar (lambda (m) (match-moved m shift)) found))
                  (append others (list shift)))))))))

(defun pieces-next-match (buffer matcher regex pieces)
  "A NEXT-MATCH for QUERY-REPLACE-LOOP over PIECES of BUFFER, (START . END) in
order: from an offset and a HALT, asked now and then whether to give way, the
next match within a piece, or :STOPPED once HALT answered true, each told where
it stands after the replacements made since (ASKED-WHERE-IT-STANDS). The
matches are those one scan of the piece finds, as a replacement made at once
finds them: the scan goes on from the offset, where the last match asked at
ended, and the matches it passes over may hide others. As a second value, a
REST for its \\`!': from an offset and a HALT, the matches left, as
PIECES-LINE-MATCHES gives them, told where they stand now."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (pieces (coerce pieces 'simple-vector))
         (texts (or regex (matcher-fold matcher)))
         (i 0))
    (asked-where-it-stands
     buffer
     (lambda (pos halt)
       (loop while (< i (length pieces))
             do (let ((piece (aref pieces i)) (found nil) (stopped nil))
                  (when (<= (max pos (car piece)) (cdr piece))
                    (stretch-matches (lambda (s e m g)
                                       (setf found (list s e (or m (and texts (tuatara.text:rope-string
                                                                               rope :start s :end e)))
                                                         g)))
                                     rope matcher (max pos (car piece)) (cdr piece) t texts
                                     (lambda () (or stopped (setf stopped (and (funcall halt) t))))
                                     (cdr piece)))
                  (cond (found (return found))
                        (stopped (return :stopped))
                        (t (incf i))))))
     (lambda (pos halt)
       (pieces-line-matches rope matcher regex
                            (loop for j from i below (length pieces)
                                  collect (if (= j i)
                                              (cons (max pos (car (aref pieces j))) (cdr (aref pieces j)))
                                              (aref pieces j)))
                            :stop halt)))))

(defun in-sight-lines (buffer low high)
  "The whole lines of BUFFER within LOW and HIGH that are in sight or near it
\(SIGHT-RANGES), as (START . END) in order, END the line's end."
  (let ((rope (tuatara.buffer:buffer-text buffer)))
    (tuatara.text:merge-ranges
     (sort (loop for (from . to) in (sight-ranges buffer)
                 for s = (max low from) and e = (min high to)
                 when (< s e)
                   collect (cons (max low (tuatara.text:rope-line-start rope s))
                                 (min high (tuatara.text:rope-line-end rope e))))
           #'< :key #'car))))

(defun sight-matches (scan matcher regex block lines high shift)
  "The matches of MATCHER on LINES, the whole lines in sight (START . END) of a
text that is SCAN moved SHIFT octets on, each line through its end, the
pattern seeing the text after it up to HIGH as a replacement's job sees it:
those within the columns of BLOCK when it is given (BLOCK-MATCHES), else
those PIECES-LINE-MATCHES finds, REGEX true for a regular expression. Each
is told where it stands in the text moved; the second value is
PIECES-LINE-MATCHES' status."
  (let ((rows (loop for (start . end) in lines collect (cons (- start shift) (- (min high (1+ end)) shift)))))
    (multiple-value-bind (found status)
        (if block
            (block-matches scan matcher block rows)
            (pieces-line-matches scan matcher regex rows :bound (- high shift)))
      (values (if (zerop shift) found (mapcar (lambda (m) (match-moved m shift)) found)) status))))

(defun rewrite-after-sight (buffer line regex low high words flags matcher replacement-for
                            &key block (before 0) (since nil asked) begun)
  "Replace LINE's matches between LOW and HIGH of BUFFER as START-REWRITE does,
those on the lines in sight at once (IN-SIGHT-LINES), so that what is seen
changes on RET, and the rest in the background, both one change for undo;
the report counts them together. The matches in sight are those one scan of
the whole scope finds on those lines, and the job leaves out just them
\(MAPPER-AFTER-SIGHT), so that together they replace what the job alone
would. All of it is done in the background with another job running or
waiting in BUFFER, with nothing out of sight, for a pattern whose matches
may run across lines (MATCHER-WITHIN-LINE-P), which one scan from LOW alone
finds as they are, and for a count (the n flag), which changes nothing, in
sight or out of it. BLOCK, a large rectangle's scope (BLOCK-SCOPE) whose
rows are the lines from LOW below HIGH, keeps the matches to its columns, in
sight (BLOCK-MATCHES) and in the job (START-REWRITE). For a replacement that
asked at each match and was then told to replace the rest, BEFORE is how
many it replaced already, counted in the report (which then names no lines),
and SINCE is BUFFER's undo stack before the first of them: they and the rest
are one change for undo. BEGUN is then the text as it was when the asking
began, the same as the text now from LOW on but moved by the answers: the
matches replaced, in sight and in the background, are those one scan of it
finds from where LOW stood there, the pattern seeing the text before them
as it was, not as the answers left it."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (scan (or begun rope))
         ;; how far the answers moved the text from LOW on
         (shift (- (tuatara.text:rope-octet-length rope) (tuatara.text:rope-octet-length scan)))
         (lines (and (not (counting-flags-p flags)) (or block (matcher-within-line-p matcher))
                     (not (job-busy-p buffer)) (not (queued-in buffer)) (not (lines-uncounted-p buffer))
                     (in-sight-lines buffer low high)))
         (rest-out-of-sight (and lines (or (rest lines) (> (car (first lines)) low)
                                           (< (cdr (car (last lines))) high)))))
    (flet ((report (shown shown-lines)
             (lambda (job how count seconds kept)
               (let ((lines (and (zerop before) (+ shown-lines (nth-value 1 (rewrite-totals job)))))
                     (shown (+ before shown)))
                 (case how
                   (:none (format nil "~a ~a~a" (replaced-words shown (and (zerop before) shown-lines)) words
                                  (cut-short-words (rewrite-cut-short job))))
                   (:done (format nil "~a ~a ~a~a" (replaced-words (+ shown count) lines)
                                  words (job-done-words seconds kept) (cut-short-words (rewrite-cut-short job))))))))
           (standing (shown)
             (and (plusp (+ before shown)) (format nil "~:d replaced~:[ in sight~;~]" (+ before shown) (plusp before))))
           (joined ()
             ;; what was replaced before the job is one change, which the job's change joins
             (when asked (tuatara.buffer:merge-undo-groups buffer since))
             (not (and asked (eq (tuatara.buffer:buffer-undo-stack buffer) since))))
           (found-in-scan (texts)
             ;; the job's matches, found in SCAN and told where they stand in ROPE
             (shifted-mapper (if block
                                 (block-mapper scan matcher block texts)
                                 (rewrite-mapper-for scan matcher texts (- high shift)))
                             shift)))
      (multiple-value-bind (found status)
          (and rest-out-of-sight
               ;; slow on them, or too deep: all of it in the background, which says why
               (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
                 (sight-matches scan matcher regex block lines high shift)))
        (if (or (null found) status)
            (telling-what-stands ((standing 0))
              (start-rewrite buffer line regex low high words flags :block block :joins (and asked (joined))
                                                                        :mapper (and begun #'found-in-scan)
                                                                        :report (and (plusp before) (report 0 0))
                                                                        :standing (standing 0)))
            (let* ((replaced (map 'vector
                                  (lambda (m)
                                    (list (first m) (second m)
                                          (tuatara.text:string-octet-length (funcall replacement-for m))))
                                  found))
                   (shown (replace-matches buffer found replacement-for))
                   (sight (coerce lines 'vector))
                   ;; nothing ran or waited as the matches in sight were replaced: the job's turn is now
                   (*starting-queued-job* t))
              (telling-what-stands ((standing shown))
                (start-rewrite buffer line regex low
                               (+ high (- (tuatara.buffer:buffer-size buffer) (tuatara.text:rope-octet-length rope)))
                               words flags
                               :mapper (lambda (texts) (mapper-after-sight (found-in-scan texts) sight replaced))
                               :joins (joined)
                               :report (report shown (matched-lines rope found)) :standing (standing shown)))))))))

(defun ask-in-block (buffer line regex low high words flags matcher replacement-for block)
  "Ask at each match of LINE within the columns of BLOCK, a large rectangle's
scope (BLOCK-SCOPE) whose rows are the lines of BUFFER from LOW below HIGH,
whether to replace it (QUERY-REPLACE-LOOP), the rows read as the asking comes
to them (BLOCK-NEXT-MATCH). \\`!' replaces what is left on the rows read at
once and the rows not yet read as a replacement in a block does, those in
sight at once and the rest in the background (REWRITE-AFTER-SIGHT), all one
change for undo with what the answers replaced and counted with them. The
other arguments are RUN-SUBSTITUTION's. Returns the number replaced by
answering."
  (goto low)
  (let ((since (tuatara.buffer:buffer-undo-stack buffer)))
    (multiple-value-bind (next rest) (block-next-match buffer matcher block low high)
      (query-replace-loop
       buffer next replacement-for (search-line-pattern line) (search-line-replacement line)
       (lambda (pos answered)
         ;; ROW and HIGH as they stood when the asking began, MOVED on by the answers
         (multiple-value-bind (found row high moved) (funcall rest pos (constantly nil))
           (if (null row)
               (values found nil (length found))
               (let* ((size (tuatara.buffer:buffer-size buffer))
                      (replaced (or (replace-matches buffer found replacement-for) 0))
                      (shift (+ moved (- (tuatara.buffer:buffer-size buffer) size))))
                 (rewrite-after-sight buffer line regex (+ row shift) (+ high shift) words flags matcher
                                      replacement-for :block block :before (+ answered replaced) :since since)
                 (values nil :background replaced)))))))))

(defun run-substitution (buffer line regex low high words origin
                         &key (flags (search-line-flags line)) stop pieces block)
  "Carry out LINE, a search line with a replacement, in BUFFER on the matches
that start at or after LOW and end by HIGH, the scope WORDS names (\"on this
line\"). REGEX tells whether the pattern is a regular expression, and so
whether the replacement reads & and \\1 (EXPAND-REPLACEMENT) or is literal text
\(LITERAL-REPLACEMENT). Every match is replaced. FLAGS, those typed and those
of the command that opened the prompt: c asks at each match; n only counts.
When the pattern ignored case, each replacement takes the case of what it
replaces (MATCH-CASE-KIND, CASE-LIKE). The replacements are one edit batch and
point stays at ORIGIN. A scope of more than *REWRITE-THRESHOLD* octets, matches
too many to hold in memory, or a pattern so slow on this text that one line
holds it up (TUATARA.RUNTIME:*SLOW-CALL-SECONDS*), go to a replacement in the
background instead (START-REWRITE), and the editor stays usable. PIECES, when
given, are the stretches (START . END) in order within LOW and HIGH the
replacement is limited to, the cursors' lines say; their matches are gathered
here, never in the background, and waited for when that takes long
\(LOOKED-FOR-WAITING). BLOCK, when given, is a large rectangle's scope
\(BLOCK-SCOPE), its rows the lines from LOW below HIGH: the matches are those
in its columns, replaced in sight at once and the rest in the background
\(REWRITE-AFTER-SIGHT), or with c asked at as the rows are come to
\(ASK-IN-BLOCK). A match a fold hides is replaced too, whatever the scope, the
fold kept folded; asked at with c, its fold is opened first
\(QUERY-REPLACE-LOOP). When STOP answers true while matches are gathered,
nothing changes and a message says so. Returns the number of matches replaced
or counted here."
  (let ((matcher (search-line-matcher line regex (and block t))))
    (let* ((replacement (search-line-replacement line))
           (replacement-for (replacement-function replacement regex matcher (tuatara.buffer:buffer-newline buffer))))
      (setf *last-search* (search-line-entry line regex)
            (tuatara.buffer:buffer-mark-active-p buffer) nil)
      (cond
        ((and block (asking-flags-p flags))
         (ask-in-block buffer line regex low high words flags matcher replacement-for block))
        (block
         (goto origin)
         (rewrite-after-sight buffer line regex low high words flags matcher replacement-for :block block)
         0)
        ((asking-flags-p flags)
         (goto (if pieces (car (first pieces)) low))
         (multiple-value-bind (next rest)
             (pieces-next-match buffer matcher regex (or pieces (list (cons low high))))
           (query-replace-loop
            buffer next replacement-for (search-line-pattern line) replacement
            ;; ! : the rest at once from the match asked at, gathered within the budget
            (let ((tail (- (tuatara.buffer:buffer-size buffer) high))
                  (since (tuatara.buffer:buffer-undo-stack buffer))
                  (begun (tuatara.buffer:buffer-text buffer)))
              (lambda (pos answered)
                (multiple-value-bind (found status count)
                    (looked-for-waiting (lambda (halt) (funcall rest pos halt)) "Replacing the matches left")
                  (if (and (eq status :over) (null pieces))
                      ;; too many to hold: those in sight at once, the rest in the background, the
                      ;; scope's end moved as the replacements made changed its length
                      (progn (rewrite-after-sight buffer line regex pos (- (tuatara.buffer:buffer-size buffer) tail)
                                                  words flags matcher replacement-for
                                                  :before answered :since since :begun begun)
                             (values nil :background count))
                      (values found status count))))))))
        (t
         (let ((rope (tuatara.buffer:buffer-text buffer)) (counting (counting-flags-p flags))
               (tuatara.syntax:*scan-cut-short* (list nil)))
           (when (and (null pieces) (large-for-here-p low high))
             ;; a large scope: what is in sight at once, the rest in the background, so nothing waits on it
             (goto origin)
             (rewrite-after-sight buffer line regex low high words flags matcher replacement-for)
             (return-from run-substitution 0))
           (multiple-value-bind (found status count)
               (if pieces
                   (looked-for-waiting (lambda (halt)
                                         (pieces-line-matches rope matcher regex pieces
                                                              :stop halt :count-only counting))
                                       (if counting "Counting" "Replacing"))
                   (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
                     (line-matches rope matcher regex low high :stop stop :count-only counting)))
             (goto origin)
             (when (and (null pieces) (member status '(:over :slow)))
               ;; too many to hold in memory: what is in sight at once, the rest in the background;
               ;; a pattern slow on this text has all of it in the background
               (if (eq status :over)
                   (rewrite-after-sight buffer line regex low high words flags matcher replacement-for)
                   (start-rewrite buffer line regex low high words flags :slow t))
               (return-from run-substitution 0))
             (let ((matches found))
               (cond (status (report-unreplaced status (or count 0) words counting) 0)
                     ((null matches)
                      (message "No match ~a~a" words (cut-short-words tuatara.syntax:*scan-cut-short*))
                      0)
                     (counting
                      (message "~a~a" (matches-on-lines-words (length matches) (matched-lines rope matches))
                               (cut-short-words tuatara.syntax:*scan-cut-short*))
                      (length matches))
                     (t (let ((lines (matched-lines rope matches))
                              (replaced (replace-matches buffer matches replacement-for)))
                          (message "~a~a" (replaced-words replaced lines)
                                   (cut-short-words tuatara.syntax:*scan-cut-short*))
                          replaced)))))))))))

(defun report-unreplaced (status count words counting)
  "Say why a replacement or count gathered COUNT matches WORDS (\"in the
buffer\") and stopped without changing anything: STATUS :STOPPED for a key
typed meanwhile, :OVER for more matches than memory can hold."
  (ecase status
    (:stopped (message "Stopped after ~:d match~:*~[es~;~:;es~]; nothing ~:[replaced~;counted~]" count counting))
    (:over (message "Over ~:d matches ~a: too many to ~:[replace~;count~] in memory; nothing changed"
                    count words counting))))
