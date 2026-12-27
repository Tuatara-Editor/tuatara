;;;; lisp/search/files.lisp --- Searching the text of many files as you type: search-in-files, search-in-formatted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The files under a directory are read on a thread of their own when the
;;;; search starts, into texts of a few megabytes each, while you type; what is
;;;; typed is searched on a thread of its own too, on nine cores in ten, each
;;;; new text searched as it comes, a new key stopping the search and starting
;;;; the next, and the lines found are the candidates as they come. Choosing
;;;; one visits its file at the match, and stops the reading and the search.

(in-package #:tuatara.defaults)

(define-setting *search-files-limit* (* 128 1024 1024)
  "The most octets of text kept in memory for a search of many files.
It holds for \\[search-in-files] and \\[search-in-formatted] and for each
directory of *INDEXED-DIRECTORIES* (and on disk with it,
*INDEXES-KEPT-ON-DISK*). Text files that do not fit are not left out but
searched from disk at each search, a piece at a time, their lines coming
after the others: memory stays at this, and a search of them takes longer,
about a second for each 1.5 GB on a fast disk, against a quarter of that kept
in memory. Raise it to keep more in memory, (* 4 1024 1024 1024) for 4 GB.
- a size: a whole number of octets, or words such as \"4G\"; 128 MB as standard."
  :values (octets 0 *))

(define-setting *search-files-min-input* 3
  "How many characters search-in-files and search-in-formatted wait for before
searching.
- a whole number, 0 or more: the characters; 3 as standard."
  :values (integer 0 *))

(define-setting *search-files-lines-limit* 2000
  "The most matching lines search-in-files and search-in-formatted list.
Raise it to see more of a pattern that matches widely, at the cost of time
and memory to list them; lower it for a quicker list.
- a whole number, 1 or more: the lines; 2000 as standard."
  :values (integer 1 *))

(defparameter *search-files-slow-seconds* 2
  "The seconds a search of files gives a pattern on one stretch of text (some
64 KB, or a line) before it gives the pattern up as too slow there and says
so: a pattern that repeats a repeated part can take for ever on a line it
fails on. One with a lookahead over any number of lines is given all the time it
needs instead, and the question says that it may take long.")

(define-record (file-corpus (:constructor make-file-corpus (rope paths starts root &optional joined endings))
                           (:copier nil))
  "The text of files read for searching: ROPE holds them one after another;
PATHS are their paths from ROOT, and STARTS the offset in ROPE where each
begins, in the same order. JOINED is true when a newline was put after each
file's text (MAKE-CORPUS), which is no part of the file and which no pattern
sees (CORPUS-LINES). ENDINGS says which files have lines ending with a carriage
return and a newline (CORPUS-CRLF), worked out when first asked for, or given
for a text that is a part of its file, whose start it does not hold."
  (rope nil :read-only t :documentation "The text of the files of a FILE-CORPUS, one after another.")
  (joined nil :read-only t
              :documentation "True when a newline that is no part of the file follows each file of a FILE-CORPUS.")
  (paths #() :type simple-vector :read-only t :documentation "The paths from the root of the files of a FILE-CORPUS.")
  (starts #() :type simple-vector :read-only t :documentation "Where each file of a FILE-CORPUS begins in its text.")
  (root "" :type string :read-only t :documentation "The directory the paths of a FILE-CORPUS are from.")
  (endings nil :documentation "A bit for each file of a FILE-CORPUS (CORPUS-CRLF), or NIL until it is asked for."))

(setf (documentation 'make-file-corpus 'function) "Return the text of files read for searching (see FILE-CORPUS).")

(defun corpus-file-at (corpus position)
  "The index in CORPUS of the file holding byte POSITION of its text."
  (tuatara.runtime:last-index-at-or-before (file-corpus-starts corpus) position))

(defvar *search-input-matchers* (cons nil nil)
  "The input last searched for and its matchers, as ((INPUT REGEX) . MATCHERS),
so that a search of many files makes them once, not once a file.")

(defun search-input-problem (input regex)
  "Why INPUT cannot be searched for, as PATTERN-PROBLEM says it of a word
that is no regular expression, with REGEX; NIL when it can."
  (and regex (some (lambda (word) (pattern-problem word t)) (tuatara.text:split-words input " "))))

(defun search-input-matchers (input regex)
  "The matchers of INPUT, the longest first: with REGEX, one for each of its
words (separated by spaces, MAKE-PATTERN-MATCHER), none when a word is no
regular expression (SEARCH-INPUT-PROBLEM says why); else one for the whole of it
as literal text, spaces and all. Matches of up to a megabyte are found whole
\(TUATARA.SYNTAX:*REGEX-THOROUGH*). Made once however many pieces and files the
same input is searched in, from any thread."
  (let ((key (list input regex))
        (last *search-input-matchers*))
    (if (equal (car last) key)
        (cdr last)
        ;; one cons replaced whole: a thread reads the input and its matchers together
        (cdr (setf *search-input-matchers*
                   (cons key
                         (if regex
                             ;; a word that is no regular expression finds nothing, so neither do they all
                             (let ((matchers (mapcar (lambda (word)
                                                       (let ((tuatara.syntax:*regex-thorough* t))
                                                         (make-pattern-matcher word :regex t)))
                                                     ;; the longest word, likely the rarest, finds the lines to look at
                                                     (stable-sort (tuatara.text:split-words input " ")
                                                                  #'> :key #'length))))
                               (and (notany #'null matchers) matchers))
                             (list (make-pattern-matcher input :regex nil)))))))))

(defun corpus-crlf (corpus)
  "A bit for each file of CORPUS, 1 when its lines end with a carriage return
and a newline, as its first line end in its first 64 KB tells, as visiting the
file tells it."
  (or (file-corpus-endings corpus)
      (setf (file-corpus-endings corpus)
            (let* ((starts (file-corpus-starts corpus))
                   (bits (make-array (length starts) :element-type 'bit)))
              (dotimes (i (length starts) bits)
                (when (eq :crlf (tuatara.buffer:detect-line-ending (file-corpus-rope corpus)
                                                                   :start (aref starts i)
                                                                   :end (corpus-text-end corpus i)))
                  (setf (aref bits i) 1)))))))

(defparameter *search-chunk* (* 1024 1024)
  "The octets of text a search of files looks through at a time (CORPUS-LINES),
the same on any machine and on one thread, so that what is found is too.")

(defun corpus-file-end (corpus index)
  "Where the INDEX-th file of CORPUS ends in its text, the newline put after it
\(FILE-CORPUS-JOINED) included."
  (let ((starts (file-corpus-starts corpus)))
    (if (< (1+ index) (length starts))
        (aref starts (1+ index))
        (tuatara.text:rope-octet-length (file-corpus-rope corpus)))))

(defun corpus-text-end (corpus index)
  "Where the text of the INDEX-th file of CORPUS ends, the newline put after it
\(FILE-CORPUS-JOINED) left out."
  (- (corpus-file-end corpus index) (if (file-corpus-joined corpus) 1 0)))

(defparameter *listed-line-octets* 65536
  "The most octets of a line found by a search of files that are read to list it
\(CORPUS-LINES): a list shows far less, and only the start of a longer line is
given.")

(defun corpus-listed-line (corpus file start text-end from)
  "The line of the FILE-th file of CORPUS from START to TEXT-END, a match on it
from FROM on, as CORPUS-LINES lists it. O(log n + *LISTED-LINE-OCTETS*)."
  (let* ((rope (file-corpus-rope corpus))
         (cut (> (- text-end start) *listed-line-octets*))
         (end (if cut (tuatara.text:rope-char-start rope (+ start *listed-line-octets*)) text-end)))
    (list* file
           (1+ (- (tuatara.text:byte->line rope start)
                  (tuatara.text:byte->line rope (aref (file-corpus-starts corpus) file))))
           (max 0 (- from start))
           (tuatara.text:rope-string rope :start start :end end)
           (and cut (list :cut)))))

(defun joined-line-holding (rope at from crlf file-end)
  "The line of ROPE that holds AT, as LINE-HOLDING gives it for FROM and CRLF.
FILE-END is where the file it is in ends with the newline put after it, NIL for
one with none put. A carriage return that ends the file ends its last line, and
makes no pair with that newline."
  (multiple-value-bind (start text-end after) (line-holding rope at from crlf)
    (values start
            (if (and file-end (= after file-end) (= text-end (1- after)) (> text-end start)
                     (= 13 (tuatara.text:rope-octet rope (1- text-end))))
                (1- text-end)
                text-end)
            after)))

(defun corpus-scan-stretch (corpus from to matchers give &key carry (marked from) crlf note-end halt)
  "Call GIVE with each line of CORPUS (INDEX LINE OFFSET TEXT, as CORPUS-LINES
lists it) from FROM below TO that the first of MATCHERS finds and the others
find on too, CRLF true when its lines end with a carriage return and a
newline; the lines before MARKED were given already, and a match before ran
on to CARRY when it is given. GIVE returns true to stop. NOTE-END, when
given, is called with where each match of the first ends; HALT, when given,
is asked now and then whether to give up. Each file is searched as a text of
its own unless the first cannot tell (MATCHER-LINE-ALONE-P); a file without
the text every match of the first holds is passed over unread. Returns where
the next line to give may start."
  (let ((first (first matchers))
        (others (rest matchers))
        (rope (file-corpus-rope corpus))
        (starts (file-corpus-starts corpus))
        ;; the octets after a file's text that are no part of it
        (added (if (file-corpus-joined corpus) 1 0))
        (done nil) (s 0) (file -1) (file-limit 0))
    (declare (type fixnum s file file-limit))
    (labels ((take (line-start text-end after)
               ;; one line for each line matched, when the other words are on it too, an
               ;; empty match as well, each seeing its file's text and no more
               (when (and (not done)
                          (let* ((bound (max text-end (- file-limit added))) (to (min after bound)))
                            (every (lambda (matcher)
                                     (stretch-matches (lambda (&rest match) (declare (ignore match)) t)
                                                      rope matcher line-start to (= to bound) nil nil
                                                      bound (aref starts file)))
                                   others)))
                 (setf done (funcall give (corpus-listed-line corpus file line-start text-end s)))))
             (unit-of (at from)
               (joined-line-holding rope at from crlf (and (plusp added) file-limit)))
             (found (start e)
               (setf s start)
               (when (>= start file-limit)
                 (setf file (corpus-file-at corpus start) file-limit (corpus-file-end corpus file)))
               ;; after a file's last line end, or in an empty file, there is no line
               (unless (and (= start e) (= start (- file-limit added))
                            (tuatara.text:rope-line-start-p rope start))
                 (when note-end (funcall note-end e))
                 (setf marked (map-match-units #'take #'unit-of start e marked to)))
               done)
             (scan-from (at to bound floor)
               ;; the matches from AT below TO, empty ones too, the pattern seeing the text
               ;; from FLOOR to BOUND
               (stretch-matches (lambda (start e m g) (declare (ignore m g)) (found start e))
                                rope first at to (= to bound) nil halt bound floor)))
      (when carry
        (setf file (corpus-file-at corpus from) file-limit (corpus-file-end corpus file))
        (found from carry)
        (setf from carry))
      (cond ((>= from to))
            ;; no match can tell where a file begins or ends: the files searched as one text
            ((matcher-line-alone-p first)
             (scan-from from to (corpus-file-end corpus (corpus-file-at corpus (1- to))) 0))
            ;; each file searched as a text of its own, the newline put after it never seen; the files
            ;; without what every match holds passed over, looked for once through the whole stretch
            (t (loop with index = (corpus-file-at corpus from)
                     with fixed = (and (eq (matcher-kind first) :regex)
                                       (tuatara.syntax:regex-fixed-place-finder (matcher-scanner first)))
                     with next = -1
                     ;; a match starting before TO may hold its fixed text up to its file's end
                     with reach = (corpus-file-end corpus (corpus-file-at corpus (1- to)))
                     while (and (< from to) (not done) (not (and halt (funcall halt))))
                     do (when (and fixed (> from next))
                          (setf next (or (funcall fixed rope from reach halt) reach))
                          (when (>= next reach) (loop-finish))
                          (let ((holder (corpus-file-at corpus next)))
                            (when (> holder index)
                              (setf index holder from (aref starts holder)))))
                        (let* ((end (corpus-file-end corpus index)) (text-end (- end added)))
                          (scan-from from (min to text-end) text-end (aref starts index))
                          (setf from end index (1+ index))))))
      marked)))

(defun corpus-scan-files (corpus from to scan undo)
  "Call SCAN with FROM and TO, octets of CORPUS's text, to search what lies
between; when a pattern is TUATARA.RUNTIME:TOO-DEEP for it and it holds several
files, UNDO, then SCAN with the part of each file in turn. Returns the indices
of the files the pattern is too deep for, what SCAN found in them before that
kept."
  (handler-case (progn (funcall scan from to) '())
    (tuatara.runtime:too-deep ()
      (let ((file (corpus-file-at corpus from)))
        (if (<= to (corpus-file-end corpus file))
            (list file)
            (progn
              (funcall undo)
              (loop for index from file
                    while (< from to)
                    append (corpus-scan-files corpus from (min to (corpus-file-end corpus index)) scan undo)
                    do (setf from (corpus-file-end corpus index)))))))))

(defun corpus-scan-chunk (corpus input regex from to carry most stop)
  "The lines of CORPUS from octet FROM below TO matching INPUT, REGEX as
CORPUS-LINES takes it, in order and at most MOST, a match before having run on
to CARRY when it is given. T as a second value when STOP, asked now and then,
answered true; as a third where its last match ends, when past TO; as a fourth
the indices of the files not searched through (CORPUS-SCAN-FILES)."
  (let* ((lines '()) (count 0) (stopped nil) (marked from) (reach (or carry 0)) (deep '())
         (halt (and stop (lambda () (when (funcall stop) (setf stopped t)))))
         (crlf (corpus-crlf corpus)) (starts (file-corpus-starts corpus)))
    (loop with index = (corpus-file-at corpus from)
          while (and (< from to) (< count most) (not stopped))
          do (let* ((ending (aref crlf index))
                    ;; the files from INDEX on whose lines end alike, searched as one
                    (next (or (loop for k from (1+ index) below (length starts)
                                    when (/= (aref crlf k) ending) return k)
                              (length starts)))
                    (stretch-end (if (< next (length starts)) (min to (aref starts next)) to))
                    (matchers (search-input-matchers input regex)))
               (when matchers
                 (let ((before (list lines count marked reach)))
                   (setf deep
                         (append
                          (corpus-scan-files
                           corpus from stretch-end
                           (lambda (low high)
                             (when (and (< count most) (not stopped))
                               (setf marked
                                     (corpus-scan-stretch
                                      corpus low high matchers
                                      (lambda (line) (push line lines) (>= (incf count) most))
                                      :carry (and carry (= low from) (> carry from) carry)
                                      :marked marked :crlf (= ending 1)
                                      :note-end (lambda (e) (setf reach (max reach e))) :halt halt))))
                           (lambda () (setf (values lines count marked reach) (values-list before))))
                          deep))))
               (setf from stretch-end index next carry nil)))
    (values (nreverse lines) stopped (and (> reach to) reach) deep)))

(defun corpus-lines
    (corpus input &key (regex t) stop (most *search-files-lines-limit*) (start 0) end (parallel t) carry)
  "The lines of CORPUS matching INPUT: with REGEX, its words (separated by
spaces) each a regular expression, all found on the line, in any order; else
the whole of it as literal text. A line is matched by the longest word when any
part of a match of it lies on the line, from the line holding the match's first
octet through the line holding its last, or an empty match is in it, as a
search filter matches it; each such line is given once, its text without its
line end, when the other words are found on it too. Each file is searched as a
text of its own: no match runs from one file into the next or takes the newline
put after a file (FILE-CORPUS-JOINED), \\A and \\z match where the file begins
and ends, and a lookbehind sees nothing of the file before. The files are
searched as one text all the same for a pattern that cannot tell
\(MATCHER-LINE-ALONE-P). A list of (INDEX LINE OFFSET TEXT) in file order, at
most MOST (*SEARCH-FILES-LINES-LIMIT*), between the octets START and END of its
text (all of it by default). INDEX is the file's index and LINE the line's
number in it (from 1). OFFSET is the offset in the line where the longest
word's first match on it begins (0 for a match coming from the line before).
TEXT is the line, or of one longer than *LISTED-LINE-OCTETS* its start, :CUT
following it then. A file whose lines end with a carriage return and a newline
is searched as such (CORPUS-CRLF): $ matches before the carriage return, and
the line given leaves it off. The text is cut at line starts into chunks of
about *SEARCH-CHUNK* octets, the same however many cores there are. Each is
searched on its own and their lines joined in order. A chunk into which a match
of the one before runs is searched again from where that match ends. So a
search of words found on many lines takes no longer than one of a rare word and
finds what one scan finds. With PARALLEL false, they are searched on this
thread alone, one after another. The text past END is seen by a match running
on into it, and a third value is where the last such match ends; CARRY, when
given, is where one of the text before START ended, the lines from START
through it matched and the search going on from there. NIL at once when STOP,
asked every few milliseconds on each thread, answers true, and a second value
true then. A file the pattern is TUATARA.RUNTIME:TOO-DEEP for is searched only
as far as that, the others whole: a fourth value lists the indices of such
files."
  (let* ((rope (file-corpus-rope corpus))
         (size (min (or end (tuatara.text:rope-octet-length rope)) (tuatara.text:rope-octet-length rope))))
    ;; worked out once, before the threads ask for it
    (corpus-crlf corpus)
    (flet ((scan (from to carry)
             (multiple-value-list (corpus-scan-chunk corpus input regex from to carry most stop))))
      (when (and stop (funcall stop))
        (return-from corpus-lines (values nil t)))
      (let* ((length (- size start))
             (chunks (max 1 (floor length *search-chunk*)))
             (bounds (let ((at start))
                       (append (loop for k from 1 below chunks
                                     collect (setf at (max at (tuatara.text:rope-line-start
                                                               rope (+ start (floor (* k length) chunks))))))
                               (list size))))
             (froms (cons start (butlast bounds)))
             (results (tuatara.runtime:run-tasks
                       (coerce (loop for from in froms
                                     for to in bounds
                                     for first = t then nil
                                     collect (let ((from from) (to to) (carry (and first carry)))
                                               (lambda () (scan from to carry))))
                               'simple-vector)
                       :parallelism (if parallel (tuatara.runtime:cpu-count) 1))))
        ;; a chunk a match of the one before runs into searched again from where that match ends
        (loop for k from 1 below (length results)
              for carry = (third (svref results (1- k)))
              for from = (nth k froms)
              when (and carry (> carry from) (not (second (svref results (1- k)))))
                do (setf (svref results k) (scan from (nth k bounds) carry)))
        (if (some #'second results)
            (values nil t)
            (let ((all (loop for (lines) across results append lines)))
              (values (subseq all 0 (min most (length all))) nil (third (svref results (1- (length results))))
                      (sort (remove-duplicates (loop for (nil nil nil deep) across results append deep)) #'<))))))))

(defparameter *search-disk-piece* (* 4 1024 1024)
  "How many octets of a file too large to be kept in memory for a search are
searched at a time (LINES-ON-DISK). As many again are read after it, or as far
as a match may reach (TUATARA.SYNTAX:*REGEX-LONGEST-MATCH*) when that is more.
That way a match running on past a piece's end is seen as one scan of the whole
file sees it.")

(defparameter *search-disk-before* 4096
  "How many octets before each piece of a file searched from disk are read
with it (LINES-ON-DISK), for a lookbehind to see them; \\A matches only where
the file begins.")

(defparameter *search-disk-longest-line* (* 64 1024 1024)
  "The longest line of a file searched from disk that is searched whole, and
how much further than the octets read ahead a match is followed
\(LINES-ON-DISK). What is read at a time grows by up to this to hold such a
line or such a match. A longer line is searched in pieces of this size, and a
match across their edge is missed.")

(defun open-text-to-search (path)
  "The file at PATH opened for reading to be searched, as a file descriptor
\(FD), when it is a regular file of text (READ-TEXT-FILE), never through a
link; NIL when it is no text or cannot be opened, which is said."
  (and (multiple-value-bind (octets why) (read-text-file path :most 0)
         (or octets (eq why :too-large)))
       (ignoring-errors-reported ("opening ~a to search" path)
         (tuatara.io:open-for-reading path t :accept '(:regular) :follow nil))))

(defun lines-moved (lines by)
  "LINES, each (INDEX LINE OFFSET TEXT) as CORPUS-LINES gives them, with each
LINE number moved on by BY."
  (mapcar (lambda (line) (list* (first line) (+ by (second line)) (cddr line))) lines))

(defun lines-on-disk
    (path relative root input &key (regex t) cancel (most *search-files-lines-limit*) (inside "") (parallel t))
  "Completion candidates for the lines of the file at PATH matching INPUT (a
regular expression's words with REGEX, else literal text: CORPUS-LINES), as
LINE-CANDIDATES makes them (RELATIVE its path from ROOT, a directory's path
INSIDE left off). The file is read from disk and searched a piece of
*SEARCH-DISK-PIECE* octets at a time, each ending at a line end and let go of
before the next, so that a gigantic file is never held in memory whole. The
octets after a piece are read with it, a match running on into them seen whole
and the next piece searched on from where it ends, so that the lines are those
one scan of the whole file finds (what is read grows for a longer line or
match, up to *SEARCH-DISK-LONGEST-LINE* more). The octets before a piece
are read with it too (*SEARCH-DISK-BEFORE*), so that a lookbehind sees them
and \\A matches only where the file begins. Nothing for a file that is no
text (READ-TEXT-FILE). At most MOST; CANCEL, a cons, stops it when its car
turns true. A second value is true when the file, within INSIDE, was not
searched, being no text or not readable, and a third when it was not searched
through, the pattern TUATARA.RUNTIME:TOO-DEEP for it."
  (let ((found '()) (count 0) (unread nil) (deep nil))
    (when (uiop:string-prefix-p inside relative)
      (let ((fd (open-text-to-search path)))
        (if (null fd)
            (setf unread t)
            (unwind-protect
                 (let* ((size (let ((stamp (ignoring-errors-reported ("examining ~a" path)
                                             (tuatara.io:fd-stamp fd path))))
                                (if stamp (tuatara.io:stamp-size stamp) *search-disk-piece*)))
                        (ahead (max *search-disk-piece* tuatara.syntax:*regex-longest-match*))
                        (limit (+ *search-disk-before* *search-disk-longest-line* ahead))
                        ;; no larger than the file, so that a small one costs little
                        (buffer (make-array (max 1 (min (+ *search-disk-before* *search-disk-piece* ahead) size))
                                            :element-type '(unsigned-byte 8)))
                        (offset 0) (lines-before 0) (carry nil)
                        ;; how the file's lines end, as its start tells and no piece after it can
                        (endings nil))
                   (loop
                     (when (or (car cancel) (>= count most)) (return))
                     (let* ((back (min offset *search-disk-before*))
                            (got (ignoring-errors-reported ("reading ~a to search" path)
                                   (tuatara.io:read-fd-at fd buffer (- offset back) :path path))))
                       ;; the rest of a file that cannot be read was not searched, which is said
                       (cond ((null got) (setf unread t) (return)) ((<= got back) (return)))
                       (let* ((whole (or (< got (length buffer)) (>= (+ offset (- got back)) size)))
                              ;; the piece: from OFFSET, BACK into what was read, up to its last line end
                              ;; before what is read ahead
                              (newline (and (not whole)
                                            (or (tuatara.text:octets-line-end-position-backward
                                                 buffer back (max back (min got (- (length buffer) ahead))) got)
                                                (tuatara.text:octets-line-end-position-backward buffer back got nil))))
                              (growing (< (length buffer) limit)))
                         (if (and (not whole) (null newline) growing)
                             (setf buffer (grown-octets buffer limit))
                             (let* ((end (if newline (1+ newline) got))
                                    (rope (tuatara.text:octets->rope
                                           (coerce (subseq buffer 0 got) 'tuatara.text:octets)))
                                    ;; the lines of what is read before the piece, seen by a lookbehind only
                                    (seen-before (tuatara.text:byte->line rope back))
                                    (corpus (make-file-corpus rope (vector relative) (vector 0) root nil endings)))
                               (multiple-value-bind (lines stopped reach deep-here)
                                   (corpus-lines corpus input :regex regex :most (- most count)
                                                              :stop (lambda () (car cancel))
                                                              :parallel parallel :start back :end end
                                                              :carry (and carry (+ back carry)))
                                 (declare (ignore stopped))
                                 (when deep-here (setf deep t))
                                 (if (and reach (>= reach got) (not whole) growing)
                                     ;; a match running to the end of what was read: read more and search again
                                     (setf buffer (grown-octets buffer limit))
                                     (progn
                                       (dolist (candidate (line-candidates
                                                           corpus (lines-moved lines (- lines-before seen-before))
                                                           inside))
                                         (push candidate found)
                                         (incf count))
                                       (setf endings (corpus-crlf corpus))
                                       (incf lines-before (tuatara.text:octets-line-ends buffer back end got))
                                       (incf offset (- end back))
                                       (setf carry (and reach (> reach end) (- reach end))))))))))))
              (ignoring-errors-reported ("closing ~a" path) (sb-posix:close fd))))))
    (values (nreverse found) unread deep)))

(defun grown-octets (octets limit)
  "An empty vector of octets twice as long as OCTETS, but no longer than LIMIT."
  (make-array (min limit (* 2 (length octets))) :element-type '(unsigned-byte 8)))

(defun lines-on-disk-many (files root input &key (regex t) cancel (most *search-files-lines-limit*) (inside ""))
  "LINES-ON-DISK for each of FILES, each (RELATIVE PATH), INPUT and REGEX as
it takes them, searched a file to a core at once, a batch after another: their
candidates, in the order of FILES, at most MOST; CANCEL, a cons, stops it when
its car turns true. A second value counts the files looked at that were not
searched, being no text or not readable, and a third lists the paths from ROOT
of those not searched through, the pattern TUATARA.RUNTIME:TOO-DEEP for them."
  (let ((found '()) (count 0) (unread 0) (deep '())
        (batch (* 2 (tuatara.runtime:cpu-count))))
    (loop for rest on files by (lambda (list) (nthcdr batch list))
          while (and (< count most) (not (car cancel)))
          do (let* ((some (loop for file in rest repeat batch collect file))
                    (results (tuatara.runtime:run-tasks
                              (coerce (mapcar (lambda (file)
                                                (destructuring-bind (relative path) file
                                                  (lambda ()
                                                    (multiple-value-call #'list relative
                                                      (lines-on-disk path relative root input :regex regex
                                                                                              :cancel cancel :most most
                                                                                              :inside inside
                                                                                              :parallel nil)))))
                                              some)
                                      'simple-vector))))
               (loop for (relative candidates skipped too-deep) across results
                     do (when skipped (incf unread))
                        (when too-deep (push relative deep))
                        (dolist (candidate candidates)
                          (when (< count most)
                            (push candidate found)
                            (incf count))))))
    (values (nreverse found) unread (nreverse deep))))

(defun line-candidates (corpus lines &optional (inside ""))
  "Completion candidates for LINES of CORPUS (CORPUS-LINES) as path:line: text,
each standing for (PATH LINE OFFSET TEXT), TEXT the line as listed, NIL for one
cut short (\\[search-files-list] edits the others), here or by CORPUS-LINES,
which is shown with … after it; with INSIDE, a directory's path from the
corpus's root, only those of files in it, their paths from it."
  (loop for (index line offset text cut) in lines
        for path = (aref (file-corpus-paths corpus) index)
        when (uiop:string-prefix-p inside path)
          collect (let* ((shown (string-left-trim '(#\Space #\Tab) text))
                         (long (or cut (> (length shown) 200))))
                    (make-candidate (format nil "~a:~d: ~a" (subseq path (length inside))
                                            (user-count-number (1- line) :line)
                                            (if long
                                                (format nil "~a…" (subseq shown 0 (min 200 (length shown))))
                                                shown))
                                    :value (list (concatenate 'string (file-corpus-root corpus) path) line offset
                                                 (and (not long) shown))))))

(defparameter *search-files-piece* (* 4 1024 1024)
  "About how many octets of text each piece of the files read for a search
holds: each is searched as soon as it is read.")

(define-record (corpus-gatherer (:constructor make-corpus-gatherer (limit piece give-piece give-large)) (:copier nil))
  "How the text of files is taken in for searching, in pieces, by the search of
many files and by the directories kept read alike. LIMIT is the most octets
kept in all. PIECE is about how many each piece holds. GIVE-PIECE is a function
given each piece as it is full, its TEXTS, each (RELATIVE OCTETS STAMP), in
order, and its SIZE, their octets with a newline after each. GIVE-LARGE is one
given the RELATIVE and PATH of each text file too large for what is left of
LIMIT, to be searched from disk (LINES-ON-DISK). TOTAL is the octets kept so
far. TEXTS and SIZE are the piece being filled."
  (limit nil :documentation "The most octets of text GATHERER keeps in all.")
  (piece nil :documentation "About how many octets each piece GATHERER gives holds.")
  (give-piece nil :documentation "The function GATHERER gives each piece as it is full, its TEXTS and its SIZE.")
  (give-large nil
              :documentation "The function GATHERER gives the RELATIVE name and PATH of each text file too large for
what is left of its limit.")
  (total 0 :documentation "How many octets of text GATHERER has kept so far.")
  (texts '() :documentation "The texts of the piece GATHERER is filling, latest first, each (RELATIVE OCTETS STAMP).")
  (size 0 :documentation "The octets of the piece GATHERER is filling, with a newline after each text."))

(setf (documentation 'make-corpus-gatherer 'function) "Return a CORPUS-GATHERER.")

(defun gather-piece (gatherer)
  "Give the piece GATHERER is filling, when it holds any text, and begin another."
  (when (corpus-gatherer-texts gatherer)
    (funcall (corpus-gatherer-give-piece gatherer)
             (nreverse (corpus-gatherer-texts gatherer))
             (corpus-gatherer-size gatherer))
    (setf (corpus-gatherer-texts gatherer) '()
          (corpus-gatherer-size gatherer) 0)))

(defun gather-text-file (gatherer relative path &key stamp (octets nil given))
  "Take in the file at PATH, RELATIVE its path from the root, with GATHERER:
its text, OCTETS when GIVEN, else read (READ-TEXT-FILE) unless STAMP says it
is too large for what is left of the limit; one too large given as such, to
be searched from disk. :TEXT when its text was taken, :LARGE when it was too
large, NIL when it is not text."
  (let ((limit (corpus-gatherer-limit gatherer))
        (total (corpus-gatherer-total gatherer)))
    (flet ((large ()
             (funcall (corpus-gatherer-give-large gatherer) relative path)
             :large))
      (if (and (not given) stamp (> (+ total (tuatara.io:stamp-size stamp) 1) limit))
          (large)
          (multiple-value-bind (octets why) (if given octets (read-text-file path :most (- limit total 1)))
            (cond ((eq why :too-large) (large))
                  ((null octets) nil)
                  ((> (+ total (length octets) 1) limit) (large))
                  (t (push (list relative octets stamp) (corpus-gatherer-texts gatherer))
                     (incf (corpus-gatherer-size gatherer) (1+ (length octets)))
                     (incf (corpus-gatherer-total gatherer) (1+ (length octets)))
                     (when (>= (corpus-gatherer-size gatherer) (corpus-gatherer-piece gatherer))
                       (gather-piece gatherer))
                     :text)))))))

(defun gather-file-texts (root)
  "Start reading the text files under the directory ROOT (FILES-UNDER, what
.gitignore files leave out left out) on a thread of their own, up to
*SEARCH-FILES-LIMIT* octets, in pieces of about *SEARCH-FILES-PIECE*, each a
FILE-CORPUS given as it is read (GATHER-TEXT-FILE); the GATHERING. A text
file too large for what is left of the limit, or past the most files read
\(*INDEXED-FILES-MOST*), is given as (:LARGE RELATIVE PATH), to be searched
from disk (LINES-ON-DISK); one that is no text, or cannot be read, as
\(:UNREAD RELATIVE). Once all are read, each directory that left entries out
is given as (:LEFT-OUT . ROW) (LEFT-OUT-ROW)."
  (let ((limit *search-files-limit*)
        (piece *search-files-piece*)
        (most *indexed-files-most*)
        (root (directory-name root)))
    (start-gathering
     "tuatara reading files to search"
     (lambda (give cancel)
       (flet ((large (relative path) (funcall give (list :large relative path))))
         (let ((gatherer (make-corpus-gatherer limit piece
                                               (lambda (texts size)
                                                 (funcall give (make-corpus (mapcar (lambda (text)
                                                                                      (cons (first text) (second text)))
                                                                                    texts)
                                                                            size root)))
                                               #'large)))
           (files-under root :gitignore t :cancel cancel :limit most
                             :each (lambda (path relative)
                                     (unless (or (car cancel) (gather-text-file gatherer relative path))
                                       (funcall give (list :unread relative))))
                             :past (lambda (path relative) (large relative path))
                             :left-out (lambda (row) (funcall give (cons :left-out row))))
           (gather-piece gatherer)))))))

(defun make-corpus (texts size root)
  "A FILE-CORPUS of TEXTS, each (RELATIVE . OCTETS), SIZE octets with a
newline after each (FILE-CORPUS-JOINED), their paths from ROOT."
  (let ((all (make-array size :element-type '(unsigned-byte 8)))
        (paths (make-array (length texts)))
        (starts (make-array (length texts)))
        (at 0))
    (loop for (path . octets) in texts
          for i from 0
          do (setf (aref paths i) path (aref starts i) at)
             (replace all octets :start1 at)
             (incf at (length octets))
             (setf (aref all at) 10)
             (incf at))
    (make-file-corpus (tuatara.text:octets->rope all) paths starts root t)))

(defun corpus-range (corpus inside)
  "The octets of CORPUS's text holding the files under INSIDE, a directory's
path from its root (\"\" for all), as two values, START and END; NIL when it
holds none. The files of a directory lie together, as they were read."
  (let* ((paths (file-corpus-paths corpus))
         (starts (file-corpus-starts corpus))
         (first (position-if (lambda (path) (uiop:string-prefix-p inside path)) paths)))
    (when first
      (let ((last (or (position-if (lambda (path) (uiop:string-prefix-p inside path)) paths :from-end t) first)))
        (values (aref starts first)
                (if (< (1+ last) (length starts))
                    (aref starts (1+ last))
                    (tuatara.text:rope-octet-length (file-corpus-rope corpus))))))))

(defvar *index-searches* (list 0)
  "A cons whose car counts the searches over a directory kept read
\(*INDEXED-DIRECTORIES*) under way now, for the mode line's sign of them.")

(define-record (found-lines (:constructor make-found-lines (lines index words &optional more)) (:copier nil))
  "The lines a search of files found, as a list of places (STEP-PLACE): LINES,
a vector of (PATH LINE OFFSET), in the order listed, INDEX, the one gone to
last, WORDS, what was searched for, and MORE, true when the search may find
more lines than these, having stopped at its most or not ended."
  (lines #() :type simple-vector :read-only t
         :documentation "The lines a search of files found, each (PATH LINE OFFSET).")
  (index 0 :type fixnum :documentation "The line of a FOUND-LINES gone to last.")
  (words "" :type string :read-only t
         :documentation "What the search of files that found a FOUND-LINES' lines searched for.")
  (more nil :read-only t :documentation "True when a FOUND-LINES' lines are not all its search may find."))

(defmethod places-name ((places found-lines))
  "The search for what was searched for, shortened to a few words: the search for kiwi."
  (format nil "the search for ~a"
          (tuatara.display:shorten-string (escape-controls (found-lines-words places)) 40 :one-line t)))

(defmethod step-place ((places found-lines) direction)
  "Visit the file of the line found after the one gone to last (DIRECTION 1),
or before it (-1), at that line, as choosing it in the search does."
  (let* ((lines (found-lines-lines places))
         (next (+ (found-lines-index places) direction)))
    (if (< -1 next (length lines))
        (destructuring-bind (path line offset &optional text) (svref lines next)
          (declare (ignore text))
          (setf (found-lines-index places) next)
          (show-file-line path line :offset offset)
          (message "Line ~:d of ~:[~;the first ~]~:d found" (1+ next) (found-lines-more places) (length lines)))
        (say-places-end places direction))))

(defvar *list-found-lines* nil
  "While \\[search-in-files] asks: a function of no arguments that ends its question
and has the lines found listed in a buffer of their own, for \\[search-files-list].")
(pushnew '*list-found-lines* *question-variables*)

(defvar *search-files-keymap* (make-keymap :name "search-files" :parent *pattern-keymap*)
  "The keys of the question \\[search-in-files] asks: those of *PATTERN-KEYMAP*, and
\\<search-files>\\[search-files-list].")

(define-command search-files-list (:cursors :once)
  "While searching files (\\[search-in-files]), list the lines found so far in a
buffer of their own, one each as path:line: text, to go through with
\\<search-results-mode>\\[list-visit] or to change at once, with \\[search-results-edit], and write
back into their files."
  (if *list-found-lines*
      (funcall *list-found-lines*)
      (message "Lines found are listed while searching files")))

(define-keys *search-files-keymap* '(("C-c C-l" search-files-list)))

(defun found-lines-cut (count most ended &optional (unread 0) (left-out '(0 0 0 0 0)) short deep)
  "What to say of COUNT lines found by a search of files as they are listed, NIL
when there is nothing to say: that it stopped at MOST
\(*SEARCH-FILES-LINES-LIMIT* when it began), or had not ENDED; that UNREAD files
were not searched, being no text or not readable, when there were any; how many
entries were LEFT-OUT, five counts as LEFT-OUT-UNDER gives them, when any were
\(LEFT-OUT-WORDS), directories that cannot be read among them; that longer
matches were not looked for, when SHORT, as there may be some; and which files
were not searched through, DEEP the paths of those the pattern is too deep for."
  (let ((lines (cond ((>= count most)
                      (format nil "The first ~:d lines found only: the search stops there, and more may be found ~
(*search-files-lines-limit* to see more)" count))
                     ((not ended)
                      (format nil "Only the ~:d line~:p found so far: the search had not ended" count))))
        (files (and (plusp unread)
                    (format nil "~:d file~:p not searched: no text (binary, UTF-16, a picture, an archive, ~
encrypted) or not readable" unread))))
    (let ((said (remove nil (list lines files
                                  (let ((words (unread-directories-words left-out)))
                                    (and words (format nil "~a, as ~:[they~;it~] cannot be read"
                                                       words (= 1 (fourth left-out)))))
                                  (left-out-words left-out)
                                  (and short (string-upcase (longest-match-words short) :end 1))
                                  (and deep (format nil "Not searched through, the pattern too deep for them: ~
~{~a~^, ~}" deep))))))
      (and said (format nil "~{~a~^. ~}" said)))))

(defun left-out-words (left-out)
  "Words saying how many entries a search of files left out, LEFT-OUT, five
counts as LEFT-OUT-UNDER gives them: hidden ones, backups, symbolic links and
those .gitignore files leave out, a directory counting as one; NIL when none.
The directories not read are said apart (UNREAD-DIRECTORIES-WORDS)."
  (destructuring-bind (hidden backups links unread ignored) left-out
    (declare (ignore unread))
    (let ((all (+ hidden backups links ignored)))
      (and (plusp all)
           (format nil "~:d left out, files or directories:~{ ~a~^,~}" all
                   (remove nil (list (and (plusp hidden) (format nil "~:d hidden" hidden))
                                     (and (plusp backups) (format nil "~:d backup~:p" backups))
                                     (and (plusp links) (format nil "~:d symbolic link~:p" links))
                                     (and (plusp ignored) (format nil "~:d as .gitignore files say" ignored)))))))))

(defun unread-directories-words (left-out)
  "Words saying how many directories a search of files could not read, and so
did not search, by LEFT-OUT, five counts as LEFT-OUT-UNDER gives them; NIL when
it read them all."
  (let ((unread (fourth left-out)))
    (and (plusp unread) (format nil "~:d director~:@p not searched" unread))))

(defun found-lines-note (count most unread &optional slow (left-out '(0 0 0 0 0)) short deep long)
  "What the question of a search of files says in brackets of the COUNT lines
found so far: that they are the first MOST only, when the search stops there,
that the pattern was given up as too SLOW on these files, how many files,
UNREAD, and how many directories were not searched, how many entries were
LEFT-OUT, five counts as LEFT-OUT-UNDER gives them, that longer matches were
not looked for, when SHORT, as there may be some, how many files were not
searched through, DEEP the paths of those the pattern is too deep for, a single
one named, and while LONG, that the search goes on and why it takes long; NIL
when none of these."
  (let ((notes (remove nil (list (cond (slow "slow pattern: search stopped")
                                       ((>= count most) (format nil "first ~:d lines only" most)))
                                 (and (plusp unread) (format nil "~:d file~:p not searched" unread))
                                 (unread-directories-words left-out)
                                 (let ((others (- (reduce #'+ left-out) (fourth left-out))))
                                   (and (plusp others) (format nil "~:d left out" others)))
                                 (longest-match-words short)
                                 (and long (format nil "still searching: ~a" (long-look-words)))
                                 (and deep (format nil "~:[~:d files~;~*~a~] not searched through: pattern too deep"
                                                   (null (rest deep)) (length deep) (first deep)))))))
    (and notes (format nil "~{~a~^; ~}" notes))))

(define-record (file-pieces (:constructor make-file-pieces (corpora large read-all)) (:copier nil))
  "The text of files read for a search of files as it comes in, between the
editor's thread, which takes it in (FILE-PIECES-ADD), and the thread
searching it, which waits for each piece (FILE-PIECES-WAIT): every slot is
read and written under LOCK alone. CORPORA are the pieces read so far, each a
FILE-CORPUS; LARGE the text files too large to keep, each (RELATIVE PATH),
searched from disk; READ-ALL true once nothing more will come."
  (lock (sb-thread:make-mutex :name "search pieces") :documentation "The lock of FILE-PIECES.")
  (more (sb-thread:make-waitqueue :name "search pieces read")
        :documentation "Woken when pieces come to FILE-PIECES or all is read.")
  (corpora '() :documentation "The pieces of FILE-PIECES read so far, each a FILE-CORPUS, in order.")
  (large '() :documentation "The files of FILE-PIECES too large to keep, each (RELATIVE PATH), in order.")
  (read-all nil :documentation "True once nothing more comes to FILE-PIECES."))

(setf (documentation 'make-file-pieces 'function) "Return the text of files read for a search (see FILE-PIECES).")

(defun file-pieces-add (pieces new done)
  "Take NEW into PIECES, what a reading of files gave since (GATHER-FILE-TEXTS):
each a FILE-CORPUS, (:LARGE RELATIVE PATH) for a file too large to keep,
\(:UNREAD ...) for one not read, or (:LEFT-OUT . ROW) for what a directory left
out (LEFT-OUT-ROW); with DONE, nothing more will come. The thread waiting is
woken. Returns how many files were not read, and the rows of what was left
out."
  (let ((unread 0) (left-out '()))
    (sb-thread:with-mutex ((file-pieces-lock pieces))
      (let ((corpora '()) (large '()))
        (dolist (thing new)
          (case (and (consp thing) (first thing))
            (:large (push (rest thing) large))
            (:unread (incf unread))
            (:left-out (push (rest thing) left-out))
            (t (push thing corpora))))
        (setf (file-pieces-corpora pieces) (append (file-pieces-corpora pieces) (nreverse corpora))
              (file-pieces-large pieces) (append (file-pieces-large pieces) (nreverse large))))
      (when done (setf (file-pieces-read-all pieces) t))
      (when (or new done) (sb-thread:condition-broadcast (file-pieces-more pieces))))
    (values unread left-out)))

(defun file-pieces-wait (pieces index cancel)
  "The INDEX-th piece of PIECES, a FILE-CORPUS, waited for while more may come;
NIL when there are no more, or once CANCEL's car turns true, which is looked
at every tenth of a second."
  (let ((lock (file-pieces-lock pieces)))
    (sb-thread:with-mutex (lock)
      (loop until (or (< index (length (file-pieces-corpora pieces))) (file-pieces-read-all pieces) (car cancel))
            do (tuatara.runtime:wait-on (file-pieces-more pieces) lock 0.1))
      (and (< index (length (file-pieces-corpora pieces))) (not (car cancel))
           (nth index (file-pieces-corpora pieces))))))

(defun file-pieces-large-files (pieces)
  "The files of PIECES too large to keep, each (RELATIVE PATH), as they are now."
  (sb-thread:with-mutex ((file-pieces-lock pieces))
    (copy-list (file-pieces-large pieces))))

(defun file-pieces-files-read (pieces)
  "How many files the pieces of PIECES hold while more may come to it; NIL once
all is read."
  (sb-thread:with-mutex ((file-pieces-lock pieces))
    (and (not (file-pieces-read-all pieces))
         (loop for corpus in (file-pieces-corpora pieces) sum (length (file-corpus-paths corpus))))))

(define-record (files-search (:constructor %make-files-search) (:copier nil))
  "A search of files as words are typed (SEARCH-FILES-AS-READ), kept on the
editor's thread: the files read meanwhile and the search of the input typed
last, started, taken in and given up by FILES-SEARCH-START,
FILES-SEARCH-TAKE and FILES-SEARCH-STOP. Only PIECES is shared with the
searching thread. FOUND is the lines found, for FOUND-INPUT, which is not the
input typed last while FRESH is true: the lines of the input before stay
shown until the new search gives some, so that the list and the preview do
not empty and fill again at every key."
  (index nil :documentation "The index kept read the files are searched in, or NIL when they are read now.")
  (inside "" :documentation "The path under the index's root the search is limited to, \"\" for all of it.")
  (root-name "" :documentation "The native name of the directory the files are searched under.")
  (reading nil :documentation "The reading of the files in the background (GATHER-FILE-TEXTS), or NIL.")
  (pieces nil :documentation "The text read so far, a FILE-PIECES, all of it at once from an index.")
  (editor nil :documentation "The editor whose thread the search belongs to, for the sign of its work.")
  (most 0 :documentation "The most lines a search gives (*SEARCH-FILES-LINES-LIMIT* when it began).")
  (unread 0 :documentation "How many files the reading or the index found no text or not readable.")
  (unread-on-disk 0 :documentation "How many files searched from disk by the search of the input typed last were not.")
  (left-out '(0 0 0 0 0) :documentation "How many entries were left out, five counts as LEFT-OUT-UNDER gives them.")
  (searching nil :documentation "The search of the input typed last, a gathering, or NIL.")
  (searched-input nil :documentation "The input and kind, (INPUT REGEX), of the search last started, or NIL.")
  (found '() :documentation "The lines found, as candidates, for FOUND-INPUT.")
  (found-input nil :documentation "The input and kind, (INPUT REGEX), the lines FOUND were found for, or NIL.")
  (fresh nil :documentation "True until the search of the input typed last has given lines.")
  (searched-all nil :documentation "True once the search of the input typed last has ended.")
  (short nil :documentation "True once that search came on a place where a match may be longer than is looked for.")
  (deep '() :documentation "The paths of the files the pattern of that search was too deep for, as they are listed.")
  (slow nil :documentation "True once that search was given up, its pattern too slow on these files.")
  (cell nil :documentation "What the scans of that search note (TUATARA.SYNTAX:*SCAN-CUT-SHORT*), or NIL.")
  (long nil :documentation "True while that search reads on for long, its pattern looking far ahead.")
  (regex t :documentation "True when what is typed is a regular expression's words, NIL for literal text.")
  (toggled nil :documentation "True once REGEX was switched, till the lines are worked out again.")
  (checked (list nil) :documentation "The input and kind last looked at and its problem, ((INPUT . REGEX) . PROBLEM)."))

(setf (documentation '%make-files-search 'function) "Return a search of files (see FILES-SEARCH).")

(defun make-files-search (root)
  "A search of the files under ROOT, nothing typed yet: their text taken from
the index kept read that holds ROOT (INDEX-SEARCH-START), else read in the
background from now on (GATHER-FILE-TEXTS)."
  (multiple-value-bind (index inside) (index-for root)
    (if index
        (multiple-value-bind (corpora large unread left-out root-name) (index-search-start index inside)
          (%make-files-search :index index :inside inside :root-name root-name :editor *editor*
                              :pieces (make-file-pieces corpora large t) :unread unread :left-out left-out
                              :most *search-files-lines-limit*))
        (%make-files-search :root-name (directory-name root) :reading (gather-file-texts root) :editor *editor*
                            :pieces (make-file-pieces '() '() nil) :left-out (left-out-under '() "")
                            :most *search-files-lines-limit*))))

(defun files-search-problem (search input)
  "Why INPUT, of the kind SEARCH reads now, cannot be searched for, or NIL
\(SEARCH-INPUT-PROBLEM), worked out once for each input and kind."
  (let ((key (cons input (files-search-regex search))) (checked (files-search-checked search)))
    (if (equal (car checked) key)
        (cdr checked)
        (cdr (setf (files-search-checked search)
                   (cons key (search-input-problem input (files-search-regex search))))))))

(defun files-search-toggle (search)
  "Switch SEARCH between a regular expression's words and literal text."
  (setf (files-search-regex search) (not (files-search-regex search))
        (files-search-toggled search) t))

(defun %files-search-start (search input)
  "Start SEARCH's search of INPUT on a thread of its own, stopping the one
under way: each piece read is searched as it comes, then the files too large
to keep, from disk, at most MOST lines in all."
  (when (files-search-searching search) (stop-gathering (files-search-searching search)))
  (let ((regex (files-search-regex search))
        (index (files-search-index search))
        (inside (files-search-inside search))
        (pieces (files-search-pieces search))
        (root-name (files-search-root-name search))
        (editor (files-search-editor search))
        (most (files-search-most search))
        ;; the question says that it reads on for long, no message
        (cell (cons nil :quiet)))
    (setf (files-search-searched-input search) (list input regex)
          (files-search-fresh search) t
          (files-search-searched-all search) nil
          (files-search-slow search) nil (files-search-short search) nil (files-search-deep search) '()
          (files-search-unread-on-disk search) 0
          (files-search-cell search) cell (files-search-long search) nil
          (files-search-searching search)
          (start-gathering
           "tuatara searching files"
           (lambda (give cancel)
             (when index
               (sb-ext:atomic-incf (car *index-searches*))
               (note-sign-work :searching editor))
             (unwind-protect
                  (call-searching-index
                   index
                   (lambda ()
                     (let ((count 0) (tuatara.syntax:*scan-cut-short* cell))
                       (loop for i from 0
                             for corpus = (file-pieces-wait pieces i cancel)
                             while (and corpus (< count most))
                             do (multiple-value-bind (from to) (corpus-range corpus inside)
                                  (when from
                                    (multiple-value-bind (lines stopped reach deep)
                                        (corpus-lines corpus input :regex regex :start from :end to
                                                                   :most (- most count)
                                                                   :stop (lambda () (car cancel)))
                                      (declare (ignore stopped reach))
                                      (incf count (length lines))
                                      (dolist (candidate (line-candidates corpus lines inside))
                                        (funcall give candidate))
                                      (dolist (index deep)
                                        (funcall give (list :deep (subseq (aref (file-corpus-paths corpus) index)
                                                                          (length inside)))))))))
                       ;; then the files too large to keep, from disk, once all is read
                       (when (< count most)
                         (multiple-value-bind (candidates skipped deep)
                             (lines-on-disk-many (file-pieces-large-files pieces) root-name input
                                                 :regex regex :cancel cancel :most (- most count) :inside inside)
                           (dolist (candidate candidates)
                             (funcall give candidate))
                           (when (plusp skipped)
                             (funcall give (list :unread skipped)))
                           (dolist (relative deep)
                             (funcall give (list :deep (subseq relative (length inside)))))))
                       (when (car tuatara.syntax:*scan-cut-short*)
                         (funcall give (list :short (car tuatara.syntax:*scan-cut-short*)))))))
               (when index
                 (sb-ext:atomic-decf (car *index-searches*))
                 (note-sign-work :searching editor))))
           :slow (and (not (some #'matcher-looks-far-p (search-input-matchers input regex)))
                      *search-files-slow-seconds*)))))

(defun files-search-take (search)
  "Take in what SEARCH's reading and its search under way gave since. Three
values: true when what the question shows changed, true while either still
works, and while files are read, how many so far."
  (let ((changed (shiftf (files-search-toggled search) nil)) (working nil)
        (reading (files-search-reading search)) (searching (files-search-searching search)))
    (when reading
      (multiple-value-bind (new done) (take-gathered reading)
        (multiple-value-bind (more-unread rows) (file-pieces-add (files-search-pieces search) new done)
          (when (plusp more-unread)
            (incf (files-search-unread search) more-unread)
            (setf changed t))
          (when rows
            (setf (files-search-left-out search) (mapcar #'+ (files-search-left-out search) (left-out-under rows ""))
                  changed t)))
        (unless done (setf working t))))
    (when searching
      (multiple-value-bind (new done) (take-gathered searching)
        ;; given among the lines: how many files searched from disk were not, those not searched through,
        ;; and that longer matches may have been missed
        (loop for (kind what) in (remove-if-not #'consp new)
              do (setf changed t)
                 (ecase kind
                   (:unread (setf (files-search-unread-on-disk search) what))
                   (:deep (setf (files-search-deep search) (append (files-search-deep search) (list what))))
                   (:short (setf (files-search-short search) what))))
        (setf new (remove-if #'consp new))
        (cond (new
               (setf (files-search-found search) (if (files-search-fresh search)
                                                     new
                                                     (append (files-search-found search) new))
                     (files-search-found-input search) (files-search-searched-input search)
                     (files-search-fresh search) nil
                     changed t))
              ;; the search ended with nothing: the lines before go too
              ((and done (files-search-fresh search))
               (setf (files-search-found search) '() (files-search-found-input search) nil
                     (files-search-fresh search) nil changed t)))
        (let ((long (and (not done) (eq t (cdr (files-search-cell search))))))
          (unless (eq long (files-search-long search))
            (setf (files-search-long search) long changed t)))
        (cond ((not done) (setf working t))
              ((gathering-slow-p searching)
               (unless (files-search-slow search) (setf (files-search-slow search) t changed t)))
              (t (setf (files-search-searched-all search) t)))))
    (values changed working (file-pieces-files-read (files-search-pieces search)))))

(defun files-search-lines (search input)
  "The lines SEARCH has found so far for INPUT, its search started when it is
new: none, the search under way stopped, while INPUT is shorter than
*SEARCH-FILES-MIN-INPUT* or cannot be searched for."
  (cond ((or (< (length (string-trim " " input)) *search-files-min-input*)
             (files-search-problem search input))
         (when (files-search-searching search)
           (stop-gathering (files-search-searching search))
           (setf (files-search-searching search) nil))
         (setf (files-search-searched-input search) nil (files-search-found search) '()
               (files-search-found-input search) nil (files-search-fresh search) nil)
         '())
        (t
         (unless (equal (list input (files-search-regex search)) (files-search-searched-input search))
           (%files-search-start search input))
         (files-search-found search))))

(defun files-search-unread-count (search)
  "How many files SEARCH did not search, being no text or not readable."
  (+ (files-search-unread search) (files-search-unread-on-disk search)))

(defun files-search-more-p (search)
  "True when SEARCH's lines may not be all there are: it stopped at MOST, or has
not ended, or could not search some file through, or for matches as long as there
may be."
  (or (files-search-deep search) (files-search-short search)
      (>= (length (files-search-found search)) (files-search-most search))
      (not (files-search-searched-all search))))

(defun files-search-stop (search)
  "Stop SEARCH's reading and its search under way."
  (when (files-search-reading search) (stop-gathering (files-search-reading search)))
  (when (files-search-searching search) (stop-gathering (files-search-searching search))))

(defun search-files-as-read (root prompt &key preview)
  "Ask with PROMPT for words to find in the files under ROOT, read in the
background meanwhile (GATHER-FILE-TEXTS), or kept read already
\(*INDEXED-DIRECTORIES*): the lines that have them listed as they are typed,
and as more files are read; visit the chosen line's file there. Each input is
searched on a thread of its own, the lines coming in as they are found. A new
key stops it and starts the next, so that typing never waits, in the middle of
a pattern slow on a text too; a pattern that takes more than
*SEARCH-FILES-SLOW-SECONDS* on one stretch of text is given up, the question
saying slow pattern. What is typed is a regular expression's words,
\\<pattern>\\[search-toggle-regex] switching to literal text and back, and
PROMPT is shown after the kind (Regex search files in ~/x/: , Literal search
files in ~/x/: , PATTERN-KIND-WORDS). In a directory under one kept read, only
its files' text is searched. Files past the limits are searched from disk once
the rest is (LINES-ON-DISK-MANY). Choosing, or leaving the question, stops the
reading and the search. With PREVIEW, the file of the line selected is shown
meanwhile, at that line, opened safely (CALL-WITH-WINDOW-PREVIEW)."
  (let ((search (make-files-search root)) (listing nil))
    (unwind-protect
         (let ((chosen (let ((*toggle-pattern-kind* (lambda () (files-search-toggle search)))
                             (*list-found-lines* (lambda ()
                                                   (if (files-search-found search)
                                                       (progn (setf listing t) (finish-minibuffer))
                                                       (message "No lines found yet")))))
                         (call-with-window-preview
                          (lambda (candidate made)
                            (destructuring-bind (path line offset &optional text) (candidate-value candidate)
                              (declare (ignore text))
                              (let ((buffer (preview-file-buffer path made)))
                                (when buffer
                                  (values buffer (+ (tuatara.buffer:buffer-goto-line buffer (1- line)) offset))))))
                          (lambda (show)
                            (completing-read (lambda ()
                                               (pattern-prompt (files-search-regex search) prompt
                                                               (or (files-search-problem
                                                                    search (editor-minibuffer-text *editor*))
                                                                   (found-lines-note
                                                                    (length (files-search-found search))
                                                                    (files-search-most search)
                                                                    (files-search-unread-count search)
                                                                    (files-search-slow search)
                                                                    (files-search-left-out search)
                                                                    (files-search-short search)
                                                                    (files-search-deep search)
                                                                    (files-search-long search)))))
                                             (lambda (input) (files-search-lines search input))
                                             :separator (code-char 0) :filter nil :require-match t
                                             :source (lambda () (files-search-take search))
                                             :keymap *search-files-keymap*
                                             :preview (and preview show))))))
               (found (files-search-found search))
               (input (or (first (files-search-found-input search)) "")))
           (when listing
             (show-search-results found input
                                  :cut (found-lines-cut (length found) (files-search-most search)
                                                        (files-search-searched-all search)
                                                        (files-search-unread-count search)
                                                        (files-search-left-out search)
                                                        (files-search-short search) (files-search-deep search))
                                  :more (files-search-more-p search)))
           (when (consp chosen)
             ;; the lines found, for M-g n and M-g p to go on from the one chosen
             (let ((lines (map 'vector #'candidate-value found)))
               (use-places (make-found-lines lines (or (position chosen lines :test #'eq) 0) input
                                             (files-search-more-p search))))
             (destructuring-bind (path line offset &optional text) chosen
               (declare (ignore text))
               (show-file-line path line :offset offset))))
      (files-search-stop search))))

(define-setting *project-root-markers* '(".git" ".project")
  "The names of the files or directories that mark the root of a project.
\\[search-in-files] searches all of the project a buffer's file is in, from
the nearest directory above the file holding one of them. Your home
directory, and those above it, are never a project's root.
- a list of names: the markers; (\".git\" \".project\") as standard."
  :values (list-of string))

(defun project-root (directory)
  "The root of the project DIRECTORY is in: the nearest directory from it up
holding one of *PROJECT-ROOT-MARKERS* (MARKED-DIRECTORY, as REPOSITORY-TOP
finds a repository), below the home directory (by any of its names); NIL when
there is none."
  (marked-directory directory *project-root-markers* :below-home t))

(define-command search-in-files (:cursors :once)
  "Find text in the files of the project the current buffer's file is in (see
*PROJECT-ROOT-MARKERS*), or under its directory when it is in none, or under
the directory it lists (\\[rimu]), or *NO-FILE-DIRECTORY* for another buffer
with no file; with a prefix argument, in a directory asked for. As you type,
every line with all the words typed (each a regular expression, in any order,
ignoring case unless it has a capital) is listed as path:line: text, once
*SEARCH-FILES-MIN-INPUT* characters are typed. The files are read in the
background as you type and searched as they are read.
\\<pattern>\\[search-toggle-regex] switches to literal text, what is typed
found as it stands, spaces and all, and back.
\\<minibuffer>\\[minibuffer-finish] visits the file at that line (the first,
once all are read, unless you moved to one), and then \\[next-place] and
\\[previous-place] go to the lines listed after it and before it; with
*PREVIEW-FILE-SEARCH*, the file of the line selected is shown meanwhile, at
that line, opened safely. \\<search-files>\\[search-files-list] lists the lines
found in a buffer instead, to change them and write them back into their files.
Hidden files and directories, backups, symbolic links, binary files and what
.gitignore files exclude are left out; the access times of those read are not
changed. Text in another encoding than UTF-8 is searched as the octets
stored, so a letter outside ASCII is found only where it is written as UTF-8.
The question says in brackets how many files were not searched, being no
text (binary, UTF-16, a picture, an archive, encrypted) or not readable, how
many files and directories were left out, and when the lines listed are only
the first *SEARCH-FILES-LINES-LIMIT*, where the search stops; the list of
lines found (\\<search-files>\\[search-files-list]) says how many were left
out of each kind."
  (let* ((here (buffer-directory (current-buffer)))
         (root (if (prefix-argument)
                   (read-directory-path "Search files in: " :initial (abbreviated-path here))
                   (or (project-root here) here))))
    (search-files-as-read root (format nil "search files in ~a" (abbreviated-path (directory-name root)))
                          :preview *preview-file-search*)))

(define-command search-in-formatted (:cursors :once)
  "Find text in *FORMATTED-FILE-DIRECTORY*, where your files with formatted
names are: every file under it, as search-in-files finds text in a directory;
the lines with the words typed are listed as you type, the files read in the
background meanwhile, \\<pattern>\\[search-toggle-regex] switching to literal text and back,
and \\<minibuffer>\\[minibuffer-finish] visits one. With
*PREVIEW-FORMATTED-SEARCH*, the file of the line selected is shown meanwhile,
at that line, opened safely."
  (search-files-as-read *formatted-file-directory* "search formatted files" :preview *preview-formatted-search*))
