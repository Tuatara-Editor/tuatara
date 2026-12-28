;;;; lisp/search/indexed.lisp --- Directories kept read in memory, so that searching and choosing files there answer
;;;; at once.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The directories of *INDEXED-DIRECTORIES* are read on a thread of their own
;;;; when the editor starts: the names of their files with their times, and the
;;;; text of those a search reads, in pieces as search-in-files reads them. The
;;;; watcher watches each of their directories, and when something in one
;;;; changes, that directory alone is listed again in the background, only the
;;;; files whose stamps changed are read again, and only the pieces of text
;;;; holding them are made anew, the rest kept as they were; the new index is
;;;; put in place of the old at once. What is read is kept on disk too, in the
;;;; cache directory, so that the next start reads only what changed meanwhile,
;;;; and the text kept there is mapped from there rather than held in the heap,
;;;; where every full collection of garbage would copy it.
;;;; Choosing a file with a formatted name (C-x n o), searching your files
;;;; (C-x n g, M-s g) and the parts of Org that list your files take what is
;;;; kept there, instead of reading the directory while you wait.

(in-package #:tuatara.defaults)

(define-setting *indexed-directories* '()
  "The directories Tuatara keeps read in memory.
So that \\[open-file-formatted], \\[search-in-formatted] and
\\[search-in-files] answer at once there, and in the directories under them,
the names of their files and the text of those a search reads (at most
*SEARCH-FILES-LIMIT* octets each) are read in the background when the editor
starts and again whenever something in them changes on disk. Each takes
memory as large as the text of its files.
- nil: none (the standard); the files are read when you ask, listed as they
  are read.
- a list of directories' names, such as '(\"~/Documents/\" \"~/notes/\"): those
  directories. (list *formatted-file-directory*) is your files with formatted
  names."
  :values (list-of directory))

(define-setting *indexing-indicator* "U"
  "What the mode line shows while directories are kept read
\(*INDEXED-DIRECTORIES*).
It is always in the same place, before [-], after the sign of work for the
buffer (*PROCESSING-INDICATOR*): in :mode-line-sign while one is being read
in the background (at least *SIGN-LIT-SECONDS*), else faint, in
:mode-line-sign-idle, so that nothing after it moves as reading starts and
ends.
- \"U\": U (for update), which any font has (the standard).
- any other text, such as ↻, or \"\" (nf-oct-sync, U+F46A) or \"\"
  (nf-fa-refresh, U+F021) for a Nerd Font, \"indexing\" in words.
- nil: nothing."
  :values (or (member nil) string))

(define-setting *searching-indicator* "S"
  "What the mode line shows after *INDEXING-INDICATOR* while directories are
kept read.
It is always in the same place: in :mode-line-sign while a search runs over a
directory kept read (\\[search-in-files] and the like; at least
*SIGN-LIT-SECONDS*), else faint, in :mode-line-sign-idle.
- \"S\": S (for search), which any font has (the standard).
- any other text, such as ⌕, or for a Nerd Font a looking glass such as
  \"\" (nf-fa-search, U+F002) or \"󰍉\" (nf-md-magnify, U+F0349);
  \"searching\" in words.
- nil: nothing."
  :values (or (member nil) string))

(define-record (directory-index (:constructor make-directory-index (root)) (:copier nil))
  "What is kept of a directory of *INDEXED-DIRECTORIES*. ROOT is its native
name ending in /. FILES is every file under it as (RELATIVE . STAMP), the ones
changed last first. CORPORA is the text of those a search reads, as
FILE-CORPUS pieces. LARGE is the text files too large to keep within the
limit or past the most files kept (*INDEXED-FILES-MOST*), each (RELATIVE
PATH), which a search reads from disk (LINES-ON-DISK). UNREAD is the paths
from ROOT of the files found to be no text or not readable, which a search
leaves out. LEFT-OUT is a row for each directory under it that left entries
out (LEFT-OUT-ROW): hidden ones, backups, symbolic links and those .gitignore
files leave out. DIRECTORIES is those under it, watched on disk. READY is true
once it has been read. READING is true while a thread reads it, and AGAIN
when it is to be read once more after, the directories reported changed
meanwhile in PENDING (:ALL for all). RESULT is what the thread read, until
taken in. TREE is each directory's entries as last listed
\(INDEX-DIRECTORY, by native name), which the walks of other threads look at
too (DIRECTORY-LISTING). KEPT-IN is the directory of the cache it is kept in
on disk, once read so, and LOST true once a search found that cleared, to be
written again. What only the reading thread uses: PIECES is the text's pieces
with the stamps of their files (INDEX-PIECE), and NOT-TEXT is the files found
not to be text, with their stamps."
  (root nil :documentation "The directory a DIRECTORY-INDEX keeps, a native name ending in /.")
  (files '()
         :documentation "The files under a DIRECTORY-INDEX's root, each
\(RELATIVE . STAMP), the ones changed last first.")
  (corpora #() :documentation "The text a search reads under a DIRECTORY-INDEX's root, in pieces.")
  (large '()
         :documentation "The text files of a DIRECTORY-INDEX too large to keep,
or past the most kept, searched from disk.")
  (unread '()
          :documentation "The files of a DIRECTORY-INDEX found to be no text or
not readable, by their paths from its root.")
  (left-out '()
            :documentation "A row for each directory under a DIRECTORY-INDEX's root that left entries out
\(LEFT-OUT-ROW).")
  (directories '() :documentation "The directories under a DIRECTORY-INDEX's root, watched on disk.")
  (ready nil :documentation "True once a DIRECTORY-INDEX has been read.")
  (reading nil :documentation "True while a thread reads a DIRECTORY-INDEX.")
  (again nil :documentation "True when a DIRECTORY-INDEX is to be read once more after the reading under way.")
  (pending '() :documentation "The directories of a DIRECTORY-INDEX reported changed while it was read, or :ALL.")
  (result nil :documentation "What a DIRECTORY-INDEX's thread read, until it is taken in.")
  (tree nil :documentation "Each directory under a DIRECTORY-INDEX's root as last listed, by native name.")
  (kept-in nil
           :documentation "The directory of the cache a DIRECTORY-INDEX is kept in
on disk (*INDEXES-KEPT-ON-DISK*), or NIL.")
  (lost nil :documentation "True once a search found a DIRECTORY-INDEX's copy on disk cleared.")
  (pieces #() :documentation "A DIRECTORY-INDEX's text pieces with their files' stamps.")
  (not-text (make-hash-table :test 'equal)
            :documentation "The files of a DIRECTORY-INDEX found not to be text, with their stamps."))

(define-record (index-piece (:constructor make-index-piece (corpus stamps &optional file kept)) (:copier nil))
  "A piece of an index's text: CORPUS, its FILE-CORPUS; STAMPS, a vector of the
stamps of its files, in the order of the corpus's paths; FILE, the name of the
file it is kept in on disk (*INDEXES-KEPT-ON-DISK*), once written, and KEPT,
that file's stamp as it was written."
  (corpus nil :documentation "The FILE-CORPUS that holds the text of INDEX-PIECE.")
  (stamps nil
          :documentation "A vector of the stamps of the files of INDEX-PIECE, in the order of the paths of its corpus.")
  (file nil :documentation "The name of the file INDEX-PIECE is kept in on disk, NIL until it is written.")
  (kept nil :documentation "The stamp of the file INDEX-PIECE is kept in, as it was written, NIL until it is."))

(define-setting *indexes-kept-on-disk* t
  "Whether what is read of *INDEXED-DIRECTORIES* is kept on disk between
sessions.
It is kept in the cache directory ($XDG_CACHE_HOME/tuatara/indexes/, readable
by you alone), and cleared *CACHE-KEEP* after a search or a reading last used
it. Only the text of the files a search reads is kept there (never an
encrypted file's).
- t: at the next start the directories are only listed again, and only the
  files changed meanwhile read, rather than all (the standard).
- nil: it is kept in memory only, read whole at each start; for directories
  whose text should not be copied anywhere.
A directory that is evidence, is in one or holds one (*EVIDENCE-DIRECTORIES*)
is never kept on disk, whatever this says."
  :values boolean)

(defvar *directory-indexes* '()
  "The directories kept read, a DIRECTORY-INDEX each, as *INDEXED-DIRECTORIES* asks.")

(defun indexed-directory-listing (path)
  "The directory PATH (a native name ending in /) as the index keeping it read
has it listed (INDEX-DIRECTORY), or NIL when none keeps it."
  (dolist (index *directory-indexes*)
    (let ((tree (directory-index-tree index)))
      (when (and tree (directory-index-ready index) (uiop:string-prefix-p (directory-index-root index) path))
        (let ((listed (gethash path tree)))
          ;; an index inside this one may have what this one left out
          (when listed (return listed)))))))

(pushnew 'indexed-directory-listing *directory-listing-functions*)

(defun index-tree-walk (tree path &optional rules listed)
  "List the directory PATH (as LISTED, when it was just listed) and every
directory under it into TREE, but those RULES (GITIGNORE-RULES, those of
the directories above PATH) and the .gitignore files on the way leave out:
git looks into no directory it leaves out, and neither does an index, which
lists and watches none of them."
  (let* ((path (compact-name path))
         (directory (or listed (list-index-directory path)))
         (rules (append rules (index-directory-rules directory))))
    (setf (gethash path tree) directory)
    (loop for (name kind) in (index-directory-entries directory)
          when (and (eq kind :directory)
                    (not (and rules (gitignored-p rules name (concatenate 'string path name) t))))
            do (index-tree-walk tree (concatenate 'string path name "/") rules))))

(defun index-tree-rules (tree root path rules)
  "The rules that apply under the directory PATH of TREE, which keeps ROOT:
RULES (those from outside ROOT, OUTER-GITIGNORE-RULES), then those of the
.gitignore of each directory from ROOT down to PATH's parent."
  (if (<= (length path) (length root))
      rules
      (let ((at (length root)))
        (loop (let ((directory (gethash (subseq path 0 at) tree)))
                (when directory (setf rules (append rules (index-directory-rules directory)))))
              (let ((slash (position #\/ path :start at)))
                (if (and slash (< (1+ slash) (length path)))
                    (setf at (1+ slash))
                    (return rules)))))))

(defun index-tree-forget (tree paths)
  "Take the directories PATHS and every one under them out of TREE, in one
pass over it: O(TREE x PATHS) string tests, PATHS being those gone from one
directory."
  (when paths
    (let ((gone '()))
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (when (some (lambda (path) (uiop:string-prefix-p path key)) paths) (push key gone)))
               tree)
      (dolist (key gone) (remhash key tree)))))

(defun index-tree-update (tree changed root rules)
  "List again the directories CHANGED (native names) that TREE, which keeps
ROOT, holds: those made in them walked, those gone forgotten, what RULES
(from outside ROOT) and the .gitignore files leave out never walked. A
directory whose .gitignore changed is walked again whole, as what it leaves
out may lie at any depth under it."
  (dolist (path changed)
    (let ((old (gethash path tree)))
      (when old
        (let* ((above (index-tree-rules tree root path rules))
               (new (list-index-directory path)))
          (if (equal (index-directory-rules old) (index-directory-rules new))
              (let* ((rules (append above (index-directory-rules new)))
                     (subdirectories (lambda (directory)
                                       (loop for (name kind) in (index-directory-entries directory)
                                             when (and (eq kind :directory)
                                                       (not (and rules
                                                                 (gitignored-p rules name
                                                                               (concatenate 'string path name) t))))
                                               collect name)))
                     (before (funcall subdirectories old))
                     (after (funcall subdirectories new)))
                (setf (gethash path tree) new)
                (index-tree-forget tree (mapcar (lambda (name) (concatenate 'string path name "/"))
                                                (set-difference before after :test #'string=)))
                (dolist (name (set-difference after before :test #'string=))
                  (index-tree-walk tree (concatenate 'string path name "/") rules)))
              (progn (index-tree-forget tree (list path))
                     (index-tree-walk tree path above new))))))))

(defun index-tree-files (tree root rules most)
  "What TREE holds under ROOT, as five values: every file RULES and the
.gitignore files do not leave out, each (RELATIVE . STAMP); the same files
as a search reads them, in the order SEARCH-FILES-AS-READ would read them,
at most MOST of them, each (RELATIVE PATH STAMP); those past MOST, each
\(RELATIVE PATH), to be searched from disk; every directory, native names;
and a row for each directory that left entries out (LEFT-OUT-ROW). A
directory they leave out is not in TREE (INDEX-TREE-WALK). Nothing on disk
is asked."
  (let ((files '()) (texts '()) (count 0) (past '()) (directories '()) (left-out '())
        (slash (load-time-value (coerce "/" 'simple-base-string))))
    (labels ((walk (path relative rules)
               (let ((directory (gethash path tree)) (ignored 0))
                 (when directory
                   (push path directories)
                   (let ((rules (if (index-directory-rules directory)
                                    (append rules (index-directory-rules directory))
                                    rules)))
                     (loop for (name kind stamp) in (index-directory-entries directory)
                           for full = (compact-join path name)
                           for inside = (compact-join relative name)
                           do (cond ((and rules (gitignored-p rules name full (eq kind :directory)))
                                     (incf ignored))
                                    ((eq kind :directory)
                                     (walk (compact-join full slash) (compact-join inside slash) rules))
                                    (t (push (cons inside stamp) files)
                                       (if (< count most)
                                           (progn (push (list inside full stamp) texts) (incf count))
                                           (push (list inside full) past))))))
                   (let ((row (left-out-row relative (index-directory-passed directory) ignored)))
                     (when row (push row left-out)))))))
      (walk (compact-name root) (coerce "" 'simple-base-string) rules))
    (values (nreverse files) (nreverse texts) (nreverse past) (nreverse directories) left-out)))

(defun index-pieces (texts old not-text root limit piece)
  "The pieces of an index's text for TEXTS (INDEX-TREE-FILES), as a vector of
INDEX-PIECE, and as a second value the text files LIMIT octets left no room
for, each (RELATIVE PATH), to be searched from disk. A piece of OLD is kept as
it is where its files come in the same order, all as they were. The others are
made anew as a search of many files makes them \(GATHER-TEXT-FILE): the text
of a file as it was is copied from its old piece, and that of a file changed
is read from disk. One found not to be text is noted in NOT-TEXT with its
stamp and not read again while it stays so; a third value lists the paths
of those, and of the files that could not be read. Pieces made anew hold
about PIECE octets."
  (let* ((where (make-hash-table :test 'equal))
         (starting (make-hash-table :test 'equal))
         (made '()) (large '()) (unread '())
         (texts (coerce texts 'simple-vector))
         (gatherer (make-corpus-gatherer
                    limit piece
                    (lambda (texts size)
                      (push (make-index-piece (make-corpus (mapcar (lambda (text) (cons (first text) (second text)))
                                                                   texts) size root)
                                              (map 'vector #'third texts))
                            made))
                    (lambda (relative path) (push (list relative path) large)))))
    ;; where each file's text lies in the old pieces, and which old piece each file begins
    (loop for p across old
          for corpus = (index-piece-corpus p)
          do (loop for path across (file-corpus-paths corpus)
                   for i from 0
                   do (setf (gethash path where) (cons p i)))
             (when (plusp (length (file-corpus-paths corpus)))
               (setf (gethash (aref (file-corpus-paths corpus) 0) starting) p)))
    (labels ((old-octets (entry)
               ;; a file's text as an old piece holds it, its newline left off
               (destructuring-bind (p . i) entry
                 (let* ((corpus (index-piece-corpus p))
                        (starts (file-corpus-starts corpus))
                        (rope (file-corpus-rope corpus))
                        (from (aref starts i))
                        (to (if (< (1+ i) (length starts)) (aref starts (1+ i)) (tuatara.text:rope-octet-length rope))))
                   (tuatara.text:rope-octets rope :start from :end (max from (1- to))))))
             (reusable (p k)
               ;; the old piece P, all its files as they were, from position K on
               (let* ((paths (file-corpus-paths (index-piece-corpus p)))
                      (stamps (index-piece-stamps p))
                      (n (length paths)))
                 (and (<= (+ k n) (length texts))
                      (loop for j below n
                            for text = (aref texts (+ k j))
                            always (and (string= (first text) (aref paths j))
                                        (tuatara.io:same-state-p (third text) (aref stamps j))))))))
      (let ((k 0))
        (loop while (< k (length texts))
              do (let* ((text (aref texts k))
                        (p (gethash (first text) starting))
                        (bytes (and p (tuatara.text:rope-octet-length (file-corpus-rope (index-piece-corpus p))))))
                   (if (and p (reusable p k)
                            (<= (+ (corpus-gatherer-total gatherer) bytes) limit))
                       ;; an old piece as it was: kept
                       (progn (gather-piece gatherer)
                              (push p made)
                              (incf (corpus-gatherer-total gatherer) bytes)
                              (incf k (length (file-corpus-paths (index-piece-corpus p)))))
                       (destructuring-bind (relative path stamp) text
                         (let ((entry (gethash relative where)))
                           (case (cond ((and entry
                                             (tuatara.io:same-state-p
                                              stamp (aref (index-piece-stamps (car entry)) (cdr entry))))
                                        (gather-text-file gatherer relative path
                                                          :stamp stamp :octets (old-octets entry)))
                                       ((tuatara.io:same-state-p stamp (gethash relative not-text)) :not-text)
                                       (t (gather-text-file gatherer relative path :stamp stamp)))
                             (:text (remhash relative not-text))
                             (:not-text (push relative unread))
                             ((nil) (push relative unread)
                              (when stamp (setf (gethash relative not-text) stamp)))))
                         (incf k)))))
        (gather-piece gatherer)))
    (values (coerce (nreverse made) 'simple-vector) (nreverse large) (nreverse unread))))

;;; Kept on disk between sessions

(defparameter *index-format* 4
  "The number in the first line of an index kept on disk (SAVE-INDEX). It is
raised when what is kept changes, and when what counts as text does
\(TUATARA.IO:OCTETS-KIND), so that a file found not to be text before is looked
at again: an index of another number is not taken.")

(defun index-head (index)
  "The first lines of INDEX kept on disk: the format's number and the
directory it keeps."
  (format nil "tuatara index ~d~%R ~a~%" *index-format* (escape-path (directory-index-root index))))

(defun index-cache-directory (root)
  "The directory the index of ROOT is kept in on disk, made if needed, for you
alone: indexes/ in the cache directory, then ROOT's name written as one file
name (TUATARA.IO:PATH-FILE-NAME), so that no two directories share one and a
long name still fits. It is an entry of the cache, called by ROOT in
\\[cache-manager], cleared *CACHE-KEEP* after a search or a reading last used
it; what else indexes/ holds, such as the index of a directory no longer kept
read, is cleared by the same rule (SWEEP-OLD-COPIES)."
  (sweep-old-copies (private-cache-directory "indexes/"))
  (let ((directory (private-cache-directory (format nil "indexes/~a/" (tuatara.io:path-file-name root)))))
    (keep-cache-directory directory "index" root root)
    directory))

(defun call-with-index-on-disk (index function)
  "Call FUNCTION with the directory INDEX is kept in on disk
\(INDEX-CACHE-DIRECTORY), held in use meanwhile so that no session clears it
under it (CALL-WITH-CACHE-DIRECTORY-USED), and made again when a session
cleared it just then; with NIL when it cannot be had. Returns what FUNCTION
returns."
  (let ((root (directory-index-root index)))
    (loop repeat 3
          for cache = (ignoring-errors-reported ("making the directory to keep ~a in" root)
                        (index-cache-directory root))
          while cache
          do (let ((had nil) (result nil))
               (call-with-cache-directory-used cache
                                               (lambda (used)
                                                 (when used
                                                   (setf had t
                                                         (directory-index-kept-in index) cache
                                                         result (funcall function cache)))))
               (when had
                 (return-from call-with-index-on-disk result))))
    (funcall function nil)))

(defun call-searching-index (index function)
  "Call FUNCTION, a search reading INDEX (or NIL, none), with INDEX's copy on
disk, whose pieces of text the search reads mapped, held in use meanwhile so
that no session clears it, and noted as last used
\(CALL-WITH-CACHE-DIRECTORY-USED). When a session cleared it first, the search
still reads the pieces whole, as mapped they stay, and the copy on disk is
written again from them (INDEXES-TICK). Returns what FUNCTION returns."
  (let ((kept (and index (directory-index-kept-in index))))
    (if kept
        (call-with-cache-directory-used kept (lambda (used)
                                               (unless used
                                                 (setf (directory-index-lost index) t))
                                               (funcall function)))
        (funcall function))))

(defun stamp-words (stamp)
  "STAMP written as nine numbers, as SAVE-INDEX writes it, its ctime last; -
for none."
  (if stamp
      (format nil "~d ~d ~d ~d ~d ~d ~d ~d ~d" (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)
              (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-nlink stamp)
              (tuatara.io:stamp-mode stamp) (tuatara.io:stamp-uid stamp) (tuatara.io:stamp-gid stamp)
              (tuatara.io:stamp-ctime stamp))
      "- - - - - - - - -"))

(defun mapped-piece-corpus (path bytes paths starts root)
  "A FILE-CORPUS of the piece of text kept at PATH, BYTES octets long, its
files PATHS beginning at STARTS from ROOT: the file mapped, not read, so
that its text is outside the heap and garbage collection never copies it;
counted for lines on this thread. An error when it is not BYTES long."
  (let ((rope (tuatara.text:open-file-rope path)))
    (unless (= (tuatara.text:rope-octet-length rope) bytes) (refuse "piece ~a is not whole" path))
    (make-file-corpus (tuatara.text:index-rope rope :threads 1) paths starts root t)))

(defun index-piece-changed-p (piece directory)
  "True when the file PIECE, a piece of an index's text, is kept in, in
DIRECTORY, was changed in place since it was written, so that its text as
mapped is changed too: the same file, but not as it was
\(TUATARA.IO:SAME-STATE-P). A file taken away or put in its place leaves the
text mapped as it was."
  (let* ((file (index-piece-file piece))
         (kept (index-piece-kept piece))
         (stamp (and file kept (tuatara.io:path-stamp (concatenate 'string directory file) :follow nil :failure nil))))
    (and stamp
         (tuatara.io:same-stamped-file-p stamp kept)
         (not (tuatara.io:same-state-p stamp kept)))))

(defun save-index (index directory)
  "Keep INDEX's text on disk in DIRECTORY (INDEX-CACHE-DIRECTORY): each piece
not kept yet written to a file of its own, those no longer used deleted, and
the list of them, with their files and stamps and the files found not to be
text, written whole (the file index). Done holding the index's lock, so that
two sessions keeping the same directory never take away each other's pieces;
left to the other when it holds the lock long."
  (tuatara.io:call-with-state-lock (concatenate 'string directory "index")
                                   (lambda () (save-index-now index directory))
                                   :wait 2))

(defun index-piece-kept-p (piece directory)
  "True when PIECE, a piece of an index's text, is kept on disk in DIRECTORY
as it was written: its file still there, not taken away by a clear of the
cache or another session's save, and not changed since, the same device,
inode, size, time and change time (TUATARA.IO:SAME-STATE-P), a regular file
and not a link."
  (let* ((file (index-piece-file piece))
         (stamp (and file (tuatara.io:path-stamp (concatenate 'string directory file) :follow nil :failure nil))))
    (and stamp (eq :regular (tuatara.io:stamp-kind stamp)) (tuatara.io:same-state-p stamp (index-piece-kept piece)))))

(defun save-index-now (index directory)
  "SAVE-INDEX's work, its lock held."
  (let ((random (make-random-state t)) (used '()))
    (loop for p across (directory-index-pieces index)
          ;; one gone is written again from the text mapped
          do (unless (index-piece-kept-p p directory)
               (let* ((name (format nil "piece-~36r" (random (expt 36 12) random)))
                      (corpus (index-piece-corpus p))
                      (rope (file-corpus-rope corpus)))
                 (tuatara.io:write-new-file (concatenate 'string directory name)
                                            (tuatara.text:rope-octets rope)
                                            :mode #o600)
                 (setf (index-piece-file p) name
                       (index-piece-kept p) (tuatara.io:path-stamp (concatenate 'string directory name)
                                                                   :follow nil :failure nil))
                 ;; read from the file kept from now on: its text out of the heap
                 (setf (index-piece-corpus p)
                       (or (ignoring-errors-reported ("reading back ~a~a" directory name)
                             (mapped-piece-corpus (concatenate 'string directory name)
                                                  (tuatara.text:rope-octet-length rope)
                                                  (file-corpus-paths corpus) (file-corpus-starts corpus)
                                                  (file-corpus-root corpus)))
                           corpus))))
             (push (index-piece-file p) used))
    (tuatara.io:write-private-file
     (concatenate 'string directory "index")
     (with-output-to-string (out)
       (write-string (index-head index) out)
       (loop for p across (directory-index-pieces index)
             for corpus = (index-piece-corpus p)
             do (format out "P ~a ~d ~d ~a~%" (index-piece-file p) (length (file-corpus-paths corpus))
                        (tuatara.text:rope-octet-length (file-corpus-rope corpus)) (stamp-words (index-piece-kept p)))
                (loop for path across (file-corpus-paths corpus)
                      for start across (file-corpus-starts corpus)
                      for stamp across (index-piece-stamps p)
                      do (format out "F ~d ~a ~a~%" start (stamp-words stamp) (escape-path path))))
       (maphash (lambda (relative stamp) (format out "N ~a ~a~%" (stamp-words stamp) (escape-path relative)))
                (directory-index-not-text index))))
    ;; pieces no longer used
    (dolist (entry (ignoring-errors-reported ("listing ~a" directory) (tuatara.io:directory-entries directory)))
      (let ((name (first entry)))
        (when (and (uiop:string-prefix-p "piece-" name) (not (member name used :test #'string=)))
          (ignoring-errors-reported ("deleting ~a~a" directory name)
            (tuatara.io:remove-file (concatenate 'string directory name))))))))

(defun load-index (index directory)
  "Take into INDEX what SAVE-INDEX kept in DIRECTORY: its pieces of text and
the files found not to be text. True when they were taken; NIL, and nothing
taken, when there is nothing kept, it cannot be made sense of, or it was kept
for another directory than INDEX's. A piece is not taken unless its file is
in DIRECTORY, it holds as many files as it says, and they start in order from
the piece's start, within it. A piece whose file is not as it was written
\(INDEX-PIECE-KEPT-P), changed by another program, is left out alone: the text
of its files is read from them again."
  (let ((text (ignoring-errors-reported ("reading the index kept in ~a" directory)
                (tuatara.io:file-text (concatenate 'string directory "index") :missing nil)))
        (head (index-head index)))
    (when (and text (uiop:string-prefix-p head text))
      (ignoring-errors-reported ("reading the index kept in ~a" directory)
        (let ((pieces '()) (not-text (make-hash-table :test 'equal)) (current nil))
          (labels ((numbers (words) (mapcar (lambda (w) (if (string= w "-") nil (parse-integer w))) words))
                   (stamp (words)
                     (let ((n (numbers words)))
                       (and (first n) (apply #'tuatara.io:make-stamp n))))
                   (close-piece ()
                     (when current
                       (destructuring-bind (file count bytes kept files) current
                         (let ((files (nreverse files)))
                           (unless (and (uiop:string-prefix-p "piece-" file) (not (find #\/ file))
                                        (= count (length files))
                                        (or (null files) (zerop (first (first files))))
                                        (loop for previous = 0 then start
                                              for (start) in files
                                              always (<= previous start bytes)))
                             (refuse "piece ~a of the index kept in ~a is damaged" file directory))
                           (let ((piece (make-index-piece nil (map 'simple-vector #'second files) file kept)))
                             ;; looked at before and after it is mapped: a change meanwhile moves its ctime
                             (when (index-piece-kept-p piece directory)
                               (setf (index-piece-corpus piece)
                                     (mapped-piece-corpus (concatenate 'string directory file) bytes
                                                          (map 'simple-vector #'third files)
                                                          (map 'simple-vector #'first files)
                                                          (directory-index-root index)))
                               (when (index-piece-kept-p piece directory)
                                 (push piece pieces))))))
                       (setf current nil))))
            (dolist (line (uiop:split-string (subseq text (length head)) :separator '(#\Newline)))
              (when (plusp (length line))
                (let ((words (uiop:split-string line :separator " ")))
                  (cond ((string= (first words) "P")
                         (close-piece)
                         ;; P FILE COUNT BYTES nine numbers, the stamp of FILE as it was written
                         (setf current (list (second words) (parse-integer (third words))
                                             (parse-integer (fourth words)) (stamp (subseq words 4 13)) '())))
                        ((string= (first words) "F")
                         ;; F START nine numbers PATH (the path may hold spaces)
                         (push (list (parse-integer (second words)) (stamp (subseq words 2 11))
                                     (unescape-path (format nil "~{~a~^ ~}" (subseq words 11))))
                               (fifth current)))
                        ((string= (first words) "N")
                         (setf (gethash (unescape-path (format nil "~{~a~^ ~}" (subseq words 10))) not-text)
                               (stamp (subseq words 1 10))))))))
            (close-piece))
          (setf (directory-index-pieces index) (coerce (nreverse pieces) 'simple-vector)
                (directory-index-not-text index) not-text)
          t)))))

(defun read-directory-index (index changed limit piece &optional kept-on-disk (most *indexed-files-most*))
  "Bring INDEX up to date on the thread reading it: the whole of its directory
when it has not been read (CHANGED :ALL), else only the directories CHANGED,
the text of only the files changed read from disk and only the pieces holding
them made anew. Returns (FILES CORPORA LARGE DIRECTORIES UNREAD LEFT-OUT), as
DIRECTORY-INDEX keeps them (TAKE-INDEX-RESULT), its text in pieces of about PIECE octets, at most
LIMIT in all, those of at most MOST files: the files past them are among
LARGE, searched from disk. With KEPT-ON-DISK, the pieces kept at the last
session are taken first, at the start, and what changed is kept again after
\(SAVE-INDEX), the directory kept in held in use all the while
\(CALL-WITH-INDEX-ON-DISK)."
  (if kept-on-disk
      (call-with-index-on-disk index (lambda (cache) (read-directory-index-into index changed limit piece cache most)))
      (read-directory-index-into index changed limit piece nil most)))

(defun read-directory-index-into (index changed limit piece cache most)
  "READ-DIRECTORY-INDEX's work, INDEX kept on disk in CACHE, a directory of
the cache held in use, or NIL for none."
  (let ((root (directory-index-root index)))
    ;; at the start, or once a piece of its own is gone: another session may have kept it again meanwhile,
    ;; whose pieces are taken rather than written beside them and taken away by turns
    (when (and cache (if (and (null (directory-index-tree index)) (zerop (length (directory-index-pieces index))))
                         t
                         (notevery (lambda (p) (index-piece-kept-p p cache)) (directory-index-pieces index))))
      (load-index index cache))
    ;; a piece whose file another program changed is not trusted: its files are read again
    (when cache
      (setf (directory-index-pieces index)
            (remove-if (lambda (p) (index-piece-changed-p p cache)) (directory-index-pieces index))))
    (let ((outer (outer-gitignore-rules root)))
      (if (or (eq changed :all) (null (directory-index-tree index)))
          ;; looked at by the walks of other threads too (DIRECTORY-LISTING)
          (let ((tree (make-hash-table :test 'equal :synchronized t)))
            (index-tree-walk tree root outer)
            (setf (directory-index-tree index) tree))
          (index-tree-update (directory-index-tree index) changed root outer))
      (multiple-value-bind (files texts past directories left-out)
          (index-tree-files (directory-index-tree index) root outer most)
        (multiple-value-bind (pieces large unread)
            (index-pieces texts (directory-index-pieces index) (directory-index-not-text index) root limit piece)
          (forget-gone-not-text (directory-index-not-text index) files)
          (setf (directory-index-pieces index) pieces)
          (when cache (ignoring-errors-reported ("keeping the index of ~a" root) (save-index index cache)))
          (list (stable-sort files #'> :key (lambda (file) (if (cdr file) (tuatara.io:stamp-mtime (cdr file)) 0)))
                (map 'simple-vector #'index-piece-corpus pieces)
                (nconc large past)
                directories
                unread
                left-out))))))

(defun forget-gone-not-text (not-text files)
  "Take out of NOT-TEXT, an index's table of the files found not to be text,
those no longer among FILES, each (RELATIVE . STAMP): gone from disk, or now
left out. O(FILES + NOT-TEXT)."
  (when (plusp (hash-table-count not-text))
    (let ((present (make-hash-table :test 'equal :size (length files))))
      (dolist (file files) (setf (gethash (car file) present) t))
      (maphash (lambda (relative stamp)
                 (declare (ignore stamp))
                 (unless (gethash relative present) (remhash relative not-text)))
               not-text))))

(defun take-index-result (index result)
  "Put RESULT, what READ-DIRECTORY-INDEX gave, in place in INDEX, which is then
ready; INDEX."
  (destructuring-bind (files corpora large directories unread left-out) result
    (setf (directory-index-files index) files
          (directory-index-corpora index) corpora
          (directory-index-large index) large
          (directory-index-unread index) unread
          (directory-index-left-out index) left-out
          (directory-index-directories index) directories
          (directory-index-ready index) t)
    index))

(defun start-reading-index (index &optional (changed :all))
  "Bring INDEX up to date on a thread of its own (READ-DIRECTORY-INDEX): the
directories CHANGED, or :ALL. While that is under way already, they are
noted, and read once it is over. Its text is kept on disk as
*INDEXES-KEPT-ON-DISK* says, never for a directory that is evidence, is in
one or holds one (EVIDENCE-PATH-P, DIRECTORY-HOLDS-EVIDENCE-P)."
  (if (directory-index-reading index)
      (setf (directory-index-again index) t
            (directory-index-pending index)
            (if (or (eq changed :all) (eq (directory-index-pending index) :all))
                :all
                (union changed (directory-index-pending index) :test #'string=)))
      (let ((limit *search-files-limit*)
            (piece *search-files-piece*)
            (most *indexed-files-most*)
            (kept-on-disk (let ((root (directory-index-root index)))
                            (and *indexes-kept-on-disk*
                                 (not (evidence-path-p root :follow t))
                                 (not (directory-holds-evidence-p root)))))
            (editor *editor*))
        (setf (directory-index-reading index) t
              (directory-index-again index) nil
              (directory-index-pending index) '())
        (note-sign-work :indexing)
        (tuatara.runtime:make-guarded-thread
         (lambda ()
           (unwind-protect
                (publish (directory-index-result index)
                         (or (tuatara.runtime:ignoring-errors-reported
                                 ("reading ~a to keep" (directory-index-root index))
                               (read-directory-index index changed limit piece kept-on-disk most))
                             :failed))
             ;; however it ends (a lack of memory too), the reading is over, never shown as going on
             (unless (directory-index-result index) (publish (directory-index-result index) :failed))
             (note-sign-work :indexing editor)))
         :name "tuatara reading an indexed directory"))))

(defun indexes-follow-setting ()
  "Keep an index of each of *INDEXED-DIRECTORIES*: those no longer asked for
go, their directories no longer watched, and those newly asked for are read
in the background."
  (let ((wanted (remove-duplicates (mapcar (lambda (d)
                                              (ignoring-errors-reported ("reading the directory name ~s" d)
                                                (directory-name d)))
                                            *indexed-directories*)
                                   :test #'equal)))
    (let ((kept (remove-if-not (lambda (index) (member (directory-index-root index) wanted :test #'equal))
                               *directory-indexes*)))
      (unless (= (length kept) (length *directory-indexes*))
        (directories-followed-changed))
      (setf *directory-indexes* kept))
    (dolist (root (remove nil wanted))
      (unless (find root *directory-indexes* :key #'directory-index-root :test #'string=)
        (let ((index (make-directory-index root)))
          (push index *directory-indexes*)
          (start-reading-index index))))))

(defvar *indexes-made-for* (list :none)
  "A list holding the value of *INDEXED-DIRECTORIES* the indexes were last
made to follow (INDEXES-TICK), so that the directories' names are worked out
again only once it changes.")

(defun indexes-tick (editor)
  "Tick function: keep an index of each of *INDEXED-DIRECTORIES*, read in the
background, and put in place what was read. True while one is read. The
directories asked for are looked at again only when the setting changes."
  (declare (ignore editor))
  (unless (eq *indexed-directories* (car *indexes-made-for*))
    (setf *indexes-made-for* (list *indexed-directories*))
    (indexes-follow-setting))
  (let ((working nil))
    (dolist (index *directory-indexes*)
      (let ((result (published (directory-index-result index))))
        (when result
          (setf (directory-index-result index) nil
                (directory-index-reading index) nil)
          (unless (eq result :failed)
            (take-index-result index result)
            (directories-followed-changed))
          (when (directory-index-again index)
            (start-reading-index index (if (eq result :failed) :all (directory-index-pending index))))))
      ;; its copy on disk cleared: written again from the pieces held, nothing read again
      (when (and (directory-index-lost index) (not (directory-index-reading index)))
        (setf (directory-index-lost index) nil)
        (start-reading-index index '()))
      (when (directory-index-reading index) (setf working t)))
    working))

(defun indexed-directory-read-at (path)
  "The stamp the directory PATH, a native name ending in /, had when a
directory kept read last listed it; NIL when none did, or when several did at
different stamps."
  (let ((stamp nil))
    (dolist (index *directory-indexes* stamp)
      (let* ((tree (directory-index-tree index))
             (directory (and tree (gethash path tree))))
        (when directory
          (let ((read (index-directory-stamp directory)))
            (if (and read (or (null stamp) (tuatara.io:same-state-p stamp read)))
                (setf stamp read)
                (return nil))))))))

(defvar *indexed-directories-watched* (cons nil '())
  "The indexes the directories to watch were last gathered for, and those
directories: the same list is given while the indexes are the same, so that
following them costs nothing between changes.")

(defun indexed-directories-watched ()
  "The directories under every directory kept read, to be watched on disk;
the same list as before while no index was read again."
  (let ((kept (car *indexed-directories-watched*)))
    (unless (and (= (length *directory-indexes*) (length kept))
                 (loop for index in *directory-indexes*
                       for directories in kept
                       always (eq (directory-index-directories index) directories)))
      (let ((key (mapcar #'directory-index-directories *directory-indexes*)))
        (setf *indexed-directories-watched* (cons key (loop for list in key append list)))))
    (cdr *indexed-directories-watched*)))

(defun indexed-directories-changed (changed)
  "Bring up to date, in the background, the indexes with a directory among
CHANGED: only those directories listed again."
  (dolist (index *directory-indexes*)
    (let ((root (directory-index-root index)))
      (let ((mine (remove-if-not (lambda (path) (uiop:string-prefix-p root path)) changed)))
        (when mine
          (start-reading-index index mine))))))

(defun index-for (directory)
  "The index kept read that holds DIRECTORY (its root, or a directory under
it), once it has been read, and as a second value DIRECTORY's path from its
root (\"\" for the root itself); NIL when there is none. A directory an index
left out, hidden or as a .gitignore file says, is not in it: its files are
found only by reading the directory itself."
  (let ((wanted (ignoring-errors-reported ("reading the directory name ~s" directory) (directory-name directory))))
    (when wanted
      (dolist (index *directory-indexes*)
        (let ((root (directory-index-root index)) (tree (directory-index-tree index)))
          (when (and (directory-index-ready index) (uiop:string-prefix-p root wanted)
                     tree (nth-value 1 (gethash wanted tree)))
            (return (values index (subseq wanted (length root))))))))))

(defun index-search-start (index inside)
  "What a search of files under INSIDE, a path from INDEX's root (\"\" for all
of it), starts from (MAKE-FILES-SEARCH), as five values: INDEX's pieces of
text, as a list of FILE-CORPUS; its files too large to keep, each (RELATIVE
PATH); how many files under INSIDE are no text or not readable; how many
entries were left out under it (LEFT-OUT-UNDER); and the native name of its
root."
  (values (coerce (directory-index-corpora index) 'list)
          (copy-list (directory-index-large index))
          (count-if (lambda (relative) (uiop:string-prefix-p inside relative)) (directory-index-unread index))
          (left-out-under (directory-index-left-out index) inside)
          (directory-index-root index)))

(defun indexed-files (directory)
  "The files under DIRECTORY as an index keeps them, each (RELATIVE . STAMP),
RELATIVE its path from DIRECTORY, the ones changed last first; NIL, and a
second value NIL, when no index holds DIRECTORY."
  (multiple-value-bind (index inside) (index-for directory)
    (if index
        (values (if (string= inside "")
                    (directory-index-files index)
                    (loop for (relative . stamp) in (directory-index-files index)
                          when (uiop:string-prefix-p inside relative)
                            collect (cons (subseq relative (length inside)) stamp)))
                t)
        (values nil nil))))

(defun indexing-mode-line (editor buffer)
  "Mode line function: while directories are kept read, *INDEXING-INDICATOR*,
lit while one is being read (and for a moment after, SIGN-LIT-P), else faint
\(MODE-LINE-SIGN)."
  (declare (ignore editor buffer))
  (and *indexed-directories*
       (mode-line-sign *indexing-indicator*
                       (sign-lit-p :indexing (some #'directory-index-reading *directory-indexes*)))))

(defun searching-mode-line (editor buffer)
  "Mode line function: while directories are kept read, *SEARCHING-INDICATOR*,
lit while a search runs over one (and for a moment after, SIGN-LIT-P), else
faint (MODE-LINE-SIGN)."
  (declare (ignore editor buffer))
  (and *indexed-directories*
       (mode-line-sign *searching-indicator* (sign-lit-p :searching (plusp (car *index-searches*))))))

(defun install-indexes ()
  "Keep the directories of *INDEXED-DIRECTORIES* read, and read again as they
change on disk, the mode line showing *INDEXING-INDICATOR* meanwhile and
*SEARCHING-INDICATOR* while they are searched (MODE-LINE-SIGNS)."
  (pushnew 'indexes-tick *tick-functions*)
  (follow-directories-for 'indexed-directories-watched 'indexed-directories-changed
                          :tells t :read 'indexed-directory-read-at))
