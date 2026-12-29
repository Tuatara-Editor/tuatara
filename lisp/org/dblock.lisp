;;;; lisp/org/dblock.lisp --- Dynamic blocks: #+BEGIN: name ... #+END:, their text made again by a writer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As Org's dynamic blocks: a block opening with #+BEGIN: and a writer's
;;;; name, its parameters after it (:scope file :maxlevel 3), closing with
;;;; #+END:, has the text between made again on asking, by the writer of that
;;;; name. The clock table (clocktable) is written as Org writes it, line for
;;;; line, so that a file kept in both editors stays the same in each. Your own
;;;; writers come from your init file (define-dblock-writer). The parameters are
;;;; read as data, never run: a file names a writer, it cannot make one.

(in-package #:tuatara.defaults)

(defvar *dblock-writers* (make-hash-table :test 'equalp)
  "The writers of dynamic blocks, by name (as #+BEGIN: names them): each a
function of the block's parameters, a property list (:SCOPE \"file\"), returning
the block's text, its lines each ended by a line end.")

(defmacro define-dblock-writer (name lambda-list &body body)
  "Define the writer of the dynamic blocks named NAME (a string): LAMBDA-LIST
takes the block's parameters, a property list whose keys are keywords and
whose values are numbers, strings, words (as strings, \"thisyear\") and lists
of them; BODY returns the block's new text, each line ended by a line end.
BODY runs on a thread of its own, away from the editor's: it works from the
parameters, :CONTENT the block's text as it was, and changes no buffer; what
it says (MESSAGE) is shown once the block is put in. For the init file:
\(define-dblock-writer \"hello\" (params) (format nil \"Hello, ~a~%\" (getf params :who)))"
  `(setf (gethash ,name *dblock-writers*) (lambda ,lambda-list ,@body)))

;;; Parameters, read as data

(defparameter *dblock-params-deepest* 16
  "How deep lists may be nested in a dynamic block's parameters
\(DBLOCK-READ-PARAMS): deeper, they are not read.")

(defun dblock-read-params (text)
  "The parameters written after a dynamic block's name, TEXT, as a property
list, read as data only: :KEYWORDs (of up to 63 characters; one that neither
Tuatara nor your init file uses, ORG-KNOWN-KEYWORD, is kept as its text,
\":name\"), numbers (of up to 18 digits), \"strings\" (\\n a line end in one),
words (symbols, as strings), ?x characters and ( lists ) of them, nested
*DBLOCK-PARAMS-DEEPEST* deep at most, \(2 . ?t) a pair; a quote before one is
passed over. NIL for what cannot be read."
  (let ((i 0) (n (length text))
        ;; markers no word of TEXT can read as, whatever keywords exist
        (end (make-symbol "END")) (none (make-symbol "NONE")))
    (labels ((blank ()
               (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return #\'))) do (incf i)))
             (item ()
               ;; END at the text's end, NONE for a ), so that an empty list, NIL, is read as any value
               (blank)
               (if (>= i n)
                   end
                   (let ((c (char text i)))
                     (cond ((char= c #\()
                            (incf i)
                            (tuatara.runtime:with-depth-limit (*dblock-params-deepest* "A dynamic block's parameters")
                              (loop collect (progn (blank)
                                                   (if (and (< i n) (char/= (char text i) #\))) (item) (loop-finish)))
                                      into items
                                    finally (incf i)
                                            (let ((items (remove-if (lambda (x) (member x (list none end))) items)))
                                              ;; (2 . ?t): a dotted pair
                                              (return (if (and (= (length items) 3) (equal (second items) "."))
                                                          (cons (first items) (third items))
                                                          items))))))
                           ((char= c #\))
                            (incf i) none)
                           ((char= c #\")
                            (incf i)
                            (with-output-to-string (out)
                              (loop while (< i n)
                                    do (let ((d (char text i)))
                                         (incf i)
                                         (cond ((char= d #\") (return))
                                               ((and (char= d #\\) (< i n))
                                                (write-char (case (char text i)
                                                              (#\n #\Newline) (#\t #\Tab) (t (char text i)))
                                                            out)
                                                (incf i))
                                               (t (write-char d out)))))))
                           (t (let* ((start i)
                                     (end (or (position-if (lambda (d)
                                                             (member d '(#\Space #\Tab #\Newline #\Return #\( #\) #\")))
                                                           text :start i)
                                              n))
                                     (word (subseq text start end)))
                                (setf i end)
                                (cond ((and (< 1 (length word) 64) (char= (char word 0) #\:))
                                       ;; a keyword no writer uses stays a word, as text
                                       (or (org-known-keyword (subseq word 1)) word))
                                      ;; a number of a size numbers come in; longer, a word, read in no time
                                      ((whole-number word :digits-only t :most-digits 18))
                                      ((let ((n (and (> (length word) 1) (char= (char word 0) #\-)
                                                     (whole-number word :start 1 :digits-only t :most-digits 18))))
                                         (and n (- n))))
                                      ((and (= (length word) 2) (char= (char word 0) #\?)) (char word 1))
                                      (t word)))))))))
      (ignoring-errors-reported ("reading the parameters of a dynamic block")
        (loop for item = (item)
              until (eq item end)
              unless (eq item none) collect item
              do (blank)
              while (< i n))))))

;;; Finding and updating blocks

(defparameter *dblock-line-scanner*
  (cl-ppcre:create-scanner
   "(?im)^(?:[ \\t]*#\\+(?:BEGIN:[ \\t]*(\\S+)(?:[ \\t]+(.*))?|END:?[ \\t]*)$|(\\*+[ \\t]))")
  "The first or the last line of a dynamic block, the first's name and arguments
groups, or a headline's stars, a third group.")

(defparameter *dblock-made-scanner* (cl-ppcre:create-scanner "[ \\t]+:made[ \\t]+\"(\\d{1,12})-([0-9a-f]{12})\"")
  "What a #+BEGIN: line says of the text its writer made (DBLOCK-MADE-LINE): its
length in characters and the start of its digest.")

(defun dblock-made-line (line made)
  "LINE, the #+BEGIN: line of a dynamic block, saying after its parameters how long
MADE, the text just made for it, is, and its digest, when that holds a heading:
the block's end is found by them when it is made again (DBLOCK-MADE-END). For any
other text LINE says nothing of the kind. Complexity: O(length of MADE)."
  (let* ((line (cl-ppcre:regex-replace-all *dblock-made-scanner* line ""))
         (end (or (position-if-not (lambda (c) (find c '(#\Space #\Tab #\Return #\Newline))) line :from-end t) -1)))
    (if (cl-ppcre:scan "(?m)^\\*+[ \\t]" made)
        (format nil "~a :made \"~d-~a\"~a" (subseq line 0 (1+ end)) (length made) (subseq (text-digest-name made) 0 12)
                (subseq line (1+ end)))
        line)))

(defun dblock-made-end (text begin content)
  "Where the #+END: line begins of the dynamic block of TEXT whose #+BEGIN: line
begins at BEGIN and whose text begins at CONTENT, when that line says how long the
text is (DBLOCK-MADE-LINE) and it is still as it was made; else NIL."
  (multiple-value-bind (start e starts ends) (cl-ppcre:scan *dblock-made-scanner* text :start begin :end content)
    (declare (ignore e))
    (let ((end (and start (+ content (parse-integer text :start (aref starts 0) :end (aref ends 0))))))
      (and end
           (<= end (length text))
           (char= #\Newline (char text (1- end)))
           (cl-ppcre:scan "(?i)\\A[ \\t]*#\\+END:?[ \\t]*$" text :start end :end (string-line-end text end))
           (string= (subseq text (aref starts 1) (aref ends 1))
                    (subseq (text-digest-name (subseq text content end)) 0 12))
           end))))

(defun dblock-blocks (tree text)
  "The dynamic blocks of TEXT, whose parse is TREE, in order: each (BEGIN-LINE
CONTENT-START CONTENT-END NAME PARAMS), characters of TEXT, CONTENT-START the
start of the line after #+BEGIN:, CONTENT-END the start of its own #+END: line,
that of a block inside it passed over; a block inside another is part of that one.
Lines in code and examples are none (ORG-AS-WRITTEN-P). A block ends before the
next headline or never, but for one whose text was made with headings in it and is
as it was made (DBLOCK-MADE-END). Those to be left alone are the second value: the
ones never ended, each so with the headline's place, or the end of TEXT, as
CONTENT-END, and the ones made with headings and changed since, unless their text was
deleted."
  (let ((found '()) (open '()) (unended '())
        ;; past the last block made with headings
        (past 0))
    (flet ((give-up (at)
             (loop for (begin content name params) in (shiftf open '())
                   do (push (list begin content at name params) unended))))
      (cl-ppcre:do-scans (s e starts ends *dblock-line-scanner* text)
        (flet ((group (i)
                 (if (aref starts i) (string-trim *org-blanks* (subseq text (aref starts i) (aref ends i))) "")))
          (cond ((< s past))
                ((aref starts 2) (give-up s))
                ((org-as-written-p tree (position #\# text :start s)))
                ((aref starts 0)
                 (let* ((content (min (length text) (1+ e))) (end (dblock-made-end text s content))
                        (params (cl-ppcre:regex-replace-all *dblock-made-scanner* (group 1) "")))
                   (cond (end (give-up content)
                              (push (list s content end (group 0) params) found)
                              (setf past (string-line-end text end)))
                         (t (push (list s content (group 0) params) open)))))
                (open
                 (destructuring-bind (begin content name params) (pop open)
                   ;; those inside it go with it
                   (loop while (and found (> (first (first found)) begin)) do (pop found))
                   ;; made by a writer and not as it was made: changed by hand, headings left in it or not
                   (if (and (cl-ppcre:scan *dblock-made-scanner* text :start begin :end content)
                            (find-if-not #'org-space-p text :start content :end s))
                       (push (list begin content s name params) unended)
                       (push (list begin content s name params) found)))))))
      (give-up (length text)))
    (values (nreverse found) (sort unended #'< :key #'first))))

(defun dblock-unended-words (block text)
  "What is said of BLOCK, a dynamic block of TEXT never ended, or changed since it was
made with headings in it (DBLOCK-BLOCKS)."
  (format nil "The dynamic block ~a on line ~d ~:[has no #+END: before the next heading: not made again~;was ~
               changed since it was made: not made again until you delete its text~]"
          (fourth block) (user-count-number (count #\Newline text :end (first block)) :line)
          (cl-ppcre:scan *dblock-made-scanner* text :start (first block) :end (second block))))

(defvar *dblock-position* nil
  "While a dynamic block is made again, where it begins, a character of its
buffer's parse: the place its writer works from (a clock table's subtree).")

;;; Made in the background

(defvar *dblock-own* nil
  "While dynamic blocks are made on a thread of their own: the ORG-PARSE of the
buffer holding them as it was when they were asked for.")

(defvar *dblock-sources* nil
  "While dynamic blocks are made on a thread of their own: the text of each
file open in a buffer when they were asked for, by its native path (the
buffer's rope, which never changes, or a copy of a file mapped from disk and
changed), read in place of the file on disk; NIL otherwise.")

(defvar *dblock-job* nil
  "While dynamic blocks are made on a thread of their own, their job: where
their writers say how far they have got (DBLOCK-PROGRESS) and learn whether
they are to stop (DBLOCK-CHECK-STOP).")

(defparameter *dblock-carried-settings*
  '(*org-now*
    *org-agenda-files*
    *org-agenda-file-functions*
    tuatara-user:*no-file-directory*
    *formatted-file-directory*
    *org-tags-column*)
  "The settings dynamic blocks are made with, carried to the thread that makes
them as they are on the editor's when they are asked for
\(TUATARA.RUNTIME:CARRY-SETTINGS).")

(defparameter *dblock-wait* 1/10
  "The seconds a command making dynamic blocks again waits for them: blocks
made by then are put in at once, as part of the command; else they are put
in when they are made, the editor free meanwhile, P lit in the mode line
\(*PROCESSING-INDICATOR*).")

(define-record (dblock-job (:include tuatara.runtime:job) (:constructor make-dblock-job (buffer pieces words count))
                          (:copier nil))
  "Dynamic blocks of BUFFER made again, a job (TUATARA.RUNTIME:JOB). PIECES are
the blocks, each (BEGIN START END FIRST WRITER PARAMS POSITION): anchors at the
start of its #+BEGIN: line, of its text and of its #+END: line, which follow the
edits made meanwhile. FIRST its #+BEGIN: line as it was, line end and all.
WRITER and PARAMS what makes its text. POSITION where it began, a character of
the parse. WORDS say what the job does, for the list of jobs; COUNT, when the
job is all the buffer's blocks, how many there are, said once they are put in.
TEXTS hold each block's new text in order, NIL for one left as it was; MESSAGES
what the writers said (a cell, as *MESSAGES-GATHERED* takes it); DONE how many
blocks are made and PART how far the one under way has got, from 0 to 1. FAILED
are the words said last of each block whose writer made nothing, the last first."
  (pieces nil
          :documentation "The dynamic blocks DBLOCK-JOB makes again, each (BEGIN START END FIRST WRITER PARAMS
POSITION).")
  (words nil :documentation "The words saying what DBLOCK-JOB does, for the list of jobs.")
  (count nil
         :documentation "How many blocks DBLOCK-JOB makes when it is all the buffer's blocks, said once they are put
in, or NIL.")
  (texts '() :documentation "The new text of each block of DBLOCK-JOB in order, NIL for one left as it was.")
  (messages (list nil) :documentation "What the writers of DBLOCK-JOB said, a cell as *MESSAGES-GATHERED* takes it.")
  (done 0 :documentation "How many blocks DBLOCK-JOB has made.")
  (part 0 :documentation "How far the block DBLOCK-JOB has under way has got, from 0 to 1.")
  (failed '() :documentation "Why each block of DBLOCK-JOB left as it was is, the words its writer said last."))

(defun dblock-check-stop ()
  "For a writer of dynamic blocks between two pieces of its work: end the job
there when it has been asked to stop (TUATARA.RUNTIME:JOB-STOPPED)."
  (when (and *dblock-job* (car (dblock-job-cancel *dblock-job*)))
    (error 'tuatara.runtime:job-stopped)))

(defun dblock-progress (fraction)
  "For a writer of dynamic blocks: say it has got FRACTION of its way, from 0
to 1, for the mode line to show; and end the job there when it has been
asked to stop."
  (when *dblock-job*
    (setf (dblock-job-part *dblock-job*) (max 0 (min 1 fraction)))
    (dblock-check-stop)))

(defmethod tuatara.runtime:job-percent ((job dblock-job))
  "How much of JOB's dynamic blocks is made, as a percentage."
  (tuatara.runtime:running-percent (+ (dblock-job-done job) (dblock-job-part job)) (length (dblock-job-pieces job))))

(tuatara.runtime:define-job-words dblock-job
  :doing "Making blocks"
  :description (dblock-job-words job)
  :verb "make the dynamic blocks"
  :left-words "the dynamic blocks are as they were")

(defmethod tuatara.runtime:job-guarded-spans ((job dblock-job))
  "The blocks being made, each from the start of its #+BEGIN: line to past the
end of its #+END: line, where they stand now."
  (let* ((buffer (dblock-job-buffer job))
         (version (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope)))
    (loop for (begin nil end) in (dblock-job-pieces job)
          for b = (tuatara.text:anchor-position begin version)
          for e = (tuatara.text:anchor-position end version)
          collect (cons (min b e) (min size (1+ (tuatara.text:rope-line-end rope (min (max b e) size))))))))

(defun dblock-reads-edits-p (buffer path)
  "True when a dynamic block reads BUFFER, which shows the file at PATH, as
edited: it is in Org mode, PATH names a file with a formatted name (an
identifier, signature, title or keywords, NAME-PARTS), or its text is not
mapped from disk. Any other file mapped from disk is read from disk, as saved."
  (or (null (tuatara.buffer:buffer-mapping buffer))
      (typep (buffer-major-mode buffer) 'org-mode)
      (some #'identity (multiple-value-list (name-parts (tuatara.io:native-file-name path))))))

(defun dblock-left-out-p (buffer)
  "True when a dynamic block of the current buffer leaves out what BUFFER holds:
decrypted text, which its file would be given in clear (DECRYPTED-TEXT-KEPT-P)."
  (and (tuatara.io:buffer-plaintext-p buffer) (not (decrypted-text-kept-p (current-buffer)))))

(defun dblock-say-left-out (name)
  "Say that the dynamic block being made leaves the file of the buffer NAME out, once
however many blocks read it; NIL."
  (let ((words (format nil "~a is left out: its text was decrypted, and this file is not encrypted" name)))
    (unless (and *dblock-job* (member words (car (dblock-job-messages *dblock-job*)) :key #'cdr :test #'equal))
      (message "~a" words)))
  nil)

(defun dblock-snapshot-sources ()
  "The text of each file open in a buffer now that a dynamic block reads as
edited (DBLOCK-READS-EDITS-P), by its native path, for *DBLOCK-SOURCES*, as
ORG-OPEN-TEXT gives it; one to be read from disk is left out. A buffer whose text
the block may not take (DBLOCK-LEFT-OUT-P) is in it as (:LEFT-OUT NAME). A large file
mapped from disk and edited, a data file say, is not copied.
Complexity: O(the buffers, and the text of each Org or formatted-name one
mapped from disk and edited)."
  (let ((sources (make-hash-table :test 'equal)))
    (dolist (buffer tuatara.buffer:*buffers* sources)
      (let* ((file (tuatara.buffer:buffer-file buffer))
             (path (and file (tuatara.io:native file)))
             (text (cond ((null path) nil)
                         ((dblock-left-out-p buffer) (list :left-out (tuatara.buffer:buffer-name buffer)))
                         ((dblock-reads-edits-p buffer path) (org-open-text buffer)))))
        (when text
          (setf (gethash path sources) text))))))

(defun dblock-source (path)
  "Where a dynamic block reads the file at PATH, a native path, from: on the
thread that makes it, its buffer's text as it was when the block was asked
for, else :DISK; else a buffer showing it now or :DISK (ORG-AGENDA-FILE-SOURCE);
NIL when it is neither open nor on disk, and for one whose text was decrypted and
may not go into the block's file, which is said (DBLOCK-LEFT-OUT-P)."
  (let ((source (if *dblock-sources*
                    (gethash path *dblock-sources* :disk)
                    (org-agenda-file-source path))))
    (cond ((and (consp source) (eq (first source) :left-out)) (dblock-say-left-out (second source)))
          ((and (typep source 'tuatara.buffer:buffer) (dblock-left-out-p source))
           (dblock-say-left-out (tuatara.buffer:buffer-name source)))
          (t source))))

(defun dblock-source-text (path)
  "The text of the file at PATH, a native path, for a dynamic block, from where
DBLOCK-SOURCE says. Its lines end in a newline alone; NIL when it cannot be
read, as ORG-READ-FILE-TEXT reads files."
  (org-agenda-source-text path (dblock-source path)))

(defparameter *dblock-head-octets* (* 4 4096)
  "How much of the start of a file a dynamic block reads when it wants only
what a note says of itself at its top (its title), in octets: room for the
4096 characters FRONT-MATTER looks at, whatever their length in UTF-8.")

(defun dblock-source-head (path)
  "The start of the text of the file at PATH, a native path, from where
DBLOCK-SOURCE says: at most *DBLOCK-HEAD-OCTETS* of it, the rest never read,
enough for the title and tags at a note's top. Its lines end in a newline
alone; NIL when it cannot be read."
  (let* ((most *dblock-head-octets*)
         (source (dblock-source path))
         (rope (typecase source
                 (tuatara.buffer:buffer (tuatara.buffer:buffer-text source))
                 (tuatara.text:rope source)))
         (head (cond ((null source) nil)
                     ((eq source :disk)
                      (let ((octets (ignoring-errors-reported ("reading the start of ~a" path)
                                      (tuatara.io:file-head path most))))
                        (and octets (tuatara.text:lenient-string octets :replacement (code-char #xFFFD)))))
                     ((stringp source) (subseq source 0 (min most (length source))))
                     ((<= (tuatara.text:rope-octet-length rope) most) (tuatara.text:rope-string rope))
                     (t (tuatara.text:rope-string rope :end (tuatara.text:rope-char-start rope most))))))
    (and head (lf-newlines head))))

(defun dblock-make (job parse sources)
  "Make the blocks of JOB on the thread it runs on, from PARSE, its buffer's
ORG-PARSE, with the SOURCES (*DBLOCK-SOURCES*) taken when it was asked
for; it ends :DONE, or :STOPPED when asked to stop
\(TUATARA.RUNTIME:JOB-STOPPED). A writer that fails leaves its block as it was,
and says why."
  (let ((*dblock-job* job)
        (*messages-gathered* (dblock-job-messages job))
        (*dblock-sources* sources)
        (*dblock-own* parse)
        (*current-buffer* (dblock-job-buffer job)))
    (dolist (piece (dblock-job-pieces job))
      (destructuring-bind (begin start end first writer params position) piece
        (declare (ignore begin start end first))
        (setf (dblock-job-part job) 0)
        (dblock-check-stop)
        (let ((said (car (dblock-job-messages job)))
              (new (let ((*dblock-position* position))
                     (handling-errors-reported ("writing the dynamic block ~a" (getf params :name))
                         (funcall writer params)
                       (error (e) (message "The dynamic block ~a: ~a" (getf params :name) e) nil)))))
          (push (and (stringp new) new) (dblock-job-texts job))
          (unless (or (stringp new) (eq said (car (dblock-job-messages job))))
            (push (cdr (first (car (dblock-job-messages job)))) (dblock-job-failed job)))
          (incf (dblock-job-done job)))))
    (dblock-check-stop)
    (setf (dblock-job-texts job) (nreverse (dblock-job-texts job)))
    (tuatara.runtime:publish (dblock-job-status job) :done)))

(defun dblock-start (parse blocks &key count)
  "Make BLOCKS again (as DBLOCK-BLOCKS gives them) of PARSE, the ORG-PARSE of
its buffer as it is now, each by the writer its #+BEGIN: line names, on a thread
of their own, as a job of the buffer. They are put in at once when they are made
within *DBLOCK-WAIT* seconds, else once they are made, as the job is taken in,
the editor free meanwhile. A job running in the buffer already has this one wait
its turn. COUNT, when BLOCKS are all of the buffer's, how many, said once they
are put in."
  (let* ((buffer (org-parse-buffer parse))
         (text (org-parse-text parse))
         (words (if count "Making the dynamic blocks again" "Making a dynamic block again")))
    (unless (queue-if-busy buffer words (list (cons (org-parse-octet parse (first (first blocks))) :after))
                           (lambda (offset) (dblock-start-queued buffer offset count)))
      (let* ((version (tuatara.buffer:buffer-version buffer))
             (pieces (loop for (begin content end name params) in blocks
                           for writer = (gethash name *dblock-writers*)
                           if (null writer)
                             do (message "No writer for the dynamic block ~a: define-dblock-writer makes one" name)
                           else
                             collect (list (tuatara.text:make-anchor version (org-parse-octet parse begin) :bias :after)
                                           (tuatara.text:make-anchor version (org-parse-octet parse content))
                                           (tuatara.text:make-anchor version (org-parse-octet parse end) :bias :after)
                                           (subseq text begin content)
                                           writer
                                           ;; the block's own name and text first: a parameter of
                                           ;; the same name on its line never hides them
                                           (list* :name name :content (subseq text content end)
                                                  (dblock-read-params params))
                                           begin)))
             (job (and pieces (make-dblock-job buffer pieces words (and count (length pieces))))))
        (when job
          (let ((sources (dblock-snapshot-sources)))
            (tuatara.runtime:start-job-thread job (tuatara.runtime:carry-settings
                                                   *dblock-carried-settings*
                                                   (lambda (job) (dblock-make job parse sources)))
                                              :name "tuatara dynamic blocks"
                                              :details (format nil "~d block~:p" (length pieces)))
            (take-in-soon job *dblock-wait*)))))))

(defun dblock-start-queued (buffer offset count)
  "Make again, its turn come, the dynamic block of BUFFER whose #+BEGIN: line
begins at its octet OFFSET, or with COUNT all of its blocks, from its text as
it is now."
  (let ((*current-buffer* buffer))
    (with-org-structure (parse buffer tree text position)
      (let ((blocks (if count
                        (values (dblock-blocks tree text))
                        (let ((block (dblock-at tree text (org-parse-char parse offset))))
                          (and block (list block))))))
        (cond ((null blocks) (message "The dynamic block is no longer there"))
              ((buffer-read-only-p buffer) (message "~a is read-only" (tuatara.buffer:buffer-name buffer)))
              (t (dblock-start parse blocks :count (and count (length blocks)))))))))

(defun dblock-piece-place (buffer piece)
  "Where the text of PIECE, a block of a job of BUFFER, stands in BUFFER now,
as three octets, its start, its end and the start of its #+BEGIN: line; NIL when its #+BEGIN: line, as it was, its
text, as it was, or its #+END: line is no longer there."
  (destructuring-bind (begin start end first writer params &rest more) piece
    (declare (ignore writer more))
    (let* ((version (tuatara.buffer:buffer-version buffer))
           (rope (tuatara.buffer:buffer-text buffer))
           (b (tuatara.text:anchor-position begin version))
           (s (tuatara.text:anchor-position start version))
           (e (tuatara.text:anchor-position end version)))
      (and (<= b s e)
           (= b (tuatara.text:rope-line-start rope b))
           (= e (tuatara.text:rope-line-start rope e))
           (string= first (remove #\Return (tuatara.text:rope-string rope :start b :end s)))
           (string= (getf params :content) (remove #\Return (tuatara.text:rope-string rope :start s :end e)))
           (cl-ppcre:scan (org-re *org-dynamic-block-end-re*)
                          (remove #\Return
                                  (tuatara.text:rope-string rope :start e :end (tuatara.text:rope-line-end rope e))))
           (values s e b)))))

(defmethod tuatara.runtime:job-take-in ((job dblock-job))
  "Show what the writers of JOB said, and put the texts JOB made in their
blocks of its buffer, in one step to undo: a block whose #+BEGIN: line, text
or #+END: line changed meanwhile is left as it is, and said to be; point moved
past the changes before it. Nothing is put in once the job was stopped, or its
buffer killed, or when it may no longer take them (RESULT-REFUSED-P)."
  (let ((buffer (dblock-job-buffer job)))
    (loop for (at . said) in (reverse (car (dblock-job-messages job)))
          do (let ((*said-at* at))
               (message "~a" said)))
    (cond ((not (live-buffer-p buffer)) nil)
          ((member (dblock-job-status job) '(:stopped :failed))
           (message "~a" (tuatara.runtime:job-ending-words job)))
          (t
           (let ((rope (tuatara.buffer:buffer-text buffer))
                 (edits '())
                 (moved 0))
             (loop for piece in (dblock-job-pieces job)
                   for new in (dblock-job-texts job)
                   when new
                     do (multiple-value-bind (s e b) (dblock-piece-place buffer piece)
                          (if (null s)
                              (progn (incf moved)
                                     (message "A dynamic block changed while it was made: ~
                                               \\[org-dblock-update] makes it again"))
                              (flet ((put (start end new)
                                       (let ((new (text-for-buffer new buffer)))
                                         (unless (string= new (tuatara.text:rope-string rope :start start :end end))
                                           (push (list start end (tuatara.text:string-octets new)) edits)))))
                                ;; from where the line differs, so that point before it stays, and without its end
                                (let* ((line (string-right-trim '(#\Return #\Newline)
                                                                (tuatara.text:rope-string rope :start b :end s)))
                                       (made (string-right-trim '(#\Newline) (dblock-made-line (fourth piece) new)))
                                       (same (mismatch line made)))
                                  (when same
                                    (put (+ b (tuatara.text:string-octet-length (subseq line 0 same)))
                                         (+ b (tuatara.text:string-octet-length line))
                                         (subseq made same))))
                                (put s e new)))))
             (setf edits (sort edits #'< :key #'first))
             (when (and edits (result-refused-p buffer "the update of the dynamic blocks"
                                                (loop for (s e octets) in edits sum (- (length octets) (- e s)))))
               (return-from tuatara.runtime:job-take-in))
             (when edits
               (let* ((point (tuatara.buffer:buffer-point buffer))
                      (shift 0) (inside nil))
                 (loop for (s e octets) in edits
                       do (cond ((<= e point) (incf shift (- (length octets) (- e s))))
                                ((< s point) (setf inside (+ s shift)) (loop-finish))))
                 (tuatara.buffer:buffer-edit
                  buffer
                  (coerce (loop for (s e octets) in edits
                                collect (tuatara.text:make-edit s e (if (plusp (length octets)) octets nil)))
                          'vector))
                 (setf (tuatara.buffer:buffer-point buffer) (or inside (+ point shift)))))
             (let ((count (dblock-job-count job))
                   (made (- (count-if #'stringp (dblock-job-texts job)) moved)))
               (cond ((null count))
                     ((= made count)
                      (message "~[No dynamic block here~;Made 1 dynamic block again~:;Made ~:*~d dynamic blocks again~]"
                               count))
                     ((or (dblock-job-failed job) (zerop moved))
                      (message "Made ~d of ~d dynamic blocks again~@[. ~a~]" made count
                               (dblock-failed-words job))))))))))

(defun dblock-failed-words (job)
  "Why the first block of JOB whose writer made nothing is as it was, and how many
more are; NIL when every one was made. Said last, as the echo area keeps one message."
  (let ((failed (reverse (dblock-job-failed job))))
    (and failed
         (format nil "~a~@[ (and ~d more, in *Messages*)~]" (first failed)
                 (and (rest failed) (length (rest failed)))))))

(defun dblock-update (parse block)
  "Make BLOCK of PARSE, its buffer's ORG-PARSE (as DBLOCK-BLOCKS gives it),
again by its writer, in the background (DBLOCK-START)."
  (dblock-start parse (list block)))

(defun dblock-at (tree text position)
  "The dynamic block of TEXT, whose parse is TREE, the character POSITION is in
\(on its #+BEGIN: or #+END: line, or between), as DBLOCK-BLOCKS gives each, or
NIL. Refused, with its line, when POSITION is in one never ended."
  (multiple-value-bind (blocks unended) (dblock-blocks tree text)
    (flet ((in-p (block end) (<= (first block) position end)))
      (or (find-if (lambda (block) (in-p block (string-line-end text (third block)))) blocks)
          (let ((block (find-if (lambda (block) (in-p block (max (first block) (1- (third block)))))
                                unended :from-end t)))
            (and block (refuse "~a" (dblock-unended-words block text))))))))

(defun dblock-first-line-p (text position)
  "True when the line of TEXT holding the character POSITION is written as the
first line of a dynamic block, #+BEGIN: and a name."
  (let ((*org-text* text))
    (org-looking-at *org-dynamic-block-re* (string-line-start text position))))

(define-command org-dblock-update ()
  "Make the dynamic block point is in again (\\`C-c C-x C-u'): the text
between #+BEGIN: and #+END: written anew by the writer #+BEGIN: names, in the
background, the editor free meanwhile. With \\[universal-argument], every
dynamic block of the buffer."
  (if (prefix-argument)
      (org-update-all-dblocks)
      (with-org-structure (parse buffer tree text position)
        (let ((block (dblock-at tree text position)))
          (if block
              (progn (check-writable buffer) (dblock-update parse block))
              (message "Not in a dynamic block (#+BEGIN: ... #+END:)"))))))

(define-command org-update-all-dblocks (:cursors :once)
  "Make every dynamic block of the current Org buffer again: each written from
the text as it is now, in the background, the editor free meanwhile, and put in
together, in one step to undo."
  (with-org-structure (parse buffer tree text position)
    (check-writable buffer)
    (multiple-value-bind (blocks unended) (dblock-blocks tree text)
      ;; the others are made; one never ended is left, and said
      (cond (blocks (when unended (message "~a" (dblock-unended-words (first unended) text)))
                    (dblock-start parse blocks :count (length blocks)))
            (unended (refuse "~a" (dblock-unended-words (first unended) text)))
            (t (message "No dynamic block here"))))))

;;; New blocks

(defvar *dblock-inserters* (make-hash-table :test 'equal)
  "The commands that put a new dynamic block in, by the name its #+BEGIN: line
gives it: \\[org-dynamic-block-insert-dblock] offers them.")

(defun dblock-param-text (value)
  "VALUE, a dynamic block's parameter, as its #+BEGIN: line has it:
a string in quotes, its quotes and backslashes escaped; a keyword
with its colon; a word (a symbol), a number as it is; NIL as nil."
  (cond ((null value) "nil")
        ((stringp value) (format nil "\"~a\"" (cl-ppcre:regex-replace-all "([\"\\\\])" value "\\\\\\1")))
        ((keywordp value) (format nil ":~(~a~)" (symbol-name value)))
        ((symbolp value) (string-downcase (symbol-name value)))
        (t (princ-to-string value))))

(defun dblock-insert (name params)
  "Put a new dynamic block NAME in the current Org buffer: on the line point
is on when it is blank, else on a line of its own after it; its #+BEGIN: line
NAME and PARAMS, a property list, written as DBLOCK-PARAM-TEXT writes them, an
empty line and #+END:; then make it (in the background), point on its #+BEGIN:
line."
  (if (not (typep (buffer-major-mode (current-buffer)) 'org-mode))
      (message "Dynamic blocks are Org's: this buffer is not in Org mode")
      (with-org-structure (parse buffer tree text position)
        (check-writable buffer)
        (let* ((line-start (string-line-start text position))
               (line-end (string-line-end text position))
               (blank (blank-text-p (subseq text line-start line-end)))
               (at (if blank position line-end))
               (column (if blank (- position line-start) 0))
               (first (format nil "#+BEGIN: ~a~{ ~a~}" name (mapcar #'dblock-param-text params)))
               (new (format nil "~:[~%~;~]~a~%~%~a#+END:~%" blank first (spaces column)))
               (begin (if blank at (1+ at))))
          (org-apply-edits parse (list (list at at new)) :point begin :final t)
          (with-org-structure (parse buffer tree text position)
            (let ((block (dblock-at tree text position)))
              (when block (dblock-update parse block))))))))

(define-command org-dynamic-block-insert-dblock ()
  "Put a new dynamic block in (\\`C-c C-x x'): its kind asked for among those
that can be (a clock table, links to files with formatted names...), then what
that kind asks."
  (let ((names (sort (alexandria:hash-table-keys *dblock-inserters*) #'string<)))
    (let ((chosen (completing-read "Dynamic block: " names :require-match t)))
      (let ((command (gethash chosen *dblock-inserters*)))
        (when command (funcall command))))))

(define-command org-clock-report ()
  "Make the clock table point is in again, or put a new one in: its scope the
subtree point is in, or the file before the first headline, its depth two
levels. With \\[universal-argument], the first clock table of the buffer, point
moved to it."
  (with-org-structure (parse buffer tree text position)
    (let* ((first (and (prefix-argument)
                       (find "clocktable" (dblock-blocks tree text) :key #'fourth :test #'string-equal)))
           (here (or first (let ((block (dblock-at tree text position)))
                             (and block (string-equal (fourth block) "clocktable") block)))))
      (cond (here
             (check-writable buffer)
             (when first (org-goto-char parse (first first)))
             (dblock-update parse here))
            (t (dblock-insert "clocktable"
                              (list :scope (if (org-current-headline tree position) 'subtree 'file) :maxlevel 2)))))))

(setf (gethash "clocktable" *dblock-inserters*) 'org-clock-report)

;;; The clock table

(defvar *clocktable-parses* nil
  "While a clock table is made: what it read, by file path (:own for the
block's own buffer, (:files . SCOPE) for a scope's files), each read once
for the table and all its steps (MEMO-VALUES); NIL otherwise.")

(defvar *clocktable-clocks* nil
  "While a clock table is made: the clocks of each headline's own text, read
once (CLOCKTABLE-CLOCKS), by its node; NIL otherwise.")

(defun clocktable-clocks (headline text)
  "The clocks of HEADLINE's own text (TEXT its parse), in order: its clock lines
(ORG-READ-CLOCK-LINE) wherever they stand in it, in a drawer or a list item too,
not in a block; each (START . END) in universal time, or the minutes of a line
giving a time alone (CLOCK: => 1:30), one still running left out; read once for
a table while *CLOCKTABLE-CLOCKS* holds them."
  (flet ((read-them ()
           (let ((found '()))
             (labels ((walk (node)
                        (dolist (child (org-node-children node))
                          (case (org-node-type child)
                            (headline)
                            (clock
                             (multiple-value-bind (started stopped duration)
                                 (org-read-clock-line text (org-node-begin child))
                               (cond (stopped
                                      (let ((ts (org-read-ts started)) (te (org-read-ts stopped)))
                                        (when (and ts te) (push (cons (org-ts-time ts) (org-ts-time te)) found))))
                                     ((and duration (null started))
                                      (let ((colon (position #\: duration)))
                                        (push (+ (* 60 (or (whole-number duration :end colon :most-digits 9) 0))
                                                 (parse-integer duration :start (1+ colon)))
                                              found))))))
                            (t (walk child))))))
               (walk headline))
             (nreverse found))))
    (memo-values *clocktable-clocks* headline #'read-them)))

(defun clocktable-minutes (headline text tstart tend)
  "The minutes clocked in HEADLINE's own text (CLOCKTABLE-CLOCKS; TEXT its
parse), each clock counted only within TSTART and TEND (universal times, NIL
for no bound), a time given alone counted whole."
  (let ((minutes 0))
    (dolist (clock (clocktable-clocks headline text) minutes)
      (if (consp clock)
          (let ((s (if tstart (max (car clock) tstart) (car clock)))
                (e (if tend (min (cdr clock) tend) (cdr clock))))
            (when (> e s) (incf minutes (floor (- e s) 60))))
          (incf minutes clock)))))

(defun clocktable-block (block now &key (wstart 1) (mstart 1))
  "The time a clock table's :block covers as three values, its start and end
\(universal times) and what the caption says of it (the year 2026): today,
yesterday, thisweek, lastweek, thismonth, lastmonth, thisyear, lastyear, today-N
and the like, 2026, 2026-03, 2026-03-01, 2026-W10, untilnow. A week beginning on
the day WSTART (1 for Monday to 7 or 0 for Sunday) and a month on its day MSTART. NIL for a
block it does not know."
  (let* ((word (string-downcase (princ-to-string block)))
         (today (org-today now)))
    (multiple-value-bind (year month) (day-date today)
      (labels ((day-range (day)
                 (values (day-universal-time day) (day-universal-time (1+ day))
                         (format-day "%A, %B %d, %Y" day)))
               (week-range (first)
                 (values (day-universal-time first) (day-universal-time (+ first 7))
                         (format-day "week %G-W%V" first)))
               (month-range (y mo)
                 ;; from the month's day MSTART to the next month's, a day past the month's end rolled over
                 ;; into the next
                 (values (day-universal-time (day-number y mo mstart))
                         (day-universal-time (day-number y (1+ mo) mstart))
                         (format-day "%B %Y" (day-number y mo 1))))
               (year-range (y)
                 (values (day-universal-time (day-number y 1 1)) (day-universal-time (day-number (1+ y) 1 1))
                         (format nil "the year ~d" y)))
               (shift (base)
                 ;; BASE alone, 0, or BASE-N, N
                 (let ((size (length base)))
                   (and (uiop:string-prefix-p base word)
                        (cond ((= (length word) size) 0)
                              ((and (> (length word) (1+ size)) (char= (char word size) #\-))
                               (whole-number word :start (1+ size) :digits-only t :most-digits 9)))))))
        (let ((first (week-start today wstart)) (n nil))
          (cond ((setf n (shift "today")) (day-range (- today n)))
                ((string= word "yesterday") (day-range (1- today)))
                ((setf n (shift "thisweek")) (week-range (- first (* 7 n))))
                ((string= word "lastweek") (week-range (- first 7)))
                ((setf n (shift "thismonth")) (multiple-value-call #'month-range (add-months year month (- n))))
                ((string= word "lastmonth") (multiple-value-call #'month-range (add-months year month -1)))
                ((setf n (shift "thisyear")) (year-range (- year n)))
                ((string= word "lastyear") (year-range (1- year)))
                ((string= word "untilnow") (values nil now "now"))
                ((cl-ppcre:scan "^\\d{4}$" word) (year-range (parse-integer word)))
                ((cl-ppcre:scan "^\\d{4}-\\d{2}$" word)
                 (month-range (parse-integer word :end 4) (parse-integer word :start 5)))
                ((eql (nth-value 3 (written-date-at word 0 (length word) :iso)) (length word))
                 (multiple-value-bind (y m d)
                     (written-date-at word 0 (length word) :iso)
                   (day-range (day-number y m d))))
                ((cl-ppcre:scan "^\\d{4}-w\\d{2}$" word)
                 (week-range (iso-week-monday (parse-integer word :end 4) (parse-integer word :start 6))))
                (t (values nil nil nil))))))))

(defun clocktable-time (minutes)
  "MINUTES as a clock table writes a time by default: 1:05, and a day or more
with its days, 1d 4:30."
  (multiple-value-bind (days rest) (floor minutes 1440)
    (multiple-value-bind (h m) (floor rest 60)
      (if (plusp days) (format nil "~dd ~d:~2,'0d" days h m) (format nil "~d:~2,'0d" h m)))))

(define-record (clocktable-entry (:conc-name clocktable-entry-))
  "A headline of a clock table: its LEVEL, TITLE (as written), MINUTES (its
own and its sub-headlines' within the table's time), HEADLINE (the parse
node), TAGS (its own and those it inherits, the file's first), CATEGORY and
TIMESTAMP (what the :timestamp column shows, or NIL)."
  (level nil :documentation "The level of a clock table entry: how many stars its headline has.")
  (title nil :documentation "The title of a clock table entry, as written.")
  (minutes nil
           :documentation "The minutes of a clock table entry, its own and its sub-headlines' within the table's time.")
  (headline nil :documentation "The parse node of the headline of a clock table entry.")
  (tags nil :documentation "The tags of a clock table entry, its own and those it inherits, the file's first.")
  (category nil :documentation "The category of a clock table entry.")
  (timestamp nil :documentation "The timestamp of a clock table entry that the :timestamp column shows, or NIL."))

(defun clocktable-timestamps-in (text start end &key skip-clocks)
  "The timestamps written in TEXT from the character START below END, in
order, each (ACTIVE . TEXT), a range (<a>--<b>) one; with SKIP-CLOCKS, those
on CLOCK: lines and in property drawers left out (it reads none from a drawer's :KEY: lines)."
  (let ((found '()) (last-line -1) (skip nil))
    (cl-ppcre:do-matches (s e *org-timestamp-or-range-scanner* text nil :start start :end end)
      (let* ((whole (subseq text s e))
             (first (subseq whole 0 (or (search "--" whole) (length whole))))
             (line-start (string-line-start text s)))
        ;; what the line begins with, looked at once for the line, and only at its beginning
        (unless (= line-start last-line)
          (setf last-line line-start
                skip (and skip-clocks
                          (cl-ppcre:scan "^[ \\t]*(?:CLOCK:|:[^\\s:]+:[ \\t])" text
                                         :start line-start :end (min s (+ line-start 256))))))
        (when (and (org-read-ts first) (not skip))
          (push (cons (char= (char whole 0) #\<) whole) found))))
    (nreverse found)))

(defun clocktable-headline-timestamp (entry)
  "The timestamp a clock table's :timestamp column shows for the headline of
ENTRY (an ORG-AGENDA-ENTRY): its SCHEDULED, else its DEADLINE, else the first
active timestamp on its line or in its own text after its planning line, else
the first inactive one; NIL for none."
  (let* ((text (agenda-entry-text entry))
         (begin (agenda-entry-position entry))
         (own-end (agenda-entry-end entry))
         (line-end (string-line-end text begin))
         (after (if (or (agenda-entry-scheduled entry) (agenda-entry-deadline entry) (agenda-entry-closed entry))
                    (org-line-after text (1+ line-end))
                    (min (length text) (1+ line-end))))
         (stamps (append (clocktable-timestamps-in text begin line-end)
                         (clocktable-timestamps-in text after (max after own-end) :skip-clocks t))))
    (or (agenda-entry-scheduled entry)
        (agenda-entry-deadline entry)
        (cdr (find t stamps :key #'car))
        (cdr (find nil stamps :key #'car)))))

(defun clocktable-walk (tree text file maxlevel &key root match timestamp)
  "The headlines of TREE (TEXT its parse, FILE its path) a clock table counts,
read once for the table and all its steps (*CLOCKTABLE-PARSES*): a list of
\(HEADLINE COUNTED ENTRY), in order, COUNTED true when its own clocks count
\(MATCH, an Org match from the file, selects it, or there is none), ENTRY a
CLOCKTABLE-ENTRY with no minutes yet for one no deeper than MAXLEVEL, else
NIL. With ROOT, only that headline's subtree; with TIMESTAMP, each entry's
timestamp found. Every headline is read (ORG-WALK-ENTRIES), those under
COMMENT and archived ones too."
  (memo-values
   *clocktable-parses* (list :walk tree root match timestamp maxlevel)
   (lambda ()
     (let ((predicate (and match (clocktable-match-predicate match)))
           (walked '()))
       (org-walk-entries (lambda (entry headline)
                           (push (list headline
                                       (or (null predicate) (funcall predicate entry))
                                       (and (<= (agenda-entry-level entry) maxlevel)
                                            (make-clocktable-entry
                                             :level (agenda-entry-level entry) :title (agenda-entry-title entry)
                                             :minutes 0 :headline headline :tags (agenda-entry-tags entry)
                                             :category (agenda-entry-category entry)
                                             :timestamp (and timestamp (clocktable-headline-timestamp entry)))))
                                 walked))
                         file text tree :root root)
       (nreverse walked)))))

(defun clocktable-match-predicate (match)
  "The predicate of MATCH, a clock table's :match, an Org match from a file
\(ORG-MATCH-PREDICATE). One that cannot be read, or is refused as one that could
take for ever, signals that, so that the block stays as it was: without it every
headline would count. Made once for a table and all its steps
\(*CLOCKTABLE-PARSES*)."
  (memo-values *clocktable-parses* (list :match match)
               (lambda () (org-match-predicate match :untrusted t))))

(defun clocktable-match (params)
  "The :match of a clock table with PARAMS, an Org match as text, or NIL for none;
refused when it is not text."
  (let ((match (getf params :match)))
    (cond ((null match) nil)
          ((not (stringp match)) (refuse "its :match is not read: write it as a string"))
          ((string/= "" (string-trim " " match)) match))))

(defun clocktable-rows (tree text file maxlevel tstart tend &key root match timestamp)
  "The rows of a clock table of TREE (TEXT its parse, FILE its path),
CLOCKTABLE-ENTRY objects: MINUTES those clocked on the headline and all under it
within TSTART and TEND, the headlines with none left out, those deeper than
MAXLEVEL counted in the ones above. ROOT, MATCH and TIMESTAMP as
CLOCKTABLE-WALK takes them, MATCH selecting the headlines whose clocks count,
the headlines above them shown with their time. Two values: the rows and the
minutes of them all."
  (let ((own (make-hash-table :test 'eq))
        (sums (make-hash-table :test 'eq))
        (rows '()))
    (loop for (headline counted entry) in (clocktable-walk tree text file maxlevel
                                                           :root root :match match :timestamp timestamp)
          do (setf (gethash headline own) (if counted (clocktable-minutes headline text tstart tend) 0))
             (when entry (push (copy-clocktable-entry entry) rows)))
    (labels ((sum (headline)
               ;; the minutes of HEADLINE and all under it, worked out once
               (or (gethash headline sums)
                   (setf (gethash headline sums)
                         (+ (gethash headline own 0)
                            (loop for child in (org-node-children headline)
                                  when (eq (org-node-type child) 'headline) sum (sum child)))))))
      (dolist (row rows)
        (setf (clocktable-entry-minutes row) (sum (clocktable-entry-headline row))))
      ;; the headlines with no time left out
      (values (remove-if-not #'plusp (nreverse rows) :key #'clocktable-entry-minutes)
              (if root
                  (sum root)
                  (loop for child in (org-node-children tree)
                        when (eq (org-node-type child) 'headline) sum (sum child)))))))

(defun clocktable-headline (title link link-path)
  "TITLE as a clock table's row shows it: with LINK, a link to the headline,
in the file at LINK-PATH when given, labelled with its title, statistics
cookies and links' brackets taken out."
  ;; a title of pages (no headline is) cut, since the patterns below look back over it
  (when (> (length title) 4096) (setf title (subseq title 0 4096)))
  (if (not link)
      title
      (let ((words (org-link-search-words title)))
        (org-link-text (format nil "~:[~*~;file:~a::~]*~a" link-path link-path words)
                       (org-links-as-labels words)))))

(defun clocktable-property (tree headline name inherit)
  "The value of the property NAME at HEADLINE of TREE,
as a clock table takes it: its own (any case), with INHERIT also from the
headlines above and the file; NIL when it has none."
  (or (org-headline-property headline name)
      (and inherit (org-inherited-property tree headline name))))

(defun clocktable-file-table (tree text file params tstart tend &key root link-path)
  "The clock table data of one file:
(FILE MINUTES ENTRIES), each entry (LEVEL HEADLINE TIME PROPERTIES TAGS
TIMESTAMP), the properties PARAMS asks for, (NAME . VALUE) of those the
headline has, its tags with the inherited, and its timestamp when asked."
  (let ((maxlevel (clocktable-maxlevel params))
        (properties (clocktable-properties params))
        (inherit (clocktable-flag params :inherit-props))
        (link (clocktable-flag params :link))
        (match (clocktable-match params)))
    (multiple-value-bind (rows total)
        (clocktable-rows tree text file maxlevel tstart tend
                         :root root :match match :timestamp (clocktable-flag params :timestamp))
      (list file total
            (loop for entry in rows
                  for headline = (clocktable-entry-headline entry)
                  collect (list (clocktable-entry-level entry)
                                (clocktable-headline (clocktable-entry-title entry) link link-path)
                                (clocktable-entry-minutes entry)
                                (loop for name in properties
                                      for value = (clocktable-property tree headline name inherit)
                                      when value collect (cons name value))
                                (clocktable-entry-tags entry)
                                (clocktable-entry-timestamp entry)))))))

(defparameter *clocktable-languages*
  '(("en" "File" "L" "Timestamp" "Headline" "Time" "ALL" "Total time" "File time" "Clock summary at")
    ("de" "Datei" "E" "Zeitstempel" "Kopfzeile" "Dauer" "GESAMT" "Gesamtdauer" "Dateizeit" "Erstellt am")
    ("es" "Archivo" "N" "Fecha y hora" "Tarea" "Duración" "TODO" "Duración total" "Tiempo archivo" "Generado el")
    ("fr" "Fichier" "N" "Horodatage" "En-tête" "Durée" "TOUT" "Durée totale" "Durée fichier" "Horodatage sommaire à")
    ("nl" "Bestand" "N" "Tijdstip" "Rubriek" "Duur" "ALLES" "Totale duur" "Bestandstijd" "Klok overzicht op")
    ("nn" "Fil" "N" "Tidspunkt" "Overskrift" "Tid" "ALLE" "Total tid" "Filtid" "Tidsoversyn")
    ("pl" "Plik" "P" "Data i godzina" "Nagłówek" "Czas" "WSZYSTKO" "Czas całkowity" "Czas pliku"
     "Poddumowanie zegara na")
    ("pt-BR" "Arquivo" "N" "Data e hora" "Título" "Hora" "TODOS" "Hora total" "Hora do arquivo" "Resumo das horas em")
    ("sk" "Súbor" "L" "Časová značka" "Záhlavie" "Čas" "VŠETKO" "Celkový čas" "Čas súboru" "Časový súhrn pre"))
  "A clock table's words in each language Org has them in (:lang): the file,
level, timestamp, headline and time columns, the row of all files, the total, a
file's time and the caption's first words.")

(defun clocktable-word (params word)
  "WORD, one of a clock table's English words, in the language the :lang of
PARAMS names; WORD itself in a language Org has no words for."
  (let* ((lang (let ((l (getf params :lang))) (if (stringp l) l "en")))
         (row (assoc lang *clocktable-languages* :test #'string-equal))
         (i (position word (rest (first *clocktable-languages*)) :test #'string=)))
    (or (and row i (nth i (rest row))) word)))

(defvar *clocktable-formatters* (make-hash-table :test 'equalp)
  "The formatters a clock table's :formatter may name, by name: each a
function of the tables and the parameters (DEFINE-CLOCKTABLE-FORMATTER).")

(defmacro define-clocktable-formatter (name lambda-list &body body)
  "Define the formatter NAME (a string) a clock table's :formatter names, as
Org's :formatter names a function: LAMBDA-LIST takes the tables, a list of
\(FILE MINUTES ENTRIES), each entry (LEVEL HEADLINE MINUTES PROPERTIES TAGS
TIMESTAMP), and the block's parameters (:multifile among them); BODY returns
the block's whole text, each line ended by a line end. For the init file."
  `(setf (gethash ,name *clocktable-formatters*) (lambda ,lambda-list ,@body)))

(defun clocktable-flag (params key)
  "True when the clock table's PARAMS give KEY a value other than nil."
  (let ((value (getf params key)))
    (and value (not (equalp value "nil")))))

(defun clocktable-maxlevel (params)
  "The deepest level a clock table of PARAMS shows (:maxlevel), 2 by default."
  (let ((m (getf params :maxlevel))) (if (integerp m) m 2)))

(defun clocktable-properties (params)
  "The property names a clock table of PARAMS has columns for (:properties)."
  (let ((value (getf params :properties)))
    (cond ((listp value) (remove-if-not #'stringp value))
          ((and (stringp value) (not (equalp value "nil"))) (list value))
          (t '()))))

(defun clocktable-percent (part whole)
  "PART of WHOLE in hundredths, written with one decimal: the double-precision
value, rounded to the nearest, halves to even."
  (let ((tenths (round (* 10 (rational (* 100 (/ (float part 1d0) (float whole 1d0))))))))
    (format nil "~d.~d" (floor tenths 10) (mod tenths 10))))

(define-record (clocktable-layout (:conc-name clocktable-layout-))
  "The columns of a clock table, as its parameters ask for them."
  (multifile nil :documentation "True when there is a column for the file.")
  (level nil :documentation "True when there is a column for the level.")
  (timestamp nil :documentation "True when there is a column for the timestamp.")
  (tags nil :documentation "True when there is a column for the tags.")
  (properties '() :documentation "The names of the property columns.")
  (percent nil :documentation "True when there is a column for hundredths.")
  (time-columns 1 :documentation "How many columns the times are shared over, one for each level.")
  (emphasize nil :documentation "True when the times and headlines of levels 1 and 2 are marked.")
  (indent nil :documentation "True when the headlines of deeper levels are set in."))

(defun clocktable-layout-for (tables params)
  "The CLOCKTABLE-LAYOUT of a clock table of TABLES (CLOCKTABLE-FILE-TABLE's)
as PARAMS asks for it."
  (let* ((maxlevel (clocktable-maxlevel params))
         (compact (clocktable-flag params :compact)))
    (make-clocktable-layout
     :multifile (getf params :multifile)
     :level (and (not compact) (clocktable-flag params :level))
     :timestamp (clocktable-flag params :timestamp)
     :tags (clocktable-flag params :tags)
     :properties (clocktable-properties params)
     :percent (equal (getf params :formula) "%")
     :emphasize (clocktable-flag params :emphasize)
     :indent (or compact (if (member :indent params) (clocktable-flag params :indent) t))
     :time-columns (if (or compact (< maxlevel 2))
                       1
                       (let ((levels (loop for (nil minutes entries) in tables
                                           when (and (integerp minutes) (/= minutes 0))
                                             append (mapcar #'first entries)))
                             (most (getf params :tcolumns)))
                         (min maxlevel (if (integerp most) most 100) (if levels (reduce #'max levels) 1)))))))

(defun clocktable-before-headline (layout)
  "How many columns come before the headline's in a clock table of LAYOUT."
  (+ (if (clocktable-layout-multifile layout) 1 0) (if (clocktable-layout-level layout) 1 0)
     (if (clocktable-layout-timestamp layout) 1 0) (if (clocktable-layout-tags layout) 1 0)
     (length (clocktable-layout-properties layout))))

(defun clocktable-padded (cells layout minutes-cell &optional percent)
  "The row of CELLS before the headline's column's end, MINUTES-CELL after it,
the other time columns empty, and PERCENT last when LAYOUT has that column."
  (append cells (list minutes-cell) (make-list (1- (clocktable-layout-time-columns layout)) :initial-element "")
          (and (clocktable-layout-percent layout) (list (or percent "")))))

(defun clocktable-header-row (layout params)
  "The header row of a clock table of LAYOUT, its words as PARAMS' :lang says."
  (clocktable-padded
   (append (and (clocktable-layout-multifile layout) (list (clocktable-word params "File")))
           (and (clocktable-layout-level layout) (list (clocktable-word params "L")))
           (and (clocktable-layout-timestamp layout) (list (clocktable-word params "Timestamp")))
           (and (clocktable-layout-tags layout) (list "Tags"))
           (clocktable-layout-properties layout)
           (list (clocktable-word params "Headline")))
   layout (clocktable-word params "Time") (and (clocktable-layout-percent layout) "%")))

(defun clocktable-total-row (layout params total)
  "The row of a clock table of LAYOUT that gives TOTAL minutes, as the first
of its time columns: the label as Org writes it, the word for all files beside
that of the total when nothing separates them."
  (let ((others (- (clocktable-before-headline layout) (if (clocktable-layout-multifile layout) 1 0)))
        (label (clocktable-word params "Total time"))
        (all (clocktable-word params "ALL")))
    (clocktable-padded
     (cond ((not (clocktable-layout-multifile layout))
            (append (make-list others :initial-element "") (list (format nil "*~a*" label))))
           ((zerop others) (list "" (format nil "~a *~a*" all label)))
           (t (append (list "" all) (make-list (1- others) :initial-element "") (list (format nil "*~a*" label)))))
     layout (format nil "*~a*" (clocktable-time total)) (and (clocktable-layout-percent layout)
                                                            (if (plusp total) "100.0" "0.0")))))

(defun clocktable-file-row (layout params file title minutes total)
  "The row of a clock table of LAYOUT for FILE, shown by TITLE, with its MINUTES of TOTAL."
  (clocktable-padded
   (append (list (or title (if file (tuatara.io:native-file-name file) "")))
           (make-list (1- (clocktable-before-headline layout)) :initial-element "")
           (list (format nil "*~a*" (clocktable-word params "File time"))))
   layout (format nil "*~a*" (clocktable-time minutes))
   (and (clocktable-layout-percent layout) (clocktable-percent minutes total))))

(defun clocktable-entry-row (layout entry total cut)
  "The row of a clock table of LAYOUT for ENTRY, (LEVEL HEADLINE MINUTES
PROPERTIES TAGS TIMESTAMP) of CLOCKTABLE-FILE-TABLE; the headline shortened
to CUT columns when that is a number. TOTAL is the minutes all the rows
share."
  (destructuring-bind (level headline minutes props entry-tags stamp) entry
    (let ((time-columns (clocktable-layout-time-columns layout))
          (headline (if cut (clocktable-cut-headline headline cut) headline)))
      (flet ((marked (text)
               (cond ((not (clocktable-layout-emphasize layout)) text)
                     ((= level 1) (format nil "*~a*" text))
                     ((= level 2) (format nil "/~a/" text))
                     (t text))))
        (append (and (clocktable-layout-multifile layout) (list ""))
                (and (clocktable-layout-level layout) (list (format nil "~d" level)))
                (and (clocktable-layout-timestamp layout) (list (or stamp "")))
                (and (clocktable-layout-tags layout) (list (format nil "~{~a~^, ~}" entry-tags)))
                (loop for name in (clocktable-layout-properties layout)
                      collect (or (cdr (assoc name props :test #'string=)) ""))
                (list (format nil "~a~a"
                              (if (and (clocktable-layout-indent layout) (> level 1))
                                  (format nil "\\_~a" (spaces (* 2 (1- level))))
                                  "")
                              (marked headline)))
                (make-list (1- (min time-columns level)) :initial-element "")
                (list (marked (clocktable-time minutes)))
                (make-list (max 0 (- time-columns level)) :initial-element "")
                (and (clocktable-layout-percent layout) (list (clocktable-percent minutes total))))))))

(defun clocktable-cut-headline (headline width)
  "HEADLINE shortened to WIDTH columns with ... at its end; the label of a link
shortened, the link kept."
  (let ((label (and (uiop:string-prefix-p "[[" headline) (uiop:string-suffix-p headline "]]")
                    (let ((stop (org-link-target-stop headline 2)))
                      (and (< (+ stop 3) (length headline)) (string= "][" headline :start2 stop :end2 (+ stop 2))
                           (+ stop 2))))))
    (flet ((shortened (text) (tuatara.display:shorten-string text width :ellipsis "...")))
      (if label
          (format nil "~a~a]]" (subseq headline 0 label) (shortened (subseq headline label (- (length headline) 2))))
          (shortened headline)))))

(defun clocktable-file-rows (layout params file minutes entries total cut narrow)
  "The rows of a clock table of LAYOUT for FILE with its MINUTES and ENTRIES, of
TOTAL minutes in all: its own row when the table has a column for the file,
then a row for each entry, their headlines cut to NARROW columns when CUT."
  (append (when (clocktable-layout-multifile layout)
            (list (clocktable-file-row layout params file
                                       (and (clocktable-flag params :filetitle) (clocktable-file-title file))
                                       minutes total)))
          (when (> (clocktable-maxlevel params) 0)
            (loop for entry in entries
                  collect (clocktable-entry-row layout entry total (and cut narrow))))))

(defun clocktable-rows-for (tables params)
  "The rows of a clock table of TABLES (CLOCKTABLE-FILE-TABLE's, one for each
file) before aligning them, PARAMS its parameters: :RULE for a rule, else the
cells of the row as text. There is a column for the file when :MULTIFILE, a
level column (:level), a timestamp column (:timestamp), a tags column (:tags),
the property columns, :emphasize, :compact, :narrow (40! by default, headlines
cut to 40), :tcolumns, :filetitle, a hundredths column (:formula %). The cells
are data: a bar in a title, a link or a property keeps its column."
  (let* ((layout (clocktable-layout-for tables params))
         (compact (clocktable-flag params :compact))
         (narrow (let ((n (getf params :narrow)))
                   (cond ((member :narrow params) (if (equalp n "nil") (and compact "40!") n))
                         (t "40!"))))
         (total (reduce #'+ tables :key #'second))
         (cut nil))
    ;; a whole number with a link: cut all the same
    (when (and (integerp narrow) (clocktable-flag params :link))
      (setf narrow (format nil "~d!" narrow)))
    (when (and (stringp narrow) (cl-ppcre:scan "^[0-9]+!$" narrow))
      ;; a width of more digits than any line has is none: the standard one
      (setf cut t narrow (or (whole-number narrow :end (1- (length narrow)) :most-digits 9) 40)))
    (loop for row in (append
                      (when (and (integerp narrow) (not cut))
                        ;; the width mark Org puts above the table, over the headline's column
                        (list (append (make-list (clocktable-before-headline layout) :initial-element "")
                                      (list (format nil "<~d>" narrow) ""))))
                      (list (clocktable-header-row layout params) :rule (clocktable-total-row layout params total))
                      (when (plusp total)
                        (loop for (file minutes entries) in tables
                              when (or (plusp minutes) (not (clocktable-flag params :fileskip0)))
                                append (cons :rule (clocktable-file-rows layout params file minutes entries total cut
                                                                         narrow)))))
          collect (if (eq row :rule)
                      row
                      (mapcar (lambda (cell) (string-trim '(#\Space #\Tab) cell)) row)))))

(defun clocktable-file-title (file)
  "The #+TITLE: of the Org file at FILE, as its clock table's :filetitle shows it, or NIL."
  (multiple-value-bind (tree text) (clocktable-file-tree file)
    (declare (ignore tree))
    (and text (org-file-keyword text "TITLE"))))

(defun clocktable-leading-number (text)
  "The number TEXT begins with, read as far as it goes (ORG-CALC-READ-NUMBER,
its exponent held); 0 for none."
  (let ((match (cl-ppcre:scan-to-strings "^[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?" text)))
    (or (and match (handler-case (org-calc-value (org-calc-read-number match)) (org-formula-error () nil))) 0)))

(defun clocktable-sort-key (cell kind)
  "What a clock table's :sort compares CELL by, KIND #\\a (its text without
emphasis marks, case folded), #\\n (the number it begins with) or #\\t (the
universal time of a timestamp in it, else the minutes of a duration, 1d 4:30,
or of the first H:MM in it; 0 for none)."
  (ecase kind
    (#\a (string-downcase (org-plain-text cell)))
    (#\n (clocktable-leading-number cell))
    (#\t (let ((stamp (cl-ppcre:scan-to-strings *org-one-timestamp-scanner* cell)))
           (cond ((and stamp (org-read-ts stamp)) (org-ts-time (org-read-ts stamp)))
                 ((cl-ppcre:scan "^(?:[0-9]+d(?: [0-9]+:[0-9]{2})?|[0-9]+:[0-9]{2})$" cell)
                  (multiple-value-bind (match groups)
                      (cl-ppcre:scan-to-strings "^(?:([0-9]+)d)? ?(?:([0-9]+):([0-9]{2}))?$" cell)
                    (declare (ignore match))
                    (flet ((int (i) (or (whole-number (aref groups i) :most-digits 9) 0)))
                      (+ (* 1440 (int 0)) (* 60 (int 1)) (int 2)))))
                 (t (let ((groups (nth-value 1 (cl-ppcre:scan-to-strings "\\b([0-9]+):([0-9]{2})\\b" cell))))
                      (if groups
                          (+ (* 60 (or (whole-number (aref groups 0) :most-digits 9) 0))
                             (parse-integer (aref groups 1)))
                          0))))))))

(defun clocktable-sorted (rows sort)
  "ROWS of a clock table (CLOCKTABLE-ROWS-FOR) with the rows about the third
row of cells, between the rules around it, sorted as :sort (COLUMN . KIND)
says: by the cell in COLUMN, KIND ?a alphabetically, ?n as numbers, ?t as
times, a capital the other way round, rows alike kept in their order; as they
are without a third row or a sort it knows."
  (let* ((kind (and (consp sort) (characterp (cdr sort)) (char-downcase (cdr sort))))
         (data (loop for row in rows for i from 0 unless (eq row :rule) collect i))
         (third (nth 2 data)))
    (if (not (and kind (member kind '(#\a #\n #\t)) (integerp (car sort)) third))
        rows
        (let* ((from (1+ (or (position :rule rows :end third :from-end t) -1)))
               (to (or (position :rule rows :start third) (length rows)))
               (column (max 1 (car sort)))
               (less (if (char= kind #\a) #'string< #'<))
               (key (lambda (row) (clocktable-sort-key (or (nth (1- column) row) "") kind)))
               (sorted (stable-sort (copy-list (subseq rows from to))
                                    (if (upper-case-p (cdr sort)) (lambda (a b) (funcall less b a)) less)
                                    :key key)))
          (append (subseq rows 0 from) sorted (subseq rows to))))))

(defun clocktable-text (rows params)
  "The clock table ROWS (CLOCKTABLE-ROWS-FOR) as the block shows them: sorted
as PARAMS' :sort says, their formulas (:formula, a #+TBLFM: line; or the old
block's, kept) worked out and written under them, aligned, each column as
wide as its widest cell."
  (let* ((rows (clocktable-sorted rows (getf params :sort)))
         (columns (loop for row in rows unless (eq row :rule) maximize (length row)))
         (rows (loop for row in rows
                     collect (if (eq row :rule) row (append row
                                                            (make-list (- columns (length row)) :initial-element "")))))
         (model (make-org-table-model :indent "" :rows rows :row -1 :field 0 :offset 0 :newline t))
         (formula (getf params :formula))
         ;; a formula of the block's, or the old block's #+TBLFM: line kept, as Org keeps it
         (tblfm (cond ((and (stringp formula) (not (equal formula "%")) (not (equalp formula "nil")))
                       (format nil "#+TBLFM: ~a" formula))
                      ((and (stringp (getf params :content)) (cl-ppcre:scan "\\S" (getf params :content)))
                       (cl-ppcre:scan-to-strings "(?im)^[ \\t]*#\\+tblfm:.*$" (getf params :content))))))
    (when tblfm
      (handler-case (org-apply-formulas
                     model (org-runnable-formulas (org-table-formula-texts (subseq tblfm (1+ (position #\: tblfm))))))
        (org-formula-error (e) (message "The clock table's formulas: ~a" (org-formula-error-text e)))))
    (format nil "~a~@[~a~%~]" (values (org-table-render model)) tblfm)))

(defun org-path-beside-p (path directory &optional agenda)
  "True when the file at PATH (native) stands in DIRECTORY or under it, every
link and .. in either followed (TUATARA.IO:REALLY-WITHIN-P), or is one of AGENDA, the
agenda's files: what a file may have the editor read when it names a file."
  (or (member path agenda :test #'equal)
      (and directory (tuatara.io:really-within-p path directory))))

(defparameter *org-default-archive* "%s_archive::"
  "Where the archived entries of a note with no #+ARCHIVE: are looked for: %s
stands for the file's name.")

(defun org-archive-files-of (path text &optional (agenda (org-agenda-file-paths)))
  "The archive files of the Org file at PATH (native; TEXT its text): the file
its #+ARCHIVE: setting names before the ::, %s standing for the file's name,
NAME_archive beside it without one, and the files its :ARCHIVE: properties name.
Of those, the regular files that exist, standing in the file's directory or under
it or among AGENDA's files, since a file must not have the editor read
elsewhere."
  (let* ((directory (tuatara.io:parent-path path))
         (name (tuatara.io:native-file-name path))
         (locations (cons (or (org-file-keyword text "ARCHIVE") *org-default-archive*)
                          (let ((found '()))
                            (cl-ppcre:do-register-groups (value)
                                ("(?im)^[ \\t]*:ARCHIVE:[ \\t]+(\\S(?:.*\\S)?)[ \\t]*$" text)
                              (push value found))
                            (nreverse found))))
         (files '()))
    (dolist (location locations (nreverse files))
      (let ((separator (search "::" location)))
        (when separator
          (let ((pattern (string-trim '(#\Space #\Tab) (subseq location 0 separator))))
            (when (plusp (length pattern))
              (let ((file (ignoring-errors-reported ("finding the file ~a" pattern)
                            (tuatara.io:native
                             (tuatara.io:expand-path (cl-ppcre:regex-replace-all "%s" pattern
                                                                                 (lambda (&rest r)
                                                                                   (declare (ignore r))
                                                                                   name)
                                                                                 :simple-calls t)
                                                     :directory (or directory (tuatara.io:default-directory)))))))
                (when (and file
                           (not (member file files :test #'equal))
                           (eq :regular (tuatara.io:path-kind file))
                           (org-path-beside-p file directory agenda))
                  (push file files))))))))))

(defun clocktable-scope-files (scope buffer)
  "The files a clock table's SCOPE names, as native paths: the agenda's for
agenda, with their archive files for agenda-with-archives. The buffer's own file
with its archives for file-with-archives (ORG-ARCHIVE-FILES-OF). Of a list, each
name read from the directory of BUFFER's file (the block's own), those that are
agenda files or stand beside that file (in its directory or under it, links
followed). Another is left out and said, since a file must not have the editor
read what it names. :OWN for the scopes within the buffer."
  (cond ((listp scope)
         (let* ((agenda (org-agenda-file-paths))
                (file (tuatara.buffer:buffer-file buffer))
                (directory (and file (tuatara.io:parent-path file))))
           (loop for name in scope
                 when (stringp name)
                   append (let ((path (ignoring-errors-reported ("finding the file ~a" name)
                                        (tuatara.io:native
                                         (tuatara.io:expand-path name
                                                                 :directory (or directory
                                                                                (tuatara.io:default-directory)))))))
                            (cond ((null path) '())
                                  ((org-path-beside-p path directory agenda) (list path))
                                  (t (message "The clock table leaves ~a out: neither an agenda file nor ~
                                              beside this one" name)
                                     '()))))))
        ((string-equal scope "agenda-with-archives")
         (let ((agenda (org-agenda-file-paths)))
           (remove-duplicates (loop for path in agenda
                                    append (cons path (let ((text (nth-value 1 (clocktable-file-tree path))))
                                                        (and text (org-archive-files-of path text agenda)))))
                              :test #'equal :from-end t)))
        ((and (string-equal scope "file-with-archives") (tuatara.buffer:buffer-file buffer))
         (let ((path (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
               (text (nth-value 1 (clocktable-own-tree buffer))))
           (cons path (and text (org-archive-files-of path text)))))
        ((string-equal scope "agenda") (org-agenda-file-paths))
        (t :own)))

(defun clocktable-file-tree (path)
  "The parse of the Org file at PATH as two values, its tree and text, from
its buffer when it is open, else from the disk, read once for a table
\(*CLOCKTABLE-PARSES*); NIL when it cannot be read."
  (memo-values *clocktable-parses* path
               (lambda ()
                 (flet ((parsed (text) (and text (values (org-parse text) text))))
                   (if *dblock-sources*
                       ;; made on a thread of its own: the text its buffer had, parsed here
                       (parsed (dblock-source-text path))
                       (let ((source (dblock-source path)))
                         (if (typep source 'tuatara.buffer:buffer)
                             (let ((parse (org-parse-now source)))
                               (and parse (values (org-parse-tree parse) (org-parse-text parse))))
                             (parsed (and source (org-agenda-source-text path source))))))))))

(defun clocktable-own-tree (buffer)
  "The parse of BUFFER, the one holding the block, as two values, read once for a table (*CLOCKTABLE-PARSES*)."
  (memo-values *clocktable-parses* :own
               (lambda ()
                 (let ((parse (or *dblock-own* (org-parse-now buffer))))
                   (and parse (values (org-parse-tree parse) (org-parse-text parse)))))))

(defun clocktable-week-start (params)
  "The day a clock table's PARAMS begin the week on (:wstart, 1 for Monday to 7 or 0 for
Sunday), as a number from 0 for Sunday to 6 for Saturday; Monday without one."
  (let ((w (getf params :wstart))) (if (integerp w) (mod w 7) 1)))

(defun clocktable-month-start (params)
  "The day a clock table's PARAMS begin the month on (:mstart), 1 to 31; the first without one."
  (let ((m (getf params :mstart))) (if (integerp m) (max 1 (min 31 m)) 1)))

(defun clocktable-block-of (params now)
  "The time the :block of a clock table's PARAMS covers, as CLOCKTABLE-BLOCK
gives it, the week and the month beginning as :wstart and :mstart say."
  (clocktable-block (getf params :block) now
                    :wstart (clocktable-week-start params) :mstart (clocktable-month-start params)))

(defparameter *clocktable-most-steps* 1000
  "The most tables a stepped clock table writes: steps past that are left out,
and said to be; those :stepskip0 leaves out do not count.")

(defun clocktable-param-time (value)
  "The universal time a clock table's :tstart or :tend VALUE names, a
timestamp as written; NIL for none."
  (let ((ts (and (stringp value) (org-read-ts value))))
    (and ts (org-ts-time ts))))

(defun clocktable-scope (params)
  "The :scope of a clock table's PARAMS: a list of files, or a word in small
letters (file without one, subtree, tree, tree2, agenda, agenda-with-archives,
file-with-archives); NIL for one a clock table does not know."
  (let ((scope (getf params :scope)))
    (if (consp scope)
        scope
        (let ((word (string-downcase (princ-to-string (or scope "file")))))
          (cond ((string= word "nil") "file")
                ((cl-ppcre:scan "^(?:(?:file|agenda)(?:-with-archives)?|subtree|tree(?:[1-9]\\d?)?)$" word) word))))))

(defun clocktable-refused-p (params)
  "True, and said, when a clock table cannot be made of PARAMS: its :scope or
its :block is none a clock table knows. Its block is then left as it was."
  (cond ((null (clocktable-scope params))
         (message "The clock table's :scope ~a is not one it knows: file, subtree, tree, tree2, agenda, ~
                  agenda-with-archives, file-with-archives or a list of files" (getf params :scope))
         t)
        ((and (getf params :block) (null (nth-value 2 (clocktable-block-of params (org-now)))))
         (message "The clock table's :block ~a is not one Org knows" (getf params :block))
         t)))

(defun clocktable-scope-root (scope tree)
  "The headline of TREE, the parse of the buffer holding the block, a clock
table of SCOPE covers with all under it: the one the block is under for
subtree, the one of level 1 above it for tree, of level 2 for tree2; NIL, the
whole file, for another scope or where the block is under none."
  (when (and (stringp scope) (cl-ppcre:scan "^(?:sub)?tree" scope))
    (let ((level (cond ((string= scope "subtree") nil)
                       ((string= scope "tree") 1)
                       (t (parse-integer scope :start 4)))))
      (loop for headline = (org-current-headline tree (or *dblock-position*
                                                          (org-parse-point (org-parse-now (current-buffer)))))
              then (org-node-parent headline)
            while (and headline level (> (org-property headline :level) level)
                       (eq (org-node-type (org-node-parent headline)) 'headline))
            finally (return headline)))))

(defun clocktable-sources (params)
  "What a clock table of PARAMS is made from, each (PATH TREE TEXT ROOT): the
parse of each file of its :scope, TREE NIL for one that cannot be read, or that
of the buffer holding the block, PATH then NIL when it has no file, with the
headline ROOT the table is held to (CLOCKTABLE-SCOPE-ROOT). As a second value,
true when they are files the scope names."
  (let* ((scope (clocktable-scope params))
         (buffer (current-buffer))
         (files (memo-values *clocktable-parses* (cons :files scope)
                             (lambda () (clocktable-scope-files scope buffer)))))
    (if (eq files :own)
        (let ((file (tuatara.buffer:buffer-file buffer)))
          (multiple-value-bind (tree text) (clocktable-own-tree buffer)
            (list (list (and file (tuatara.io:native file)) tree text (clocktable-scope-root scope tree)))))
        (values (loop for path in files
                      collect (multiple-value-bind (tree text) (clocktable-file-tree path) (list path tree text nil)))
                t))))

(defun clocktable-clocked-times (sources)
  "The clocks in SOURCES (CLOCKTABLE-SOURCES), each (START . END) in universal
time, the earliest begun first; as a second value, true when there is also a
time given alone, which counts in every step of a stepped table."
  (let ((times '()) (alone nil))
    (loop for (nil tree text root) in sources
          do (labels ((walk (node)
                        (dolist (clock (clocktable-clocks node text))
                          (cond ((atom clock) (setf alone t))
                                ((< (car clock) (cdr clock)) (push clock times))))
                        (dolist (child (org-node-children node))
                          (when (eq (org-node-type child) 'headline) (walk child)))))
               (when tree (walk (or root tree)))))
    (values (sort times #'< :key #'car) alone)))

(defun clocktable-one (params)
  "One clock table of PARAMS, as two values: its text (its caption, or
:header's text instead, then the table) and its minutes."
  (let* ((now (org-now))
         (scope (clocktable-scope params))
         (block (getf params :block)))
    (when (clocktable-refused-p params)
      (return-from clocktable-one (values (or (getf params :content) "") 0)))
    (multiple-value-bind (bstart bend words) (if block (clocktable-block-of params now) (values nil nil nil))
      ;; the block's time when there is one, else the times given
      (let* ((tstart (if block bstart (clocktable-param-time (getf params :tstart))))
             (tend (if block bend (clocktable-param-time (getf params :tend))))
             (files nil)
             (tables (multiple-value-bind (sources files-p) (clocktable-sources params)
                       (setf files files-p)
                       (loop for (path tree text root) in sources
                             collect (if tree
                                         (clocktable-file-table tree text path params tstart tend
                                                                :root root :link-path path)
                                         (list path 0 '())))))
             ;; a file with its archives is one file to the table
             (multifile (and files (not (clocktable-flag params :hidefiles))
                             (not (equal scope "file-with-archives"))))
             (header (getf params :header))
             (caption (if (and (stringp header) (not (equalp header "nil")))
                          header
                          (format nil "#+CAPTION: ~a ~a~@[, for ~a.~]~%" (clocktable-word params "Clock summary at")
                                  (org-timestamp-text now) words)))
             (formatter (let ((name (getf params :formatter)))
                          (and (stringp name) (not (equalp name "nil"))
                               (or (gethash name *clocktable-formatters*)
                                   (progn (message "No clock table formatter is named ~a: ~
                                                  define-clocktable-formatter makes one" name)
                                          nil))))))
        (values (if formatter
                    (funcall formatter tables (list* :multifile multifile params))
                    (concatenate 'string caption
                                 (clocktable-text (clocktable-rows-for tables (list* :multifile multifile params))
                                                  params)))
                (reduce #'+ tables :key #'second))))))

(defun clocktable-step-next (start step wstart mstart)
  "When the clock table step after the one beginning at the universal time START
begins: STEP day, the next day; week, the next day WSTART of the week (Monday
1); semimonth, the 16th or the next month's first; month, the next month's day
MSTART; quarter, three months on; year, the next year's first day."
  (let ((day (time-day start)))
    (multiple-value-bind (y m d) (day-date day)
      (flet ((at (day month year) (day-universal-time (day-number year month day))))
        (cond ((string-equal step "day") (at (1+ d) m y))
              ((string-equal step "week")
               (let ((dow (weekday day)))
                 (at (+ d (if (= dow wstart) 7 (mod (- wstart dow) 7))) m y)))
              ((string-equal step "semimonth") (if (< d 16) (at 16 m y) (at 1 (1+ m) y)))
              ((string-equal step "month") (at mstart (1+ m) y))
              ((string-equal step "quarter") (at mstart (+ 3 m) y))
              (t (at 1 1 (1+ y))))))))

(defun clocktable-steps (params)
  "The clock tables of PARAMS one for each :step (day, week, semimonth, month,
quarter, year) of its :block, or from its :tstart to its :tend: each under a
line saying its step and first day, those with no time left out with :stepskip0
\(an empty line when all are, and after the last one written when those after it
are). The block's old text when it has neither a block nor both times."
  (let* ((step (string-downcase (princ-to-string (getf params :step))))
         (title (cond ((string= step "day") "Daily report: ")
                      ((string= step "week") "Weekly report starting on: ")
                      ((string= step "semimonth") "Semimonthly report starting on: ")
                      ((string= step "month") "Monthly report starting on: ")
                      ((string= step "quarter") "Quarterly report starting on: ")
                      ((string= step "year") "Annual report starting on: ")))
         (wstart (clocktable-week-start params))
         (mstart (clocktable-month-start params))
         (block (getf params :block))
         (skip0 (clocktable-flag params :stepskip0)))
    (multiple-value-bind (bstart bend) (if block (clocktable-block-of params (org-now)) (values nil nil))
      ;; without a start, from the year Org was born, as Org has it
      (let ((start (or (and block bstart)
                       (clocktable-param-time (getf params :tstart))
                       (day-universal-time (day-number 2003 1 1))))
            (end (if block bend (clocktable-param-time (getf params :tend)))))
        (cond ((null title)
               (message "The clock table's :step ~a is not one Org knows: ~
                        day, week, semimonth, month, quarter or year" step)
               (or (getf params :content) ""))
              ((clocktable-refused-p params) (or (getf params :content) ""))
              ((null end)
               (message "A clock table's :step needs a :block, or a :tend")
               (or (getf params :content) ""))
              (t
               (let* ((last-skipped nil)
                      (begun start)
                      (made 0)
                      (written
                        (multiple-value-bind (clocks alone)
                            (if skip0 (clocktable-clocked-times (clocktable-sources params)) (values '() t))
                          (with-output-to-string (out)
                            (loop while (< start end)
                                  do (dblock-progress (/ (- start begun) (- end begun)))
                                     (let ((next (clocktable-step-next start step wstart mstart)))
                                       ;; a step that gets nowhere would go on for ever
                                       (when (<= next start)
                                         (message "The clock table's steps go nowhere from ~a"
                                                  (org-timestamp-text start :clock nil))
                                         (return))
                                       ;; a step no clock falls in is passed over without its table made
                                       (loop while (and clocks (<= (cdr (first clocks)) start)) do (pop clocks))
                                       (setf last-skipped t)
                                       (cond ((or alone (and clocks (< (car (first clocks)) next)))
                                              (when (>= made *clocktable-most-steps*)
                                                (message "The clock table stops at ~d steps" *clocktable-most-steps*)
                                                (return))
                                              (multiple-value-bind (text total)
                                                  (clocktable-one (list* :header "" :step nil :block nil
                                                                         :tstart (org-timestamp-text start)
                                                                         :tend (org-timestamp-text (min end next))
                                                                         params))
                                                (unless (and skip0 (zerop total))
                                                  (setf last-skipped nil)
                                                  (incf made)
                                                  (format out "~%~a~a~%~a" title (org-timestamp-text start :clock nil)
                                                          text))))
                                             ((null clocks) (return)))
                                       (setf start next)))))))
                 (cond ((zerop (length written)) (string #\Newline))
                       (last-skipped (concatenate 'string written (string #\Newline)))
                       (t written)))))))))

(define-dblock-writer "clocktable" (params)
  ;; each file read and parsed once, each headline's clocks read once, for the table and all its steps
  (let ((*clocktable-parses* (make-hash-table :test 'equal))
        (*clocktable-clocks* (make-hash-table :test 'eq)))
    (if (clocktable-flag params :step)
        (clocktable-steps params)
        (values (clocktable-one params)))))
