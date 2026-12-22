;;;; lisp/files/state-journals.lisp --- Files of lines kept in the state directory, each change a line added.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A state journal is a file in the state directory that keeps what a
;;;; package records about a file of yours (outlook's labels of a mailbox,
;;;; rowpaint's colours of a file's lines): every change is a line added at its
;;;; end in one write, holding the file's lock, so that sessions side by side
;;;; lose nothing of each other's. Read from the first line, the lines leave
;;;; what is kept now; once the file holds many more lines than that, it is
;;;; written again with those alone. A line beginning @ tells what the journal
;;;; is for (a file's name, where it was, its size and sum); the latest holds.
;;;; Lines are added in the background, as a job of the buffer they are for,
;;;; and those asked for while a write runs follow it. Every function here
;;;; takes and gives lines without their line end; the journal's own line ends
;;;; are written by these functions alone. A journal is read and written a
;;;; piece at a time, so one of a million lines is never held whole as text.

(in-package #:tuatara.defaults)

(defparameter *state-journal-piece* (* 256 1024)
  "How many octets of a state journal are read, or written, at a time.")

(defun map-state-journal-lines (function path)
  "Call FUNCTION with each line of the state journal at PATH, in the order they
were written, without its line end, empty lines left out, each octet that is
not UTF-8 read as ?. The file is read a piece at a time, so a journal of any
size takes the memory of a piece and the line at hand, never its whole text:
FUNCTION may keep what it needs of each line and let the rest go. True when
there is such a file; NIL, FUNCTION never called, when there is none. Reads
the file, so it is called in the background. Only what the file held when it
was opened is read: lines added meanwhile, by FUNCTION's own work too, are
not. Complexity: O(the journal's size)."
  (let ((opened nil))
    (handler-bind ((tuatara.io:file-system-error
                     (lambda (condition)
                       (when (and (not opened)
                                  (member (tuatara.io:file-system-error-errno condition)
                                          (list sb-posix:enoent sb-posix:enotdir)))
                         (return-from map-state-journal-lines nil)))))
      (tuatara.io:call-with-file
       path
       (lambda (fd name size)
         (setf opened t)
         (let ((piece (make-array *state-journal-piece* :element-type '(unsigned-byte 8)))
               (filled 0) (offset 0))
           (flet ((give (start end)
                    (when (< start end)
                      (funcall function (tuatara.text:lenient-string piece :start start :end end)))))
             (loop
               (when (= filled (length piece))
                 ;; a line longer than a piece: room for it
                 (setf piece (replace (make-array (* 2 (length piece)) :element-type '(unsigned-byte 8)) piece)))
               (let ((got (tuatara.io:read-fd-at fd piece offset :start filled :path name
                                                 :end (min (length piece) (+ filled (- size offset))))))
                 (incf offset got)
                 (let ((end (+ filled got)) (start 0))
                   (loop for newline = (position 10 piece :start filled :end end)
                         while newline
                         do (give start newline)
                            (setf start (1+ newline) filled (1+ newline)))
                   (when (zerop got)
                     (give start end)
                     (return t))
                   (replace piece piece :start2 start :end2 end)
                   (setf filled (- end start))))))))))))

(defun state-journal-lines (path)
  "The lines of the state journal at PATH, in the order they were written,
without their line ends, empty lines left out; NIL when there is no such
file. Every line is held at once, so a journal that may be large is read in
the background, or a line at a time (MAP-STATE-JOURNAL-LINES). Complexity:
O(the journal's size)."
  (let ((lines '()))
    (map-state-journal-lines (lambda (line) (push line lines)) path)
    (nreverse lines)))

(defun state-journal-text (lines)
  "LINES, a journal's lines without their line ends, as the text that writes
them: each followed by a newline."
  (format nil "~{~a~%~}" lines))

(defun write-journal-lines (lines write &key newline-first)
  "Write LINES, a list of lines without their line ends, each of which may
instead be a function giving lines as KEEP-STATE-JOURNAL-LINES takes one, as
the text of a journal: each line followed by a line end, a line end first
with NEWLINE-FIRST. WRITE, a function of octets and how many of them hold
text, is called with a piece of whole lines at a time (*STATE-JOURNAL-PIECE*
octets or so), so that the lines are never held whole as text. Returns how
many lines were written. Complexity: O(the lines written)."
  (let ((out (make-array *state-journal-piece* :element-type '(unsigned-byte 8))) (at 0) (count 0)
        (newline (string #\Newline)))
    (flet ((put (line)
             (setf (values out at) (tuatara.text:put-string-octets line out at))
             (setf (values out at) (tuatara.text:put-string-octets newline out at))
             (incf count)
             (when (>= at *state-journal-piece*)
               (funcall write out at)
               (setf at 0))))
      (when newline-first
        (setf (values out at) (tuatara.text:put-string-octets newline out at)))
      (dolist (line lines)
        (if (functionp line) (funcall line #'put) (put line)))
      (when (plusp at)
        (funcall write out at))
      count)))

(defun state-journal-add (path lines)
  "Add LINES to the end of the journal at PATH, a line end put first when its
last line has none, as one cut short by a crash while it was written leaves
it. LINES is a list of lines without their line ends, each of which may
instead be a function giving lines as KEEP-STATE-JOURNAL-LINES takes one. They
are written a piece of whole lines at a time (WRITE-JOURNAL-LINES), so that
they are never held whole as text, and all or none of them: a write that
fails part way is taken back (TUATARA.IO:CALL-APPENDING-WHOLE). Called holding
the journal's lock. Only the journal's last octet is read. Returns how many
lines were added."
  (let ((newline-first (and (tuatara.io:path-stamp path :failure nil)
                            (tuatara.io:call-with-file
                             path (lambda (fd name size)
                                    (declare (ignore name))
                                    (let ((last (make-array 1 :element-type '(unsigned-byte 8))))
                                      (and (plusp size)
                                           (= 1 (tuatara.io:read-fd-at fd last (1- size) :path path))
                                           (/= 10 (aref last 0)))))))))
    (tuatara.io:call-appending-whole
     path (lambda (fd)
            (write-journal-lines lines (lambda (octets end) (tuatara.io:write-octets fd octets :end end :path path))
                                 :newline-first newline-first)))))

(defun state-journal-items (lines)
  "LINES, a list of lines or a function giving them (KEEP-STATE-JOURNAL-LINES),
as a list STATE-JOURNAL-ADD takes."
  (if (functionp lines) (list lines) lines))

(defun state-journal-append (path lines &key (wait 5))
  "Add LINES, strings without their line ends, to the end of the state journal
at PATH while holding its lock (CALL-WITH-STATE-LOCK), the file made for you
alone when it is not there, each line ended there. LINES may instead be a
function giving them a line at a time, as KEEP-STATE-JOURNAL-LINES takes one.
They are written a piece of whole lines at a time, so many lines are never held
whole as text; no session adds a line between the pieces, and a write that fails
part way is taken back, so that all of LINES or none is there
\(STATE-JOURNAL-ADD). A line end is put first when the journal's last line has
none, as a crash while it was written leaves it. True once written; NIL when the
lock was not had in WAIT seconds. Waits, so it is called in the background.
Complexity: O(the lines added); only the journal's last octet is read."
  (tuatara.io:call-with-state-lock path (lambda () (state-journal-add path (state-journal-items lines)) t)
                                   :wait wait))

(defun state-journal-change (path change &key (wait 5) pieces)
  "Holding the lock of the state journal at PATH, call CHANGE with its lines
\(STATE-JOURNAL-LINES, without their line ends) and add to its end the lines
CHANGE returns, also without their line ends, in one write: how many it added,
or NIL when the lock was not had in WAIT seconds. No session adds a line
between the reading and the writing. With PIECES, CHANGE is called instead
with a function that calls its argument with each line of the journal in turn
\(MAP-STATE-JOURNAL-LINES), and may return a function of GIVE in place of a
list (KEEP-STATE-JOURNAL-LINES): neither the journal nor what is added is
held whole. Waits, so it is called in the background. Complexity: O(the
journal's size) and what CHANGE does."
  (tuatara.io:call-with-state-lock
   path (lambda ()
          (let ((new (funcall change (if pieces
                                         (lambda (function) (map-state-journal-lines function path))
                                         (state-journal-lines path)))))
            (if new (state-journal-add path (state-journal-items new)) 0)))
   :wait wait))

(defun state-journal-meta-p (line)
  "True when LINE of a state journal is an @ line, telling what the journal is for."
  (and (> (length line) 1) (char= (char line 0) #\@) (char= (char line 1) #\Tab)))

(defun state-journal-meta-line (kind fields)
  "The line of a state journal telling what it is for, without its line end: @,
a tab, KIND (a word, such as mailbox or file), and FIELDS (strings or numbers)
apart by tabs, each on one line (ONE-LINE, which leaves no tab). The latest
such line of a journal holds (STATE-JOURNAL-META)."
  (format nil "@~c~a~{~c~a~}" #\Tab kind
          (loop for field in fields collect #\Tab collect (tuatara.text:one-line (princ-to-string field)))))

(defun state-journal-meta (lines kind count)
  "The fields of the latest @ line of KIND among LINES, a state journal's,
that has COUNT fields after its kind (STATE-JOURNAL-META-LINE): a list of
strings; NIL when there is none. Complexity: O(lines)."
  (let ((prefix (format nil "@~c~a~c" #\Tab kind #\Tab)) (found nil))
    (dolist (line lines found)
      (when (uiop:string-prefix-p prefix line)
        (let ((fields (rest (rest (uiop:split-string line :separator '(#\Tab))))))
          (when (= (length fields) count)
            (setf found fields)))))))

(defun state-journal-compact (path live &key (slack 256) (wait 5) pieces)
  "Write the state journal at PATH again with only the lines LIVE, a function
of its lines, says they leave (all without their line ends), after the latest
@ line: when it holds more than twice as many lines as LIVE gives and SLACK
more. Holds the journal's lock, so that no session's line is lost meanwhile;
the file is written beside it and renamed over it (REPLACE-FILE), for you
alone. With PIECES, LIVE is called instead with a function that calls its
argument with each line of the journal in turn (MAP-STATE-JOURNAL-LINES), and
returns two values: the lines left, a list or a function of GIVE
\(KEEP-STATE-JOURNAL-LINES), and how many they are; the journal is read and
written a piece at a time, never held whole. True when it was written again;
NIL when it was not, or the lock was not had in WAIT seconds. Complexity:
O(the journal's size)."
  (tuatara.io:call-with-state-lock
   path
   (lambda ()
     (let ((count 0) (meta nil))
       (flet ((seen (line)
                (incf count)
                (when (state-journal-meta-p line) (setf meta line))))
         (multiple-value-bind (kept kept-count)
             (if pieces
                 (let ((mapped nil))
                   (multiple-value-prog1
                       (funcall live (lambda (function)
                                       (map-state-journal-lines (if mapped
                                                                    function
                                                                    (lambda (line) (seen line) (funcall function line)))
                                                                path)
                                       (setf mapped t)))
                     (unless mapped (map-state-journal-lines #'seen path))))
                 (let* ((lines (state-journal-lines path)) (kept (funcall live lines)))
                   (mapc #'seen lines)
                   (values kept (length kept))))
           (when (> count (+ (* 2 kept-count) slack))
             (tuatara.io:replace-file path
                                      (lambda (fd)
                                        (write-journal-lines
                                         (append (and meta (list meta)) (state-journal-items kept))
                                         (lambda (octets end) (tuatara.io:write-octets fd octets :end end :path path))))
                                      :private t)
             t)))))
   :wait wait))

;;; Lines added in the background, and a journal forgotten

(define-record (state-journal-job (:include tuatara.runtime:job)
                                  (:constructor make-state-journal-job (buffer path lines))
                                  (:copier nil))
  "Lines being added to a state journal in the background, a job of BUFFER;
with no LINES, the journal being deleted (FORGET-STATE-JOURNAL)."
  (path nil :documentation "The state journal STATE-JOURNAL-JOB adds its lines to, or deletes, a native name.")
  (lines nil :documentation "The lines STATE-JOURNAL-JOB adds to the end of its journal, or NIL when it deletes it.")
  (base nil :documentation "The function that gave the base lines put first in STATE-JOURNAL-JOB's lines, or NIL.")
  (gone nil :documentation "True once STATE-JOURNAL-JOB has deleted its journal.")
  (told nil :documentation "The function told whether STATE-JOURNAL-JOB deleted its journal, or NIL."))

(tuatara.runtime:define-job-words state-journal-job
  :at-exit :quiet
  :doing (if (state-journal-job-lines job) "Keeping" "Forgetting")
  :description (format nil "~:[Deleting~;Keeping changes in~] ~a" (state-journal-job-lines job)
                       (tuatara.io:native-file-name (state-journal-job-path job)))
  :verb (if (state-journal-job-lines job) "keep the changes" "forget them")
  :left-words "not done")

(defmethod tuatara.runtime:job-reads-text-p ((job state-journal-job))
  "False: it writes the lines it was given, never reading its buffer's text, so
killing the buffer does not wait for it."
  nil)

(defvar *state-journal-lock-wait* 5
  "How many seconds a write of KEEP-STATE-JOURNAL-LINES, or the deleting of
FORGET-STATE-JOURNAL, waits for its journal's lock, held by another session,
before it fails.")

(define-record (state-journal-writes (:constructor make-state-journal-writes ()) (:copier nil))
  "What this session keeps of the writes to one state journal, touched on the
editor's thread alone."
  (job nil :documentation "The job that writes the journal's lines or deletes it now, or last did, or NIL.")
  (pending '() :documentation "The lines waiting for the job under way to end.")
  (begun 0 :documentation "How many jobs writing the journal, or deleting it, have begun this session.")
  (buffer nil :documentation "The buffer the next write is a job of.")
  (meta nil :documentation "The function giving the @ line put after each write's lines, or NIL.")
  (base nil :documentation "The function giving the lines put first in each write until one carrying them is
written, or NIL.")
  (on-failure nil :documentation "The function told why a write failed, or NIL."))

(defvar *state-journal-writes* (make-hash-table :test 'equal)
  "The writes to each state journal KEEP-STATE-JOURNAL-LINES or
FORGET-STATE-JOURNAL was asked for this session, by the journal's native name
\(STATE-JOURNAL-WRITES). Touched on the editor's thread alone.")

(defun state-journal-writes (path)
  "What this session keeps of the writes to the state journal at PATH, made
the first time. Called on the editor's thread."
  (let ((path (tuatara.io:native path)))
    (or (gethash path *state-journal-writes*)
        (setf (gethash path *state-journal-writes*) (make-state-journal-writes)))))

(defun state-journal-busy-p (writes)
  "True while the job of WRITES, a STATE-JOURNAL-WRITES, runs."
  (let ((job (state-journal-writes-job writes)))
    (and job (tuatara.runtime:job-running-p job))))

(defun state-journal-write-next (path)
  "Start writing the lines waiting for the state journal at PATH, a native
name, when no job of it runs. Called on the editor's thread."
  (let ((writes (state-journal-writes path)))
    (when (and (state-journal-writes-pending writes) (not (state-journal-busy-p writes)))
      (let* ((meta (state-journal-writes-meta writes))
             (line (and meta (funcall meta)))
             (base (state-journal-writes-base writes))
             (lines (append (and base (state-journal-items (funcall base)))
                            (shiftf (state-journal-writes-pending writes) '())
                            (and line (list line))))
             (job (make-state-journal-job (state-journal-writes-buffer writes) path lines))
             (wait *state-journal-lock-wait*))
        (incf (state-journal-writes-begun writes))
        (setf (state-journal-job-base job) base
              (state-journal-writes-job writes)
              (tuatara.runtime:start-job-thread
               job
               (lambda (job)
                 (unless (state-journal-append (state-journal-job-path job) (state-journal-job-lines job) :wait wait)
                   (error "~a is held by another session" (state-journal-job-path job))))
               :name "tuatara state journal"))))))

(defun keep-state-journal-lines (path lines &key buffer meta on-failure base)
  "Have LINES, strings without their line ends, added to the end of the state
journal at PATH in the background (STATE-JOURNAL-APPEND), as a job of BUFFER,
whose P sign the mode line lights meanwhile. LINES may instead be a function of
one argument, GIVE, called on the job's thread, which calls GIVE with each line
in turn: the lines are then made as they are written, a piece at a time, never
all held at once, so that a change of a million lines takes the memory of a
piece. Such a function reads only what does not change meanwhile, or what it was
given. Lines asked for while a write to the same journal runs, or while it is
being forgotten, wait and are written, in order, when that ends. META, a
function of no arguments called on the editor's thread as each write begins,
gives an @ line (STATE-JOURNAL-META-LINE) put after its lines, or NIL.
ON-FAILURE, a function of the words saying why, is called on the editor's thread
when a write fails, its lock not had in a few seconds; the lines of a failed
write are not tried again. The latest BUFFER, META and ON-FAILURE given hold for
every line waiting.

BASE, a function of no arguments called on the editor's thread as each write
begins, gives lines put before that write's own, a list or a function giving
them as LINES may be: what the journal is to hold
before its first change, such as lines read from a file copied out beside the
file it is about (STATE-JOURNAL-OR-BESIDE). They are put first in every write
until one carrying them is written, a failed write's and those begun before
its failure is known included, so none is written without them; the journal
being forgotten drops them. A later call without BASE leaves the one given.
Called on the editor's thread alone; returns at once. Complexity: O(LINES),
and what BASE gives at each write while it holds."
  (let* ((path (tuatara.io:native path))
         (writes (state-journal-writes path)))
    (setf (state-journal-writes-pending writes) (append (state-journal-writes-pending writes)
                                                        (state-journal-items lines))
          (state-journal-writes-buffer writes) buffer
          (state-journal-writes-meta writes) meta
          (state-journal-writes-on-failure writes) on-failure)
    (when base
      (setf (state-journal-writes-base writes) base))
    (state-journal-write-next path)))

(defun state-journal-settled (path)
  "NIL while lines KEEP-STATE-JOURNAL-LINES was given for the state journal at
PATH wait to be written or are being written, or the journal is being
forgotten; else how many of this session's jobs writing it have begun, all
of them ended by then, a whole number. Two equal numbers mean nothing of this
session's was written to it between them. Called on the editor's thread alone.
Complexity: O(1)."
  (let ((writes (gethash (tuatara.io:native path) *state-journal-writes*)))
    (cond ((null writes) 0)
          ((or (state-journal-writes-pending writes) (state-journal-busy-p writes)) nil)
          (t (state-journal-writes-begun writes)))))

(defun forget-state-journal (path buffer function)
  "Delete the state journal at PATH: drop the lines KEEP-STATE-JOURNAL-LINES
was given for it that wait, and its BASE, then, as a job of BUFFER in the
background, wait for the write under way, if any, to end (a few seconds at
most) and delete the journal holding its lock, which stays for the sessions
that may wait for it. FUNCTION is called on the editor's thread with true
once the journal is gone, NIL when it could not be deleted (its lock held by
another session); a second call while the first deletes waits for it, and
each FUNCTION is told how its own call went. Lines asked for meanwhile are
written once it is gone, into a new journal. Called on the editor's thread
alone; returns at once."
  (let* ((path (tuatara.io:native path))
         (writes (state-journal-writes path))
         (writer (state-journal-writes-job writes))
         (wait *state-journal-lock-wait*))
    (incf (state-journal-writes-begun writes))
    (setf (state-journal-writes-pending writes) '()
          (state-journal-writes-base writes) nil
          (state-journal-writes-job writes)
          (tuatara.runtime:start-job-thread
           (let ((job (make-state-journal-job buffer path nil)))
             (setf (state-journal-job-told job) function)
             job)
           (lambda (job)
             (when (and writer (tuatara.runtime:job-thread writer))
               (ignore-errors (sb-thread:join-thread (tuatara.runtime:job-thread writer) :default nil :timeout wait)))
             (setf (state-journal-job-gone job)
                   (tuatara.io:call-with-state-lock path (lambda () (tuatara.io:remove-file-if-there path) t)
                                                    :wait wait)))
           :name "tuatara state journal"))))

(defmethod tuatara.runtime:job-take-in ((job state-journal-job))
  "Say how JOB, a write to a state journal or its deleting, went, to the
function waiting to be told: ON-FAILURE when lines were not kept, the function
FORGET-STATE-JOURNAL was given once the journal is gone or not. A write that
carried the base lines and was kept drops them. Then write the lines asked for
meanwhile."
  (let ((writes (state-journal-writes (state-journal-job-path job))))
    (if (state-journal-job-lines job)
        (if (eq (tuatara.runtime:job-status job) :done)
            (let ((base (state-journal-job-base job)))
              (when (and base (eq base (state-journal-writes-base writes)))
                (setf (state-journal-writes-base writes) nil)))
            (let ((on-failure (state-journal-writes-on-failure writes)))
              (when on-failure
                (funcall on-failure (tuatara.runtime:job-ending-words job)))))
        (let ((told (state-journal-job-told job)))
          (when told
            (funcall told (and (eq (tuatara.runtime:job-status job) :done) (state-journal-job-gone job))))))
    (state-journal-write-next (state-journal-job-path job))))

;;; A journal's lines copied out to a file of their own, and read back

(defun copied-out-text (heading fields lines)
  "The text of a file of a journal's lines copied out: HEADING (a line such as
\"# tuatara-rowpaint 1\"), a line \"# KEY VALUE\" for each (KEY . VALUE) of
FIELDS, the value on one line (ONE-LINE), then LINES, without their line ends,
each ended. Read back by READ-COPIED-OUT-FILE. Complexity: O(the text made)."
  (format nil "~a~%~:{# ~a ~a~%~}~a" heading
          (loop for (key . value) in fields collect (list key (tuatara.text:one-line (princ-to-string value))))
          (state-journal-text lines)))

(defun copied-out-heading-version (heading line)
  "Whether LINE is the first line of a file COPIED-OUT-TEXT wrote with HEADING:
the version LINE says, a whole number, when HEADING ends in one (\"#
tuatara-rowpaint 1\") and LINE is HEADING with that number or any other, an
earlier or a later version of the format; T when LINE is HEADING, which ends
in none; else NIL. Complexity: O(LINE)."
  (let* ((space (position #\Space heading :from-end t))
         (own (and space (whole-number heading :start (1+ space) :digits-only t))))
    (cond ((null own) (string= heading line))
          ((string= heading line :end1 (1+ space) :end2 (min (length line) (1+ space)))
           (let ((said (whole-number line :start (1+ space) :digits-only t :most-digits 6)))
             (and said (plusp said) said))))))

(defun read-copied-out-file (path heading &key (most-octets (* 4 1024 1024)) (most-lines 200000))
  "What the file at PATH, written by COPIED-OUT-TEXT with HEADING, holds, read
as data and nothing else, as three values: its fields, a list of (KEY . VALUE)
strings; its other lines, without their line ends, a carriage return before
one taken away too, empty ones left out, an octet that is not UTF-8 read as
its raw byte's character; and the version its first line says, when HEADING
ends in a version number (COPIED-OUT-HEADING-VERSION). A file of another
version of the format is read too, so that a release reads what an earlier or
a later one wrote. NIL, with the words saying why, when it is not there, is a
symbolic link (never followed) or no regular file, holds more than
MOST-OCTETS octets or MOST-LINES lines, cannot be read, or does not begin
with HEADING. PATH may name a file on another machine, /ssh:HOST:/path,
brought here through SFTP into a private copy, taken away after. Reads the
file, so it is called in the background. Complexity: O(the file's size)."
  (when (remote-name-p path)
    (return-from read-copied-out-file
      (read-remote-copied-out-file path most-octets
                                   (lambda (copy)
                                     (read-copied-out-file copy heading :most-octets most-octets
                                                                        :most-lines most-lines)))))
  (let ((name (tuatara.io:native-file-name path))
        (stamp (ignore-errors (tuatara.io:path-stamp path :follow nil))))
    (flet ((refuse-with (control &rest arguments)
             (return-from read-copied-out-file (values nil (apply #'format nil control name arguments)))))
      (cond ((null stamp) (refuse-with "~a is not there"))
            ((eq (tuatara.io:stamp-kind stamp) :symlink) (refuse-with "~a is a symbolic link: not read"))
            ((not (eq (tuatara.io:stamp-kind stamp) :regular)) (refuse-with "~a is not a regular file: not read"))
            ((> (tuatara.io:stamp-size stamp) most-octets)
             (refuse-with "~a holds more than ~a: not read" (tuatara.text:octets-words most-octets))))
      (let ((text (handler-case (tuatara.text:octets-string (tuatara.io:file-octets path :limit most-octets
                                                                                         :follow nil))
                    (tuatara.io:file-system-error (e)
                      (refuse-with "~a cannot be read: ~a" (tuatara.runtime:failure-words e))))))
        (when (> (count #\Newline text) most-lines)
          (refuse-with "~a holds more than ~:d lines: not read" most-lines))
        (let* ((lines (loop for line in (uiop:split-string text :separator (string #\Newline))
                            for trimmed = (string-right-trim '(#\Return) line)
                            unless (zerop (length trimmed)) collect trimmed))
               (version (and lines (copied-out-heading-version heading (first lines)))))
          (unless version (refuse-with "~a is not a file of ~a" (subseq heading 2)))
          (let ((fields '()) (body '()))
            (dolist (line (rest lines))
              (if (uiop:string-prefix-p "# " line)
                  (let ((space (position #\Space line :start 2)))
                    (when space (push (cons (subseq line 2 space) (subseq line (1+ space))) fields)))
                  (push line body)))
            (values (nreverse fields) (nreverse body) (and (integerp version) version))))))))

(defun copy-out-later (buffer path contents &key type then pieces)
  "Write what CONTENTS, a function of no arguments run in the background, gives
\(a string or octets) into a new file PATH names, as a job of BUFFER; with
PIECES, CONTENTS is a function of one argument, PUT, that it calls with each
piece in turn (a string or octets), each written as it comes, so that a large
file is never held whole. The file is made under its name, .TYPE put after it
when TYPE is given and it lacks it, or with (2) and so on where that is taken
\(CALL-WITH-FREE-FILE), never over a file; a write that fails or is stopped part
way leaves no file. Refused, nothing written, in a place nothing may be written
in (NEW-FILE-TARGET): a directory set as evidence (*EVIDENCE-DIRECTORIES*),
judged by where it really is, every link followed. THEN, a function of the words
saying what was done, is called on the editor's thread; without THEN they are
said in the echo area. Called on the editor's thread; returns at once.
Complexity: O(1) on the calling thread, the rest in the background."
  (work-later buffer "writing a file" (lambda () (copy-out path contents :type type :pieces pieces))
              (or then (lambda (words) (message "~a" words)))))

(defun copy-out (path contents &key type pieces)
  "Write what CONTENTS, a function of no arguments, gives (a string or octets)
into a new file PATH names, as COPY-OUT-LATER says (with PIECES, CONTENTS
gives it a piece at a time), and return the words
saying what was done, and the name of the file written, or NIL when none was.
PATH may name a file on another machine, /ssh:HOST:/path: the file is then
made there through SFTP, readable by you alone (REMOTE-WRITE-FREE-FILE), and
refused in a directory there that is evidence, as written or where it really
is (REMOTE-DIRECTORY-EVIDENCE-WORDS), its pieces gathered first in a
scratch file here with no name. Called in the background. Complexity:
O(what CONTENTS gives); memory O(a piece) with PIECES."
  (labels ((octets (made)
             (if (stringp made) (tuatara.text:string-octets made) made))
           (write-into (fd path)
             ;; what CONTENTS gives, into FD; how many octets
             (let ((size 0))
               (flet ((put (made)
                        (let ((octets (octets made)))
                          (tuatara.io:write-octets fd octets :path path)
                          (incf size (length octets)))))
                 (if pieces (funcall contents #'put) (put (funcall contents))))
               size))
           (written (name) (values (format nil "Written to ~a" name) name)))
    (if (remote-name-p path)
        (multiple-value-bind (host there) (remote-name-parts path)
          (multiple-value-bind (directory name) (remote-path-directory-and-name there)
            (let ((name (tuatara.io:name-with-type name type)))
              (if (zerop (length name))
                  "No file named: nothing written"
                  (let ((refusal (remote-directory-evidence-words host directory)))
                    (if refusal
                        (format nil "~a: nothing written" refusal)
                        (let ((fd (tuatara.io:open-scratch-file (tuatara.io:scratch-directory nil))))
                          (unwind-protect
                               (let ((size (write-into fd "a scratch file")))
                                 (sb-posix:lseek fd 0 sb-posix:seek-set)
                                 (written (remote-name host (remote-write-free-file
                                                             host (concatenate 'string directory name) fd size))))
                            (sb-posix:close fd)))))))))
        (multiple-value-bind (directory name) (tuatara.io:new-file-target path "written" :type type)
          (if (null directory)
              name
              (written (tuatara.io:call-with-free-file directory name
                                                       (lambda (fd written)
                                                         (write-into fd written)
                                                         written))))))))

(defun state-journal-or-beside (journal beside heading sum &key (most-octets (* 4 1024 1024)) (most-lines 200000))
  "The lines kept about a file of yours: those of the state journal at JOURNAL
when it has any; else those of the file copied out at BESIDE (written by
COPIED-OUT-TEXT with HEADING) that lies beside it, read as data
\(READ-COPIED-OUT-FILE, within MOST-OCTETS and MOST-LINES), when its sha256
field is SUM, the file's own. Four values: the lines, without their line
ends; where they came from, :STATE, :BESIDE or NIL for none; words saying why
a file beside it was passed over, or NIL (nothing said when there is none);
and the fields of the file beside it, when it was read. Reads files, so it is
called in the background. Complexity: O(the lines read)."
  (let ((lines (state-journal-lines journal)))
    (if lines
        (values lines :state nil nil)
        (if (null (ignore-errors (tuatara.io:path-stamp beside :follow nil)))
            (values nil nil nil nil)
            (multiple-value-bind (fields body)
                (read-copied-out-file beside heading :most-octets most-octets :most-lines most-lines)
              (let ((name (tuatara.io:native-file-name beside)))
                (cond ((stringp body) (values nil nil body nil))
                      ((not (equal (cdr (assoc "sha256" fields :test #'string=)) sum))
                       (values nil nil (format nil "~a is for another version of the file: not used" name) fields))
                      (t (values body :beside nil fields)))))))))
