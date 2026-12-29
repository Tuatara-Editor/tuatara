;;;; lisp/editing/state.lisp --- The lists kept between sessions: recent files, places, paths chosen.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each list is a file of lines in the state directory, shared by the
;;;; sessions side by side. A change made here is kept in memory at once, so
;;;; that the list shown next has it, and written by one thread in the
;;;; background: the file read again under its lock, the changes made since
;;;; put first, and written back whole, so that no session loses another's
;;;; entries and a slow disk never holds the editor up. The list in memory is
;;;; read again from the file once another session has changed it.
;;;;
;;;; A file begins with a line naming the list and the version of its
;;;; format (# tuatara bookmarks 1; a file without one is version 1). A later
;;;; release may add fields at the end of a line, after every field of today
;;;; written even when empty, or lines of a new kind. An earlier release reads
;;;; the fields it knows; it writes back as they were the entries it does not
;;;; change, the lines it cannot read (as many again as the list keeps, all of
;;;; a list you make) and the comment lines of a later release's file. An
;;;; entry it changes is written as it writes one, without the later fields,
;;;; and a line it cannot read goes when an entry of the same name or path is
;;;; put, replaced or taken out. In a list of what you trusted, a line of a
;;;; later version with fields this release does not know is not read: what
;;;; it would not understand is never taken as trust.

(in-package #:tuatara.defaults)

(defparameter *path-escapes* '((#\\ . #\\) (#\n . #\Newline) (#\r . #\Return) (#\t . #\Tab))
  "The escapes of a path in a list kept between sessions, an alist of the letter
after a backslash to the character it stands for (ESCAPE-PATH, UNESCAPE-PATH).")

(defun escape-path (path)
  "PATH as a line of a list kept between sessions writes it: a backslash, a
newline, a carriage return and a tab in it written \\\\, \\n, \\r and \\t,
so that a list may part its fields by tabs."
  (with-output-to-string (out)
    (loop for c across path
          do (let ((escape (rassoc c *path-escapes*)))
               (cond (escape (write-char #\\ out) (write-char (car escape) out))
                     (t (write-char c out)))))))

(defun unescape-path (text)
  "The path a line of a list kept between sessions writes as TEXT
\(ESCAPE-PATH): \\\\, \\n, \\r and \\t back to a backslash, a newline, a carriage
return and a tab, any other backslash kept as it is (UNESCAPE-WITH)."
  (unescape-with text *path-escapes*))

(defun state-line-fields (line)
  "The fields of LINE, a line of a list kept between sessions, a tab ending
each: a list of strings. A later release may add fields at the end, which a
list reading the first ones passes over."
  (uiop:split-string line :separator '(#\Tab)))

(defun state-fields-line (fields)
  "The line of a list kept between sessions holding FIELDS, strings written as
they are, parted by tabs, as STATE-LINE-FIELDS reads them back."
  (joined-text fields (string #\Tab)))

(defun state-line-path (line &optional (start 0))
  "The path LINE, a line of a list kept between sessions, writes from START to
its end or to a tab (ESCAPE-PATH writes none in a path), after which a later
release may add fields; an empty string when there is none."
  (unescape-path (subseq line start (position #\Tab line :start start))))

(defun digits-word-p (word)
  "True when WORD is one to twenty figures 0 to 9, as many as a place, size or
time in nanoseconds a list writes may take."
  (and (whole-number word :digits-only t :most-digits 20) t))

(defun field-line-key (fields index &optional (first-ok (constantly t)))
  "A LINE-KEY for a list whose lines part their fields by tabs: what field
INDEX of a line of at least FIELDS fields, its first passing FIRST-OK, writes
\(UNESCAPE-PATH); NIL for any other line."
  (lambda (line)
    (let ((parts (state-line-fields line)))
      (and (>= (length parts) fields) (funcall first-ok (first parts))
           (unescape-path (nth index parts))))))

(defun spaced-line-key (spaces first-ok)
  "A LINE-KEY for a list whose lines are SPACES words and a space each, the
first passing FIRST-OK, then a path: that path (STATE-LINE-PATH); NIL for any
other line."
  (lambda (line)
    (let ((start 0))
      (and (loop repeat spaces
                 always (let ((space (position #\Space line :start start)))
                          (and space (setf start (1+ space)))))
           (funcall first-ok (subseq line 0 (position #\Space line)))
           (state-line-path line start)))))

(defun parse-absolute-path-line (line)
  "The path LINE, a line of a list of paths kept between sessions, writes
\(STATE-LINE-PATH), or NIL for a line that writes none: a path begins with /."
  (let ((path (state-line-path line)))
    (and (plusp (length path)) (char= #\/ (char path 0)) path)))

(define-record (state-list (:constructor make-state-list (name parse print limit-variable
                                                         &key header (path-of #'identity) key (version 1)
                                                           (class :remembered) (fields 1) trust line-key formerly))
                          (:copier nil))
  "A list kept between sessions in a file of the state directory. NAME is the
file's name there. PARSE is a function making an entry of a line (NIL for a
line to pass over). PRINT is one making the line of an entry. LIMIT-VARIABLE
is the variable saying how many entries are kept. HEADER is lines written
first, or NIL. PATH-OF is a function giving the path an entry is about. KEY is
one giving what makes two entries one (PATH-OF when NIL). VERSION is the
version of the format its lines are written in, said in the file's first line.
CLASS is :KEPT for a list you make yourself, whose loss would lose work, or
:REMEMBERED for one of what you did, kept for convenience. FIELDS is how many
fields parted by tabs a line of today's format has at most. TRUST is true for
a list of what you trusted, whose lines of a later version with more fields
are not read. LINE-KEY is a function giving the name or path a line is about,
read or not, to match PATH-OF, or NIL for a line not of the shape of its
entries (FIELD-LINE-KEY, SPACED-LINE-KEY; the first field, STATE-LINE-PATH,
when NIL). FORMERLY is the name its file had in the state directory before, or
NIL; a file of that name is moved over to NAME when there is none of NAME
\(MOVE-FORMER-STATE-FILE). What is known of it: FILE is the native name of the
file read last, its STAMP then and the entries it had then, DISK. PENDING is
the changes made and not yet taken to be written, and WRITING is those being
written, the latest first, each (FILE . CHANGE). SHOWN is the entries as
STATE-LIST-ENTRIES gave them last. NOTED and TRIED are how many changes were
made, and how many there were when the writer last took them. LOCK is held
while these change. FAILING is the file last said could not be read or
written, until it is written. KNOWN-PATH is the native name of its file as
last worked out, and PLACE is the setting of the state directory it was worked
out for. CHANGES is how many times the entries may have changed, and LOOKED is
when the file was last looked at for another session's change
\(STATE-LIST-GENERATION)."
  (name nil :documentation "The name of a STATE-LIST's file in the state directory.")
  (parse nil :documentation "The function making an entry of a line of LIST, NIL for a line to pass over.")
  (print nil :documentation "The function making the line of an entry of LIST.")
  (limit-variable nil :documentation "The variable saying how many entries of LIST are kept.")
  (header nil :documentation "The lines written first in the file of LIST, or NIL.")
  (path-of nil :documentation "The function giving the path an entry of LIST is about.")
  (key nil :documentation "The function giving what makes two entries of LIST one, PATH-OF when NIL.")
  (version nil
           :documentation "The version of the format the lines of LIST are written in, said in the file's first line.")
  (class nil
         :documentation ":KEPT for a list of LIST you make yourself, whose loss would lose work, or :REMEMBERED for
one of what you did.")
  (fields nil :documentation "How many fields parted by tabs a line of today's format of LIST has at most.")
  (trust nil
         :documentation "True when LIST is of what you trusted, whose lines of a later version with more fields are
not read.")
  (line-key nil
            :documentation "The function giving the name or path a line of LIST is about, read or not; NIL for a line
not of the shape of its entries.")
  (formerly nil :documentation "The name the file of LIST had in the state directory before, or NIL.")
  (failing nil
           :documentation "The native name of the file last said could not be read or written for LIST, NIL when
none is, or after it is written.")
  (known-path nil :documentation "The native name of the file of LIST as last worked out, NIL when not yet.")
  (place nil :documentation "The setting of the state directory that the KNOWN-PATH of LIST was worked out for.")
  (changes 0 :documentation "How many times the entries of LIST may have changed.")
  (looked nil :documentation "When the file of LIST was last looked at for another session's change.")
  (file nil :documentation "The native name of the file of LIST read last.")
  (stamp nil :documentation "The stamp of the file of LIST when it was read last.")
  (disk '() :documentation "The entries the file of LIST had when it was read last.")
  (pending '()
           :documentation "The changes to LIST made and not yet taken to be written, latest first, each (FILE .
CHANGE).")
  (writing '() :documentation "The changes to LIST being written, latest first, each (FILE . CHANGE).")
  (shown nil
         :documentation "The entries of LIST as STATE-LIST-ENTRIES gave them last, NIL when it has to work them out
again.")
  (noted 0 :documentation "How many changes to LIST were made.")
  (tried 0 :documentation "How many changes to LIST there were when the writer last took them.")
  (lock (sb-thread:make-mutex :name "state list")
        :documentation "The mutex held while the changes to LIST are made or taken."))

(setf (documentation 'make-state-list 'function)
      "Return a STATE-LIST: a list kept between sessions in the state directory.")

(defvar *state-lists* '()
  "Every list kept between sessions (DEFINE-STATE-LIST), for the writer to look through.")

(defmacro define-state-list (variable name &rest arguments)
  "Define VARIABLE as a list kept between sessions in the file NAME of the state
directory, made by MAKE-STATE-LIST with ARGUMENTS (PARSE PRINT LIMIT and the
keys: :HEADER, :PATH-OF, :KEY, :VERSION, :CLASS, :FIELDS, :TRUST, :LINE-KEY and
:FORMERLY), and known to the writer (*STATE-LISTS*). Its file begins with the
line # tuatara NAME VERSION; lines beginning with # are comments, never given to
PARSE."
  `(progn
     (defvar ,variable (make-state-list ,name ,@arguments)
       ,(format nil "The list kept between sessions in ~a, in the state directory (STATE-LIST): ~
                     ~:[what you did, kept for convenience~;made by you, kept by every later release~]."
                name (eq (getf (nthcdr 3 arguments) :class) :kept)))
     (setf *state-lists* (cons ,variable (remove ,name *state-lists* :key #'state-list-name :test #'string=)))
     ',variable))

(defun state-list-path (list &key known)
  "The native name of LIST's file: NAME in the state directory, made if
needed. With KNOWN, the name worked out last is given again while
*STATE-DIRECTORY* is the same and the environment has not changed
\(FORGET-STATE-PATHS), nothing looked at on the disk and nothing made: for
reading LIST, which an edit may ask for each key. Never while the state
directory set is kept in memory for want of its drive (CHOSEN-DIRECTORY):
it is looked for each time, to be used once there. Nor before the init file has
been read, when a file of a name it had before cannot be renamed yet."
  (let ((place tuatara-user:*state-directory*)
        (keep (and known (not tuatara.io:*own-directories-held-back*)
                   (not (tuatara.io:directory-in-memory-p 'tuatara-user:*state-directory*)))))
    (if (and keep (state-list-known-path list) (eq place (state-list-place list)))
        (state-list-known-path list)
        (let* ((directory (tuatara.io:state-directory))
               (path (tuatara.io:native (merge-pathnames (state-list-name list) directory))))
          (when (and (state-list-formerly list) (not tuatara.io:*own-directories-held-back*))
            (move-former-state-file list path directory))
          (when keep
            (setf (state-list-place list) place
                  (state-list-known-path list) path))
          path))))

(defun move-former-state-file (list path directory)
  "Give the file of LIST in the state directory DIRECTORY under the name it
had before (STATE-LIST-FORMERLY) the name PATH, its file now, when there is
none at PATH: what an earlier release kept is read from then on, and written
back in today's format."
  (let ((old (tuatara.io:native (merge-pathnames (state-list-formerly list) directory))))
    (when (and (null (tuatara.io:path-stamp path :follow nil :failure nil))
               (tuatara.io:path-stamp old :follow nil :failure nil))
      (ignoring-errors-reported ("moving ~a to ~a" old path)
        (tuatara.io:rename-path old path)))))

(defun former-directories-notice (editor)
  "Tick function: say once, as the editor starts, which directories hold
settings, state or a trash written by a version that got their names wrong
\(TUATARA.IO:FORMER-DIRECTORIES), each with the one used now. Nothing is moved:
there may be files in both."
  (declare (ignore editor))
  (setf *tick-functions* (remove 'former-directories-notice *tick-functions*))
  (let ((former (ignoring-errors-reported ("looking for directories of an earlier version")
                  (tuatara.io:former-directories))))
    (when former
      ;; where to read it whole comes first, as two names are longer than most echo areas
      (message "An earlier version kept files elsewhere (\\[view-echo-area-messages] says where): ~
                ~{~a instead of ~a~^, ~}. Nothing was moved"
               (loop for (old . new) in former collect old collect new))))
  nil)

(defun forget-state-paths ()
  "Work out the files of the lists kept between sessions anew the next time
they are asked for: after the environment that says where the state
directory is ($XDG_STATE_HOME, $HOME) has been changed."
  (dolist (list *state-lists*)
    (setf (state-list-known-path list) nil)))

(defun state-list-generation (list)
  "A number that is another once the entries of LIST may have changed
\(STATE-LIST-ENTRIES): by a change made here, by the file written, or by
another session's change, looked for at most once a second. For answers kept
elsewhere to be looked at again only then, with no file looked at each time
they are asked for."
  (let ((now (get-internal-real-time))
        (looked (state-list-looked list)))
    (when (or (null looked) (>= (- now looked) internal-time-units-per-second))
      (setf (state-list-looked list) now)
      (state-list-entries list))
    (state-list-changes list)))

(defun state-file-stamp (file)
  "What FILE is like now, to tell whether it has changed: (INODE SIZE TIME),
or NIL when it is not there."
  (let ((stamp (tuatara.io:path-stamp file :failure nil)))
    (and stamp (list (tuatara.io:stamp-ino stamp) (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp)))))

(defun state-list-limit (list)
  "The value of LIST's LIMIT-VARIABLE: how many entries it keeps, or, for a
list you make (CLASS :KEPT), how many it may have before adding one says so."
  (symbol-value (state-list-limit-variable list)))

(defun state-list-most (list)
  "How many entries LIST keeps, those past them dropped: its limit, or NIL for
a list you make (CLASS :KEPT), of which no entry is ever dropped for its
number."
  (and (not (eq (state-list-class list) :kept)) (state-list-limit list)))

(defun state-list-past-limit (list adding)
  "How many entries LIST, a list you make (CLASS :KEPT), will have with ADDING
more, when that is more than its limit; NIL when it is not. Asked before they
are put, while the entries shown last still stand (STATE-LIST-ENTRIES), so
that only they are counted."
  (let ((count (+ adding (length (state-list-entries list)))))
    (and (> count (state-list-limit list)) count)))

(defun state-entry-key (list entry)
  "What makes ENTRY of LIST the same as another: its KEY, or its path."
  (funcall (or (state-list-key list) (state-list-path-of list)) entry))

(defun state-list-find (list key)
  "The entry of LIST that KEY makes (STATE-ENTRY-KEY): a bookmark by its name,
a place by its file; NIL when there is none."
  (find key (state-list-entries list) :key (lambda (entry) (state-entry-key list entry)) :test #'equal))

(define-record (state-contents (:constructor make-state-contents (entries unread version lines comments))
                              (:copier nil) (:predicate nil))
  "What the file of a list kept between sessions holds. ENTRIES is the
entries, the latest first. UNREAD is the lines that are no entry this release
reads, in their order. VERSION is the version its first line says, 1 when it
says none. LINES is a table from each of ENTRIES to the line it was read from.
COMMENTS is the comment lines of a file of a later version than the list's,
but the version line."
  (entries nil :documentation "The entries of CONTENTS, the latest first.")
  (unread nil :documentation "The lines of CONTENTS that are no entry this release reads, in their order.")
  (version nil :documentation "The version the first line of the file of CONTENTS says, 1 when it says none.")
  (lines nil :documentation "A table from each of the entries of CONTENTS to the line it was read from.")
  (comments nil :documentation "The comment lines of CONTENTS when its file is of a later version than the list's."))

(defun state-line-key (list line)
  "The name or path LINE of LIST, an entry or not, is about (LINE-KEY); NIL for
a line not of the shape of LIST's entries, a line of a new kind beginning with
@ among them."
  (and (char/= (char line 0) #\@)
       (let ((key (ignoring-errors-reported ("reading a line of ~a" (state-list-name list))
                    (funcall (or (state-list-line-key list) #'state-line-path) line))))
         (and key (plusp (length key)) key))))

(defun state-version-line (list version)
  "The line beginning the file of LIST, a list kept between sessions, written
in the format of VERSION: # tuatara NAME VERSION."
  (format nil "# tuatara ~a ~d" (state-list-name list) version))

(defun state-line-version (list line)
  "The version of the format of LIST's file that LINE, a comment line of it,
says (STATE-VERSION-LINE), under its name or the one it had before
\(STATE-LIST-FORMERLY), or NIL when it says none."
  (flet ((version-under (name)
           (let ((start (+ 11 (length name))))
             (and (string= name line :start2 10 :end2 (min (length line) (+ 10 (length name))))
                  (< start (length line) (+ start 7))
                  (char= #\Space (char line (1- start)))
                  (let ((version (whole-number line :start start :digits-only t)))
                    (and version (plusp version) version))))))
    (and (uiop:string-prefix-p "# tuatara " line)
         (or (version-under (state-list-name list))
             (and (state-list-formerly list) (version-under (state-list-formerly list)))))))

(defun read-state-contents (list file)
  "What FILE, LIST's file, holds (STATE-CONTENTS). Its entries are the latest
first, each once (the first of those with one key), at most as many as LIST
keeps (STATE-LIST-MOST). The lines that make no entry are as many again at
most, and every one for a list you make, to be written back as they are. The
version is the one its version line says, wherever it stands. The comment
lines of a later version are held, but not LIST's own header. In a list of
what you trusted (TRUST), no line of a file of a later version with more
fields than LIST's makes an entry. Empty when there is no FILE, and NIL when
it is there and cannot be read. Lines beginning with # are comments, and lines
beginning with @ are of a kind a later release adds, never read as entries.
An octet that is not UTF-8, as in a path whose name is not, is read as its raw
byte's character, the one that wrote it, so that the path comes back whole."
  (ignoring-errors-reported ("reading ~a" file)
    (let ((text (and (tuatara.io:path-stamp file :failure nil)
                     (tuatara.text:octets-string (tuatara.io:file-octets file)))))
      (let ((all (and text (remove "" (tuatara.text:text-lines text) :test #'string=)))
            (entries '()) (count 0) (unread '()) (unread-count 0) (version 1) (most (state-list-most list))
            (comments '()) (seen (make-hash-table :test 'equal)) (lines (make-hash-table :test 'eq)))
        (dolist (line all)
          (let ((said (and (char= (char line 0) #\#) (state-line-version list line))))
            (when said (setf version (max version said)))))
        (let ((fence (and (state-list-trust list) (> version (state-list-version list))))
              (own (and (state-list-header list)
                        (uiop:split-string (string-right-trim '(#\Newline) (state-list-header list))
                                           :separator '(#\Newline)))))
          (dolist (line all)
            (cond ((char= (char line 0) #\#)
                   (unless (or (state-line-version list line) (member line own :test #'string=))
                     (push line comments)))
                  (t (let ((entry (and (char/= (char line 0) #\@)
                                       (not (and fence (> (1+ (count #\Tab line)) (state-list-fields list))))
                                       (ignoring-errors-reported ("reading a line of ~a" file)
                                         (funcall (state-list-parse list) line)))))
                       (cond ((null entry)
                              (when (or (null most) (< unread-count most))
                                (push line unread)
                                (incf unread-count)))
                             ((or (null most) (< count most))
                              (let ((key (state-entry-key list entry)))
                                (unless (gethash key seen)
                                  (setf (gethash key seen) t
                                        (gethash entry lines) line)
                                  (push entry entries)
                                  (incf count))))))))))
        (make-state-contents (nreverse entries) (nreverse unread) version lines
                             (and (> version (state-list-version list)) (nreverse comments)))))))

(defun read-state-file (list file)
  "The entries of LIST as FILE has them, the latest first, each once (the first
of those with one key), at most as many as LIST keeps (STATE-LIST-MOST); empty
when it cannot be read. Lines that make no entry are passed over
\(READ-STATE-CONTENTS)."
  (let ((contents (read-state-contents list file)))
    (if contents (state-contents-entries contents) '())))

(defun state-file-text (list contents entries)
  "The text of LIST's file holding ENTRIES, CONTENTS what it held before
\(READ-STATE-CONTENTS): the version line, the newer of LIST's and the file's;
LIST's header and the comment lines of a later version's file; a line for
each entry, as it was read for one read; then the lines that made no entry,
as they were."
  (with-output-to-string (out)
    (write-line (state-version-line list (max (state-list-version list) (state-contents-version contents))) out)
    (when (state-list-header list) (write-string (state-list-header list) out))
    (dolist (line (state-contents-comments contents))
      (write-line line out))
    (let ((lines (state-contents-lines contents)))
      (dolist (entry entries)
        (write-line (or (gethash entry lines) (funcall (state-list-print list) entry)) out)))
    (dolist (line (state-contents-unread contents))
      (write-line line out))))

(defun state-list-text (list entries)
  "The text of a file of LIST holding ENTRIES alone, in their order, as LIST's
own file is written (STATE-FILE-TEXT): its version line, its header and a
line for each entry. The file of a list copied out, which reads back as LIST's
own file does. Complexity: O(ENTRIES)."
  (state-file-text list (make-state-contents '() '() 1 (make-hash-table :test 'eq) '()) entries))

(defun apply-state-changes (list entries changes &optional unread)
  "ENTRIES of LIST with CHANGES made to them in turn, the oldest first. Each
change is one of these. \(:PUT NEW MOST) puts NEW first, takes out those of
ENTRIES with one of their keys, and keeps at most MOST (all when MOST is NIL).
\(:REPLACE NEW) replaces each entry that has the key of one of NEW with that
one, where it stands, and leaves out those of NEW not there. \(:DROP PATHS)
takes out the entries about PATHS. \(:FORGET KEYS PATHS) takes out the entries
of KEYS. \(:CUT N) keeps the first N. \(:CLEAR) takes out every entry. UNREAD,
lines of LIST's file that make no entry, lose those about the paths each change
is about (STATE-LINE-KEY), all of them for :CLEAR. What is left of them is the
second value."
  (flet ((forget-unread (paths)
           (when (and unread paths)
             (setf unread (remove-if (lambda (line) (member (state-line-key list line) paths :test #'equal)) unread))))
         (paths-of (new) (mapcar (state-list-path-of list) new)))
    (dolist (change changes (values entries unread))
      (case (first change)
        ((:put :replace) (forget-unread (paths-of (second change))))
        (:drop (forget-unread (second change)))
        (:forget (forget-unread (third change)))
        (:clear (setf unread '())))
      (setf entries (apply-state-change list entries change)))))

(defun among-function (items)
  "A function telling whether what it is given is one of ITEMS, by EQUAL, however many
they are."
  (if (nthcdr 8 items)
      (let ((table (make-hash-table :test 'equal :size (length items))))
        (dolist (item items) (setf (gethash item table) t))
        (lambda (item) (values (gethash item table))))
      (lambda (item) (member item items :test #'equal))))

(defun apply-state-change (list entries change)
  "ENTRIES of LIST with CHANGE made to them (APPLY-STATE-CHANGES). Complexity:
O(ENTRIES and what CHANGE names), but for :REPLACE, which looks at each of NEW for
each of ENTRIES."
  (flet ((key (entry) (state-entry-key list entry)))
    (ecase (first change)
      (:put (destructuring-bind (new most) (rest change)
              (let* ((among (among-function (mapcar #'key new)))
                     (all (append new (remove-if (lambda (entry) (funcall among (key entry))) entries))))
                (if (and most (> (length all) most)) (subseq all 0 most) all))))
      (:replace (let ((new (second change)))
                  (mapcar (lambda (entry) (or (find (key entry) new :key #'key :test #'equal) entry)) entries)))
      (:drop (let ((among (among-function (second change))))
               (remove-if (lambda (entry) (funcall among (funcall (state-list-path-of list) entry))) entries)))
      (:forget (let ((among (among-function (second change))))
                 (remove-if (lambda (entry) (funcall among (key entry))) entries)))
      (:cut (let ((most (second change)))
              (if (> (length entries) most) (subseq entries 0 most) entries)))
      (:clear '()))))

(defun changes-for (file changes)
  "The changes among CHANGES (each (FILE . CHANGE), the latest first) made to
FILE, the oldest first."
  (loop for (to . change) in (reverse changes)
        when (string= to file) collect change))

(defun state-list-entries (list)
  "The entries of LIST, the latest first: as its file has them, read again once
another session has changed it, with the changes made here and not yet written
made to them; at most as many as it keeps (STATE-LIST-MOST). The same list is
given again while nothing changed; empty when there is no state directory."
  (let* ((file (or (ignoring-errors-reported ("finding the file of ~a" (state-list-name list))
                     (state-list-path list :known t))
                   (return-from state-list-entries '())))
         (stamp (state-file-stamp file))
         (lock (state-list-lock list))
         (known nil))
    (sb-thread:with-mutex (lock)
      (when (and (equal file (state-list-file list)) (equal stamp (state-list-stamp list)))
        (when (state-list-shown list)
          (return-from state-list-entries (state-list-shown list)))
        (setf known t)))
    (let ((disk (and (not known) (read-state-file list file)))
          (most (state-list-most list)))
      (sb-thread:with-mutex (lock)
        ;; what was read kept, unless the writer has put what it wrote in place meanwhile; nothing read when the
        ;; file was known, so that what the writer put in place since is never taken back
        (unless (or known
                    (and (equal file (state-list-file list)) (not (equal stamp (state-list-stamp list)))
                         (equal (state-list-stamp list) (state-file-stamp file))))
          (incf (state-list-changes list))
          (setf (state-list-file list) file
                (state-list-stamp list) stamp
                (state-list-disk list) disk))
        (let ((entries (apply-state-changes
                        list (state-list-disk list)
                        (changes-for file (append (state-list-pending list) (state-list-writing list))))))
          (setf (state-list-shown list) (if (and most (> (length entries) most)) (subseq entries 0 most) entries)))))))

(defun note-state-change (list change &key only)
  "Make CHANGE to LIST: at once in memory, and on disk in the background
\(START-STATE-WRITER); none when there is no state directory, or when ONLY, a
native name, is given and is not LIST's file now. True when it was made."
  (let ((file (ignoring-errors-reported ("finding the file of ~a" (state-list-name list)) (state-list-path list))))
    (when (and file (or (null only) (string= file only)))
      (sb-thread:with-mutex ((state-list-lock list))
        (push (cons file change) (state-list-pending list))
        (incf (state-list-noted list))
        (incf (state-list-changes list))
        (setf (state-list-shown list) nil))
      (tuatara.io:when-own-directories-free 'state-writer #'start-state-writer)
      t)))

(defun state-list-put (list entries)
  "Put ENTRIES first in LIST, in their order, those with the same keys taken
out, at most as many kept as LIST keeps (STATE-LIST-MOST); written in the
background, with what other sessions wrote meanwhile."
  (when entries
    (note-state-change list (list :put entries (state-list-most list)))))

(defun state-list-replace (list entries)
  "Put ENTRIES in LIST where those with the same keys stand, the order kept;
one not there is not added. Written in the background, with what other
sessions wrote meanwhile."
  (when entries
    (note-state-change list (list :replace entries))))

(defun state-list-drop (list paths)
  "Take the entries about PATHS out of LIST; written in the background."
  (when paths
    (note-state-change list (list :drop paths))))

(defun state-list-follow (list moved &key (path #'car) (renamed (lambda (entry path) (cons path (cdr entry)))))
  "Have the entries of LIST name the files they are about where those went: MOVED
gives for a path where it is now, or NIL when it did not move, PATH the path of
an entry, and RENAMED the entry with another path. Those known by their path are
put first, in their order; others stay where they stand."
  (let ((before '()) (after '()))
    (dolist (entry (state-list-entries list))
      (let ((to (funcall moved (funcall path entry))))
        (when to
          (push entry before)
          (push (funcall renamed entry to) after))))
    (when after
      (if (equal (state-entry-key list (first before)) (state-entry-key list (first after)))
          (state-list-replace list (nreverse after))
          (progn (state-list-drop list (mapcar (state-list-path-of list) before))
                 (state-list-put list (nreverse after)))))))

(defun write-state-file (list file changes)
  "Write CHANGES (the oldest first) to FILE, LIST's file, holding its lock:
the file read again, the changes made to what it has, and written back whole,
readable by you alone, the lines it holds that make no entry kept
\(STATE-FILE-TEXT). :WRITTEN, with the entries written as a second value and
the file's stamp just after (STATE-FILE-STAMP), taken under the lock, as a
third; :BUSY when another session held the lock for long; :UNREADABLE when the
file is there and could not be read, and so was not written over; NIL when it
could not be written."
  (let ((how nil) (entries '()) (stamp nil))
    (if (tuatara.io:call-with-state-lock
         file
         (lambda ()
           (let ((contents (read-state-contents list file)))
             (if contents
                 (multiple-value-bind (now unread)
                     (apply-state-changes list (state-contents-entries contents) changes
                                          (state-contents-unread contents))
                   (setf entries now
                         (state-contents-unread contents) unread)
                   (when (find :clear changes :key #'first)
                     (setf (state-contents-comments contents) '()))
                   (ignoring-errors-reported ("writing ~a" file)
                     (tuatara.io:write-private-file file (state-file-text list contents entries) :follow-links t)
                     (setf how :written
                           stamp (state-file-stamp file))))
                 (setf how :unreadable)))
           t)
         :wait 2)
        (if (eq how :written) (values :written entries stamp) how)
        ;; the lock not had: another session holds it, or the directory is gone
        (and (tuatara.io:path-stamp (tuatara.io:parent-path file) :failure nil) :busy))))

(defun compact-state-changes (list changes)
  "CHANGES to one file of LIST, each (FILE . CHANGE), the latest first, as
fewer doing just what they do to any entries, the latest first. What they put
is one :PUT, of the latest entry for each key still there. What they replace
of what was there before is one :REPLACE. What they do to what was there
before is the entries taken out (:DROP, :FORGET) and the cuts of the limit
\(:CUT), in their order. Those taken out between two cuts are made one of each
kind, and a cut no smaller than the one before it is left out, so that there
are at most as many as the limit and the keys and paths named. Nothing is cut
that the changes in turn would keep. A :CLEAR stays one, and nothing before it
is kept."
  (let ((file (car (first changes)))
        (front '()) (replace '()) (program '()) (gone-paths '()) (cut nil))
    (labels ((key (entry) (state-entry-key list entry))
             (path (entry) (funcall (state-list-path-of list) entry))
             (without (entries test) (remove-if test entries))
             (take-out (kind items paths)
               ;; taken out of what was there before: one of each kind since the last cut
               (setf gone-paths (union paths gone-paths :test #'equal))
               (unless (eql cut 0)
                 (let ((same (loop for change in program
                                   until (eq (first change) :cut)
                                   when (eq (first change) kind) return change)))
                   (if same
                       (setf (second same) (union items (second same) :test #'equal))
                       (push (if (eq kind :forget) (list :forget items '()) (list :drop items)) program)))))
             (cut-before (n)
               ;; the first N of what was there before kept
               (when (or (null cut) (< n cut))
                 (setf cut n)
                 (if (zerop n)
                     (setf program (list (list :cut 0)))
                     (push (list :cut n) program))))
             (cut-all (n)
               (if (>= (length front) n)
                   (setf front (subseq front 0 n)
                         ;; nothing of what was there before stays
                         cut (progn (cut-before 0) 0))
                   (cut-before (- n (length front)))))
             (forget (keys paths)
               (setf front (without front (lambda (entry) (member (key entry) keys :test #'equal)))
                     replace (without replace (lambda (entry) (member (key entry) keys :test #'equal))))
               (take-out :forget keys paths)))
      (dolist (change (reverse (mapcar #'cdr changes)))
        (ecase (first change)
          (:put (destructuring-bind (new most) (rest change)
                  (forget (mapcar #'key new) (mapcar #'path new))
                  (setf front (append new front))
                  (when most (cut-all most))))
          (:replace (dolist (new (second change))
                      (if (find (key new) front :key #'key :test #'equal)
                          (setf front (mapcar (lambda (entry) (if (equal (key entry) (key new)) new entry)) front))
                          (setf replace (cons new (without replace (lambda (entry) (equal (key entry) (key new)))))))))
          (:drop (let ((paths (second change)))
                   (setf front (without front (lambda (entry) (member (path entry) paths :test #'equal)))
                         replace (without replace (lambda (entry) (member (path entry) paths :test #'equal))))
                   (take-out :drop paths paths)))
          (:forget (forget (second change) (third change)))
          (:cut (cut-all (second change)))
          (:clear (setf front '() replace '() gone-paths '() cut 0
                        program (list (list :clear))))))
      (mapcar (lambda (change) (cons file change))
              (append (and front (list (list :put front nil)))
                      (and replace (list (list :replace replace)))
                      program
                      (and gone-paths (list (list :forget '() gone-paths))))))))

(defun write-state-list (list)
  "Write the changes made to LIST and not yet written, each to its file; those
another session kept from being written wait for the next time, and those to
a file that could not be read or written wait, made fewer
\(COMPACT-STATE-CHANGES), it said once in the echo area and the debug log, to
be tried again at the next change and as the editor stops. True when there
were any."
  (let ((changes (sb-thread:with-mutex ((state-list-lock list))
                   (setf (state-list-tried list) (state-list-noted list))
                   (let ((pending (state-list-pending list)))
                     (setf (state-list-writing list) (append pending (state-list-writing list))
                           (state-list-pending list) '())
                     pending))))
    (when changes
      (dolist (file (remove-duplicates (mapcar #'car changes) :test #'string=))
        (multiple-value-bind (how entries stamp)
            ;; one that cannot be written waits, never in the way of the others
            (ignoring-errors-reported ("writing ~a" file)
              (write-state-file list file (changes-for file changes)))
          (let ((say nil))
            (sb-thread:with-mutex ((state-list-lock list))
              (let ((mine (remove-if-not (lambda (change) (string= (car change) file)) changes)))
                (setf (state-list-writing list)
                      (remove-if (lambda (change) (member change mine :test #'eq)) (state-list-writing list)))
                (case how
                  (:busy (setf (state-list-pending list) (append (state-list-pending list) mine)))
                  ((:unreadable nil)
                   (let ((waiting (append (remove-if-not (lambda (change) (string= (car change) file))
                                                         (state-list-pending list))
                                          mine)))
                     (setf (state-list-pending list)
                           (append (remove-if (lambda (change) (string= (car change) file)) (state-list-pending list))
                                   (compact-state-changes list waiting))))
                   (unless (equal file (state-list-failing list))
                     (setf (state-list-failing list) file say (if how "read" "write"))))
                  (:written (when (equal file (state-list-failing list))
                              (setf (state-list-failing list) nil)))))
              (when (and (eq how :written) (equal file (state-list-file list)))
                (setf (state-list-disk list) entries
                      (state-list-stamp list) stamp))
              (incf (state-list-changes list))
              (setf (state-list-shown list) nil))
            (when say
              (tuatara.runtime:debug-report :file "cannot ~a ~a: its changes wait" say file)
              (message "Cannot ~a ~a: its changes wait until it can be" say file)))))
      t)))

(defvar *bare-state-directory* nil
  "The directory of the state of an editor started without its init file
\(START-BARE) and the file descriptor (FD) of the lock it holds on it, as
(DIRECTORY . FD), deleted once the lists kept between sessions have been written
as it stops; NIL for the usual state directory.")

(sb-ext:defglobal **state-writer** nil
  "The thread writing the lists kept between sessions, while it runs.")

(sb-ext:defglobal **state-writer-lock** (sb-thread:make-mutex :name "state writer")
  "Held while the writer of the lists kept between sessions is started or ends.")

(defun state-writer-loop ()
  "Write the changes made to the lists kept between sessions, again and again
while more are made, then end."
  (loop
    (dolist (list *state-lists*) (write-state-list list))
    (sb-thread:with-mutex (**state-writer-lock**)
      (when (every (lambda (list) (= (state-list-noted list) (state-list-tried list))) *state-lists*)
        (setf **state-writer** nil)
        (return)))))

(defun start-state-writer ()
  "Start the thread writing the lists kept between sessions, unless it runs
already; one at a time, so that changes made together are written together. None
starts for the editor started bare (*BARE-STATE-DIRECTORY*), which keeps
nothing."
  (sb-thread:with-mutex (**state-writer-lock**)
    (unless (or **state-writer** *bare-state-directory*)
      (setf **state-writer**
            (tuatara.runtime:make-guarded-thread
             (lambda ()
               (unwind-protect (state-writer-loop)
                 ;; however it ends, another can start
                 (sb-thread:with-mutex (**state-writer-lock**)
                   (when (eq **state-writer** sb-thread:*current-thread*)
                     (setf **state-writer** nil)))))
             :name "tuatara writing state" :kept t)))))

(defun finish-state-list (list &key (within 10))
  "Wait until the changes made to LIST so far are in its file, on the disk: for what
must be kept before something else is done. Not past WITHIN seconds, a tenth of one
on the editor's own thread (TUATARA.RUNTIME:HOST-WAITS-BRIEFLY-P). True once they are;
NIL when they are not by then, which *Messages* says when WITHIN is more than 0,
and :LATE as a second value; NIL alone when they cannot be written, or nothing is kept now
\(*BARE-STATE-DIRECTORY*, TUATARA.IO:*OWN-DIRECTORIES-HELD-BACK*)."
  (let ((mine (sb-thread:with-mutex ((state-list-lock list))
                (append (state-list-pending list) (state-list-writing list))))
        (end (+ (get-internal-real-time)
                (* internal-time-units-per-second
                   (if (tuatara.runtime:host-waits-briefly-p tuatara.runtime:*host*) (min within 1/10) within)))))
    (loop while (sb-thread:with-mutex ((state-list-lock list))
                  (some (lambda (change)
                          (or (member change (state-list-pending list) :test #'eq)
                              (member change (state-list-writing list) :test #'eq)))
                        mine))
          do (when (or *bare-state-directory* tuatara.io:*own-directories-held-back*)
               (return nil))
             (when (> (get-internal-real-time) end)
               (when (plusp within)
                 (log-message (format nil "The list ~a is still to be written: another session may be writing it, ~
                                           or the disk is slow" (state-list-name list))))
               (return (values nil :late)))
             ;; one that ended as another session held the lock is started again
             (start-state-writer)
             (sleep 1/1000)
          finally (return (null (state-list-failing list))))))

(defun finish-state-writes (&optional editor)
  "Wait a moment (TUATARA.RUNTIME:*STOP-WAIT*) for the lists kept between
sessions to be written, those another session kept from being written tried
once more: as the editor stops. EDITOR is not used. Then the state directory of
a bare start (*BARE-STATE-DIRECTORY*) is deleted, but only when the writer has
ended; as an editor started bare writes none, it is always gone, and the
changes made to the lists for files in it go with it."
  (declare (ignore editor))
  (when (some (lambda (list) (state-list-pending list)) *state-lists*)
    (start-state-writer))
  (let* ((thread (sb-thread:with-mutex (**state-writer-lock**) **state-writer**))
         (ended (or (null thread) (eq thread sb-thread:*current-thread*)
                    (tuatara.runtime:join-within thread))))
    (when *bare-state-directory*
      (if ended
          (let ((directory (car *bare-state-directory*)))
            (ignoring-errors-reported ("deleting ~a" directory)
              (tuatara.io:delete-tree directory))
            (dolist (list *state-lists*)
              (sb-thread:with-mutex ((state-list-lock list))
                (setf (state-list-pending list)
                      (remove-if (lambda (change) (uiop:string-prefix-p directory (car change)))
                                 (state-list-pending list)))))
            (tuatara.runtime:close-fd-quietly (cdr *bare-state-directory*) "~a" directory)
            (setf *bare-state-directory* nil))
          (tuatara.runtime:debug-report :file "the state writer is still running: ~a is left"
                                        (car *bare-state-directory*))))))

(defun state-list-clear (list file)
  "Take every entry out of LIST, and the lines of its file that make none, as a
later release may have written, when its file is still FILE, the one looked at
before (the drive of the state directory may have come or gone since). Waits
until it is written: for a thread of its own. True once FILE holds none of
them; NIL when LIST has another file now, or when FILE cannot be written yet:
LIST is empty in memory then, and FILE is emptied when it can be."
  (when (note-state-change list (list :clear) :only file)
    (flet ((waiting-p ()
             (sb-thread:with-mutex ((state-list-lock list))
               (find-if (lambda (change) (and (string= file (first change)) (eq :clear (second change))))
                        (append (state-list-pending list) (state-list-writing list))))))
      ;; the writer ends with a change still waiting when another session holds the file, or it cannot be written
      (loop repeat 1000
            for writing = (sb-thread:with-mutex (**state-writer-lock**) **state-writer**)
            while (waiting-p)
            do (if writing (sleep 1/100) (return)))
      (or (and *bare-state-directory* t) (not (waiting-p))))))

(defun install-state-lists ()
  "Write what is left of the lists kept between sessions as the editor stops,
after every other function then (*EXIT-FUNCTIONS*), and say as it starts where
an earlier version kept files of them elsewhere (FORMER-DIRECTORIES-NOTICE)."
  (pushnew 'former-directories-notice *tick-functions*)
  (setf *exit-functions* (append (remove 'finish-state-writes *exit-functions*) (list 'finish-state-writes))))
