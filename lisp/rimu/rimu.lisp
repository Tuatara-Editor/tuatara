;;;; lisp/rimu/rimu.lisp --- Rimu: a directory listed, and moved through.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x rimu (C-x d) lists a directory in a buffer of its own, laid out as a
;;;; file manager lays out a directory: its name over its entries, one a
;;;; line, directories first. I shows or hides the details before the names
;;;; (the columns of *RIMU-COLUMNS*), H the entries whose names start with a
;;;; dot, s orders them by name or by time; l or RET opens the entry on the
;;;; line, a directory in the same buffer, and h goes up. A directory is read
;;;; and laid out on a thread of its own, the list saying it is being read
;;;; when that takes a while. The preview (preview.lisp) shows the entry on
;;;; the line in a window beside the list.

(in-package #:tuatara.defaults)

;;; Settings

(define-setting *rimu-details* nil
  "Whether rimu shows the details of each entry before its name.
The details are its inode number, as ls -i does, then as ls -l does its
permissions, links, owner, group, size and when it last changed, and after the
name where a symbolic link leads. \\<rimu-mode>\\[rimu-toggle-details] shows or
hides them in one list; *RIMU-HIDDEN-COLUMNS* leaves some of them out.
- t: shown.
- nil: not shown, as standard."
  :values boolean)

(define-setting *rimu-permissions* :symbolic
  "How rimu's details write each entry's permissions.
- :symbolic: as ls -l does, drwxr-xr-x.
- :octal: its kind's letter and the number chmod takes, d755, -644, -4755 with
  the set-user, set-group or sticky bit."
  :values (member :symbolic :octal))

(define-setting *rimu-hidden-columns* '()
  "The columns rimu's lists never show, however they are asked for.
(setf *rimu-hidden-columns* '(:inode :group)) shows the details without the
inode numbers and groups.
- nil: none hidden, as standard.
- a list of keywords: :inode, :permissions, :links, :owner, :group, :size and
  :time among the details, and the columns of their own, :sizes (directories'
  sizes) and :git (the last commits)."
  :values (list-of (member :inode :permissions :links :owner :group :size :time :sizes :git)))

(define-setting *rimu-dotfiles* nil
  "Whether rimu shows the entries whose names start with a dot, . and .. among
them.
\\<rimu-mode>\\[rimu-toggle-dotfiles] shows or hides them in one list.
- t: shown.
- nil: hidden."
  :values boolean)

(define-setting *rimu-directory-sizes* nil
  "Whether rimu's lists show each entry's size before its name, a directory's with
everything under it.
- t: shown.
- nil: shown only on \\<rimu-mode>\\[rimu-toggle-sizes] in a list, as
  standard."
  :values boolean)

(define-setting *rimu-git-info* nil
  "Whether rimu's lists show, after each name, the entry's last commit in git's
history.
It is when it was made and the first line of its message.
- t: shown.
- nil: shown only on \\<rimu-mode>\\[rimu-toggle-git] in a list, as standard."
  :values boolean)

(define-setting *rimu-sort* :name
  "The order rimu lists entries in.
\\<rimu-mode>\\[rimu-toggle-sort] switches between them in one list.
- :name: by name, octet by octet as ls orders names in the C locale (capitals
  before small letters).
- :time: those changed last first."
  :values (member :name :time))

(define-setting *rimu-directories-first* t
  "Whether rimu lists directories, and the symbolic links that lead to
directories, before everything else, as ls --group-directories-first does.
- t: directories first.
- nil: all in one order."
  :values boolean)

(define-setting *rimu-ignored-extensions* '(".o" ".so" ".a" ".fasl" ".elc" ".pyc" ".pyo" ".class" "~" "#")
  "Endings of names rimu shows set back, in the :list-dim face.
The standard ones are compiled files, backups (~) and the files some editors
save as you type (#).
- a list of texts: the endings set back.
- nil: no name is set back."
  :values (list-of string))

(define-setting *rimu-follow-changes* t
  "Whether rimu's lists are read again by themselves when their directory changes
on disk.
A change is a file made, deleted, renamed or finished being written by another
program, many at once as one.
- t: read again by themselves.
- nil: read again only with \\<rimu-mode>\\[revert-buffer]."
  :values boolean)

(define-setting *rimu-reuse-lists* t
  "Whether a directory a bookmark goes to (\\[bookmark-jump]), or a list goes to
across a project's edge, is listed in a rimu list that already belongs to its
project.
A list listing that directory already is the one shown either way.
- t: it is listed in the list there is of its project, moved there, the one
  used last (for a directory in no project, one in none); a list of its own only
  when there is none.
- nil: it is listed in a list of its own."
  :values boolean)

(defparameter *rimu-read-wait* 0.2
  "Seconds a command waits for a directory to be read and laid out before
showing that it is being read; the list fills in when the reading is done.")

(defun rimu-wait-seconds ()
  "The seconds a command waits for the place it goes to: *RIMU-READ-WAIT*, and
*SAVE-WAIT* while recorded keys play, as the keys after it are for that place
and the play stops when it is not there by then, and while keys are recorded, so
that they act there too."
  (if (or (keys-playing-p) (keys-recording-p)) *save-wait* *rimu-read-wait*))

;;; The mode

(define-major-mode rimu-mode special-mode
  "A directory as rimu lists it (\\[rimu]): its name, then a line per entry.
\\<support>\\[next-line] and \\[previous-line] move.
\\<rimu-mode>\\[rimu-open] or \\`RET' opens the entry on the line, a directory
in this buffer, a file as \\[find-file] visits it. \\[rimu-up] goes up to the
directory holding this one. \\[rimu-quick-edit] edits the file in the
preview's place, the quick edit, until
\\<*rimu-quick-edit-normal-keymap*>\\[rimu-quick-edit-finish] there, or coming
back to the list, returns to the preview. \\<rimu-mode>\\[rimu-display] shows
the entry in another window, staying in the list. \\[rimu-goto-file] goes to
an entry by name, \\[rimu-next-directory] and \\[rimu-previous-directory] to
the next and the previous directory. \\[rimu-toggle-details] shows or hides
the details, \\[rimu-toggle-dotfiles] the entries whose names start with a
dot. \\[rimu-toggle-sort] orders by name or by time. \\[list-toggle-preview]
turns the preview on or off, \\[rimu-toggle-picture] switches it between a
file's picture and its text. \\[revert-buffer] reads the directory again.
\\[rimu-home] lists your home directory, \\[rimu-last-directory] the one
listed before. \\[quit-window] leaves. \\[list-mark-entry] marks the entry on
the line, \\[list-unmark-entry] unmarks it, \\[list-unmark-all] unmarks all,
\\[list-toggle-marks] turns the marks about, \\[list-mark-for-deletion] marks
it for deletion and \\[list-execute] puts those marked for deletion in the
trash. On the marked entries, or the one on the line, \\[rimu-copy] copies,
\\[rimu-move] moves into a directory, \\[rimu-symlink] and \\[rimu-hardlink]
make symbolic and hard links to them, \\[rimu-rename] renames one,
\\[list-delete-marked] puts in the trash (with \\[universal-argument], deletes
for good). \\[rimu-make-directory] makes a directory, \\[rimu-touch] an empty
file or touches one there, \\[rimu-make-formatted-file] a file with a
formatted name. \\[rimu-edit-names] edits the names as text to rename them.
\\[trash-manager] lists the trash, to put things back. \\[search-filter-regex]
narrows the list to the entries whose lines match what is typed, as in every
list. The filters are kept while it is read again and dropped when another
directory is listed. The commands on the marked entries take those it hides
too, their questions saying how many it hides. \\<support>\\[select-lines]
selects lines, \\[select-next-line] and \\[select-previous-line] take in the
next and the previous line. NORMAL state's motions by word and by expression
and its other selections are not bound here: \\`w', \\`b', \\`W', \\`B', \\`v'
and \\`%' are free."
  :lighter "Rimu" :interactive nil)

(defmethod mode-wraps-p ((mode rimu-mode))
  "A directory is listed in columns, a line each: its lines never wrap."
  nil)

(defvar *rimu-keymap* (mode-keymap 'rimu-mode)
  "Keys of rimu's lists (rimu-mode's keymap).")

;;; What a directory holds

(define-record (rimu-listing (:constructor make-rimu-listing (directory entries free reason
                                                            &optional found groups stopped stamp))
                            (:copier nil))
  "A directory as rimu read it: DIRECTORY, its native name ending in /;
ENTRIES, a vector of its entries (TUATARA.IO:LISTED), . and .. among them;
FREE, the octets that may still be written on its file system, or NIL;
REASON, why it could not be read, or NIL; CELLS, the texts of the columns
found so far, by column name, each a vector in the order of ENTRIES, or
:PENDING while they are found in the background. A list of files found
under DIRECTORY (\\[rimu-find], \\[rimu-duplicates]) has FOUND, a line saying
what was found, its entries named by their paths from DIRECTORY, and GROUPS,
for files kept together in the order given, the group of each entry, a
vector, or NIL; STOPPED, true when the search was stopped before its end.
KEYS, by column name, what each column that keeps its texts while something
stays the same (RIMU-SET-COLUMN's KEEP-WHILE) found when it was read, for a
list read again (RIMU-CARRY-CELLS); MARK-KEYS, each entry's key among the marks
\(RIMU-ENTRY-MARK); STAMP, the directory's own as its reading began, or NIL."
  (directory "" :read-only t :documentation "The native name of the directory of RIMU-LISTING, ending in /.")
  (entries #() :read-only t
           :documentation "A vector of the entries of RIMU-LISTING (TUATARA.IO:LISTED), . and .. among them.")
  (free nil :read-only t
        :documentation "The octets that may still be written on the file system of RIMU-LISTING, or NIL.")
  (reason nil :read-only t :documentation "Why RIMU-LISTING could not be read, or NIL.")
  (found nil :read-only t
         :documentation "A line saying what was found, for a list of files found under the directory, or NIL.")
  (groups nil :read-only t
          :documentation "For files kept together, a vector of the group of each entry of RIMU-LISTING, or NIL.")
  (stopped nil :read-only t :documentation "True when the search RIMU-LISTING shows was stopped before its end.")
  (cells (make-hash-table :test 'eq :synchronized t) :read-only t
         :documentation "The texts of the columns found so far, by column name, each a vector in the order of the
entries, or :PENDING while they are found in the background.")
  (keys (make-hash-table :test 'eq :synchronized t) :read-only t
        :documentation "By column name, what each column that keeps its texts while something stays the same found when
RIMU-LISTING was read.")
  (mark-keys (make-hash-table :test 'eq :synchronized t) :read-only t
             :documentation "The key among the marks of each entry of RIMU-LISTING.")
  (stamp nil :read-only t :documentation "The stamp RIMU-LISTING's directory had as its reading began, or NIL."))

(defun rimu-read (directory)
  "Read DIRECTORY, a native name ending in /, into a RIMU-LISTING."
  (multiple-value-bind (entries reason stamp) (tuatara.io:list-directory directory :labels t)
    (make-rimu-listing directory (coerce entries 'simple-vector)
                       (and (null reason) (ignoring-errors-reported ("finding the free space of ~a" directory)
                                            (tuatara.io:free-octets directory)))
                       reason nil nil nil stamp)))

(defun rimu-kind (entry)
  "The kind of ENTRY (as TUATARA.IO:STAMP-KIND gives it), a symbolic link not
followed; NIL when it could not be examined."
  (let ((stamp (tuatara.io:listed-stamp entry)))
    (and stamp (tuatara.io:stamp-kind stamp))))

(defun rimu-leads-to (entry)
  "The kind of what ENTRY is, a symbolic link followed; NIL for a link that
leads nowhere, and for an entry that could not be examined."
  (let ((kind (rimu-kind entry)))
    (if (eq kind :symlink)
        (let ((target (tuatara.io:listed-target-stamp entry)))
          (and target (tuatara.io:stamp-kind target)))
        kind)))

(defun rimu-directory-p (entry)
  "True when ENTRY is a directory, or a symbolic link leading to one."
  (eq (rimu-leads-to entry) :directory))

(defun rimu-dots-p (entry)
  "True when ENTRY is . or .., the directory itself or the one holding it."
  (let ((octets (tuatara.io:listed-octets entry)))
    (and (<= 1 (length octets) 2) (every (lambda (o) (= o 46)) octets))))

(defun rimu-dotfile-name-p (octets)
  "True when OCTETS, the name of an entry, start with a dot."
  (and (plusp (length octets)) (= (aref octets 0) 46)))

(defun rimu-dotfile-p (entry)
  "True when ENTRY's name starts with a dot."
  (rimu-dotfile-name-p (tuatara.io:listed-octets entry)))

(defun rimu-octets< (a b)
  "True when the octets A come before the octets B, taken octet by octet, a
name coming before the longer names it starts."
  (let ((i (mismatch a b)))
    (and i (or (= i (length a)) (and (< i (length b)) (< (aref a i) (aref b i)))))))

(defun rimu-mtime (entry)
  "When ENTRY last changed, in nanoseconds since 1970; 0 when it could not be examined."
  (let ((stamp (tuatara.io:listed-stamp entry)))
    (if stamp (tuatara.io:stamp-mtime stamp) 0)))

(defun rimu-path (directory entry)
  "The native name of ENTRY of DIRECTORY, a native name ending in /."
  (concatenate 'string directory (tuatara.io:listed-name entry)))

(defun rimu-size-words (octets)
  "OCTETS as a rimu list says a size, in its columns and its first lines: as
narrow as a column wants, in units of 1,024, 4.1K, 12M."
  (tuatara.text:octets-words octets :compact t))

;;; Columns

(define-record (rimu-column (:constructor make-rimu-column
                               (name cells place align shown documentation &optional keep-while interim))
                           (:copier nil))
  "A column rimu can show beside the names of entries (RIMU-SET-COLUMN): NAME,
a keyword; CELLS, the function giving its texts; PLACE, :BEFORE or :AFTER the
names; ALIGN, :LEFT or :RIGHT; SHOWN, a function of a list's buffer, true
where it shows; DOCUMENTATION, what it shows; KEEP-WHILE, a function of a
directory, or NIL; INTERIM, true when its old texts show while it is found
again."
  (name nil :documentation "The name of RIMU-COLUMN, a keyword.")
  (cells nil :documentation "The function giving the texts of RIMU-COLUMN.")
  (place nil :documentation "Where RIMU-COLUMN shows, :BEFORE or :AFTER the names.")
  (align nil :documentation "How RIMU-COLUMN is aligned, :LEFT or :RIGHT.")
  (shown nil :documentation "A function of a list's buffer, true where RIMU-COLUMN shows.")
  (documentation nil :documentation "What RIMU-COLUMN shows, in words.")
  (keep-while nil
              :documentation "A function of a directory, or NIL, that tells when the texts of RIMU-COLUMN are kept.")
  (interim nil :documentation "True when the old texts of RIMU-COLUMN show while it is found again."))

(defvar *rimu-columns* '()
  "The columns rimu can show beside the names of entries, in the order they
show, each a RIMU-COLUMN made by RIMU-SET-COLUMN: the details (inode,
permissions, links, owner, group, size, time) before the names, and any others.")

(defvar *rimu-ready* '()
  "Texts of columns found in the background and given by RIMU-COLUMN-READY,
each (NAME ENTRIES CELLS), for RIMU-TICK to show: for each column and entries
the texts given last.")

(defvar *rimu-ready-lock* (sb-thread:make-mutex :name "rimu ready")
  "Held while *RIMU-READY* changes, which threads other than the editor's do.")

(defvar *rimu-editor* nil
  "The editor rimu last ran in, which RIMU-COLUMN-READY wakes.")

(defvar *rimu-columns-running* 0
  "How many threads working out columns (RIMU-COLUMN-IN-BACKGROUND) run;
changed while *RIMU-READY-LOCK* is held.")

(defun check-column-cells (name cells)
  "Refuse CELLS, the function of the column NAME (a function or a function's
name), in words, when it cannot be called with three arguments: a directory,
its entries and the list's buffer. A name not yet defined, or a function whose
arguments cannot be told, is not looked at."
  (multiple-value-bind (lambda-list known)
      (and (or (functionp cells) (fboundp cells))
           (handler-case (values (sb-introspect:function-lambda-list (if (symbolp cells) (fdefinition cells) cells))
                                 t)
             (error () (values nil nil))))
    (when (and known (listp lambda-list))
      (let ((required (loop for parameter in lambda-list
                            until (member parameter lambda-list-keywords)
                            count t))
            (by-place (loop for parameter in lambda-list
                            until (member parameter '(&rest &key &aux))
                            count (not (eq parameter '&optional))))
            (rest (member '&rest lambda-list)))
        (unless (and (<= required 3) (or rest (>= by-place 3)))
          (refuse "The column ~(~s~)'s function takes ~:[~d argument~:p~;~*more than three arguments~], not three: ~
a directory, its entries and the list's buffer"
                  name (> required 3) by-place))))))

(defun rimu-set-column (name cells &key (place :before) (align :left) (shown 'rimu-details-p) documentation
                                        keep-while interim)
  "Make NAME, a keyword, a column rimu shows beside the names of entries, in
place of the column of that name, or after the others. CELLS is a function of
a directory (its native name, ending in /), a vector of its entries
\(TUATARA.IO:LISTED) and the list's buffer (NIL when there is none): three
arguments, and a function that cannot take three is refused here. It returns
a vector of the texts to show beside them in the same order, each a string, a
\(STRING . FACE), a list of those, or NIL for none; or :PENDING when they are
found in the background, to be given by RIMU-COLUMN-READY. PLACE :BEFORE puts
the column before the names, among the details, :AFTER after them; ALIGN :LEFT
or :RIGHT lines its texts up on that side; SHOWN, a function of a list's
buffer, is true where the column shows: by default where the details do
\(\\<rimu-mode>\\[rimu-toggle-details]). When a list is read again,
KEEP-WHILE, a function of its directory, keeps the column's texts as they were
while it gives the same value (EQUALP, not NIL) and the same names are listed;
with INTERIM, the texts found before show beside the same names until the
column is found again. A column whose function fails shows nothing, and says
why once. Returns NAME."
  (check-column-cells name cells)
  (let ((column (make-rimu-column name cells place align shown documentation keep-while interim))
        (old (find name *rimu-columns* :key #'rimu-column-name)))
    (setf *rimu-columns* (if old (substitute column old *rimu-columns*) (append *rimu-columns* (list column))))
    name))

(defparameter *rimu-column-interval* 0.25
  "The fewest seconds between two gives of a column's texts found so far
\(RIMU-COLUMN-IN-BACKGROUND), so that a list is laid out again a few times a
second at most while its column is found; a list that takes long to lay out
is given them less often still (*RIMU-LAY-OUT-REST*).")

(defun rimu-column-ready (name entries cells)
  "Give the column NAME the CELLS it found in the background for ENTRIES, the
vector its function was given when it returned :PENDING or the texts to show
meanwhile; the lists showing those entries show them. CELLS NIL says they are
no longer wanted: the lists forget them, and find them again when they next
show the column. Texts given before for NAME and ENTRIES and not shown yet
give way to these, so that what waits never grows with the number of gives.
Any thread may call it."
  (sb-thread:with-mutex (*rimu-ready-lock*)
    (setf *rimu-ready* (cons (list name entries cells)
                             (delete-if (lambda (item) (and (eq (first item) name) (eq (second item) entries)))
                                        *rimu-ready*))))
  (let ((editor *rimu-editor*))
    (when editor (wake-editor editor)))
  name)

(defun rimu-column-in-background (column entries thread-name cells &key shown)
  "Start working out COLUMN (:SIZES, :GIT) for ENTRIES on a thread called
THREAD-NAME, CELLS a function of their names giving the column's texts, a
vector, given to the lists by RIMU-COLUMN-READY, or NIL when they are no
longer wanted (RIMU-COLUMN-READY). With SHOWN, the texts shown meanwhile, a
vector, CELLS takes a second argument: a function of the texts found so far, a
vector CELLS may go on changing, that gives a copy of them to the lists when
*RIMU-COLUMN-INTERVAL* seconds have gone since it last did, and the lists have
rested (RIMU-LAY-OUT-REST), returning true; else it does nothing and returns
NIL. CELLS calls it when it has found something not given yet, as each give
has every list of ENTRIES laid out again.
However it ends, the column is given, empty when CELLS failed, never pending
for ever. Returns SHOWN, or else :PENDING."
  (let ((names (map 'list #'tuatara.io:listed-name entries))
        (last nil)
        (started nil))
    (flet ((give (found)
             (let ((now (get-internal-real-time)))
               (when (or (null last)
                         (>= (- now last) (* (max *rimu-column-interval* (rimu-lay-out-rest entries))
                                             internal-time-units-per-second)))
                 (setf last now)
                 (rimu-column-ready column entries (copy-seq found))
                 t)))
           (running (change)
             (sb-thread:with-mutex (*rimu-ready-lock*)
               (incf *rimu-columns-running* change))))
      (running 1)
      (unwind-protect
           (progn
             (tuatara.runtime:make-guarded-thread
              (lambda ()
                (let ((given nil))
                  (unwind-protect
                       (progn (rimu-column-ready column entries
                                                 (if shown (funcall cells names #'give) (funcall cells names)))
                              (setf given t))
                    (unless given
                      (ignoring-errors-reported ("emptying the column ~(~a~)" column)
                        (rimu-column-ready column entries (make-array (length entries) :initial-element nil))))
                    ;; the editor woken once more, to see that nothing is found in the background any longer
                    (running -1)
                    (let ((editor *rimu-editor*))
                      (when editor (wake-editor editor))))))
              :name thread-name)
             (setf started t))
        (unless started (running -1))))
    (or shown :pending)))

(defvar *rimu-columns-failed* '()
  "The names of the columns whose function has failed, said once each (RIMU-CELLS).")

(defvar *rimu-pending-listings* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The listings a column has said :PENDING for (RIMU-CELLS), which may wait
for texts found in the background: RIMU-PENDING-P looks through these alone.")

(defun rimu-cells (listing column buffer)
  "The texts of COLUMN for LISTING's entries, the list BUFFER's (or NIL), a
vector in their order, found now when they were not before; :PENDING while
they are found in the background. A column whose function fails shows
nothing, said in the echo area the first time. Texts given meanwhile by
RIMU-COLUMN-READY are kept over those its function returns."
  (let ((table (rimu-listing-cells listing))
        (name (rimu-column-name column)))
    (or (gethash name table)
        (let ((cells (or (handling-errors-reported ("finding the column ~(~a~) of ~a"
                                                    name (rimu-listing-directory listing))
                             (funcall (rimu-column-cells column)
                                      (rimu-listing-directory listing) (rimu-listing-entries listing) buffer)
                           (error (condition)
                             (unless (member name *rimu-columns-failed*)
                               (push name *rimu-columns-failed*)
                               (message "The column ~(~a~) could not be shown: ~a" name
                                        (tuatara.runtime:condition-words condition)))
                             nil))
                         (make-array (length (rimu-listing-entries listing)) :initial-element nil))))
          (when (eq cells :pending)
            (setf (gethash listing *rimu-pending-listings*) t))
          ;; its function may start a thread whose texts the editor has stored by now
          (sb-ext:with-locked-hash-table (table)
            (or (gethash name table) (setf (gethash name table) cells)))))))

(defun rimu-cell-pieces (cell)
  "CELL, a column's text for an entry, as a list of (STRING . FACE)."
  (cond ((null cell) '())
        ((stringp cell) (list (cons cell nil)))
        ((stringp (car cell)) (list cell))
        (t cell)))

(defun rimu-pieces-width (pieces)
  "The columns of the screen PIECES, a list of (STRING . FACE), take."
  (loop for piece in pieces sum (text-columns (car piece))))

(defun rimu-faced-runs (text face-at)
  "TEXT as a list of (STRING . FACE), each the longest run of its characters to
which FACE-AT, a function of a character's index, gives one face."
  (let ((runs '()) (start 0) (end (length text)))
    (loop for i from 1 to end
          when (or (= i end) (not (eq (funcall face-at i) (funcall face-at start))))
            do (push (cons (subseq text start i) (funcall face-at start)) runs)
               (setf start i))
    (nreverse runs)))

(defun rimu-permissions-cell (entry)
  "ENTRY's permissions as *RIMU-PERMISSIONS* says: as ls -l writes them,
drwxr-xr-x, the set-user, set-group and sticky letters (s, S, t, T) in
:rimu-set-id, the group's and others' w in :rimu-perm-write; or in octal,
d755, the digit of those bits in :rimu-set-id. After them . for a security
context (SELinux), + for an access control list; question marks when it
could not be examined."
  (let ((stamp (tuatara.io:listed-stamp entry))
        (octal (eq *rimu-permissions* :octal)))
    (cond ((null stamp) (if octal "????" "??????????"))
          (octal
           (let ((text (format nil "~a~@[~c~]"
                               (mode-octal-text (tuatara.io:stamp-mode stamp)) (tuatara.io:listed-label entry))))
             (rimu-faced-runs text
                              (lambda (i) (and (= i 1) (logtest (tuatara.io:stamp-mode stamp) #o7000) :rimu-set-id)))))
          (t
           (let ((text (format nil "~a~@[~c~]"
                               (first (mode-field (tuatara.io:stamp-mode stamp))) (tuatara.io:listed-label entry))))
             (rimu-faced-runs text (lambda (i)
                                     (let ((c (char text i)))
                                       (cond ((and (member i '(3 6 9)) (find c "sStT")) :rimu-set-id)
                                             ((and (member i '(5 8)) (char= c #\w)) :rimu-perm-write))))))))))

(defun rimu-time-text (mtime now)
  "When an entry last changed, MTIME (nanoseconds since 1970), as ls -l writes
it: Sep 30 11:03 within half a year before NOW (a universal time), else
Sep 30  2025."
  (let ((time (mtime-universal-time mtime)))
    (format-time (if (< (- now 15778476) time (1+ now)) "%b %e %R" "%b %e  %Y") time)))

(defun rimu-cells-by-entry (function)
  "A function giving a column's texts (RIMU-SET-COLUMN) by calling FUNCTION on
each entry, for its text."
  (lambda (directory entries buffer)
    (declare (ignore directory buffer))
    (map 'simple-vector function entries)))

(defun rimu-cells-by-stamp (function)
  "A function giving a column's texts (RIMU-SET-COLUMN) by calling FUNCTION on
each entry's stamp and the entry, for its text; ? for one that could not be
examined."
  (rimu-cells-by-entry (lambda (entry)
                         (let ((stamp (tuatara.io:listed-stamp entry)))
                           (if stamp (funcall function stamp entry) "?")))))

(rimu-set-column :inode (rimu-cells-by-stamp (lambda (stamp entry)
                                               (declare (ignore entry))
                                               ;; none: a directory as a commit left it, not on the disk
                                               (if (zerop (tuatara.io:stamp-ino stamp))
                                                   "-"
                                                   (princ-to-string (tuatara.io:stamp-ino stamp)))))
                 :align :right
                 :documentation (concatenate 'string "The inode number of each entry, as ls -i writes it: which file "
                                             "on its file system it is; - for an entry of a directory as a commit "
                                             "left it."))

(rimu-set-column :permissions (rimu-cells-by-entry 'rimu-permissions-cell)
                 :documentation "The permissions of each entry, as ls -l writes them: drwxr-xr-x.")

(rimu-set-column :links (rimu-cells-by-stamp (lambda (stamp entry)
                                               (declare (ignore entry))
                                               (princ-to-string (tuatara.io:stamp-nlink stamp))))
                 :align :right :documentation "How many names each entry has, its links.")

(rimu-set-column :owner (rimu-cells-by-stamp (lambda (stamp entry)
                                               (declare (ignore entry))
                                               (let ((uid (tuatara.io:stamp-uid stamp)))
                                                 (or (tuatara.io:owner-name uid) (princ-to-string uid)))))
                 :documentation "The account that owns each entry.")

(rimu-set-column :group (rimu-cells-by-stamp (lambda (stamp entry)
                                               (declare (ignore entry))
                                               (let ((gid (tuatara.io:stamp-gid stamp)))
                                                 (or (tuatara.io:owner-group-name gid) (princ-to-string gid)))))
                 :documentation "The group each entry belongs to.")

(rimu-set-column :size (rimu-cells-by-stamp (lambda (stamp entry)
                                              (let ((device (tuatara.io:listed-device entry)))
                                                (if device
                                                    (format nil "~d, ~d" (car device) (cdr device))
                                                    (rimu-size-words (tuatara.io:stamp-size stamp))))))
                 :align :right
                 :documentation "The size of each entry as ls -h writes it, 4.1K or 12M; a device's numbers.")

(rimu-set-column :time (lambda (directory entries buffer)
                         (declare (ignore directory buffer))
                         (let ((now (get-universal-time)))
                           (map 'simple-vector (lambda (entry)
                                                 (if (tuatara.io:listed-stamp entry)
                                                     (rimu-time-text (rimu-mtime entry) now)
                                                     "?"))
                                entries)))
                 :documentation (concatenate 'string "When each entry last changed, as ls -l writes it: Sep 30 11:03, "
                                             "or Sep 30  2025 when older than half a year."))

;;; Laying a directory out

(define-record (rimu-view (:constructor make-rimu-view
                                       (details dotfiles sort directories-first ignored columns marks elsewhere
                                        taken-out &optional buffer))
                         (:copier nil))
  "How a rimu list lays its directory out, taken as it is asked for. DETAILS,
DOTFILES and SORT are as the list has them. DIRECTORIES-FIRST and IGNORED are
the values of *RIMU-DIRECTORIES-FIRST* and *RIMU-IGNORED-EXTENSIONS*. COLUMNS
are the RIMU-COLUMNs it shows. MARKS is a copy of its marks (RIMU-MARKS) of
the files of its directory, or NIL. ELSEWHERE is the full names of the files
it has marked \(>) in other directories (RIMU-MARK-KEYS-ELSEWHERE). TAKEN-OUT
is a copy of the names of the entries taken out of it
\(\\<rimu-mode>\\[rimu-take-out-lines]), or NIL. BUFFER is the list's buffer,
or NIL for a view taken of no list."
  (details nil :documentation "Whether RIMU-VIEW lays out details, as the list has it.")
  (dotfiles nil :documentation "Whether RIMU-VIEW lays out dotfiles, as the list has it.")
  (sort nil :documentation "How RIMU-VIEW sorts the entries, as the list has it.")
  (directories-first nil :documentation "The value of *RIMU-DIRECTORIES-FIRST* when RIMU-VIEW was taken.")
  (ignored nil :documentation "The value of *RIMU-IGNORED-EXTENSIONS* when RIMU-VIEW was taken.")
  (columns nil :documentation "The RIMU-COLUMNs RIMU-VIEW shows.")
  (marks nil :documentation "A copy of the marks of the files of the directory of RIMU-VIEW, or NIL.")
  (elsewhere nil :documentation "The full names of the files marked in other directories (RIMU-MARK-KEYS-ELSEWHERE).")
  (taken-out nil :documentation "A copy of the names of the entries taken out of the list, or NIL.")
  (buffer nil :documentation "The list's buffer RIMU-VIEW was taken of, or NIL."))

(define-record (rimu-layout (:constructor make-rimu-layout (text spans lines names &optional table)) (:copier nil))
  "A directory laid out for its list. TEXT is its text. SPANS is a vector of
\(START END FACE), octets of TEXT in faces, in order. LINES is the entry on
each line, NIL on the others. NAMES is a table from each entry to the octets
its name starts after the start of its line, so that its name is found on
whichever line shows it, the list narrowed by search filters or not. TABLE is
its columns as KEEP-LIST-TABLE takes them (TITLES TEXTS FIRST), the name among
them, or NIL when it shows the names alone."
  (text nil :documentation "The text of the directory laid out as RIMU-LAYOUT.")
  (spans nil :documentation "A vector of (START END FACE), the octets of the text of RIMU-LAYOUT in faces, in order.")
  (lines nil :documentation "The entry on each line of RIMU-LAYOUT, NIL on the others.")
  (names nil
         :documentation "A table from each entry of RIMU-LAYOUT to the octets its name starts after the start of its
line.")
  (table nil
         :documentation "The columns of RIMU-LAYOUT as KEEP-LIST-TABLE takes them (TITLES TEXTS FIRST), or NIL when it
shows the names alone."))

(defun rimu-details-p (buffer)
  "True when the rimu list BUFFER shows the details (\\<rimu-mode>\\[rimu-toggle-details])."
  (tuatara.buffer:buffer-local buffer 'rimu-details))

(defun rimu-marks-here (buffer)
  "A copy of the marks of the rimu list BUFFER (RIMU-MARKS) on files of the
directory it shows (RIMU-MARK-HERE-P), or NIL when there are none."
  (let ((marks (tuatara.buffer:buffer-local buffer 'rimu-marks))
        (directory (rimu-list-directory buffer))
        (found (rimu-found-p buffer))
        (here nil))
    (when (and marks (plusp (hash-table-count marks)))
      (maphash (lambda (key mark)
                 (when (rimu-mark-here-p key directory found)
                   (setf (gethash key (or here (setf here (make-hash-table :test 'equal)))) mark)))
               marks))
    here))

(defun rimu-mark-keys-elsewhere (buffer mark)
  "The full names of the files of the rimu list BUFFER with MARK in other
directories than the one it shows, the files not looked at on the disk."
  (let ((marks (tuatara.buffer:buffer-local buffer 'rimu-marks))
        (directory (rimu-list-directory buffer))
        (found (rimu-found-p buffer))
        (keys '()))
    (when marks
      (maphash (lambda (key value)
                 (when (and (eql value mark) (not (rimu-mark-here-p key directory found)))
                   (push key keys)))
               marks))
    keys))

(defun rimu-mark-still-there-p (key &optional files-only)
  "True when the file KEY names, one marked (RIMU-MARK-KEY), is still there;
with FILES-ONLY, only when it is a regular file, or a link to one. A file on
another machine (/ssh:HOST:/path) is not looked at and counts as there: the
operation taking it says so when it has gone."
  (cond ((remote-name-p key))
        (files-only (eq (tuatara.io:path-kind key) :regular))
        (t (tuatara.io:path-kind key :follow nil))))

(defun rimu-view-of (buffer)
  "How the rimu list BUFFER lays its directory out now, a RIMU-VIEW."
  (make-rimu-view (tuatara.buffer:buffer-local buffer 'rimu-details)
                  (tuatara.buffer:buffer-local buffer 'rimu-dotfiles)
                  (tuatara.buffer:buffer-local buffer 'rimu-sort)
                  *rimu-directories-first* (setting-in-force '*rimu-ignored-extensions*)
                  (let ((hidden (setting-in-force '*rimu-hidden-columns*)))
                    (remove-if-not (lambda (column) (and (not (member (rimu-column-name column) hidden))
                                                         (funcall (rimu-column-shown column) buffer)))
                                   *rimu-columns*))
                  (rimu-marks-here buffer)
                  (rimu-mark-keys-elsewhere buffer #\>)
                  (let ((out (tuatara.buffer:buffer-local buffer 'rimu-taken-out)))
                    (and out (plusp (hash-table-count out)) (alexandria:copy-hash-table out)))
                  buffer))

(defun rimu-sort-predicate (sort)
  "The function of two entries true when the first comes before the second in a list
sorted by SORT, :TIME, the latest first, or by name. Directories are not told apart."
  (flet ((name< (a b) (rimu-octets< (tuatara.io:listed-octets a) (tuatara.io:listed-octets b))))
    (if (eq sort :time)
        (lambda (a b)
          (let ((ta (rimu-mtime a)) (tb (rimu-mtime b)))
            (if (= ta tb) (name< a b) (> ta tb))))
        #'name<)))

(defun rimu-rank (entry directories-first)
  "Where ENTRY stands in a list before its sort is looked at, a lower rank first:
0 for ., 1 for .., 2 for a directory with DIRECTORIES-FIRST, else 3."
  (cond ((rimu-dots-p entry) (1- (length (tuatara.io:listed-octets entry))))
        ((and directories-first (rimu-directory-p entry)) 2)
        (t 3)))

(defun rimu-shown (listing view)
  "The positions among LISTING's entries of those VIEW shows, in the order it
shows them: . and .. first, when names starting with a dot are shown; then by
name or by time, the directories first when VIEW says so; files found in
groups (RIMU-LISTING-GROUPS) in the order given. Those taken out of the list
are left out."
  (let* ((entries (rimu-listing-entries listing))
         (dotfiles (rimu-view-dotfiles view))
         (out (rimu-view-taken-out view))
         (kept (loop for i below (length entries)
                     for entry = (aref entries i)
                     unless (or (and (not dotfiles) (rimu-dotfile-p entry))
                                (and out (not (rimu-dots-p entry)) (gethash (tuatara.io:listed-octets entry) out)))
                       collect i))
         (grouped (rimu-listing-groups listing))
         (sorted (if grouped
                     kept
                     (sort kept (rimu-sort-predicate (rimu-view-sort view)) :key (lambda (i) (aref entries i)))))
         (directories-first (and (rimu-view-directories-first view) (not grouped))))
    (loop for rank from 0 to 3
          nconc (remove-if-not (lambda (i) (= (rimu-rank (aref entries i) directories-first) rank)) sorted))))

(defun rimu-name-face (entry ignored)
  "The face of ENTRY's name: that of a directory, a symbolic link (one leading
nowhere its own), a named pipe, socket or device; a file whose name ends with
one of IGNORED dimmed."
  (case (rimu-kind entry)
    (:directory :list-directory)
    (:symlink (if (or (tuatara.io:listed-target-stamp entry) (tuatara.io:listed-unread entry))
                  :rimu-symlink
                  :rimu-broken-symlink))
    ((:fifo :socket :character-device :block-device) :rimu-special)
    (:regular (let ((name (tuatara.io:listed-name entry)))
                (and (some (lambda (ending)
                             (and (> (length name) (length ending))
                                  (string= ending name :start2 (- (length name) (length ending)))))
                           ignored)
                     :list-dim)))))

(defun rimu-header-face (directory)
  "The face of DIRECTORY's name on the first line of its list: one for a
directory on this computer, another for one on another machine."
  (if (remote-name-p directory) :rimu-directory-remote :rimu-directory-local))

(defun rimu-header-name (directory)
  "DIRECTORY, a native name ending in /, as the first line of its list shows
it: without the / at its end, but for /, each control character in it written
as the lists write one (ESCAPE-CONTROLS), so that it takes one line."
  (escape-controls (if (string= directory "/") "/" (string-right-trim "/" directory))))

(defun rimu-name-part (entry details)
  "The text of ENTRY's name as its line shows it, with DETAILS where a symbolic
link leads, or that it was not followed (TUATARA.IO:LISTED-UNREAD), and the name
alone as a second value."
  (let* ((name (escape-controls (tuatara.io:listed-name entry)))
         (leads (and details
                     (cond ((tuatara.io:listed-unread entry) "(not read, being evidence)")
                           ((tuatara.io:listed-target entry) (escape-controls (tuatara.io:listed-target entry)))))))
    (values (if leads (concatenate 'string name " -> " leads) name) name)))

(define-record (rimu-writer (:constructor make-rimu-writer ()) (:copier nil))
  "The text of a list being laid out (RIMU-LAY-OUT): OUT, where it is written;
OCTETS, how many were written; SPANS, (START END FACE) for the octets in
faces, the last first; LINES, the entry of each line written, the last first."
  (out (make-string-output-stream) :documentation "Where the text of RIMU-WRITER is written.")
  (octets 0 :documentation "How many octets RIMU-WRITER has written.")
  (spans '() :documentation "The (START END FACE) of the octets RIMU-WRITER wrote in faces, the last first.")
  (lines '() :documentation "The entry of each line RIMU-WRITER wrote, the last first."))

(defun rimu-put (writer text &optional face)
  "Write TEXT with WRITER, in FACE."
  (let ((n (tuatara.text:string-octet-length text)) (at (rimu-writer-octets writer)))
    (when (and face (plusp n)) (push (list at (+ at n) face) (rimu-writer-spans writer)))
    (write-string text (rimu-writer-out writer))
    (setf (rimu-writer-octets writer) (+ at n))))

(defun rimu-pad (writer n)
  "Write N spaces with WRITER, none when N is not above 0."
  (when (plusp n) (rimu-put writer (spaces n))))

(defun rimu-put-cell (writer pieces width align)
  "Write PIECES, a list of (STRING . FACE), with WRITER in a cell WIDTH
columns wide, lined up on the ALIGN side, :LEFT or :RIGHT."
  (let ((room (- width (rimu-pieces-width pieces))))
    (when (eq align :right) (rimu-pad writer room))
    (dolist (piece pieces) (rimu-put writer (car piece) (cdr piece)))
    (when (eq align :left) (rimu-pad writer room))))

(defun rimu-end-line (writer entry)
  "End the line WRITER writes, the line of ENTRY, or of none when it is NIL."
  (rimu-put writer (string #\Newline))
  (push entry (rimu-writer-lines writer)))

(defun rimu-lay-out-header (writer listing view shown)
  "Write with WRITER the first lines of LISTING's list as VIEW lays it out,
SHOWN the positions of the entries shown: the directory's name, the marks kept
in other directories, what was found, with the details the octets used and
free, and why it could not be read."
  (flet ((line (text &optional face)
           (rimu-put writer "  ")
           (rimu-put writer text face)
           (rimu-end-line writer nil)))
    (rimu-put writer "  ")
    (let ((directory (rimu-listing-directory listing)))
      (rimu-put writer (rimu-header-name directory) (rimu-header-face directory)))
    (rimu-put writer ":")
    (rimu-end-line writer nil)
    ;; marks kept in other directories, which the operations take too
    (let ((elsewhere (count-if #'rimu-mark-still-there-p (rimu-view-elsewhere view))))
      (when (plusp elsewhere)
        (rimu-put writer (substitute-command-keys
                          (format nil "  ~d marked in other directories, taken by the operations too ~
                                       (\\<rimu-mode>\\[list-unmark-all] takes every mark away)"
                                  elsewhere))
                  :list-marked)
        (rimu-end-line writer nil)))
    (when (rimu-listing-found listing)
      (line (escape-controls (rimu-listing-found listing))))
    (when (rimu-view-details view)
      (let ((entries (rimu-listing-entries listing))
            (free (rimu-listing-free listing)))
        (line (format nil "total used in directory ~a available ~a"
                      (rimu-size-words (loop for i in shown sum (tuatara.io:listed-used (aref entries i))))
                      (if free (rimu-size-words free) "unknown")))))
    (when (rimu-listing-reason listing)
      (line (escape-controls (rimu-listing-reason listing)) :error))))

(defun rimu-lay-out-entry (writer listing view i cells widths name-width last-after parts)
  "Write with WRITER the line of the entry at I among LISTING's entries, as
VIEW lays it out: a column for its mark, a space, the columns before the name
lined up (CELLS and WIDTHS, those of VIEW's columns), its name and where a
symbolic link leads (RIMU-NAME-PART, its two values kept as a list at I in
PARTS when that is a vector), and, after the names lined up NAME-WIDTH wide,
the columns after it, LAST-AFTER the position of the last of those, given no
width. Those empty at the end of the line are left out. Returns the octets
from the line's start its name starts after."
  (let* ((entry (aref (rimu-listing-entries listing) i))
         (columns (rimu-view-columns view))
         (line-start (rimu-writer-octets writer))
         (mark (and (rimu-view-marks view)
                    (gethash (rimu-mark-key (rimu-listing-directory listing) entry) (rimu-view-marks view)))))
    (flet ((cell (vector) (rimu-cell-pieces (and (vectorp vector) (aref vector i)))))
      ;; the first column for its mark; its colour and its name's come from the marks as
      ;; they are when shown (mode-syntax-highlights), so that unmarking shows at once
      (rimu-put writer (string (or mark #\Space)))
      (rimu-put writer " ")
      (loop for column in columns
            for vector in cells
            for width in widths
            when (eq (rimu-column-place column) :before)
              do (rimu-put-cell writer (cell vector) width (rimu-column-align column))
                 (rimu-put writer " "))
      (prog1 (- (rimu-writer-octets writer) line-start)
        (multiple-value-bind (part alone) (if parts
                                              (values-list (aref parts i))
                                              (rimu-name-part entry (rimu-view-details view)))
          (rimu-put writer alone (rimu-name-face entry (rimu-view-ignored view)))
          (when (> (length part) (length alone))
            (rimu-put writer " -> ")
            (rimu-put writer (subseq part (+ (length alone) 4))
                      (if (tuatara.io:listed-unread entry)
                          :list-note
                          (case (rimu-leads-to entry) ((nil) :rimu-broken-symlink) (:directory :list-directory)))))
          (let ((after (loop for column in columns
                             for vector in cells
                             for width in widths
                             for k from 0
                             when (eq (rimu-column-place column) :after)
                               collect (list (cell vector) (if (eql k last-after) 0 width)
                                             (rimu-column-align column)))))
            (loop while (and after (null (first (car (last after))))) do (setf after (butlast after)))
            (when after
              (rimu-pad writer (- name-width (text-columns part)))
              (loop for (pieces width align) in after
                    for k from 1
                    do (rimu-put writer "  ")
                       (rimu-put-cell writer pieces (if (= k (length after)) 0 width) align)))))))))

(defun rimu-table-row (entry i ordered)
  "The texts of the entry ENTRY, at I among its listing's, for the table of its
list's columns (KEEP-LIST-TABLE): for each of ORDERED, (COLUMN . CELLS) or NIL
for the name, its text, a vector."
  (map 'simple-vector
       (lambda (place)
         (if place
             (let ((vector (cdr place)))
               (let ((pieces (rimu-cell-pieces (and (vectorp vector) (aref vector i)))))
                 (if (rest pieces)
                     (apply #'concatenate 'string (mapcar #'car pieces))
                     (or (car (first pieces)) ""))))
             (escape-controls (tuatara.io:listed-name entry))))
       ordered))

(defun rimu-lay-out (listing view)
  "LISTING laid out as VIEW says, a RIMU-LAYOUT. It has the directory's name;
with the details, the octets its entries shown take on the disk and those
still free; why it could not be read, if it could not; then a line per entry
shown (RIMU-LAY-OUT-ENTRY), files found in groups a line apart."
  (let* ((entries (rimu-listing-entries listing))
         (groups (rimu-listing-groups listing))
         (shown (rimu-shown listing view))
         (columns (rimu-view-columns view))
         (cells (mapcar (lambda (column) (rimu-cells listing column (rimu-view-buffer view))) columns))
         (widths (loop for vector in cells
                       collect (if (vectorp vector)
                                   (loop for i in shown maximize (rimu-pieces-width (rimu-cell-pieces (aref vector i))))
                                   0)))
         (last-after (position :after columns :key #'rimu-column-place :from-end t))
         ;; with columns after the names, each name's part is made once, for the width and the line
         (parts (and last-after (make-array (length entries) :initial-element nil)))
         (name-width (if last-after
                         (loop for i in shown
                               for part = (setf (aref parts i)
                                                (multiple-value-list
                                                 (rimu-name-part (aref entries i) (rimu-view-details view))))
                               maximize (text-columns (first part)))
                         0))
         (writer (make-rimu-writer))
         (names (make-hash-table :test 'eq))
         ;; the columns in the order the line shows them, NIL for the name
         (ordered (and columns
                       (append (loop for column in columns for vector in cells
                                     when (eq (rimu-column-place column) :before) collect (cons column vector))
                               (list nil)
                               (loop for column in columns for vector in cells
                                     when (eq (rimu-column-place column) :after) collect (cons column vector)))))
         (texts (and ordered (make-hash-table :test 'eq)))
         (first-texts nil)
         (last-group nil))
    (rimu-lay-out-header writer listing view shown)
    (dolist (i shown)
      (when groups
        (unless (eql (aref groups i) last-group)
          (when last-group (rimu-end-line writer nil))
          (setf last-group (aref groups i))))
      (let ((entry (aref entries i)))
        (setf (gethash entry names) (rimu-lay-out-entry writer listing view i cells widths name-width last-after
                                                                    parts))
        (when texts
          (let ((row (rimu-table-row entry i ordered)))
            (setf (gethash entry texts) row)
            (unless first-texts (setf first-texts row))))
        (rimu-end-line writer entry)))
    (make-rimu-layout (get-output-stream-string (rimu-writer-out writer))
                      (coerce (nreverse (rimu-writer-spans writer)) 'simple-vector)
                      (coerce (nreverse (rimu-writer-lines writer)) 'simple-vector)
                      names
                      (and texts
                           (list (map 'simple-vector
                                      (lambda (place)
                                        (if place (string-downcase (rimu-column-name (car place))) "name"))
                                      ordered)
                                 texts first-texts)))))

(defun rimu-reading-layout (directory &optional (doing "Reading..."))
  "The layout of a list whose DIRECTORY is being read: its name, and DOING."
  (let ((name (rimu-header-name directory)))
    (make-rimu-layout (format nil "  ~a:~%  ~a~%" name doing)
                      (vector (list 2 (+ 2 (tuatara.text:string-octet-length name)) (rimu-header-face directory)))
                      (vector nil nil) (make-hash-table :test 'eq))))

;;; A list's buffer

(defun rimu-list-p (buffer)
  "True when BUFFER is a rimu list."
  (typep (buffer-major-mode buffer) 'rimu-mode))

(defun rimu-plain-list-p (buffer)
  "True when BUFFER is a rimu list of a directory as the disk keeps it: not a
preview's list, not one of files found, not one of a source other than the
disk (a commit's directory, another machine's)."
  (and (rimu-list-p buffer)
       (not (tuatara.buffer:buffer-local buffer 'rimu-preview-buffer))
       (not (rimu-found-p buffer))
       (not (rimu-source buffer))))

(defmacro do-rimu-lists ((list) &body body)
  "Run BODY with LIST bound to each rimu list there is, without making a list
of them."
  `(dolist (,list tuatara.buffer:*buffers*)
     (when (rimu-list-p ,list) ,@body)))

(defun rimu-source (buffer)
  "The source BUFFER lists its directory from, when it is a rimu list of a directory
as something other than the disk keeps it, as a commit left it
\(\\[git-rewind]) or on another machine, read through RIMU-SOURCE-LISTING and
the rest of that protocol; NIL for a list of the disk, or a buffer that is
no rimu list."
  (and (rimu-list-p buffer) (tuatara.buffer:buffer-local buffer 'rimu-rewound)))

;;; A directory listed as something other than the disk keeps it

(defgeneric rimu-source-listing (source directory)
  (:documentation "DIRECTORY, a native name ending in /, as SOURCE keeps it, a RIMU-LISTING;
called on a thread of its own."))

(defgeneric rimu-source-call-with-entry (source directory octets function &key cancel start-only)
  (:documentation "Call FUNCTION as TUATARA.IO:CALL-WITH-ENTRY does, with a descriptor of the
file named OCTETS in DIRECTORY as SOURCE keeps it, its name and its size. CANCEL, a cons whose
car turns true when the file is no longer wanted, stops a source that takes long to fetch it.
START-ONLY, a number of octets, says that no more than the first of them is wanted, unless
the kind of file needs all of it (PREVIEW-NEEDS-WHOLE-FILE-P): a source that takes long to fetch
a file may then give a descriptor of its start alone, with the whole file's size."))

(defmethod rimu-source-call-with-entry ((source null) directory octets function &key cancel start-only)
  "With no SOURCE, the file on the disk."
  (declare (ignore cancel start-only))
  (tuatara.io:call-with-entry directory octets function))

(defgeneric rimu-source-open (source buffer entry where safe)
  (:documentation "Open ENTRY of BUFFER, a list of a directory as SOURCE keeps it, or with no
SOURCE as the disk does: a directory in the list itself with WHERE :HERE, or in another list in
another window with :DISPLAY, BUFFER staying selected; a file in the selected window or, with
:DISPLAY, in another. With SAFE it is opened safely: a method that cannot do so opens nothing and
says why."))

(defgeneric rimu-source-shown (source buffer)
  (:documentation "Once BUFFER, a list of a directory as SOURCE keeps it, shows what was last read."))

(defgeneric rimu-source-top (source)
  (:documentation "The directory SOURCE keeps nothing above, a native name ending in /."))

(defgeneric rimu-source-buffer-name (source directory)
  (:documentation "The name of a list of DIRECTORY as SOURCE keeps it."))

(defgeneric rimu-source-taken (source buffer)
  (:documentation "BUFFER, a list made like another, now lists its directory as SOURCE keeps it too."))

(defgeneric rimu-source-commands (source)
  (:documentation "The commands a list of a directory as SOURCE keeps it does through SOURCE, of
those refused there otherwise: those that change files (*FILE-CHANGING-COMMANDS*) and those that work
on the files as the disk has them (*RIMU-DISK-COMMANDS*) (RIMU-SOURCE-REFUSAL).")
  (:method (source)
    (declare (ignore source))
    '()))

(defgeneric rimu-source-home (source)
  (:documentation "The directory \\<rimu-mode>\\[rimu-home] lists in a list of a directory as SOURCE
keeps it, a name ending in / (or naming the home directory of another machine): with no SOURCE,
your home directory.")
  (:method ((source null))
    (directory-name (tuatara.io:native (tuatara.io:home-directory)) :clean t)))

(defgeneric rimu-source-refusal-words (source command)
  (:documentation "What a list of a directory as SOURCE keeps it says instead of running COMMAND,
one it refuses (RIMU-SOURCE-REFUSAL)."))

(defvar *rimu-disk-commands*
  '(rimu-quick-edit rimu-goto-file rimu-home rimu-last-directory rimu-toggle-picture rimu-diff rimu-archive-list
    gpg-verify-file show-file-metadata open-externally rimu-find rimu-find-text rimu-duplicates diff-files
    sha256-sum)
  "The commands refused in a rimu list of a directory as something other than
the disk keeps it (RIMU-SOURCE), as they work on the files as the disk has
them, unless its source does them itself, as it does the commands that change
files (RIMU-SOURCE-COMMANDS). A column worked out from the disk adds the
command that shows it.")

(defun rimu-source-refusal (command buffer)
  "What to say instead of running COMMAND in BUFFER when it is a rimu list of
a directory as something other than the disk keeps it and COMMAND works on the
files as the disk has them (*RIMU-DISK-COMMANDS*), or changes files, unless
its source does COMMAND itself (RIMU-SOURCE-COMMANDS); else NIL. In a list of
files given here and on other machines, the sources are those of the file on
the line and of the files marked. Complexity: O(1), in such a list O(the
marks)."
  (when (and (rimu-list-p buffer)
             (or (member command *rimu-disk-commands*) (member command *file-changing-commands*)))
    (flet ((refusal (source)
             (and source
                  (not (member command (rimu-source-commands source)))
                  (rimu-source-refusal-words source command))))
      (or (refusal (rimu-source buffer))
          (and (rimu-given-elsewhere-p buffer)
               (or (refusal (rimu-entry-source buffer (list-entry-at buffer (tuatara.buffer:buffer-point buffer))))
                   (loop for path being the hash-keys of (rimu-marks buffer) using (hash-value mark)
                           thereis (and (eql mark #\>) (refusal (remote-found-source path nil))))))))))

(defun rimu-column-allowed-p (buffer key &optional command)
  "True when the rimu list BUFFER has the column KEY (its buffer-local
setting) turned on, and may show it: never in a list opened safely, as
working the column out reads the directories below, nor in one of a directory
as something other than the disk keeps it, as a commit left it, unless its
source does COMMAND, the one showing the column, itself (RIMU-SOURCE-COMMANDS)."
  (and (tuatara.buffer:buffer-local buffer key)
       (not (tuatara.io:safe-visit-p buffer))
       (let ((source (rimu-source buffer)))
         (or (null source) (and command (member command (rimu-source-commands source)) t)))))

(defun rimu-list-directory (buffer)
  "The directory the rimu list BUFFER shows, a native name ending in /; for a
list of files found, the one they are all under."
  (tuatara.buffer:buffer-local buffer 'rimu-directory))

(defun rimu-list-listing (buffer)
  "What the rimu list BUFFER last read of its directory, a RIMU-LISTING; NIL
until it is read."
  (tuatara.buffer:buffer-local buffer 'rimu-listing))

(defun rimu-list-job (buffer)
  "The reading or laying out of the rimu list BUFFER under way, a RIMU-JOB; NIL
when none is."
  (tuatara.buffer:buffer-local buffer 'rimu-job))

(defun rimu-buffer-name (directory)
  "The name of a rimu list of DIRECTORY, a native name ending in /: the last
part of it, with its /."
  (if (string= directory "/")
      "/"
      (concatenate 'string (tuatara.io:native-file-name directory) "/")))

(defun rimu-take-directory (buffer directory)
  "Make DIRECTORY, a native name ending in /, the one the rimu list BUFFER
lists: where what is made from it goes, and the one watched on disk for it
\(*RIMU-FOLLOW-CHANGES*)."
  (setf (tuatara.buffer:buffer-local buffer 'rimu-directory) directory
        (buffer-given-directory buffer) directory)
  (directories-followed-changed))

(defun rimu-set-up (buffer directory &optional like)
  "Make BUFFER, in rimu-mode, a list of DIRECTORY (a native name ending in /),
showing what LIKE, another list, shows (details, names starting with a dot,
order, and opened safely when it is), or else what the settings say."
  (flet ((from (key setting)
           (if like (tuatara.buffer:buffer-local like key) setting)))
    (rimu-take-directory buffer directory)
    (setf (tuatara.buffer:buffer-local buffer 'rimu-listing) nil
          (tuatara.buffer:buffer-local buffer 'rimu-generation) 0
          (tuatara.buffer:buffer-local buffer 'rimu-details) (from 'rimu-details *rimu-details*)
          (tuatara.buffer:buffer-local buffer 'rimu-dotfiles) (from 'rimu-dotfiles *rimu-dotfiles*)
          (tuatara.buffer:buffer-local buffer 'rimu-git) (from 'rimu-git *rimu-git-info*)
          (tuatara.buffer:buffer-local buffer 'rimu-sizes) (from 'rimu-sizes *rimu-directory-sizes*)
          (tuatara.buffer:buffer-local buffer 'rimu-sort) (from 'rimu-sort *rimu-sort*)
          (list-preview-p buffer) *rimu-preview*
          (buffer-read-only-p buffer) t)
    ;; a list made from one opened safely, a preview's, is opened safely too
    (when (and like (tuatara.io:safe-visit-p like))
      (setf (tuatara.io:safe-visit-p buffer) t))
    ;; and from one of a commit, a preview's, lists that commit too
    (when (and like (rimu-source like))
      (setf (tuatara.buffer:buffer-local buffer 'rimu-rewound) (rimu-source like))
      (rimu-source-taken (rimu-source like) buffer))))

(defun rimu-make-list (directory &key name like)
  "A new rimu list of DIRECTORY (a native name ending in /), called NAME or
after the directory, showing what LIKE, another list, shows."
  (let ((buffer (tuatara.buffer:make-buffer
                 (tuatara.buffer:unique-buffer-name (or name (rimu-buffer-name directory))))))
    (set-major-mode buffer 'rimu-mode)
    (rimu-set-up buffer directory like)
    buffer))

(defun rimu-line-position (buffer line)
  "Where point goes on LINE of the rimu list BUFFER: the start of the entry's
name, else the line's start."
  (let* ((layout (tuatara.buffer:buffer-local buffer 'rimu-layout))
         (entry (list-line-entry buffer line))
         (start (tuatara.buffer:buffer-goto-line buffer line)))
    (+ start (or (and entry layout (gethash entry (rimu-layout-names layout))) 0))))

(defun rimu-name-lines (buffer)
  "A table of the names the rimu list BUFFER shows, as octets, each with the first
line showing it, for looking up many of them (RIMU-NAME-LINE). Complexity:
O(entries)."
  (let ((lines (make-hash-table :test 'equalp))
        (first (tuatara.buffer:buffer-local buffer 'list-first-line 0)))
    (loop for entry across (tuatara.buffer:buffer-local buffer 'list-entries #())
          for line from first
          when entry
            do (let ((octets (tuatara.io:listed-octets entry)))
                 (unless (gethash octets lines)
                   (setf (gethash octets lines) line))))
    lines))

(defun rimu-name-line (buffer octets &optional near lines)
  "The line of the rimu list BUFFER showing the entry whose name is the octets
OCTETS, or NIL when none does; of several, as a list of files given may show one
twice, the line NEAR when it is one of them, else the first. With LINES, the
table of the list's names (RIMU-NAME-LINES), the name is looked up there."
  (let ((entries (tuatara.buffer:buffer-local buffer 'list-entries #()))
        (first (tuatara.buffer:buffer-local buffer 'list-first-line 0)))
    (flet ((named-p (entry)
             (and entry (equalp (tuatara.io:listed-octets entry) octets))))
      (cond ((and near (named-p (list-line-entry buffer near))) near)
            (lines (values (gethash octets lines)))
            (t (let ((at (position-if #'named-p entries)))
                 (and at (+ first at))))))))

(defun rimu-entry-line (buffer octets)
  "The line of the rimu list BUFFER showing the entry whose name is the octets
OCTETS, else the line of its first entry shown, else 0."
  (or (and octets (rimu-name-line buffer octets))
      (let ((at (position-if #'identity (tuatara.buffer:buffer-local buffer 'list-entries #()))))
        (and at (+ at (tuatara.buffer:buffer-local buffer 'list-first-line 0))))
      0))

(defun rimu-line-come-between (buffer entry above below)
  "The first line of the rimu list BUFFER between the lines ABOVE and BELOW, or its ends
for NIL, whose entry would come after ENTRY, which the list no longer has: one new
there. NIL when there is none, or the list, of files found, is not sorted.
Complexity: O(lines between)."
  (unless (rimu-found-p buffer)
    (let* ((before-p (rimu-sort-predicate (tuatara.buffer:buffer-local buffer 'rimu-sort)))
           (first (tuatara.buffer:buffer-local buffer 'list-first-line 0))
           (end (+ first (length (tuatara.buffer:buffer-local buffer 'list-entries #())))))
      (flet ((after-p (other)
               (let ((rank (rimu-rank entry *rimu-directories-first*))
                     (other-rank (rimu-rank other *rimu-directories-first*)))
                 (or (< rank other-rank)
                     (and (= rank other-rank) (funcall before-p entry other))))))
        (loop for line from (if above (1+ above) first) below (or below end)
              for other = (list-line-entry buffer line)
              when (and other (after-p other)) return line)))))

(defun rimu-line-after (buffer line before first gone)
  "The line of the rimu list BUFFER, just laid out again, for a cursor that was
on LINE, when the entries its lines showed were the vector BEFORE, from the line
FIRST on: that of the same entry, or when it is shown no more that of the entry
that took its place: a new one where it would stand (RIMU-LINE-COME-BETWEEN), as
report.pdf.gpg for report.pdf encrypted and wiped, the next one below still shown,
else the nearest above. The first entry's for a LINE that showed none. The entries in
the table GONE (or NIL) are known to be shown no more. Complexity: O(entries)."
  (let ((index (- line first)))
    (flet ((line-now (index &optional lines)
             (let ((entry (svref before index)))
               (and entry
                    (not (and gone (gethash entry gone)))
                    (rimu-name-line buffer (tuatara.io:listed-octets entry) (+ first index) lines)))))
      (or (and (< -1 index (length before)) (svref before index)
               (or (line-now index)
                   ;; many may be hidden, each looked for: the names shown are gone through once
                   (let* ((lines (rimu-name-lines buffer))
                          (below (loop for i from (1+ index) below (length before) thereis (line-now i lines)))
                          (above (loop for i from (1- index) downto 0 thereis (line-now i lines))))
                     (or (rimu-line-come-between buffer (svref before index) above below) below above))))
          (rimu-entry-line buffer nil)))))

(defun rimu-entry-mark-key (buffer)
  "A function giving what the mark of an entry of the rimu list BUFFER is kept
by (ENTRY-MARK-KEY): its full name (RIMU-MARK-KEY); NIL for . and .., which
take none."
  (lambda (entry)
    (and (rimu-markable-p entry) (rimu-mark-key (rimu-list-directory buffer) entry))))

(defun rimu-show-layout (buffer layout point-on &key fresh gone)
  "Make the rimu list BUFFER show LAYOUT, point on the name of the entry whose
name is the octets POINT-ON when it is shown. Else point, as in each other window
showing the list, and each that showed it before and shows it again when it comes
back to it (TUATARA.DISPLAY:WINDOW-HISTORY), keeps to the entry it was on, or goes
to the one that took its place (RIMU-LINE-AFTER, GONE as it takes it). FRESH is
true when the list shows another directory than before: point is then on the first
entry when POINT-ON is not shown, and its windows show it from its start, on the
entry point goes to. A preview beside it follows the entry now at point, which may
be another after the entries changed. The list keeps its entries as every list
does (SHOW-LIST-TEXT), so that search filters (\\[search-filter-regex]) narrow
it to the entries whose lines match. LAYOUT is kept whole and narrowed again
each time it is laid out."
  (let* ((selected (and *editor* (editor-window *editor*)))
         (before (tuatara.buffer:buffer-local buffer 'list-entries #()))
         (first (tuatara.buffer:buffer-local buffer 'list-first-line 0))
         (version (tuatara.buffer:buffer-version buffer))
         (here (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer)))
         (others (and *editor*
                      (loop for window in (buffer-windows buffer)
                            unless (eq window selected)
                              collect (cons window (tuatara.buffer:buffer-line-number
                                                    buffer (tuatara.display:window-point window))))))
         (remembered (and *editor* (not fresh)
                          (loop for window in (frames-windows)
                                nconc (loop for (owner nil point) in (tuatara.display:window-history window)
                                            when (eq owner buffer)
                                              collect (cons window
                                                            (tuatara.buffer:buffer-line-number
                                                             buffer (tuatara.text:anchor-position point version))))))))
    ;; the columns first: a filter on one judges the entries by them as they are shown
    (apply #'keep-list-table buffer (or (rimu-layout-table layout) (list nil nil nil)))
    (show-list-text buffer (rimu-layout-text layout) (rimu-layout-spans layout) '()
                    :entries (rimu-layout-lines layout) :point :start :refill 'rimu-refill
                    :mark-key (rimu-entry-mark-key buffer))
    (setf (tuatara.buffer:buffer-local buffer 'rimu-layout) layout)
    (flet ((place-after (line)
             (rimu-line-position buffer (rimu-line-after buffer line before first gone))))
      (let ((named (and point-on (rimu-name-line buffer point-on here))))
        (setf (tuatara.buffer:buffer-point buffer)
              (cond (named (rimu-line-position buffer named))
                    (fresh (rimu-line-position buffer (rimu-entry-line buffer nil)))
                    (t (place-after here)))))
      (loop for (window . line) in others
            do (setf (tuatara.display:window-point-anchor window)
                     (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer)
                                               (if fresh (tuatara.buffer:buffer-point buffer) (place-after line))
                                               :bias :after)))
      (loop with version = (tuatara.buffer:buffer-version buffer)
            for (window . line) in remembered
            for at = (place-after line)
            do (setf (tuatara.display:window-history window)
                     (substitute (list buffer
                                       (tuatara.text:make-anchor version
                                                                 (tuatara.buffer:buffer-line-start buffer at)
                                                                 :bias :before)
                                       (tuatara.text:make-anchor version at :bias :after))
                                 buffer (tuatara.display:window-history window) :key #'first :count 1))))
    (when (and fresh *editor*)
      (dolist (window (buffer-windows buffer))
        (setf (tuatara.display:window-start window) 0)))
    (when (and *editor* selected (eq (tuatara.display:window-buffer selected) buffer))
      (rimu-preview-follow *editor*))))

;;; Reading in the background

(define-record (rimu-job (:constructor make-rimu-job (generation directory point-on fresh)) (:copier nil))
  "The reading and laying out of a rimu list's DIRECTORY on THREAD. GENERATION
is which of the list's jobs it is, only its last being shown. POINT-ON is the
octets of the name point goes to, or NIL for the entry point is on when it is
shown, else the one that took its place. FRESH is true when the list shows
another directory than before. LISTING is what it lays out: the list's own from
the start when that is only laid out again, else what it read, once it has.
LAYOUT holds the result once done, SECONDS how long laying it out took, GONE the
entries shown no more, or REASON holds why it failed. DONE is true then."
  (generation nil :documentation "Which of the jobs of the list RIMU-JOB is, only the last being shown.")
  (directory nil :documentation "The directory the list of RIMU-JOB showed as it began, a native name ending in /.")
  (point-on nil
            :documentation "The octets of the name point goes to when RIMU-JOB is shown, or NIL for the entry point is
on.")
  (fresh nil :documentation "True when the list of RIMU-JOB shows another directory than before.")
  (thread nil :documentation "The thread RIMU-JOB runs on.")
  (listing nil :documentation "The RIMU-LISTING that RIMU-JOB lays out; NIL while it reads the directory.")
  (layout nil :documentation "The RIMU-LAYOUT that RIMU-JOB made, once it is done.")
  (seconds 0 :documentation "How many seconds RIMU-JOB took to lay its listing out.")
  (gone nil :documentation "The entries the layout of RIMU-JOB shows no more, as RIMU-ENTRIES-GONE gives them.")
  (reason nil :documentation "Why RIMU-JOB failed, or NIL.")
  (done nil :documentation "True once RIMU-JOB is over."))

(defvar *rimu-waiting* '()
  "The rimu lists whose directory is read or laid out in the background, for
RIMU-TICK to show when that is done.")

(defun rimu-list-job-here (buffer)
  "The job of the rimu list BUFFER not shown yet (RIMU-LIST-JOB) when it is for
the directory the list shows now, else NIL."
  (let ((job (rimu-list-job buffer)))
    (and job (equal (rimu-job-directory job) (rimu-list-directory buffer)) job)))

(defun rimu-keep-reading (buffer reread point-on fresh)
  "True when the rimu list BUFFER's job of its directory still reads, or its
read failed, and is kept: one read at a time. POINT-ON and FRESH are given to
it, and once it is shown, what it read is laid out again or, with REREAD, the
directory read again, as it may have changed since that read began; a read
that failed is kept so that why is said before the list is laid out again."
  (let ((before (rimu-list-job-here buffer)))
    (when (and before (null (published (rimu-job-listing before)))
               (or (not (published (rimu-job-done before))) (rimu-job-reason before)))
      (when point-on (setf (rimu-job-point-on before) point-on))
      (when fresh (setf (rimu-job-fresh before) t))
      (rimu-flag-list buffer (if reread 'rimu-read-again 'rimu-lay-out-again))
      t)))

(defun rimu-fail-late (late)
  "While recorded keys play, fail the play (NOTE-COMMAND-FAILED), saying LATE,
words, telling what the keys after it are for and has not come: they would act on
something else. While keys are recorded, say that those typed now act on what is
shown (RIMU-SAY-RECORDED-EARLY). Otherwise nothing is said."
  (cond ((keys-playing-p)
         (message "~a" late)
         (note-command-failed))
        ((keys-recording-p) (rimu-say-recorded-early late))))

(defun rimu-fail-late-read (buffer)
  "Fail a play of recorded keys as RIMU-FAIL-LATE does, as the directory of the
rimu list BUFFER is still being read: the next keys would find no entries, or
point on another one than it is to go to."
  (rimu-fail-late (format nil "~a is still being read" (rimu-place-told (rimu-list-directory buffer)))))

(defun rimu-say-recorded-early (late)
  "Say that the keys recorded now act on the list as it is, LATE, words, telling
what has not come yet: played later, they act in the place gone to."
  (message "Keys recorded now act on the list as it is: ~a" late))

(defun rimu-show-or-await (buffer job fresh awaited)
  "Show in the rimu list BUFFER what JOB read when it is done, else leave that
to RIMU-TICK, the list saying meanwhile, when FRESH, that its directory is
being read. With AWAITED, recorded keys being played stop when the directory
could not be read or still is (RIMU-FAIL-LATE-READ)."
  (cond ((published (rimu-job-done job))
         (rimu-take-in buffer job)
         (when (and awaited (rimu-job-reason job))
           (note-command-failed)))
        (t
         (pushnew buffer *rimu-waiting*)
         (when fresh
           (rimu-show-layout buffer (rimu-reading-layout (rimu-list-directory buffer)) nil :fresh t))
         (when awaited (rimu-fail-late-read buffer)))))

(defun rimu-start-job (buffer job)
  "Make JOB the one of the rimu list BUFFER, and read its directory, unless JOB
has a listing already, and lay it out on a thread of its own."
  (let ((directory (rimu-job-directory job))
        (listing (rimu-job-listing job))
        (old (rimu-list-listing buffer))
        (found (rimu-found-p buffer))
        (rewound (rimu-source buffer))
        (view (rimu-view-of buffer))
        (editor *editor*)
        (started nil))
    ;; the job is the list's before its thread starts, and holds what it lays out as soon as that is known, as a
    ;; column's walk asks whether its entries are wanted
    (setf (tuatara.buffer:buffer-local buffer 'rimu-job) job)
    (unwind-protect
         (setf *rimu-editor* editor
               (rimu-job-thread job)
               (tuatara.runtime:make-guarded-thread
                (tuatara.runtime:carry-settings
                 '(*rimu-permissions*)
                 (lambda ()
                   (unwind-protect
                        (handling-errors-reported ("listing ~a" directory)
                            (let ((listing (or listing (cond (found (rimu-found-again old found))
                                                             (rewound (rimu-source-listing rewound directory))
                                                             (t (rimu-carry-cells old (rimu-read directory) view))))))
                              (publish (rimu-job-listing job) listing)
                              (let ((start (get-internal-real-time)))
                                (setf (rimu-job-layout job) (rimu-lay-out listing view)
                                      (rimu-job-seconds job) (tuatara.runtime:seconds-since start)
                                      (rimu-job-gone job) (rimu-entries-gone old listing (rimu-job-layout job)))))
                          (serious-condition (e)
                            (setf (rimu-job-reason job) (tuatara.runtime:failure-words e :said t))))
                     (publish (rimu-job-done job) t)
                     (when editor (wake-editor editor)))))
                :name "tuatara rimu")
               started t)
      ;; no thread could be started: the list is not left as being read for ever
      (unless (or started (not (eq (rimu-list-job buffer) job)))
        (setf (tuatara.buffer:buffer-local buffer 'rimu-job) nil)))))

(defun rimu-await-job (job deadline)
  "Wait for JOB, the reading of a rimu list or NIL, to end, until DEADLINE
\(TUATARA.RUNTIME:DEADLINE-IN) at most, and not at all when *RIMU-READ-WAIT* is 0."
  (let ((left (tuatara.runtime:seconds-left deadline)))
    (when (and job (plusp *rimu-read-wait*) (plusp left))
      (sb-thread:join-thread (rimu-job-thread job) :timeout left :default nil))))

(defun rimu-update (buffer &key reread point-on fresh (wait t))
  "Lay the rimu list BUFFER's directory out again from what was read, reading it
afresh first with REREAD or when nothing was, on a thread of its own; point
goes to the entry whose name is the octets POINT-ON, else stays on the entry it
is on when the list is shown. FRESH when the list shows another directory than
before. With WAIT, for what is typed, waits *RIMU-READ-WAIT* seconds for it
when FRESH or nothing is shown yet; a list already shown keeps what it shows
meanwhile. While keys play or are recorded, one that is to have point on another
entry is waited for too, longer (RIMU-WAIT-SECONDS), a reading under way before
it included, and a play stops when what is waited for cannot be read or is not
there by then (RIMU-FAIL-LATE-READ). After that, and at once otherwise, the list
goes on to be shown by RIMU-TICK, saying meanwhile, when FRESH, that the
directory is being read. A job of the same directory not shown yet is taken over:
while it still reads, or once its read failed, it goes on (RIMU-KEEP-READING), so
that two reads never run together; else what it read is laid out, or with REREAD
the directory read again, its POINT-ON and FRESH holding when none are given. In
a list of files found, reading again looks at those files again
\(RIMU-FOUND-AGAIN); nothing is done while they are being found."
  (when (and (rimu-found-p buffer) (null (rimu-list-listing buffer)))
    (return-from rimu-update buffer))
  (let* ((before (rimu-list-job-here buffer))
         (point-on (or point-on (and before (rimu-job-point-on before))))
         ;; what the keys after the command that asks are for
         (awaited (and wait (or point-on (null (tuatara.buffer:buffer-local buffer 'rimu-listing)))))
         (patient (and awaited (or (keys-playing-p) (keys-recording-p))))
         (deadline (tuatara.runtime:deadline-in (rimu-wait-seconds))))
    ;; a change just made has the list read already: that read ends before the directory is read for POINT-ON
    (when patient (rimu-await-job before deadline))
    (if (rimu-keep-reading buffer reread point-on fresh)
        (when patient (rimu-show-or-await buffer before nil t))
        (let* ((fresh (or fresh (and before (rimu-job-fresh before))))
               (job (make-rimu-job (setf (tuatara.buffer:buffer-local buffer 'rimu-generation)
                                         (1+ (tuatara.buffer:buffer-local buffer 'rimu-generation 0)))
                                   (rimu-list-directory buffer) point-on fresh)))
          (if reread
              (setf (tuatara.buffer:buffer-local buffer 'rimu-read-again) nil)
              (setf (rimu-job-listing job) (or (and before (published (rimu-job-listing before)))
                                               (rimu-list-listing buffer))))
          (rimu-start-job buffer job)
          (when (and wait (or fresh patient (null (tuatara.buffer:buffer-local buffer 'rimu-layout))))
            (rimu-await-job job deadline))
          (rimu-show-or-await buffer job fresh awaited)))
    ;; laid out another way, a list has other entries beside point: the next key played acts on it so
    (when (and wait (not awaited) (keys-playing-p)) (rimu-await-lists))
    buffer))

(defun rimu-point-on-read (buffer octets &key (wait t))
  "Have point of the rimu list BUFFER go to the entry whose name is the octets
OCTETS as its directory, just changed, is shown: by the read under way, begun
since (RIMU-REFRESH-LISTS), so that a long directory is read once, or by one begun
now when there is none. While keys play or are recorded, and with WAIT, that is
waited for as RIMU-UPDATE does, a play stopping when it takes longer."
  (let ((job (rimu-list-job-here buffer)))
    (cond ((null job)
           (rimu-update buffer :reread t :point-on octets :wait wait))
          (t
           (setf (rimu-job-point-on job) octets)
           (when wait
             (when (or (keys-playing-p) (keys-recording-p))
               (rimu-await-job job (tuatara.runtime:deadline-in (rimu-wait-seconds))))
             (rimu-show-or-await buffer job nil t)
             ;; a read begun before the change is not shown: another has taken its place
             (unless (member (rimu-list-job-here buffer) (list nil job))
               (rimu-point-on-read buffer octets)))))))

(defun rimu-name-here (buffer path)
  "The octets of the name the rimu list BUFFER has for the file at PATH, a
native name: the last part of it in the list of its directory, all of it from
the directory searched in a list of files found there. NIL for a file the list
could not show."
  (let ((directory (rimu-list-directory buffer)))
    (cond ((not (rimu-found-p buffer))
           (and (string= (tuatara.io:parent-path path) directory)
                (tuatara.text:string-octets (tuatara.io:native-file-name path))))
          ((uiop:string-prefix-p directory path)
           (tuatara.text:string-octets (subseq path (length directory)))))))

(defun rimu-same-names-p (old new)
  "True when the listings OLD and NEW list the same names in the same order."
  (let ((old-entries (rimu-listing-entries old)) (new-entries (rimu-listing-entries new)))
    (and (= (length old-entries) (length new-entries))
         (every (lambda (a b) (equalp (tuatara.io:listed-octets a) (tuatara.io:listed-octets b)))
                old-entries new-entries))))

(defun rimu-entries-gone (old new layout)
  "The entries of the listing OLD, or NIL, that LAYOUT, of the listing NEW, shows
none of the name of, a table for RIMU-LINE-AFTER; NIL when there are none. Made on
the thread that lays the list out, as it may be long. Complexity: O(entries)."
  (let ((shown (rimu-layout-names layout)) (gone nil))
    (when old
      (let* ((entries (rimu-listing-entries new))
             (names (unless (or (eq old new) (rimu-same-names-p old new))
                      (let ((table (make-hash-table :test 'equal :size (max 16 (hash-table-count shown)))))
                        (loop for entry being the hash-keys of shown
                              do (setf (gethash (tuatara.io:listed-name entry) table) t))
                        table))))
        (loop for entry across (rimu-listing-entries old)
              for i from 0
              unless (if names
                         (gethash (tuatara.io:listed-name entry) names)
                         (gethash (aref entries i) shown))
                do (setf (gethash entry (or gone (setf gone (make-hash-table :test 'eq)))) t))))
    gone))

(defun rimu-carry-cells (old new view)
  "NEW, a listing of the directory OLD listed read again, with what of OLD's
columns still holds for it, in VIEW (RIMU-SET-COLUMN's KEEP-WHILE and
INTERIM). OLD may be NIL, or a listing of another directory, which gives
nothing. Returns NEW."
  (let ((old (and old (equal (rimu-listing-directory old) (rimu-listing-directory new)) old))
        (new-cells (rimu-listing-cells new)))
    (dolist (column (rimu-view-columns view) new)
      (let ((name (rimu-column-name column))
            (keep-while (rimu-column-keep-while column)))
        (when keep-while
          (let ((key (ignoring-errors-reported ("finding whether the column ~(~a~) of ~a still holds"
                                                name (rimu-listing-directory new))
                       (funcall keep-while (rimu-listing-directory new))))
                (cells (and old (gethash name (rimu-listing-cells old)))))
            (setf (gethash name (rimu-listing-keys new)) key)
            (when (and key (vectorp cells) (equalp key (gethash name (rimu-listing-keys old)))
                       (rimu-same-names-p old new))
              (setf (gethash name new-cells) cells))))
        (when (and old (rimu-column-interim column) (not (gethash name new-cells)))
          (let ((cells (gethash name (rimu-listing-cells old))))
            (when (vectorp cells)
              (let ((by-name (make-hash-table :test 'equalp)))
                (loop for entry across (rimu-listing-entries old)
                      for cell across cells
                      do (setf (gethash (tuatara.io:listed-octets entry) by-name) cell))
                ;; the column found again; while it is in the background, the old texts shown until it gives the new
                (when (eq (rimu-cells new column (rimu-view-buffer view)) :pending)
                  (setf (gethash name new-cells)
                        (map 'simple-vector (lambda (entry) (gethash (tuatara.io:listed-octets entry) by-name))
                             (rimu-listing-entries new))))))))))))

;; laying out a list of very many entries then takes a fifth of the time at most, however fast texts are found
(defparameter *rimu-lay-out-rest* 4
  "How many times as long as laying a rimu list out and showing it took the
list rests before a column found in the background gives it texts again
\(RIMU-LAY-OUT-REST).")

(defun rimu-lay-out-rest (entries)
  "The seconds to let go by between two gives of a column's texts for
ENTRIES, the vector of a listing's entries: *RIMU-LAY-OUT-REST* times what
laying out and showing took the list holding them that took longest, when
each was last shown; 0 when no list holds them. Takes a look at each buffer;
any thread may call it, as for RIMU-SIZE-WANTED-P."
  (let ((longest 0))
    (do-rimu-lists (list)
      (let ((listing (rimu-list-listing list)))
        (when (and listing (eq (rimu-listing-entries listing) entries))
          (setf longest (max longest (tuatara.buffer:buffer-local list 'rimu-lay-out-seconds 0))))))
    (* *rimu-lay-out-rest* longest)))

(defun rimu-place-told (place)
  "PLACE, the name of a file or directory, short enough to leave room beside it
in the echo area: its start and its end, where its own name is, control
characters written out and a text held by a variable marked secret left out."
  (values (tuatara.display:fit-columns (escape-controls (tuatara.runtime:secrets-hidden place)) '() 36 :middle t)))

(defun rimu-say-not-shown (buffer octets)
  "When no line of the rimu list BUFFER shows the entry whose name is OCTETS,
which point was to go to, stop recorded keys being played, point being on
another entry, and say why: its line was taken out of the list (RIMU-TAKE-OUT),
names starting with a dot or a search filter hide it, or it is not there. The
last is said only while keys play: it is no news to who deleted it.
O(entries)."
  (flet ((among (entries)
           (find-if (lambda (entry) (and entry (equalp (tuatara.io:listed-octets entry) octets))) entries)))
    (unless (among (tuatara.buffer:buffer-local buffer 'list-entries #()))
      (let* ((entry (among (rimu-listing-entries (rimu-list-listing buffer))))
             (out (tuatara.buffer:buffer-local buffer 'rimu-taken-out))
             (name (rimu-place-told (if entry (tuatara.io:listed-name entry) (tuatara.text:octets-string octets)))))
        (cond ((null entry)
               (when (keys-playing-p) (message "~a is not in this list" name)))
              ((and out (gethash octets out))
               (message "~a is there, its line taken out: \\<rimu-mode>\\[revert-buffer] shows it" name))
              ((and (rimu-dotfile-name-p octets) (not (tuatara.buffer:buffer-local buffer 'rimu-dotfiles)))
               (message "~a is there, but hidden: \\<rimu-mode>\\[rimu-toggle-dotfiles] shows names starting with a dot"
                        name))
              (t
               ;; not known yet while the filters are being worked out
               (message "~a is there, but a search filter ~:[may hide~;hides~] it"
                        name (filter-left (list-filtering buffer) 0))))
        (note-command-failed)))))

(defvar *rimu-working-on* '()
  "While a play of recorded keys waits for work on files, their paths: that point of a
list was on one of them that is gone does not stop the play (RIMU-CHECK-POINT-IN-PLAY).")

(defun rimu-check-point-in-play (buffer file)
  "While recorded keys play, stop the play, saying why, when FILE, which point of the
rimu list BUFFER was on, or NIL, is no longer in what was just read, and no work waited
for took it away (*RIMU-WORKING-ON*): the next key would act on another. A file there
still but not shown, as after \\<rimu-mode>\\[rimu-take-out-lines], stops nothing.
Complexity: O(entries) once point's file is not shown."
  (when (and file
             (not (tuatara.buffer:buffer-local buffer 'rimu-preview-buffer))
             (not (equal file (rimu-file-at-point buffer)))
             (not (find (rimu-name-here buffer file) (rimu-listing-entries (rimu-list-listing buffer))
                        :key #'tuatara.io:listed-octets :test #'equalp))
             (notany (lambda (path)
                       (let ((path (string-right-trim "/" path)))
                         (or (string= path file) (uiop:string-prefix-p (concatenate 'string path "/") file))))
                     *rimu-working-on*))
    (message "~a is no longer in the list" (rimu-place-told (tuatara.io:native-file-name file)))
    (note-command-failed)))

(defun rimu-take-in (buffer job)
  "Show in the rimu list BUFFER what JOB read and laid out, unless a later job
took its place or the buffer was killed meanwhile; how long laying it out and
showing it took is noted for the list (RIMU-LAY-OUT-REST). When JOB was to put
point on an entry and no line shows it, RIMU-SAY-NOT-SHOWN tells. What JOB read
before files were changed from here (RIMU-KEEP-READING) is not shown: it holds
their old names, and the directory is read again in its place. The first read of a
list is shown all the same, so that asking again never keeps a long directory from
being seen."
  (when (and (live-buffer-p buffer)
             (eql (rimu-job-generation job) (tuatara.buffer:buffer-local buffer 'rimu-generation)))
    (when (and (tuatara.buffer:buffer-local buffer 'rimu-read-again)
               (tuatara.buffer:buffer-local buffer 'rimu-listing)
               (null (rimu-job-reason job)))
      (rimu-update buffer :reread t :wait nil)
      (return-from rimu-take-in))
    ;; watched from now on, when it is another directory than before
    (directories-followed-changed)
    (if (rimu-job-reason job)
        (progn
          (setf (tuatara.buffer:buffer-local buffer 'rimu-job) nil)
          ;; a list still showing that it is being read shows why it was not
          (when (null (tuatara.buffer:buffer-local buffer 'rimu-listing))
            (rimu-show-layout buffer (rimu-reading-layout (rimu-list-directory buffer)
                                                          (format nil "Could not list it: ~a"
                                                                  (escape-controls (rimu-job-reason job))))
                              nil :fresh t))
          (message "Could not list ~a: ~a~:[~;; the list shows it as last read~]" (rimu-list-directory buffer)
                   (rimu-job-reason job) (tuatara.buffer:buffer-local buffer 'rimu-listing))
          (when (eq buffer (current-buffer)) (note-command-failed)))
        (let ((read (rimu-listing-directory (rimu-job-listing job))))
          ;; a source may find where the directory is, from the root, only as it reads it
          (when (and (rimu-source buffer) (string/= read (rimu-list-directory buffer)))
            (rimu-take-directory buffer read)
            (setf (tuatara.buffer:buffer-name buffer)
                  (tuatara.buffer:unique-buffer-name (rimu-source-buffer-name (rimu-source buffer) read))))
          ;; the listing the list's before the job is no longer, as a column's walk asks for either
          (setf (tuatara.buffer:buffer-local buffer 'rimu-listing) (rimu-job-listing job)
                (tuatara.buffer:buffer-local buffer 'rimu-job) nil)
          (let ((start (get-internal-real-time))
                ;; where point is told to go, that is looked at (RIMU-SAY-NOT-SHOWN)
                (file (and (keys-playing-p) (not (rimu-job-fresh job)) (not (rimu-job-point-on job))
                           (rimu-file-at-point buffer))))
            (rimu-show-layout buffer (rimu-job-layout job) (rimu-job-point-on job)
                              :fresh (rimu-job-fresh job) :gone (rimu-job-gone job))
            (rimu-check-point-in-play buffer file)
            (setf (tuatara.buffer:buffer-local buffer 'rimu-lay-out-seconds)
                  (+ (rimu-job-seconds job) (tuatara.runtime:seconds-since start))))
          (when (rimu-source buffer)
            (rimu-source-shown (rimu-source buffer) buffer))
          (when (and (rimu-job-point-on job) (eq buffer (current-buffer)))
            (rimu-say-not-shown buffer (rimu-job-point-on job)))))))

(defun rimu-list-awaits-p (buffer entries &optional (while-reading t))
  "True when the rimu list BUFFER holds ENTRIES, the vector of a listing's
entries, or its job is laying them out; and WHILE-READING, true as standard,
when its job is still reading its directory, so may come to hold them."
  (let ((listing (rimu-list-listing buffer))
        (job (rimu-list-job buffer)))
    (or (and listing (eq (rimu-listing-entries listing) entries))
        (and job
             (let ((read (rimu-job-listing job)))
               (if read
                   (eq (rimu-listing-entries read) entries)
                   while-reading))))))

(defun rimu-show-ready ()
  "Show the texts of columns found in the background (RIMU-COLUMN-READY) in
the lists showing the entries they are for, but for those a waiting question
is about, kept for once it is answered (BUFFER-HELD-BY-QUESTION-P). A list
being read or laid out just then is laid out again once that is over
\(RIMU-LAY-OUT-AGAIN), not in its place. Texts no list holds, lays out or may
come to hold (RIMU-LIST-AWAITS-P) are dropped. For each batch of texts, the
work here is a look at each buffer; the laying out is done in the background."
  (let ((ready (sb-thread:with-mutex (*rimu-ready-lock*) (shiftf *rimu-ready* '())))
        (unshown '()))
    (loop for item in (reverse ready)
          for (name entries cells) = item
          do (unless (plusp (loop for buffer in tuatara.buffer:*buffers*
                                  for listing = (and (rimu-list-p buffer)
                                                     (rimu-list-listing buffer))
                                  when (and listing (eq (rimu-listing-entries listing) entries)
                                            (not (buffer-held-by-question-p buffer)))
                                    do (if cells
                                           (setf (gethash name (rimu-listing-cells listing)) cells)
                                           (remhash name (rimu-listing-cells listing)))
                                       (if (rimu-list-job buffer)
                                           (rimu-flag-list buffer 'rimu-lay-out-again)
                                           (rimu-update buffer :wait nil))
                                    and count t))
               (push item unshown)))
    ;; kept for a list read in the background and not shown yet, or one a waiting question is about, unless texts
    ;; for the same column and entries were given since
    (let ((awaited (remove-if-not (lambda (item)
                                    (some (lambda (buffer)
                                            (and (rimu-list-p buffer) (rimu-list-awaits-p buffer (second item))))
                                          tuatara.buffer:*buffers*))
                                  unshown)))
      (when awaited
        (sb-thread:with-mutex (*rimu-ready-lock*)
          (dolist (item awaited)
            (unless (find-if (lambda (later) (and (eq (first later) (first item)) (eq (second later) (second item))))
                             *rimu-ready*)
              (setf *rimu-ready* (append *rimu-ready* (list item))))))))))

(defun rimu-pending-p ()
  "True when a column is being found in the background: a thread of
RIMU-COLUMN-IN-BACKGROUND runs, or a list shown waits for texts its column
said were :PENDING. Only the listings a column said that for are looked at
\(*RIMU-PENDING-LISTINGS*), each forgotten once it waits for none: nothing is
done while there are none."
  (or (plusp *rimu-columns-running*)
      (and (plusp (hash-table-count *rimu-pending-listings*))
           (let ((waiting nil))
             (dolist (listing (sb-ext:with-locked-hash-table (*rimu-pending-listings*)
                                (loop for listing being the hash-keys of *rimu-pending-listings* collect listing)))
               (cond ((not (let ((table (rimu-listing-cells listing)))
                             (sb-ext:with-locked-hash-table (table)
                               (loop for cells being the hash-values of table thereis (eq cells :pending)))))
                      (remhash listing *rimu-pending-listings*))
                     ((and (not waiting)
                           (some (lambda (buffer) (and (rimu-list-p buffer) (eq (rimu-list-listing buffer) listing)))
                                 tuatara.buffer:*buffers*))
                      (setf waiting t))))
             waiting))))

(defun rimu-shows-its-directory-p (list)
  "True when what the rimu list LIST last read is of the directory it is on
now, not of one it is leaving while that is read."
  (let ((listing (rimu-list-listing list)))
    (and listing (string= (rimu-listing-directory listing) (rimu-list-directory list)))))

(defun rimu-watched-directories ()
  "The directories of the lists shown, to be watched on disk while
*RIMU-FOLLOW-CHANGES* is true; one still being read for the first time not
yet, for what changes in it meanwhile is told of as its watch begins
\(RIMU-DIRECTORY-READ-AT)."
  (and *rimu-follow-changes*
       (loop for buffer in tuatara.buffer:*buffers*
             when (and (rimu-list-p buffer) (not (rimu-source buffer)) (not (rimu-given-elsewhere-p buffer))
                        (or (rimu-shows-its-directory-p buffer) (not (rimu-list-job buffer))))
               collect (rimu-list-directory buffer))))

(defun rimu-directory-read-at (directory)
  "The stamp DIRECTORY, a native name, had when the list showing it was read;
NIL while it is still being read, and when lists read at different stamps
show it."
  (let ((stamp nil))
    (do-rimu-lists (list)
      (when (string= directory (rimu-list-directory list))
        (let ((read (and (rimu-shows-its-directory-p list) (rimu-listing-stamp (rimu-list-listing list)))))
          (if (and read (or (null stamp) (tuatara.io:same-state-p stamp read)))
              (setf stamp read)
              (return-from rimu-directory-read-at nil)))))
    stamp))

(defvar *rimu-flagged* '()
  "The rimu lists that have a flag set for RIMU-UPDATE-FLAGGED (RIMU-FLAG-LIST):
only these are looked at as each tick updates the lists flagged.")

(defun rimu-flag-list (list flag)
  "Set the buffer-local FLAG of LIST, a rimu list (RIMU-DISK-CHANGED,
RIMU-READ-AGAIN or RIMU-LAY-OUT-AGAIN), for RIMU-UPDATE-FLAGGED to update it."
  (setf (tuatara.buffer:buffer-local list flag) t)
  (pushnew list *rimu-flagged*))

(defun rimu-directories-changed (changed)
  "Note that the lists of the directories CHANGED (native names) are to be read
again, and read them (RIMU-FOLLOW-DISK); the sizes kept of those directories
and of those above them are forgotten (RIMU-FORGET-SIZES)."
  (rimu-forget-sizes changed)
  (do-rimu-lists (list)
    (when (member (rimu-list-directory list) changed :test #'string=)
      (rimu-flag-list list 'rimu-disk-changed)))
  (rimu-follow-disk))

(defun rimu-update-flagged (flag &key reread)
  "Update, in the background, the lists whose buffer-local FLAG is true, the
flag cleared (RIMU-UPDATE), read again with REREAD, else laid out again; a
list being read just then, or one a waiting question is about, once that is
over. Only the lists flagged are looked at (*RIMU-FLAGGED*)."
  (dolist (list (copy-list *rimu-flagged*))
    (cond ((not (live-buffer-p list))
           (setf *rimu-flagged* (remove list *rimu-flagged*)))
          ((and (tuatara.buffer:buffer-local list flag)
                (not (rimu-list-job list))
                (not (buffer-held-by-question-p list)))
           (setf (tuatara.buffer:buffer-local list flag) nil)
           (rimu-update list :reread reread :wait nil)))
    (unless (or (tuatara.buffer:buffer-local list 'rimu-disk-changed)
                (tuatara.buffer:buffer-local list 'rimu-read-again)
                (tuatara.buffer:buffer-local list 'rimu-lay-out-again))
      (setf *rimu-flagged* (remove list *rimu-flagged*)))))

(defun rimu-follow-disk ()
  "Read again, in the background, the lists whose directory changed on disk
\(*RIMU-FOLLOW-CHANGES*), point and marks kept (RIMU-UPDATE-FLAGGED)."
  (when *rimu-follow-changes*
    (rimu-update-flagged 'rimu-disk-changed :reread t)))

(defun rimu-take-in-read ()
  "Show the rimu lists whose directories were read or laid out in the background
\(RIMU-TAKE-IN), but for those a waiting question is about."
  (dolist (buffer (copy-list *rimu-waiting*))
    (let ((job (and (live-buffer-p buffer) (rimu-list-job buffer))))
      (when (or (null job) (and (published (rimu-job-done job)) (not (buffer-held-by-question-p buffer))))
        (setf *rimu-waiting* (remove buffer *rimu-waiting*))
        (when job (rimu-take-in buffer job))))))

(defun rimu-list-reading (&optional (lists *rimu-waiting*))
  "The job of one of LISTS, rimu lists, being read or laid out in the background, or NIL
when there is none, but for those done for a list a waiting question is about."
  (loop for buffer in lists
        for job = (and (live-buffer-p buffer) (rimu-list-job buffer))
        when (and job (not (and (rimu-job-done job) (buffer-held-by-question-p buffer))))
          return job))

(defun rimu-update-asked ()
  "Read again the rimu lists asked for while they were being read, and lay out
again those marked or given the texts of a column meanwhile (RIMU-SET-MARK,
RIMU-SHOW-READY), and the narrowed ones whose marks changed line by line, so that
the whole list shows them too."
  (rimu-update-flagged 'rimu-read-again :reread t)
  (rimu-update-flagged 'rimu-lay-out-again))

(defun rimu-lists-touched (paths)
  "The rimu lists work on PATHS may change: the current buffer, those of files found, and
those of a directory any of PATHS is in, is, or holds. Complexity: O(PATHS and buffers)."
  (let ((directories (make-hash-table :test 'equal)))
    ;; T for one whose lists below are touched too
    (dolist (path paths)
      (setf (gethash (string-right-trim "/" (tuatara.io:parent-path path)) directories) :itself))
    (dolist (path paths)
      (setf (gethash (string-right-trim "/" path) directories) t))
    (remove-if-not (lambda (buffer)
                     (and (rimu-list-p buffer)
                          (or (eq buffer (current-buffer))
                              (rimu-found-p buffer)
                              (let ((directory (string-right-trim "/" (rimu-list-directory buffer))))
                                (or (gethash directory directories)
                                    (call-with-each-above directory
                                                          (lambda (above rest)
                                                            (declare (ignore rest))
                                                            (eq t (gethash above directories)))))))))
                   tuatara.buffer:*buffers*)))

(defun rimu-await-lists (&optional paths)
  "While recorded keys play, wait until the current list, and those work on PATHS may
have changed (RIMU-LISTS-TOUCHED), show what is being read of their directories, so that
the next key acts on the list as it then is, \\`C-g' stopping the play (WAIT-IN-PLAY).
Another list, of a slow machine as it may be, is not waited for."
  (let ((lists (rimu-lists-touched paths)))
    (wait-in-play (lambda ()
                    (rimu-take-in-read)
                    (rimu-update-asked)
                    (null (rimu-list-reading lists)))
                  "Reading the list"
                  (lambda (seconds)
                    ;; the job may be over since it was asked
                    (let ((job (rimu-list-reading lists)))
                      (when job
                        (sb-thread:join-thread (rimu-job-thread job) :timeout seconds :default nil)))))))

(defvar *rimu-following* nil
  "Whether *RIMU-FOLLOW-CHANGES* had the lists' directories watched when RIMU-TICK last looked.")

(defun rimu-tick (editor)
  "Tick function: show the lists whose directories were read in the
background, the texts of columns found there, and the preview, but for the
lists a waiting question is about, shown once it is answered
\(BUFFER-HELD-BY-QUESTION-P); T while something is read or a column is
found, the seconds until the preview is due, or NIL."
  (setf *rimu-editor* editor)
  (unless (eq *rimu-following* (and *rimu-follow-changes* t))
    (setf *rimu-following* (and *rimu-follow-changes* t))
    (directories-followed-changed))
  (rimu-take-in-read)
  ;; after the lists taken in, so that the texts found for what they read show at once
  (when *rimu-ready* (rimu-show-ready))
  (rimu-follow-disk)
  (rimu-update-asked)
  (let ((preview (rimu-preview-tick editor)))
    ;; a list laid out again just now, for texts shown or a change followed, counts too
    (cond ((or (eq preview t) (rimu-pending-p) (rimu-list-reading)) t)
          (t preview))))

(defun rimu-entry-mark (buffer entry marks)
  "The mark ENTRY of the rimu list BUFFER has among MARKS (RIMU-MARKS), its
key (RIMU-MARK-KEY) made once for each entry listed."
  (let* ((listing (rimu-list-listing buffer))
         (directory (rimu-list-directory buffer))
         (key (if (and listing (equal directory (rimu-listing-directory listing)))
                  (let ((keys (rimu-listing-mark-keys listing)))
                    (or (gethash entry keys) (setf (gethash entry keys) (rimu-mark-key directory entry))))
                  (rimu-mark-key directory entry))))
    (gethash key marks)))

(defmethod mode-syntax-highlights ((mode rimu-mode) buffer rows)
  "The faces of a rimu list's rows ROWS: those it was laid out with, and the
mark and name of each entry marked since in the face of its mark."
  (let ((layout (tuatara.buffer:buffer-local buffer 'rimu-layout)))
    (when layout
      (list (loop for (from . to) in (tuatara.display:shown-ranges rows :buffer buffer)
                  nconc (made-spans-between buffer from to)
                  ;; marks given since the list was laid out: the mark and the name in its face
                  nconc (let ((marks (tuatara.buffer:buffer-local buffer 'rimu-marks)))
                          (when (and marks (plusp (hash-table-count marks)))
                            (loop for line from (tuatara.buffer:buffer-line-number buffer from)
                                    to (tuatara.buffer:buffer-line-number buffer (max from (1- to)))
                                  for entry = (list-line-entry buffer line)
                                  for mark = (and entry (rimu-entry-mark buffer entry marks))
                                  when mark
                                    collect (let ((start (tuatara.buffer:buffer-goto-line buffer line)))
                                              (list start (1+ start) (list-mark-face mark)))
                                    and collect (let ((name (rimu-line-position buffer line)))
                                                  (list name
                                                        (tuatara.buffer:buffer-line-end buffer name)
                                                        (list-mark-face mark)))))))))))

(defmethod mode-file-name-at-point ((mode rimu-mode) buffer)
  "The file or directory of the entry on point's line in a rimu list, else the
directory it lists, for the commands that offer a file name."
  (let ((entry (list-entry-at buffer (tuatara.buffer:buffer-point buffer)))
        (directory (rimu-list-directory buffer)))
    (cond ((null entry) directory)
          ((rimu-dots-p entry)
           (if (= (length (tuatara.io:listed-octets entry)) 1) directory (tuatara.io:parent-path directory)))
          (t (rimu-path directory entry)))))

(defmethod mode-line-extra ((mode rimu-mode) buffer)
  "What the mode line says of a rimu list's order: by time or by name."
  (if (eq (tuatara.buffer:buffer-local buffer 'rimu-sort) :time) "by time" "by name"))

;;; Commands

(defun rimu-show-nearest (directory &key point-on)
  "List with rimu DIRECTORY, or where it is gone the nearest directory above it
that is there; point on the entry whose name is the octets POINT-ON when it
is DIRECTORY's."
  (let ((place (tuatara.io:nearest-directory directory :including-self t)))
    (rimu-show-directory place :point-on (and (string= (string-right-trim "/" place) (string-right-trim "/" directory))
                                              point-on))))

(defun rimu-plain-list-of (directory &optional safe)
  "The plain rimu list (RIMU-PLAIN-LIST-P) of DIRECTORY, a native name ending
in /, when there is one: one opened safely with SAFE, else one opened as
usual."
  (find-if (lambda (b)
             (and (rimu-plain-list-p b)
                  (equal (rimu-list-directory b) directory)
                  (eq (and safe t) (and (tuatara.io:safe-visit-p b) t))))
           tuatara.buffer:*buffers*))

(defun rimu-directory-name (path)
  "PATH, the name of a directory here or on another machine, as a rimu list
keeps it: ending in /, no . or .. in it."
  (if (remote-name-p path) (remote-directory-name path) (directory-name path :clean t)))

(defvar *rimu-going-back* nil
  "True while a list goes back to a directory it listed before
\(\\<rimu-mode>\\[rimu-last-directory]), where names starting with a dot stay hidden
once you hid them, though point was on one.")

(defun rimu-show-name-with-dot (buffer octets)
  "Have the rimu list BUFFER show the names starting with a dot from now on when
OCTETS, the name point is to go to, or NIL, is one. A list that only goes back
there (*RIMU-GOING-BACK*) is left as it is, unless it is new and has shown
nothing yet: nobody hid them in it."
  (when (and octets (rimu-dotfile-name-p octets)
             (or (not *rimu-going-back*) (null (tuatara.buffer:buffer-local buffer 'rimu-layout))))
    (setf (tuatara.buffer:buffer-local buffer 'rimu-dotfiles) t)))

(defun rimu-show-directory (path &key point-on other show safe root back)
  "List the directory at PATH with rimu: in the list of it there is, opened
safely or not as this one is, else in a new one; in the selected window, or
with OTHER in another, or as SHOW, a function of the list, shows it; point on
the entry whose name is the octets POINT-ON, names starting with a dot shown
in the list from then on when that is one, but in a list that only goes back
there (RIMU-SHOW-NAME-WITH-DOT); when a search filter hides it or its line was
taken out, that is said (RIMU-SAY-NOT-SHOWN). With SAFE the list is opened
safely: what is opened from it opens safely, its preview shows files as they
are opened safely, and it shows no git column or sizes. With ROOT, a
directory at or above PATH, \\<rimu-mode>\\[rimu-up] there goes back to BACK,
the buffer the list was opened from, instead of the directory above. A
directory on another machine (/ssh:HOST:/directory/) is listed through SFTP
\(REMOTE-RIMU-LIST), whether it is one found once it is read. Returns the
list, or NIL (said) when PATH is no directory."
  (check-no-link-in-evidence path)
  (let* ((remote (remote-name-p path))
         (directory (rimu-directory-name path))
         (stamp (and (not remote) (tuatara.io:path-stamp directory :failure nil))))
    (cond ((and (not remote) (not (and stamp (eq (tuatara.io:stamp-kind stamp) :directory))))
           (if stamp
               (message "~a is not a directory" (abbreviated-path (string-right-trim "/" directory)))
               (message "No directory ~a" (abbreviated-path directory)))
           (note-command-failed)
           nil)
          (t (let ((buffer (if remote
                               (remote-rimu-list directory safe)
                               (or (rimu-plain-list-of directory safe)
                                   (rimu-make-list directory)))))
               (when safe (setf (tuatara.io:safe-visit-p buffer) t))
               (rimu-show-name-with-dot buffer point-on)
               (when root
                 (setf (tuatara.buffer:buffer-local buffer 'rimu-root) (directory-name root :clean t)
                       (tuatara.buffer:buffer-local buffer 'rimu-back) back))
               (cond (show (funcall show buffer))
                     (other (pop-to-buffer buffer :other t))
                     (t (show-buffer buffer)))
               (rimu-update buffer :reread t :point-on point-on
                                   :fresh (null (tuatara.buffer:buffer-local buffer 'rimu-layout)))
               buffer)))))

(defun rimu-list-of-project (directory)
  "The rimu list used last that lists a directory of the project DIRECTORY is in
\(PROJECT-ROOT), or of no project when it is in none; not a preview's list,
one of files found or one opened safely. NIL when there is none."
  (let ((root (project-root directory)))
    (find-if (lambda (b)
               (and (live-buffer-p b) (rimu-plain-list-p b) (not (tuatara.io:safe-visit-p b))
                    (equal root (project-root (rimu-list-directory b)))))
             (append *buffer-order* (remove-if (lambda (b) (member b *buffer-order*)) tuatara.buffer:*buffers*)))))

(defun rimu-show-in-project (directory &key point-on show safe)
  "List DIRECTORY with rimu as RIMU-SHOW-DIRECTORY does (SHOW and POINT-ON as
it takes them), but with *RIMU-REUSE-LISTS*, when no list lists it yet, in the
list of its project used last (RIMU-LIST-OF-PROJECT), moved there; with SAFE
in a list of its own, opened safely. Returns the list, or NIL (said) when
DIRECTORY is no directory."
  (check-no-link-in-evidence directory)
  (let* ((directory (directory-name directory :clean t))
         (reused (and *rimu-reuse-lists* (not safe)
                      (eq :directory (tuatara.io:path-kind directory))
                      (not (rimu-plain-list-of directory))
                      (rimu-list-of-project directory))))
    (if reused
        (progn (if show (funcall show reused) (show-buffer reused))
               (rimu-enter reused directory :point-on point-on)
               reused)
        (rimu-show-directory directory :point-on point-on :show show :safe safe))))

(defun rimu-visit-directory (path show)
  "Show the directory at PATH as its rimu list, with SHOW, a function of the
list, when it is a directory: what visiting a directory gives (tuatara
~/src/ in a terminal), opened safely when it is visited safely
\(*VISITING-SAFELY*). Returns the list, or NIL for a file visited as usual."
  (let ((native (ignoring-errors-reported ("finding the directory ~a" path)
                  (tuatara.io:native (tuatara.io:expand-path path)))))
    (when (and native (eq :directory (tuatara.io:path-kind native)))
      (rimu-show-directory native :show show :safe *visiting-safely*))))

(defun rimu-enter-elsewhere (buffer directory point-on)
  "List DIRECTORY, in another project than the rimu list BUFFER's, or on
another machine, in another list in BUFFER's place, BUFFER left listing what
it lists: the list of DIRECTORY there is, else one of its project
\(RIMU-SHOW-IN-PROJECT), else a new one, point on the entry whose name is the
octets POINT-ON; \\<rimu-mode>\\[rimu-last-directory] there comes back to
BUFFER's directory."
  (let* ((leaving (rimu-list-directory buffer))
         (entry (list-entry-at buffer (tuatara.buffer:buffer-point buffer)))
         (safe (tuatara.io:safe-visit-p buffer))
         (list (if (remote-name-p directory)
                   (rimu-show-directory directory :point-on point-on :safe safe)
                   (rimu-show-in-project directory :point-on point-on :safe safe))))
    (when list
      (setf (tuatara.buffer:buffer-local list 'rimu-last-directory)
            (cons leaving (and entry (tuatara.io:listed-octets entry)))))
    list))

(defun rimu-enter (buffer directory &key point-on)
  "Make the rimu list BUFFER list DIRECTORY (a native name ending in /) in
place of the one it lists, named after it, point on the entry whose name is the
octets POINT-ON. The directory it leaves is kept, with the entry point was on,
for \\<rimu-mode>\\[rimu-last-directory]; its marks stay with their files
\(RIMU-MARKED-ELSEWHERE), and the lines taken out of it come back, as does
everything the search filters (\\[search-filter-regex]) hid: the filters go,
another directory being listed whole. A DIRECTORY of another project
\(PROJECT-ROOT), in a project when the list is in none or the other way about,
or on another machine, is listed in another list instead
\(RIMU-ENTER-ELSEWHERE): a list stays in its project and on its machine. So is
any directory entered from a list of files given with some on other machines,
which stays as it is. One reached by a link in evidence is refused
\(CHECK-NO-LINK-IN-EVIDENCE). A place on another machine still looked for
from the list is given up (RIMU-STOP-GOING). Names starting with a dot are shown
from then on when POINT-ON is one (RIMU-SHOW-NAME-WITH-DOT)."
  (check-no-link-in-evidence directory)
  (rimu-stop-going buffer)
  (let ((leaving (rimu-list-directory buffer)))
    (flet ((machine (name)
             (and (remote-name-p name) (remote-name-host name))))
      (when (and leaving
                 (or (rimu-given-elsewhere-p buffer)
                     (not (equal (machine leaving) (machine directory)))
                     (and (not (rimu-source buffer)) (not (equal (project-root leaving) (project-root directory))))))
        (return-from rimu-enter (rimu-enter-elsewhere buffer directory point-on))))
    (when (and leaving (not (string= leaving directory)))
      (setf (tuatara.buffer:buffer-local buffer 'rimu-last-directory)
            (cons leaving (let ((entry (list-entry-at buffer (tuatara.buffer:buffer-point buffer))))
                            (and entry (tuatara.io:listed-octets entry)))))
      ;; the lines taken out and the filters go; the marks stay with their files
      (let ((table (tuatara.buffer:buffer-local buffer 'rimu-taken-out)))
        (when table (clrhash table)))
      (drop-search-filters buffer)))
  (rimu-forget-found buffer)
  (rimu-show-name-with-dot buffer point-on)
  (rimu-take-directory buffer directory)
  (setf (tuatara.buffer:buffer-local buffer 'rimu-listing) nil)
  (let ((name (if (rimu-source buffer)
                  (rimu-source-buffer-name (rimu-source buffer) directory)
                  (rimu-buffer-name directory))))
    (unless (string= (tuatara.buffer:buffer-name buffer) name)
      (setf (tuatara.buffer:buffer-name buffer) (tuatara.buffer:unique-buffer-name name))))
  (rimu-update buffer :reread t :point-on point-on :fresh t))

(define-command rimu ()
  "List a directory with rimu, asked for with completion from the directory of the
path chosen last in a question for a path, else the current buffer's: its
name, then its entries a line each, directories first.
\\<rimu-mode>\\[rimu-open] opens the entry on the line, a directory in the same
list, \\[rimu-up] goes up; \\[rimu-toggle-details] shows the details
\(permissions, links, owner, group, size, time), \\[rimu-toggle-dotfiles] the names
starting with a dot, \\[list-toggle-preview] the preview beside the list. See
rimu-mode for its keys."
  (let ((chosen (read-directory-path "Rimu (directory): " :note nil)))
    (when chosen (note-visited-path chosen (rimu-show-directory chosen) :directory t))))

(define-command rimu-other-frame (:cursors :once)
  "List a directory with rimu in another frame and work in it, the directory asked
for as \\[rimu] asks."
  (let ((chosen (read-directory-path "Rimu in other frame (directory): " :note nil)))
    (when chosen
      (note-visited-path chosen
                         (rimu-show-directory chosen :show (lambda (buffer) (open-frame *editor* :buffer buffer)))
                         :directory t))))

(define-command rimu-jump (:cursors :once)
  "List the directory of the current buffer's file with rimu, point on the
file, the directory on the other machine for a file there; a buffer with no
file lists the directory it stands in. In a rimu list, go up to the
directory holding its own (\\<rimu-mode>\\[rimu-up]). From a buffer opened
safely, the list is opened safely."
  (let* ((buffer (current-buffer))
         (file (buffer-visited-name buffer))
         (safe (tuatara.io:safe-visit-p buffer)))
    (cond ((rimu-list-p buffer) (rimu-up))
          (file (rimu-show-file file :safe safe))
          (t (rimu-show-directory (tuatara.io:native (buffer-directory buffer)) :safe safe)))))

(defun rimu-show-file (path &key safe)
  "List the directory of the file at PATH with rimu, in the selected window,
point on the file, opened safely with SAFE; returns the list."
  (rimu-show-directory (tuatara.io:parent-path path)
                       :point-on (tuatara.text:string-octets (tuatara.io:native-file-name path))
                       :safe safe))

(define-command rimu-up (:cursors :once)
  "List the directory holding this one, in this list, point on the one left;
in a list of files found, list the directory they were found in, opened
safely when the list is. At the top of a list opened from somewhere with a top
of its own, a package's directory opened from the package manager, go back
there."
  (let* ((buffer (current-buffer))
         (directory (rimu-list-directory buffer))
         (parent (and (string/= directory "/") (tuatara.io:parent-path directory)))
         (back (tuatara.buffer:buffer-local buffer 'rimu-back)))
    (cond
      ((rimu-found-p buffer) (rimu-show-directory directory :safe (tuatara.io:safe-visit-p buffer)))
      ((and (rimu-source buffer) (string= directory (rimu-source-top (rimu-source buffer))))
       (refuse "~a is the top of this list" (abbreviated-path directory)))
      ((equal directory (tuatara.buffer:buffer-local buffer 'rimu-root))
       (if (live-buffer-p back)
           (show-buffer back)
           (refuse "~a is the top of this list" (abbreviated-path directory))))
      ((null parent)
       (refuse "/ has nothing above it"))
      (t (rimu-enter buffer parent :point-on (tuatara.text:string-octets (tuatara.io:native-file-name directory)))))))

(defun rimu-unopenable-reason (entry)
  "Why ENTRY of a rimu list is not opened, a sentence with no full stop, its
names' control characters written out (ESCAPE-CONTROLS); NIL when it can be:
an entry that could not be examined, a link in evidence, which is not read, one
that leads nowhere or where nothing could be examined, a named pipe, a socket or
a device."
  (let ((name (escape-controls (tuatara.io:listed-name entry)))
        (target (escape-controls (or (tuatara.io:listed-target entry) "")))
        (kind (rimu-leads-to entry)))
    (cond ((null (tuatara.io:listed-stamp entry)) (format nil "~a could not be examined" name))
          ((tuatara.io:listed-unread entry)
           (format nil "~a is ~a: open what it leads to, by its own path" name (tuatara.io:listed-unread entry)))
          ((and (null kind) (tuatara.io:listed-target-failure entry))
           (format nil "where ~a leads could not be examined (~a)~:[: ~a~;~]"
                   name (escape-controls (tuatara.io:listed-target-failure entry)) (string= target "") target))
          ((null kind) (format nil "~a leads nowhere: ~a" name target))
          ((not (member kind '(:directory :regular)))
           (format nil "~a is ~a; rimu does not open it" name (tuatara.io:kind-words kind))))))

(defun rimu-open-entry (entry where &key safe)
  "Open ENTRY of the current rimu list: a directory in the list itself (WHERE
:HERE) or in another list in another window (:DISPLAY, the list staying
selected); a file visited as \\[find-file] visits it, safely where that would be
or with SAFE, and shown there, a quick edit beside the list ending first
\(asking whether to save). A named pipe, a socket, a device and a link leading
nowhere are not opened: what they are is said. In a list of files found, a
directory is listed in a list of its own, the files found kept; so is one
opened with SAFE from a list opened as usual, which stays so. In a list opened
safely, everything opens safely."
  (let* ((buffer (current-buffer))
         (why (and entry (rimu-unopenable-reason entry)))
         (safe-list (and (tuatara.io:safe-visit-p buffer) t)))
    (cond ((null entry) (refuse "No file on this line"))
          ((and (rimu-dots-p entry) (eq where :here) (or safe-list (not safe)))
           (if (= (length (tuatara.io:listed-octets entry)) 1) (rimu-refill buffer) (rimu-up)))
          (why (refuse "~a" why))
          (t (rimu-source-open (rimu-source buffer) buffer entry where (or safe-list (and safe t)))))))

(defmethod rimu-source-open (source buffer entry where safe)
  "An entry of the disk, or of another machine, whose names say where they are."
  (let ((path (rimu-path (rimu-list-directory buffer) entry)))
    (cond ((not (rimu-directory-p entry))
           (when (eq where :here)
             (rimu-end-quick-edit-first))
           (visit-path path :safe safe
                            :show (ecase where
                                    (:here #'show-buffer)
                                    (:display #'rimu-display-show))))
          ((eq where :display) (rimu-show-directory path :show #'rimu-display-show :safe safe))
          ((or (rimu-found-p buffer) (and safe (not (tuatara.io:safe-visit-p buffer))))
           (rimu-show-directory path :safe safe))
          (t (rimu-enter buffer (rimu-directory-name path))))))

(define-command rimu-open (:cursors :once)
  "Open the entry on the current line: a directory is listed in its place in
this list; a file is visited as \\[find-file] visits it, safely where that would
be, and with a prefix argument (\\[universal-argument]) safely always, a
directory then in a list of its own. A named pipe, a socket or a device is not
opened; rimu says what it is."
  (rimu-open-entry (list-entry-at) :here :safe (and (prefix-argument) t)))

(define-command rimu-display (:cursors :once)
  "Show the entry on the current line in another window, staying in the list:
a directory in a list of its own, a file as \\<rimu-mode>\\[rimu-open] opens it. With
the preview on, it is shown in the preview's window, in place of the preview
until point moves on; a quick edit there ends first (asking whether to save)."
  (rimu-end-quick-edit-first)
  (rimu-open-entry (list-entry-at) :display :safe (and (prefix-argument) t)))

(defun rimu-goto-line (buffer line)
  "Put point on the name of the entry on LINE of the rimu list BUFFER."
  (setf (tuatara.buffer:buffer-point buffer) (rimu-line-position buffer line)))

(defun rimu-keep-point-on-entries (editor)
  "After each command: in the rimu list in EDITOR's selected window, point gone
below the last entry (\\[end-of-buffer], \\[next-line] on the last entry, a
list come back to) goes back to the name of the last entry. Where the last
entry is is found once for each laying out of the list, not at each command."
  (let* ((buffer (tuatara.display:window-buffer (editor-window editor)))
         (entries (and (rimu-list-p buffer) (tuatara.buffer:buffer-local buffer 'list-entries)))
         (index (and entries
                     (let ((known (tuatara.buffer:buffer-local buffer 'rimu-last-entry)))
                       (if (eq (car known) entries)
                           (cdr known)
                           (cdr (setf (tuatara.buffer:buffer-local buffer 'rimu-last-entry)
                                      (cons entries (position-if #'identity entries :from-end t))))))))
         (last (and index (+ index (tuatara.buffer:buffer-local buffer 'list-first-line 0)))))
    (when (and last (> (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer)) last))
      (rimu-goto-line buffer last))))

(define-command rimu-goto-file (:cursors :once)
  "Go to an entry of this list, its name asked for with completion; among
those the search filters leave, while they narrow the list."
  (let ((buffer (current-buffer)))
    (multiple-value-bind (entries lines) (list-shown-entries buffer)
      ;; each offered with its place, so that two names shown alike once escaped are each reached
      (let ((names (loop for entry in entries
                         for i from 0
                         collect (make-candidate (escape-controls (tuatara.io:listed-name entry)) :value i))))
        (if (null names)
            (refuse "No files in this list")
            (let ((index (completing-read "Go to file: " names :require-match t)))
              (when (integerp index) (rimu-goto-line buffer (aref lines index)))))))))

(defun rimu-say-in-short (words short)
  "Show SHORT in the echo area, which has one line, and keep WORDS, the whole of
it, in *Messages*."
  (message "~a" words)
  (echo "~a" short))

(defun rimu-show-place (place kind &key safe)
  "List PLACE, the name of a place here or on another machine, in the selected
window: a directory itself, anything else in its directory, point on it, as KIND
tells what it is, links followed (REMOTE-OR-LOCAL-KIND). When KIND is NIL,
nothing is there: that is said, nothing is listed, and recorded keys being
played stop there. SAFE is as RIMU-SHOW-DIRECTORY has it."
  (case kind
    (:directory (rimu-show-directory place :safe safe))
    ((nil) (flet ((words (place) (format nil "~a: nothing is there" place)))
             (rimu-say-in-short (words (escape-controls place)) (words (rimu-place-told place)))
             (note-command-failed)))
    (t (rimu-show-file place :safe safe))))

(defun rimu-stop-going (&optional (buffer (current-buffer)))
  "Stop looking for the place on another machine asked for in the rimu list
BUFFER (RIMU-GO-LATER), if that is under way; a keyboard-quit function too."
  (let ((job (shiftf (tuatara.buffer:buffer-local buffer 'rimu-going) nil)))
    (when job (tuatara.runtime:job-stop job))))

(defun rimu-go-later (place &key safe)
  "List PLACE, a name on another machine, as RIMU-SHOW-PLACE does, from the
current rimu list, once its server has said in the background what it is.
\\[keyboard-quit] in the list, another place asked for there or another
directory gone into gives it up (RIMU-STOP-GOING), and its answer then does and
says nothing. A place whose server does not say what it is is listed as a
directory. When the machine cannot be asked, the echo area says why, in few
words, and *Messages* keeps all of them. When the window shows another
buffer by then, it is left so, and that is said. An answer that comes at once
\(RIMU-WAIT-SECONDS) is acted on before this returns; recorded keys being played
stop there when none has come by then, or nothing could be asked, and who
records keys is told that they act on the list as it is. Refused at once for a
machine ssh cannot be given."
  (remote-name-parts place)
  (let* ((buffer (current-buffer))
         (window (current-window))
         (told (rimu-place-told place))
         (reason nil)
         (job nil)
         (asking t)
         (landing nil))
    (flet ((wanted-p ()
             ;; else it was given up, or another place asked for since
             (and (live-buffer-p buffer) (eq job (tuatara.buffer:buffer-local buffer 'rimu-going)))))
      (setf job (work-later buffer (format nil "looking for ~a" (escape-controls place))
                            (lambda ()
                              (handler-bind ((tuatara.io:file-system-error
                                               (lambda (condition) (setf reason (remote-failure-reason condition)))))
                                (let ((place (remote-name-from-root place)))
                                  (multiple-value-bind (kind untold) (remote-or-local-kind place :follow t)
                                    (list place (if untold :directory kind))))))
                            (lambda (found)
                              (flet ((land ()
                                       (when (wanted-p)
                                         (setf (tuatara.buffer:buffer-local buffer 'rimu-going) nil)
                                         (if (and (eq window (current-window)) (eq buffer (current-buffer)))
                                             (rimu-show-place (first found) (second found) :safe safe)
                                             (message "~a not listed: you went on to something else" told)))))
                                ;; an answer that comes at once is acted on by the command itself, before the next
                                ;; of the recorded keys being played, which are read before any action put off
                                (if asking (setf landing #'land) (defer-action #'land))))
                            :failed (lambda (words)
                                      (when (wanted-p)
                                        (setf (tuatara.buffer:buffer-local buffer 'rimu-going) nil)
                                        (if reason
                                            (rimu-say-in-short words (format nil "~a (~a)" reason told))
                                            (message "~a" words)))))
            (tuatara.buffer:buffer-local buffer 'rimu-going) job)
      (take-in-soon job (rimu-wait-seconds) (format nil "Looking for ~a" told))
      (setf asking nil)
      (cond (landing (funcall landing))
            ((and (keys-recording-p) (tuatara.runtime:job-running-p job))
             (rimu-say-recorded-early (format nil "still looking for ~a" told)))
            (t (note-command-failed))))))

(define-command rimu-goto-path (:cursors :once)
  "List with rimu the place a path typed or pasted names, in this window: a
directory itself, a file in its directory, point on it, not opened. The path
is asked as \\[find-file] asks one, the question empty for a path to be pasted
or typed whole. It is a path on the machine this list is of, whose entries are
offered: / is the root there, ~ your home there, and a name typed alone is taken
from this list's directory. So in a list of a directory on another machine no
path on this computer is asked for: \\[find-file] and \\[rimu] go to one. A path
/ssh:HOST:/path is on the machine it names, from any list. What another machine
has there is asked in the background, and \\[keyboard-quit] gives that up. A list
opened safely opens the next safely too. A path that names nothing is said, and
the list stays, as it does when the machine does not answer. So is a file that is
there but not shown, a search filter hiding it or its line taken out of the
list. Recorded keys being played stop at any of these, and at a machine too slow
to answer at once, as the keys after this one are for the place gone to. A link
in evidence is refused, not followed."
  (let* ((buffer (current-buffer))
         (directory (buffer-directory buffer))
         (typed (read-path (format nil "Go to path~@[ on ~a~]: "
                                   (and (remote-name-p directory) (remote-name-host directory)))
                           :initial "" :from directory))
         (place (place-from typed directory))
         (safe (tuatara.io:safe-visit-p buffer)))
    (rimu-stop-going)
    (if (remote-name-p place)
        (rimu-go-later place :safe safe)
        ;; a / after the name of a file is let pass; / alone is the root
        (let ((native (tuatara.io:clean-path (tuatara.io:native place))))
          ;; before a link is followed to see what is there: that alone changes its time of access
          (check-no-link-in-evidence (tuatara.io:native place))
          (rimu-show-place native (remote-or-local-kind native :follow t) :safe safe)))))

(defun rimu-step-directory (step)
  "Put point on the name of the next directory of this list (STEP 1) or the
one before (STEP -1); true when there is one."
  (let ((buffer (current-buffer)))
    (when (list-step-entry buffer step :test #'rimu-directory-p)
      (rimu-goto-line buffer (tuatara.buffer:buffer-line-number buffer (point)))
      t)))

(define-command rimu-next-directory (:cursors :once)
  "Go to the next directory of this list."
  (unless (rimu-step-directory 1) (refuse "No directory below")))

(define-command rimu-previous-directory (:cursors :once)
  "Go to the previous directory of this list."
  (unless (rimu-step-directory -1) (refuse "No directory above")))

(defun rimu-toggle (key on off &optional (on-value t) (off-value nil))
  "Turn the rimu list's KEY local on (ON-VALUE, T as standard) or off
\(OFF-VALUE, NIL), the other of the two it has, lay it out again, and say
which: ON or OFF."
  (let* ((buffer (current-buffer))
         (value (setf (tuatara.buffer:buffer-local buffer key)
                      (if (eql (tuatara.buffer:buffer-local buffer key) on-value) off-value on-value))))
    (rimu-update buffer)
    (message (if (eql value on-value) on off))))

(define-command rimu-toggle-details (:cursors :once)
  "Show or hide the details before each name in this list: its inode number, as
ls -i shows it, then its permissions, links, owner, group, size and when it
last changed, as ls -l shows them, and where a symbolic link leads.
*RIMU-DETAILS* says whether new lists show them."
  (rimu-toggle 'rimu-details "Details shown" "Details hidden"))

(define-command rimu-toggle-dotfiles (:cursors :once)
  "Show or hide the entries of this list whose names start with a dot, . and
.. among them. *RIMU-DOTFILES* says whether new lists show them."
  (rimu-toggle 'rimu-dotfiles "Names starting with a dot shown" "Names starting with a dot hidden"))

(define-command rimu-toggle-sort (:cursors :once)
  "Order this list by name or by time, those changed last first; the mode
line says which. *RIMU-SORT* says how new lists are ordered."
  (rimu-toggle 'rimu-sort "Sorted by time, the latest first" "Sorted by name" :time :name))

(defun rimu-refill (buffer)
  "Read the directory of the rimu list BUFFER again, point staying on its
entry, the lines taken out of it shown again (\\[revert-buffer]); in a list of
files found, find them again. The sizes kept of its directory, those under it
and those above it are forgotten, to be worked out afresh (RIMU-FORGET-SIZES)."
  (let ((out (tuatara.buffer:buffer-local buffer 'rimu-taken-out)))
    (when out (clrhash out)))
  (rimu-forget-sizes (list (rimu-list-directory buffer)) :below t)
  (if (rimu-found-p buffer)
      (rimu-start-search buffer)
      (rimu-update buffer :reread t)))

(define-command rimu-home (:cursors :once)
  "List your home directory in this list's place, or the remote one in a list
of another machine, as its server names it, asked in the background."
  (let ((home (rimu-source-home (rimu-source (current-buffer)))))
    (rimu-end-quick-edit-first)
    (rimu-enter (current-buffer) home)))

(define-command rimu-last-directory (:cursors :once)
  "List again the directory this list listed before, point on the entry it was
on; again, back to this one, as cd - goes back and forth. Each list keeps its
own; in a list of another machine it is read through the same connection, and
one on another machine than the list's is listed in a list of its own. Names
starting with a dot that you hid there stay hidden."
  (let ((last (tuatara.buffer:buffer-local (current-buffer) 'rimu-last-directory)))
    (if (null last)
        (refuse "No directory listed before in this list")
        (progn
          (rimu-end-quick-edit-first)
          (let ((*rimu-going-back* t))
            (rimu-enter (current-buffer) (car last) :point-on (cdr last)))))))

(defmethod mode-before-quit ((mode rimu-mode) buffer)
  "Leaving a rimu list (\\[quit-window]): a quick edit beside it ends first,
asking whether to save, and its preview closes."
  (declare (ignore buffer))
  (rimu-end-quick-edit-first)
  (rimu-close-preview))

(defun install-rimu (editor)
  "Bind the keys of rimu's lists, of its quick edits and those that start it.
Show what is read in the background, mark a quick edit in the mode line, keep
point on a list's entries, and have EDITOR's preview follow the list. Refuse
the commands that change files in a list opened safely, and in a list of a
directory not on the disk those it does not do (RIMU-SOURCE-REFUSAL)."
  (pushnew 'rimu-preview-follow (editor-post-command-functions editor))
  (pushnew 'rimu-keep-point-on-entries (editor-post-command-functions editor))
  (dolist (command '(rimu-copy rimu-move rimu-symlink rimu-hardlink rimu-rename list-delete-marked list-execute
                     rimu-make-directory rimu-edit-names rimu-names-finish rimu-touch rimu-make-formatted-file
                     rimu-wipe-files
                     trash-manager rimu-trash-restore rimu-trash-empty
                     gpg-encrypt-file gpg-decrypt-file gpg-sign-file
                     rimu-archive-create rimu-archive-extract rename-formatted rename-formatted-keywords))
    (pushnew command *file-changing-commands*))
  (define-keys *rimu-keymap* '(("RET" rimu-open) ("l" rimu-open) ("h" rimu-up)
                               ("o" rimu-quick-edit) ("C-o" rimu-display) ("g f" rimu-goto-file)
                               ("g p" rimu-goto-path) ("C-c p" rimu-goto-path)
                               (">" rimu-next-directory) ("<" rimu-previous-directory)
                               ("I" rimu-toggle-details) ("H" rimu-toggle-dotfiles)
                               ("s" rimu-toggle-sort) ("T" rimu-toggle-picture)
                               ("g h" rimu-home) ("g l" rimu-last-directory)))
  (commands-for-mode 'rimu-mode "a rimu list (\\[rimu])"
                     'rimu-up 'rimu-open 'rimu-quick-edit 'rimu-display 'rimu-goto-file
                     'rimu-next-directory 'rimu-previous-directory 'rimu-toggle-details 'rimu-toggle-dotfiles
                     'rimu-toggle-sort 'rimu-goto-path)
  (entry-preview-keys 'rimu-mode "a rimu list (\\[rimu])")
  (free-list-keys *rimu-keymap*)
  (define-key *rimu-quick-edit-keymap* "C-c C-c" 'rimu-quick-edit-finish)
  (define-key *rimu-quick-edit-normal-keymap* "q" 'rimu-quick-edit-finish)
  (pushnew 'rimu-quick-edit-mode-line *mode-line-functions*)
  (define-key *global-keymap* "C-x d" 'rimu)
  (define-key *global-keymap* "C-x 5 d" 'rimu-other-frame)
  (define-key *global-keymap* "C-x C-j" 'rimu-jump)
  (pushnew 'rimu-preview-hex *hex-view-functions*)
  (install-rimu-operations)
  (install-rimu-gpg)
  (install-rimu-sizes)
  (pushnew 'rimu-stop-going *keyboard-quit-functions*)
  (pushnew 'rimu-visit-directory *file-views*)
  (pushnew 'rimu-refresh-lists *paths-changed-functions*)
  (pushnew 'rimu-source-refusal *command-refusal-functions*)
  (pushnew 'rimu-tick *tick-functions*)
  (follow-directories-for 'rimu-watched-directories 'rimu-directories-changed
                          :tells t :read 'rimu-directory-read-at))
