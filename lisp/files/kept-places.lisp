;;;; lisp/files/kept-places.lisp --- Places nothing is written in, found anew for each operation.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; *EVIDENCE-DIRECTORIES* marks directories. Nothing in a marked directory
;;;; or below it is changed, by any path that leads there nor through another
;;;; name of a file (a hard link). An entry is a path, with * for the name of one
;;;; directory, or a pattern: a path with ** in it, a directory's name or a
;;;; regular expression. While one cannot be read nothing is written.
;;;;
;;;; Nothing is watched. Each operation takes one look at the disk
;;;; (PLACES-LOOK): the directories the entries match, links followed, by path
;;;; and by device and inode, and the places they are mounted at too. Its steps
;;;; ask that look (PLACE-MARK, TREE-MARK), which is taken anew after a second.
;;;; What was once found marked stays so until the setting changes
;;;; (KEPT-PLACES). What cannot be looked at is refused.

(in-package #:tuatara.defaults)

(define-setting *evidence-directories* '()
  "The directories whose files are evidence.
Each opens safely however it is opened (read-only, no mode, hooks or version
control run on it), and nothing is written in such a directory or below it, by
saving, saving as, exporting, copying, moving, renaming, deleting or making
directories, nor any of the editor's own files (backups, auto-saves, locks). The
directory itself is not renamed, moved or deleted either, nor a directory holding
one. Names are compared without regard to case. A file is evidence when the
directory it really is in, links followed, is one of these or below one, and a
drive mounted in a second place is evidence under both names. An entry that
cannot be read (a typo, a malformed glob) is said in *Messages* and by
\\[self-check], and until it is mended every file but Tuatara's own (its
configuration, where the init file is, state, cache and fetched packages) counts
as evidence: it opens safely and nothing is written, the mode line saying why.
A name in an entry with ?, [ or a backslash in it stands both for the directory
of just that name and, as in a glob, for ? any one character and [abc] one of
those. An entry is written without .., as a link on the way would make that lead
elsewhere.
- nil: no directory is evidence and nothing is looked at, as standard.
- a list of entries, each one of three forms.
- \"~/cases/*/evidence/\": a directory's path, * standing for any name of one
  directory, ** for any directories, none too.
- (:name \"evidence\" :within \"~/cases/\"): every directory of that name, within
  the directory :within names (anywhere without it).
- (:regex \"^[0-9]{4}-[0-9]{4}$\" :within \"~/cases/\" :then \"evidence\"):
  every directory within ~/cases/ whose whole name the regular expression matches
  (as searches read one), and the directory :then names inside it (that directory
  itself without :then)."
  :values (list-of "a directory's path, (:name ...) or (:regex ...)"))

;;; Names of directories

(defun nfc-name (text)
  "TEXT in Unicode's composed form (NFC), so that a name written é and one
written e and a combining accent compare alike, as some drives store either."
  (if (every (lambda (c) (< (char-code c) 128)) text)
      text
      (sb-unicode:normalize-string text :nfc)))

(defun written-directory-name (path)
  "PATH, a directory's path (~ for the home directory), as a native name from the
root as written, . and .. taken out, with no / at its end (/ for the root)."
  (tuatara.io:clean-path (tuatara.io:native (tuatara.io:expand-path path))))

(defun real-directory-name (path)
  "PATH, a directory's path (~ for the home directory), as a native name from the
root where it really is as far as it is there (REAL-PATH-SO-FAR), every
link followed, its last name too, with no / at its end (/ for the root)."
  (tuatara.io:without-end-slash (tuatara.io:real-path-so-far (tuatara.io:native (tuatara.io:expand-path path)))))

(defun glob-fixed-end (glob)
  "Where the directories at the front of GLOB that hold none of * ? [ \\ end:
the position of the / after the last of them, or GLOB's length when it holds
none of them at all."
  (let ((special (position-if (lambda (c) (find c "*?[\\")) glob)))
    (if special
        (or (position #\/ glob :end special :from-end t) 0)
        (length glob))))

(defun home-outside-p (directory)
  "True when DIRECTORY, a real path, is not your home directory nor one it is in."
  (not (tuatara.io:path-within-p (real-directory-name (tuatara.io:native (user-homedir-pathname))) directory)))

(defun configuration-place-p (place)
  "True when PLACE, a native name, is Tuatara's own configuration: in its directory
\(CONFIG-PATH), as written or where that really is, unless it holds your home
directory; or the init file (CONFIG-FILE), wherever that is, or what saving it
puts beside it, which has its name within its own."
  (let ((init (tuatara.io:native (config-file))))
    (flet ((beside-p (file)
             (and (string= (tuatara.io:parent-path place) (tuatara.io:parent-path file))
                  (search (tuatara.io:native-file-name file) (tuatara.io:native-file-name place)))))
      (and (or (let* ((written (config-path "")) (real (real-directory-name written)))
                 (and (home-outside-p real)
                      (or (tuatara.io:path-within-p place written) (tuatara.io:path-within-p place real))))
               (beside-p init)
               (beside-p (tuatara.io:real-path-so-far init)))
           t))))

(defun name-from-root (path)
  "PATH as a native name from the root, a relative one from the process's own
directory, . and .. left in it."
  (let ((name (tuatara.io:native path)))
    (if (uiop:string-prefix-p "/" name)
        name
        (concatenate 'string (tuatara.io:slash-ended (sb-posix:getcwd)) name))))

(defun absolute-native (path)
  "PATH as a native name from the root (NAME-FROM-ROOT), . and .. taken out."
  (tuatara.io:clean-path (name-from-root path)))

(defun path-led-back (path)
  "Where PATH leads when it has a .. in it, as the system takes it: a link before the
.. followed first, so that work/link/../a is beside where the link leads; a
native name, its last name as written. NIL for a path without one."
  (let* ((names (uiop:split-string (name-from-root path) :separator "/"))
         (last (position ".." names :test #'string= :from-end t)))
    (when last
      (format nil "~a~{/~a~}" (tuatara.io:real-path-so-far (format nil "~{~a~^/~}" (subseq names 0 (1+ last))))
              (nthcdr (1+ last) names)))))

(defun several-names-p (stamp)
  "True when the file with STAMP has more than one name (hard links). A directory
has no other name: its count of names counts the directories in it."
  (and (> (tuatara.io:stamp-nlink stamp) 1) (not (eq (tuatara.io:stamp-kind stamp) :directory))))

(defun within-directory-p (directory tops)
  "True when DIRECTORY, a path, is one of TOPS or within one, case disregarded."
  (some (lambda (top) (tuatara.io:path-within-p (string-downcase directory) (string-downcase top))) tops))

(defvar *mounts* :unread
  "The drives mounted (MOUNTS-SHOWN) while one directory is looked at: read
once when first wanted.")

(defun mounts-at-hand ()
  "The drives mounted, read when first wanted (*MOUNTS*). A FILE-SYSTEM-ERROR when
they cannot be read, as whether a place is evidence cannot be told then."
  (when (eq *mounts* :unread)
    (setf *mounts* (or (mounts-shown)
                       (error 'tuatara.io:file-system-error :operation "read the drives mounted in"
                                                            :path *mounts-info-file* :reason "it names none"))))
  *mounts*)

(defun directory-above (directory)
  "The directory DIRECTORY (a path with no / at its end) is in, with no / at its
end: / for one at the root."
  (tuatara.io:without-end-slash (tuatara.io:parent-path directory)))

(defun examined-p (path)
  "True when it can be told what is at PATH, nothing being there too."
  (handler-case (progn (tuatara.io:path-stamp path :follow nil) t)
    (tuatara.io:file-system-error () nil)))

(defun folded-name (path)
  "PATH as marked directories are kept by it: composed (NFC-NAME) and in small
letters, as names compare without regard to either."
  (string-downcase (nfc-name path)))

(defun refuse-leading-back (path)
  "Refuse PATH, in an entry of *EVIDENCE-DIRECTORIES*, when it has a .. in it: where
that leads depends on the links before it."
  (when (member ".." (uiop:split-string path :separator "/") :test #'string=)
    (refuse "~s has .. in it: write the path without" path)))

(defun path-entry-named (given)
  "GIVEN, a directory's path, perhaps with * and ** in it, an entry of
*EVIDENCE-DIRECTORIES*, as a composed native name from the root as written, a
/** at its end left out, as everything below an evidence directory is evidence.
Nothing on the disk is looked at. For a path on another machine
\(/ssh:HOST:/path) that path, and true as a second value. An error saying why
when it names no directory from the root or from ~/."
  (when (zerop (length (string-trim " " given)))
    (refuse "an empty path names no directory"))
  (unless (from-root-p given)
    (refuse "~s is not a path from the root or from ~~/" given))
  (refuse-leading-back given)
  (let ((bare (tuatara.io:without-end-slash given)))
    (cond ((uiop:string-suffix-p bare "/**") (path-entry-named (subseq bare 0 (- (length bare) 2))))
          ((remote-name-p given)
           (multiple-value-bind (host path) (remote-name-parts given)
             (unless (uiop:string-prefix-p "/" path)
               (refuse "~s is not a path from the root there" given))
             (values (nfc-name (remote-name host (if (string= path "/") path (string-right-trim "/" path)))) t)))
          (t (nfc-name (written-directory-name given))))))

;;; The entries as read

(define-record (place-mark (:constructor make-place-mark (kind directory &optional entry why birth)) (:copier nil))
  "Why nothing is written in a place. KIND is one of:
- :MARKED: DIRECTORY is marked by ENTRY.
- :SECOND-NAME: a file of several names, another of them in a marked directory,
  or WHY that could not be told.
- :UNREAD: nothing can read ENTRY, for the reason WHY.
- :UNLISTED: DIRECTORY, on the way ENTRY matches, could not be listed, WHY.
- :UNKNOWN: ENTRY leads through a drive that does not answer, at DIRECTORY.
- :FAILED: it could not be told, WHY."
  (kind nil :documentation "What keeps the place, a keyword.")
  (directory nil :documentation "The directory it is kept by, a native name with no / at its end.")
  (entry nil :documentation "The entry of *EVIDENCE-DIRECTORIES* as written.")
  (why nil :documentation "The reason in words, for the kinds that have one.")
  (birth nil :documentation "When the directory was made, as its drive says, so that another one given its number
later is not taken for it; NIL where that is not kept."))

(define-record (kept-entry (:constructor make-kept-entry (given kind &key parts name why marks)) (:copier nil))
  "An entry of *EVIDENCE-DIRECTORIES* as it is read, the disk not looked at."
  (given nil :documentation "The entry as written.")
  (kind nil
        :documentation "What it is: :PATH, a path with * at most; :REMOTE, one on another machine; :PATTERN, a path
with ** in it, a name or a regular expression, told by MARKS; :UNREAD, one that cannot be read.")
  (parts nil
         :documentation "The names of its path in order, each perhaps with * in it, for :PATH; those of its fixed
front for :PATTERN, NIL for one without.")
  (name nil :documentation "The path of a :REMOTE entry, as written.")
  (why nil :documentation "Why an :UNREAD entry cannot be read, in words.")
  (marks nil :documentation "For :PATTERN, a function of a directory's path, true when the entry marks it."))

(defun path-matches-p (pattern path)
  "True when PATTERN, a path in an entry of *EVIDENCE-DIRECTORIES* or one name of it,
stands for PATH, whatever the case. A ?, a [ and a \\ stand for what they do in a
glob and for themselves too, as a directory's name may hold them."
  (or (glob-match pattern path :test #'char-equal)
      (and (find-if (lambda (char) (find char "?[\\")) pattern)
           (glob-match (with-output-to-string (s)
                         (loop for char across pattern
                               do (when (find char "?[]\\") (write-char #\\ s))
                                  (write-char char s)))
                       path :test #'char-equal))))

(defun path-parts-before-special (written)
  "The names of WRITTEN, a path from the root, before the first that has a special
character of globs in it."
  (glob-components (subseq written 0 (glob-fixed-end written))))

(defun from-root-p (path)
  "True when PATH is written from the root or from ~/, not from the home directory
of another account (~NAME)."
  (and (plusp (length path))
       (or (char= (char path 0) #\/) (string= path "~") (uiop:string-prefix-p "~/" path))))

(defun entry-within (given)
  "The directory after :within in GIVEN, a list of *EVIDENCE-DIRECTORIES*, from the
root and composed; NIL for none. Refused when it is no directory on this
machine written from the root or from ~/."
  (loop for (key value) on given by #'cddr
        when (eq key :within)
          return (if (and (stringp value) (from-root-p value) (not (remote-name-p value)))
                     (progn (refuse-leading-back value) (nfc-name (written-directory-name value)))
                     (refuse ":within ~s is not a directory of this machine, from the root or from ~~/" value))))

(defun one-name-p (name)
  "True when NAME can be that of one directory: not empty, no / in it, not . or ..,
and no * or ?, which stand for nothing in a name."
  (and (stringp name) (plusp (length name)) (not (find-if (lambda (char) (find char "/*?")) name))
       (not (member name '("." "..") :test #'string=))))

(defun within-entry-p (directory within)
  "True when DIRECTORY is WITHIN or in it, whatever the case; WITHIN NIL holds all."
  (or (null within) (within-directory-p directory (list within))))

(defun name-marks (name within)
  "A function true of each directory called NAME, whatever the case, in WITHIN or
anywhere when that is NIL."
  (unless (one-name-p name)
    (refuse ":name ~s is not the name of one directory: it is taken as it is, with no / * or ? in it" name))
  (let ((name (nfc-name name)))
    (lambda (directory) (and (string-equal name (tuatara.io:native-file-name directory))
                             (within-entry-p directory within)))))

(defparameter *entry-match-seconds* 1/4
  "The longest a :regex of *EVIDENCE-DIRECTORIES* is matched against one name.")

(defun name-matcher (regex scanner)
  "A function of a name, true when SCANNER, compiled from REGEX, matches it. As one
can take minutes over a long name it nearly matches, each name is given
*ENTRY-MATCH-SECONDS*, and as long once more; past them an error says that it cannot be told, at once
when that name is asked of again.
Complexity: a match, and a timer beside it."
  (let ((given-up (make-hash-table :test 'equal :synchronized t)))
    (flet ((give-up (name)
             (setf (gethash name given-up) t)
             (refuse ":regex ~s takes too long to match against ~a, so whether that is marked cannot be told"
                     regex name)))
      (lambda (name)
        (when (gethash name given-up) (give-up name))
        ;; twice, as memory being cleared may have taken the first time
        (loop repeat 2
              do (handler-case (return (sb-ext:with-timeout *entry-match-seconds* (cl-ppcre:scan scanner name)))
                   (sb-ext:timeout ()))
              finally (give-up name))))))

(defun regex-marks (regex within then)
  "A function true of each directory in WITHIN whose whole name REGEX matches,
whatever the case, or with THEN, a directory's name or path, of the one of that
name in it. A line end in a name counts as a space too, as . matches none.
Complexity of each question: two matches at most, whatever the path's length."
  (unless (and (stringp regex) (plusp (length regex))) (refuse ":regex ~s is not a pattern" regex))
  (when (find #\/ regex) (refuse ":regex ~s has a / in it, and is matched against one name, which has none" regex))
  (unless (or (null then)
              (and (stringp then) (glob-components then) (char/= #\/ (char then 0))
                   (every #'one-name-p (glob-components then))))
    (refuse ":then ~s is not a directory's name, or path, inside the one matched" then))
  (flet ((compiled (text)
           ;; asked at every write: one with a repeat of a repeat is refused; NAME-MATCHER limits the rest
           (handler-case (tuatara.syntax:compile-pattern text :case-fold t :untrusted t)
             (error (e) (refuse ":regex ~s cannot be used: ~a" regex e))))
         (line-end-p (char) (find char '(#\Newline #\Return))))
    ;; by itself first, as one with a bracket too many may be whole once put in brackets
    (compiled (nfc-name regex))
    (let ((matches-p (name-matcher regex (compiled (format nil "\\A(?:~a)\\z" (nfc-name regex)))))
          (below (and then (glob-components (nfc-name then)))))
      (lambda (directory)
        (let* ((names (glob-components directory)) (place (- (length names) (length below) 1)))
          (and (>= place 0)
               (every #'string-equal below (nthcdr (1+ place) names))
               (let ((name (nth place names)))
                 (and (within-entry-p (format nil "~{/~a~}" (subseq names 0 (1+ place))) within)
                      (or (funcall matches-p name)
                          (and (find-if #'line-end-p name)
                               (funcall matches-p (substitute-if #\Space #'line-end-p name))))))
               t))))))

(defun list-entry-marks (entry within)
  "ENTRY, a list of *EVIDENCE-DIRECTORIES*, (:name NAME :within DIRECTORY) or (:regex
REGEX :within DIRECTORY :then NAME), as a function true of each directory it
marks; WITHIN is its directory as ENTRY-WITHIN has it. Refused, saying why, when
it cannot be read."
  (loop for (key) on entry by #'cddr
        unless (member key '(:name :regex :within :then))
          do (refuse "~s is none of :name, :regex, :within and :then" key)
        when (find key seen) do (refuse "~s is given twice" key)
        collect key into seen)
  (destructuring-bind (&key name regex then &allow-other-keys) entry
    (cond ((and name regex) (refuse "an entry has :name or :regex, not both"))
          ((and name then) (refuse ":then goes with :regex"))
          (name (name-marks name within))
          (regex (regex-marks regex within then))
          (t (refuse "~s has neither :name nor :regex" entry)))))

(defun read-kept-entry (given)
  "GIVEN, an entry of *EVIDENCE-DIRECTORIES*, as a KEPT-ENTRY; an error saying why
it cannot be read."
  (if (stringp given)
      (multiple-value-bind (path remote-p) (path-entry-named given)
        (let ((parts (and (not remote-p) (glob-components path))))
          (cond (remote-p (make-kept-entry given :remote :name path))
                ((notany (lambda (part) (search "**" part)) parts) (make-kept-entry given :path :parts parts))
                (t (make-kept-entry given :pattern :parts (path-parts-before-special path)
                                                   :marks (lambda (directory) (path-matches-p path directory)))))))
      (progn
        (unless (and (consp given) (alexandria:proper-list-p given))
          (refuse "~s is neither a directory's path nor a list" given))
        (unless (evenp (length given)) (refuse "~s has a keyword without a value" given))
        (let ((within (entry-within given)))
          (make-kept-entry given :pattern :parts (and within (glob-components within))
                                          :marks (list-entry-marks given within))))))

(define-record (kept-places (:constructor make-kept-places (setting copy entries)) (:copier nil))
  "*EVIDENCE-DIRECTORIES* as read, with every directory found marked since: kept by
path and by device and inode until the setting changes, so that a link taken
away or a directory renamed ends nothing."
  (setting nil :documentation "The value of the setting it was read from.")
  (copy nil :documentation "A copy of that value, as a list may be changed in place.")
  (entries nil :documentation "The entries, each a KEPT-ENTRY.")
  (paths (make-hash-table :test 'equal :synchronized t)
         :documentation "The PLACE-MARK of each directory found marked, by its path (FOLDED-NAME), by which it is
asked of: of two whose names differ in capitals alone, that of one.")
  (marks (make-hash-table :test 'equal :synchronized t)
         :documentation "The same by its path as it is, every one of them, to go through.")
  (inodes (make-hash-table :test 'equal :synchronized t)
          :documentation "The same by (DEVICE . INODE).")
  (settled '()
           :documentation "What waited for a far drive and was followed there once without a fault, each (ENTRY PLACE
PARTS MOUNT), the entry as written.")
  (agreed '() :documentation "What you said to write by while its drive does not answer, each (ENTRY . MOUNT).")
  (trees (make-hash-table :test 'equal :synchronized t)
         :documentation "The TREE-ANSWER of each directory DIRECTORY-HOLDS-EVIDENCE-P was asked of, by its path.")
  (silent '() :documentation "Each drive that did not answer, (PLACE . WHEN), in internal real time."))

(define-record (tree-answer (:constructor make-tree-answer ()) (:copier nil))
  "Whether a directory holds evidence, as last looked for (DIRECTORY-HOLDS-EVIDENCE-P)."
  (words nil :documentation "The words saying that it does, or NIL.")
  (ended nil :documentation "When the look they come from ended, in internal real time; NIL before the first.")
  (thread nil :documentation "The thread looking for the editor's, or the last that did.")
  (owed-p nil :documentation "True when a look as the disk stands now was asked for and has not been answered yet."))

(defvar *kept-places* nil
  "*EVIDENCE-DIRECTORIES* as last read (KEPT-PLACES-NOW), or NIL.")

(defvar *kept-places-lock* (sb-thread:make-mutex :name "tuatara kept places")
  "Held while *KEPT-PLACES* is read anew.")

(defun read-kept-places (value)
  "VALUE, a value of *EVIDENCE-DIRECTORIES*, as KEPT-PLACES, nothing looked at."
  (make-kept-places value (copy-tree value)
                    (if (alexandria:proper-list-p value)
                        (loop for given in value
                              collect (handler-case (read-kept-entry given)
                                        (error (e) (make-kept-entry given :unread :why (princ-to-string e)))))
                        (list (make-kept-entry value :unread :why "the setting is no list of entries")))))

(defvar *evidence-generation* (list 0)
  "How many times what counts as evidence has changed, or may have, in a list so
that it is counted from any thread (EVIDENCE-GENERATION).")

(defun evidence-generation ()
  "A number that changes when *EVIDENCE-DIRECTORIES* does, when a directory is
found marked that was not, and when the drives mounted change: an
answer kept with it holds while it stays the same."
  (kept-places-now)
  (car *evidence-generation*))

(defun next-evidence-generation ()
  "Have what is kept by EVIDENCE-GENERATION worked out again."
  (sb-ext:atomic-incf (car *evidence-generation*)))

(defun kept-places-now ()
  "*EVIDENCE-DIRECTORIES* as KEPT-PLACES, read again when it has changed, which begins
a generation (EVIDENCE-GENERATION); NIL at once when it names nothing."
  ;; read once: another thread may set it meanwhile
  (let ((value *evidence-directories*) (last *kept-places*))
    (flet ((same-p (kept) (and kept (eq value (kept-places-setting kept)) (equal value (kept-places-copy kept)))))
      (cond ((null value)
             (when last
               (setf *kept-places* nil)
               (next-evidence-generation))
             nil)
            ((same-p last) last)
            (t (sb-thread:with-mutex (*kept-places-lock*)
                 (let ((last *kept-places*))
                   (if (same-p last)
                       last
                       (let ((kept (read-kept-places value)))
                         (publish *kept-places* kept)
                         (next-evidence-generation)
                         kept)))))))))

;;; One look at the disk

(define-record (places-look (:constructor make-places-look (kept made)) (:copier nil))
  "What the disk shows of the marked directories at one moment."
  (kept nil :documentation "The KEPT-PLACES it was taken for.")
  (made 0 :documentation "When it was begun, in internal real time.")
  (mounts '() :documentation "The drives mounted (MOUNTS-SHOWN).")
  (mount-at nil :documentation "The mounts at each place, in the order they were mounted (MOUNT-TABLES).")
  (shown-at nil
            :documentation "Where each mounted directory of a drive is mounted, by where it is on it (DRIVE-PLACE), with
no / at the end.")
  (seen nil :documentation "The mount in force at each such place, or :NONE (LOOK-MOUNT).")
  (fronts (make-hash-table :test 'equal)
          :documentation "Where entries go on by names: for a directory (FOLDED-NAME, \"\" for the root), each (PARTS
. KEPT-ENTRY), PARTS the names still to match below it.")
  (front-depth 0 :documentation "The most names in a directory FRONTS has something for.")
  (starts '()
          :documentation "Where the fixed fronts of patterns really are, each (REAL WRITTEN KEPT-ENTRY).")
  (waiting '() :documentation "Entries not followed onto a far drive, each (KEPT-ENTRY PLACE PARTS MOUNT).")
  (answers (make-hash-table :test 'equal) :documentation "The mark of each directory asked of by name, or :NONE.")
  (drives (make-hash-table :test 'equal)
          :documentation "The mark of each marked directory by where it is on its drive (DRIVE-PLACE), the same
at every place the drive is mounted.")
  (drive-fronts (make-hash-table :test 'equal) :documentation "FRONTS by where they are on their drives.")
  (unlisted '() :documentation "A mark for each directory on an entry's way that could not be listed.")
  (names (make-hash-table :test 'equal)
         :documentation "What MARKED-NAMES gave, both values in a list, by the numbers of the far drive it was asked
for, or :HERE; and by a device's number what MARK-MOVED gave, in a list."))

(defparameter *places-look-seconds* 1
  "How many seconds one look at the disk serves the steps of an operation before
it is taken anew.")

(defun map-names-up (path function)
  "Call FUNCTION with PATH, a path from the root with no / at its end, and with
each directory above it but the root, whole names only, until it returns true;
that value."
  (loop for end = (length path) then (position #\/ path :end end :from-end t)
        while (and end (plusp end))
        thereis (funcall function (subseq path 0 end))))

(defun look-mount (look place)
  "The mount of LOOK that PLACE, a real path, is seen in (MOUNT-SEEN), or NIL.
Complexity: a table read for each name of PLACE; the first time for a place
something is mounted at, once through the mounts at it and above it."
  (let* ((at (or (map-names-up place (lambda (above) (and (gethash above (places-look-mount-at look)) above))) "/"))
         (seen (or (gethash at (places-look-seen look))
                   (setf (gethash at (places-look-seen look))
                         (let ((over (and (string/= at "/") (gethash "/" (places-look-mount-at look)))))
                           (map-names-up at (lambda (above)
                                              (setf over (append (gethash above (places-look-mount-at look)) over))
                                              nil))
                           (or (mount-seen at over) :none))))))
    (and (not (eq seen :none)) seen)))

(defun far-mount (look place)
  "The mount PLACE, a real path, is seen in when another machine or a program
serves it, told by its name alone; else NIL."
  (let ((mount (look-mount look place)))
    (and mount (fourth mount) (eq :remote (tuatara.io:mount-type-class (fourth mount))) mount)))

(defun drive-place (look place)
  "Where PLACE, a real path, is on its drive: the drive's numbers and the path there,
the same for every place it is mounted at. NIL when no mount is known for it."
  (let ((mount (look-mount look place)))
    (and mount
         (string-right-trim "/" (concatenate 'string (first mount) (string-right-trim "/" (second mount))
                                             (subseq place (length (string-right-trim "/" (third mount)))))))))

(defun other-places (look place)
  "The other paths that PLACE, a real path, is seen by, its drive or a directory of it
being mounted in several places; and as a second value, true when PLACE is where
its own mount begins, so that what it is in on the drive is not above it here.
Complexity: a table read for each name of PLACE on its drive."
  (let ((there (drive-place look place)) (others '()))
    (when there
      (map-names-up there (lambda (above)
                            (dolist (mounted (gethash above (places-look-shown-at look)))
                              (let ((other (concatenate 'string mounted (subseq there (length above)))))
                                (unless (string= other place) (push (if (string= other "") "/" other) others))))
                            nil))
      (values others (string= place (tuatara.io:without-end-slash (third (look-mount look place))))))))

(defun stamp-key (stamp)
  "The device and inode of STAMP, (DEVICE . INODE)."
  (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)))

(defun mark-directory (look directory given &optional (stamp (tuatara.io:path-stamp directory)))
  "Mark DIRECTORY, a real path, by the entry GIVEN, by its path and, when STAMP says
it is there, by its device and inode, in LOOK and from now on. Its mark."
  (let* ((kept (places-look-kept look)) (key (and stamp (stamp-key stamp)))
         (mark (gethash directory (kept-places-marks kept))))
    (unless mark (next-evidence-generation))
    (unless (and mark (or (null key) (eq mark (gethash key (kept-places-inodes kept)))))
      (setf mark (make-place-mark :marked directory given nil
                                  (and key (getf (tuatara.io:path-times directory) :born)))
            (gethash directory (kept-places-marks kept)) mark
            (gethash (folded-name directory) (kept-places-paths kept)) mark)
      (when key (setf (gethash key (kept-places-inodes kept)) mark))
      (clrhash (places-look-answers look)))
    mark))

(defun add-front (look place parts entry)
  "Have LOOK tell by names that ENTRY goes on by PARTS below PLACE, a real path."
  (pushnew (cons parts entry) (gethash (folded-name (if (string= place "/") "" place)) (places-look-fronts look))
           :test #'equal)
  (alexandria:maxf (places-look-front-depth look) (count #\/ (string-right-trim "/" place)))
  (clrhash (places-look-answers look)))

(defun part-matches-p (part name)
  "True when PART, one name of an entry's path, stands for NAME."
  (path-matches-p part (nfc-name name)))

(defun real-place-so-far (look place &optional far)
  "Where PLACE, a path from the root, really is, its last name followed too: a
real path with no / at its end. NIL when a link on the way is in a marked
directory, as such a one is not read, or cannot be followed, :NOWHERE then a
second value. When the way comes onto a far drive, the place there and, as a
second value, the names left."
  (let* ((reached "/")
         (ended (map-path-places place
                                 (lambda (there stamp)
                                   (declare (ignore stamp))
                                   (setf reached there)
                                   ;; PLACE itself may be named as evidence: where it leads is what is wanted
                                   (and (string/= there place) (named-mark look there) :marked))
                                 :follow t
                                 :nowhere (constantly :nowhere)
                                 :stop (lambda (there names)
                                         (let ((mount (far-mount look there)))
                                           (and mount (not (equal mount far)) (list there names)))))))
    (cond ((null ended) reached)
          ((consp ended) (values-list ended))
          ((eq ended :nowhere) (values nil :nowhere)))))

(defun names-matched (part names pattern-p)
  "Those of NAMES, the entries of a directory, that PART, one name of an entry's
path, stands for: as a pattern with PATTERN-P, else as the name it is."
  (remove-if-not (lambda (name) (if pattern-p (part-matches-p part name) (string-equal part (nfc-name name)))) names))

(defun follow-entry (look entry place parts &key far &aux (whole t))
  "Go on from PLACE, a real path (\"\" for the root), by PARTS, the names of ENTRY
still to come, each directory they match there gone into and links followed, and
take in LOOK what they come to: a marked directory for a path, where its front
really is for a pattern. No link in a marked directory is read. A far
drive is not stepped onto but the one mounted as FAR: the entry then waits
\(PLACES-LOOK-WAITING). A directory that cannot be listed is itself held. True
when all was seen; NIL when the drive mounted as FAR gave errors, as one cut off
does, so that what it leads to is not known.
Complexity: a look at each directory matched, and one through each directory a *
is matched in."
  (labels ((arrive (place)
             (if (eq (kept-entry-kind entry) :path)
                 (mark-directory look (if (string= place "") "/" place) (kept-entry-given entry))
                 (pushnew (list place (format nil "~{/~a~}" (kept-entry-parts entry)) entry)
                          (places-look-starts look) :test #'equal)))
           (far-p (place)
             (let ((mount (far-mount look place))) (and mount (not (equal mount far)) mount)))
           (wait (place parts mount) (push (list entry place parts mount) (places-look-waiting look)))
           (names (place part starred)
             (let ((special (and (eq (kept-entry-kind entry) :path) (find-if (lambda (c) (find c "*?[\\")) part))))
               ;; on the way to the first * the name as written is enough; past it, one written with other
               ;; capitals may be a link that leads elsewhere
               (if (and (not special) (not starred) (examined (concatenate 'string place "/" part)))
                   (list part)
                   (multiple-value-bind (names why errno) (tuatara.io:directory-names (tuatara.io:slash-ended place))
                     (when why (unlisted place why errno))
                     (if (and why (not special))
                         (list part)
                         (names-matched part names special))))))
           (unlisted (place why errno)
             ;; none left to open is no fault of this directory: nothing at all can be told then
             (when (member errno (list sb-posix:emfile sb-posix:enfile sb-posix:enomem))
               (error 'tuatara.io:file-system-error :operation "list" :path place :reason why))
             (cond
               ((tuatara.io:errno-missing-p errno))
               ;; no leave to look is an answer; any other failure is the drive's
               ((and far (not (member errno (list sb-posix:eacces sb-posix:eperm)))) (setf whole nil))
               (t (push (make-place-mark :unlisted place (kept-entry-given entry) why) (places-look-unlisted look)))))
           (examined (place)
             (handler-case (tuatara.io:path-stamp place :follow nil)
               (tuatara.io:file-system-error (e)
                 (unlisted (directory-above place) (tuatara.io:file-system-error-reason e)
                           (tuatara.io:file-system-error-errno e))
                 nil)))
           (enter (place parts starred)
             (if (null parts)
                 (arrive place)
                 (let ((there (and (eq (kept-entry-kind entry) :path)
                                   (drive-place look (if (string= place "") "/" place)))))
                   ;; what is made below it later may be named through another mount of the drive
                   (when there (push (cons parts entry) (gethash there (places-look-drive-fronts look))))))
             (when parts
                 (let ((mount (far-p (concatenate 'string place "/" (first parts)))))
                   (if mount
                       (wait place parts mount)
                       (dolist (name (names place (first parts) starred))
                         (step-to (concatenate 'string place "/" name) (rest parts)
                                  (or starred (string/= name (first parts)))))))))
           (step-to (place parts starred)
             (let* ((mount (far-p place)) (stamp (and (not mount) (examined place))))
               (cond (mount (wait place parts mount))
                     ((null stamp))
                     ((eq :directory (tuatara.io:stamp-kind stamp)) (enter place parts starred))
                     ((eq :symlink (tuatara.io:stamp-kind stamp)) (follow place parts starred)))))
           (follow (link parts starred)
             (multiple-value-bind (real left) (real-place-so-far look link far)
               (when (and far (eq left :nowhere))
                 (handler-case (tuatara.io:symlink-target link)
                   (tuatara.io:file-system-error (e)
                     (unlisted link (tuatara.io:file-system-error-reason e) (tuatara.io:file-system-error-errno e)))))
               (when real
                 (let ((parts (append left parts)))
                   ;; a pattern's names lead to its front only, which it does not mark
                   (when (and parts (eq (kept-entry-kind entry) :path)) (add-front look real parts entry))
                   (cond (left (step-to real parts t))
                         ((far-p real) (wait real parts (far-p real)))
                         (t (enter (if (string= real "/") "" real) parts starred))))))))
    (if far (step-to place parts t) (enter place parts nil))
    whole))

(defun mark-mounts (look)
  "Note in LOOK where on its drive each marked directory is, and each drive that is
mounted in one: what is mounted in evidence is evidence, wherever else it is seen.
Complexity: once through the marks, and once through the mounts for each drive
found within another so, a table read for each name of each."
  (let ((drives (places-look-drives look)))
    (loop for mark in (alexandria:hash-table-values (kept-places-marks (places-look-kept look)))
          for there = (drive-place look (place-mark-directory mark))
          do (when there (setf (gethash there drives) mark)))
    (clrhash (places-look-answers look))
    (loop for more = nil
          do (dolist (mount (places-look-mounts look))
               (let* ((place (tuatara.io:without-end-slash (third mount))) (mark (named-mark look place))
                      (there (and mark (equal mount (look-mount look place)) (drive-place look place))))
                 (when (and there (not (gethash there drives)))
                   (setf (gethash there drives) mark more t))))
             (when more (clrhash (places-look-answers look)))
          while more)))

(defvar *mount-tables* '(:none)
  "What MOUNT-TABLES last gave, after the mounts it was made of.")

(defun mount-tables (mounts)
  "Three tables of MOUNTS (MOUNTS-SHOWN), for the slots of a PLACES-LOOK: the mounts at
each place in the order they were mounted, where each directory of a drive is
mounted, and one empty at first for the mount in force at each place. The same
ones, shared by every look on any thread, while the mounts are the same.
Complexity: constant then; else once through MOUNTS."
  (let ((kept *mount-tables*))
    (if (eq mounts (first kept))
        (rest kept)
        (let ((at (make-hash-table :test 'equal :synchronized t))
              (shown-at (make-hash-table :test 'equal :synchronized t)))
          (dolist (mount (reverse mounts))
            (push mount (gethash (tuatara.io:without-end-slash (third mount)) at))
            (push (string-right-trim "/" (third mount))
                  (gethash (concatenate 'string (first mount) (string-right-trim "/" (second mount))) shown-at)))
          (rest (setf *mount-tables* (list mounts at shown-at (make-hash-table :test 'equal :synchronized t))))))))

(defun take-places-look (kept)
  "A PLACES-LOOK of the disk as it is now for KEPT. A FILE-SYSTEM-ERROR when the
drives mounted cannot be read, or nothing more can be opened."
  (let* ((look (make-places-look kept (get-internal-real-time))) (*mounts* :unread))
    (setf (places-look-mounts look) (mounts-at-hand))
    (setf (values (places-look-mount-at look) (places-look-shown-at look) (places-look-seen look))
          (values-list (mount-tables (places-look-mounts look))))
    ;; by names first, so that a link in what another entry marks is not read
    (dolist (entry (kept-places-entries kept))
      (when (eq (kept-entry-kind entry) :path) (add-front look "" (kept-entry-parts entry) entry)))
    (dolist (entry (kept-places-entries kept))
      (when (or (eq (kept-entry-kind entry) :path)
                (and (eq (kept-entry-kind entry) :pattern) (kept-entry-parts entry)))
        (follow-entry look entry "" (kept-entry-parts entry))))
    (mark-mounts look)
    look))

;;; Asked of the look

(defun parts-below-p (parts names)
  "True when PARTS, names of an entry's path, stand for NAMES one for one."
  (and (= (length parts) (length names)) (every #'part-matches-p parts names)))

(defun pattern-marks-p (entry path)
  "True when ENTRY, a KEPT-ENTRY that is a pattern, marks the directory at PATH."
  (let ((marks (kept-entry-marks entry)))
    (and marks (funcall marks (nfc-name path)))))

(defun entry-by-names (look directory)
  "The entry of LOOK that DIRECTORY, a path from the root with no / at its end, is
marked by, told by its names alone: those of an entry's path, below the root or
below where a link on it leads. For a pattern, by DIRECTORY itself, by what it
is called below the entry's front as written, and by both of these where its
drive is mounted elsewhere (OTHER-PLACES)."
  (let ((names (glob-components directory)))
    (or (loop for depth from (min (length names) (places-look-front-depth look)) downto 0
              for above = (format nil "~{/~a~}" (subseq names 0 depth))
              thereis (cdr (find-if (lambda (front) (parts-below-p (car front) (nthcdr depth names)))
                                    (gethash (folded-name above) (places-look-fronts look)))))
        (dolist (entry (kept-places-entries (places-look-kept look)))
          (when (eq (kept-entry-kind entry) :pattern)
            (flet ((named-p (place)
                     (or (pattern-marks-p entry place)
                         (loop for (real written of) in (places-look-starts look)
                                 thereis (and (eq of entry) (string/= real written)
                                              (tuatara.io:path-within-p place real)
                                              (pattern-marks-p entry
                                                              (concatenate 'string written
                                                                           (subseq place (length real)))))))))
              (when (or (named-p directory)
                        (multiple-value-bind (others begins-p) (other-places look directory)
                          (some (lambda (other) (if begins-p (map-names-up other #'named-p) (named-p other)))
                                others)))
                (return entry))))))))

(defun named-mark (look directory)
  "The mark of LOOK that DIRECTORY, a path from the root as written or a real one, is
kept by, told by its names: of the topmost directory of it that is marked; else
NIL. A directory a pattern marks, met here, is marked from now on,
where it really is too.
Complexity: a table read once DIRECTORY was asked of; else for each name of it
one for each directory above."
  (if (string= directory "/")
      (gethash "/" (kept-places-paths (places-look-kept look)))
      (let ((kept (gethash directory (places-look-answers look))))
        (if kept
            (and (not (eq kept :none)) kept)
            (let ((mark (or (named-mark look (directory-above directory))
                            (gethash (folded-name directory) (kept-places-paths (places-look-kept look)))
                            (drive-mark look directory)
                            (let ((entry (entry-by-names look directory)))
                              (and entry (marked-by-names look entry directory))))))
              (setf (gethash directory (places-look-answers look)) (or mark :none))
              mark)))))

(defun drive-mark (look directory)
  "The mark of DIRECTORY, a path from the root, by where it is on its drive: marked, or
matched by an entry, where the same drive is mounted elsewhere; else NIL. What it
is in was asked of before."
  (let ((there (drive-place look directory)) (names nil))
    (and there
         (or (map-names-up there (lambda (above) (gethash above (places-look-drives look))))
             (when (plusp (hash-table-count (places-look-drive-fronts look)))
               ;; from the directory up, on the drive: past the place it is mounted at too
               (loop for end = (length there) then (position #\/ there :end end :from-end t)
                     while end
                     do (setf names (glob-components (subseq there end)))
                        (let ((front (find-if (lambda (front) (parts-below-p (car front) names))
                                              (gethash (subseq there 0 end) (places-look-drive-fronts look)))))
                          (when front
                            (return (make-place-mark :marked directory (kept-entry-given (cdr front))))))))))))

(defun marked-by-names (look entry directory)
  "The mark of DIRECTORY, which ENTRY marks by its names. For a
pattern, where it really is is marked from now on too, unless that is on a far
drive, whose place is marked by its name."
  (let ((mark (make-place-mark :marked directory (kept-entry-given entry))))
    (when (eq (kept-entry-kind entry) :pattern)
      ;; before it is followed, so that asking of it again ends
      (setf (gethash directory (places-look-answers look)) mark)
      (multiple-value-bind (real left) (real-place-so-far look directory)
        (when real
          (mark-directory look (format nil "~a~{/~a~}" (string-right-trim "/" real) left) (kept-entry-given entry)
                          (and (null left) (not (far-mount look real)) (tuatara.io:path-stamp real))))))
    mark))

(defun inode-mark (look stamp birth)
  "The mark of the marked directory that the one with STAMP is, whatever it is
called, or NIL; BIRTH, a function of none, gives when it was made, so that
another directory given the number of one gone is not taken for it."
  (when (eq :directory (tuatara.io:stamp-kind stamp))
    (let ((mark (gethash (stamp-key stamp) (kept-places-inodes (places-look-kept look)))))
      (and mark
           (let ((then (place-mark-birth mark)) (now (funcall birth)))
             (or (null then) (null now) (= then now)))
           mark))))

(defun way-mark (look written follow)
  "The mark met on the way along WRITTEN, a path from the root, one name at a time,
each place judged before a link there is read, its last name followed with
FOLLOW; else NIL. The whole way as it reads after each link is judged by its
names too, as a pattern may name a place by what a link on it is called. Two
values: that, and the last place reached, a real path."
  (let ((reached "/"))
    (values (map-path-places written
                             (lambda (place stamp)
                               (setf reached place)
                               (or (named-mark look place)
                                   (and stamp (inode-mark look stamp
                                                          (lambda () (getf (tuatara.io:path-times place) :born))))))
                             :follow follow
                             :onward (lambda (whole) (named-mark look whole))
                             :nowhere (lambda (place)
                                        (make-place-mark :failed place nil "a link there cannot be followed")))
            reached)))

(defun open-directory-mark (look fd)
  "The mark of the directory open as file descriptor (FD), or of one it is in, by
where it really is now and by each directory above it (MAP-DIRECTORIES-UP)."
  (let ((real (tuatara.io:fd-real-path fd)))
    (or (and real (named-mark look (tuatara.io:without-end-slash real)))
        (tuatara.io:map-directories-up (lambda (stamp birth) (inode-mark look stamp (constantly birth))) fd))))

(defun unlisted-mark (look place)
  "The mark of LOOK that holds PLACE, a path, though no entry is known to mark it, by
any place it is mounted at: that of a directory it is in that could not be
listed; else NIL."
  (when (places-look-unlisted look)
    (let ((places (cons place (other-places look place))))
      (find-if (lambda (mark)
                 (some (lambda (place) (within-directory-p place (list (place-mark-directory mark)))) places))
               (places-look-unlisted look)))))

(defun waiting-key (waiting)
  "What WAITING, one of PLACES-LOOK-WAITING, is known by from one look to the next:
the entry as written, the place, the names left and the mount."
  (cons (kept-entry-given (first waiting)) (rest waiting)))

(defun note-silent-drive (kept place)
  "Remember in KEPT that the drive mounted at PLACE did not answer just now."
  (sb-ext:atomic-update (kept-places-silent kept)
                        (lambda (silent)
                          (acons place (get-internal-real-time) (remove place silent :key #'car :test #'equal)))))

(defun follow-waiting (look mount)
  "Follow in LOOK the entries that wait for the drive mounted as MOUNT: when what is
written is on it, or it was seen to answer. Each counts as followed from now on;
one that met an error of the drive waits on, and the drive counts as one that
does not answer."
  (let ((mine (remove mount (places-look-waiting look) :key #'fourth :test-not #'equal)))
    (when mine
      (setf (places-look-waiting look) (set-difference (places-look-waiting look) mine))
      ;; what is marked now has names of its own
      (clrhash (places-look-names look))
      (loop for (entry place parts) in mine
            for waiting = (list entry place parts mount)
            do (cond ((follow-entry look entry place parts :far mount)
                      (sb-ext:atomic-update (kept-places-settled (places-look-kept look))
                                            (lambda (settled) (adjoin (waiting-key waiting) settled :test #'equal))))
                     (t (push waiting (places-look-waiting look))
                        (note-silent-drive (places-look-kept look) (third mount)))))
      (mark-mounts look))))

(defun unsettled-entries (look)
  "What of LOOK waits for a far drive (PLACES-LOOK-WAITING) and was never followed
there."
  (remove-if (lambda (waiting)
               (member (waiting-key waiting) (kept-places-settled (places-look-kept look)) :test #'equal))
             (places-look-waiting look)))

;;; Files of several names

(defun give-up-look-when-ending ()
  "Refuse once the system, or a client of a daemon, has asked the editor to end: a
long look in evidence is given up then, what waited for it is not written, and
the auto-saved copies keep the changes."
  (let ((editor (running-editor)))
    (when (and editor (host-ending-asked-p tuatara.runtime:*host* editor))
      (refuse "the editor was asked to end before it was looked through"))))

(defparameter *kept-names-directories* 100000
  "The most directories of evidence gone through in one operation for the other
names of a file (MARKED-NAMES): past it, a file of several names is not written.")

(defun marked-names (look far)
  "The files of several names in the marked directories of LOOK, by (DEVICE . INODE),
each with its directory's mark: every marked directory gone through once, no
access time changed, those on a far drive left out but for the one with the
numbers FAR, wherever it is mounted. Second value, why not all could be told, in
words, or NIL.
Complexity: an examination of each file there."
  (let ((found (make-hash-table :test 'equal)) (missing nil) (left *kept-names-directories*))
    (flet ((far-p (place) (let ((mount (far-mount look place))) (and mount (not (equal (first mount) far)))))
           (missing (control &rest arguments) (unless missing (setf missing (apply #'format nil control arguments)))))
      (flet ((go-through (top mark-of)
               ;; MARK-OF gives the mark a directory's files count for, or NIL
               (when (and (not (far-p top)) (eq :directory (tuatara.io:path-kind top)))
                   (unless (walk-directory
                            (tuatara.io:slash-ended top)
                            (lambda (directory relative entry)
                              (declare (ignore relative))
                              (cond ((null entry) (decf left))
                                    ((null (fifth entry))
                                     (missing "~a~a could not be examined" directory (first entry)))
                                    ((several-names-p (fifth entry))
                                     ;; of the directory it is in: one in that is gone through before the names after it
                                     (let ((mark (funcall mark-of (tuatara.io:without-end-slash directory))))
                                       (when mark (setf (gethash (stamp-key (fifth entry)) found) mark)))))
                              t)
                            :list (lambda (directory)
                                    (give-up-look-when-ending)
                                    (unless (far-p (tuatara.io:without-end-slash directory))
                                      (multiple-value-bind (entries why)
                                          (tuatara.io:directory-entries directory :stamps t :links nil :keep-times t)
                                        (when why (missing "~a is not read: ~a" (abbreviated-path directory) why))
                                        entries)))
                            :limit (max 0 left) :cancel (tuatara.runtime:current-job-cancel))
                     (missing "they hold more than ~:d directories (*kept-names-directories*)"
                              *kept-names-directories*)))))
        (loop for mark in (alexandria:hash-table-values (kept-places-marks (places-look-kept look)))
              do (let ((mark mark)) (go-through (place-mark-directory mark) (constantly mark))))
        ;; what lies in one that could not be listed is not known
        (dolist (mark (places-look-unlisted look))
          (missing "~a is not read: ~a" (abbreviated-path (place-mark-directory mark)) (place-mark-why mark)))
        ;; what a pattern marks is not known until its front is gone through
        (dolist (entry (kept-places-entries (places-look-kept look)))
          (when (eq (kept-entry-kind entry) :pattern)
            (if (kept-entry-parts entry)
                (loop for (real nil of) in (places-look-starts look)
                      when (eq of entry) do (go-through real (lambda (directory) (named-mark look directory))))
                (missing "~s may mark a directory anywhere" (kept-entry-given entry)))))))
    (values found missing)))

(defun mark-moved (look device)
  "Why the other names of a file on the drive numbered DEVICE cannot all be told, in
words, or NIL: a marked directory there is no longer where it was, renamed or
deleted by another program, or something is mounted over it.
Complexity: a look at each marked directory of that drive."
  (loop for (key . mark) in (alexandria:hash-table-alist (kept-places-inodes (places-look-kept look)))
        for place = (place-mark-directory mark)
        when (and (eql device (car key))
                  (let ((stamp (tuatara.io:path-stamp place :follow nil :failure nil)))
                    (not (and stamp (equal key (stamp-key stamp))))))
          return (format nil "~a is no longer where it was" (abbreviated-path place))))

(defun second-name-mark (look stamp place)
  "The mark of the file with STAMP at PLACE when it has several names and one of
them is, or may be, in a marked directory; NIL at once for a file of one name.
On the editor's thread the marked directories are gone through on another and
waited for, the editor reading keys (WAIT-FOR-LOOK)."
  (when (several-names-p stamp)
    (let* ((names (places-look-names look)) (far (first (far-mount look place))) (most *kept-names-directories*)
           (device (tuatara.io:stamp-dev stamp)))
      (flet ((gone-through ()
               (let ((*kept-names-directories* most)) (multiple-value-list (marked-names look far)))))
        (destructuring-bind (found missing)
            (alexandria:ensure-gethash (or far :here) names
                                       (if (tuatara.command:on-editor-thread-p)
                                           (wait-for-look #'gone-through
                                                          (format nil "Looking for other names of ~a in evidence"
                                                                  (tuatara.io:native-file-name place)))
                                           (gone-through)))
          (let ((mark (gethash (stamp-key stamp) found))
                (missing (or missing (first (alexandria:ensure-gethash device names
                                                                       (list (mark-moved look device)))))))
            (cond (mark (make-place-mark :second-name (place-mark-directory mark) (place-mark-entry mark)))
                  (missing (make-place-mark :second-name nil nil missing)))))))))

;;; The questions

(defun places-look-fresh-p (look)
  "True while LOOK still tells what is on the disk now (*PLACES-LOOK-SECONDS*)."
  (< (tuatara.runtime:seconds-since (places-look-made look)) *places-look-seconds*))

(defun places-look-now (kept)
  "The PLACES-LOOK to ask for KEPT: that of the operation under way while it is
under *PLACES-LOOK-SECONDS* old, else a new one."
  (let ((look (car tuatara.io:*places-looked*)))
    (if (and look (eq kept (places-look-kept look)) (places-look-fresh-p look))
        look
        (let ((look (take-places-look kept)))
          (when tuatara.io:*places-looked* (setf (car tuatara.io:*places-looked*) look))
          look))))

(defun own-directory-tops ()
  "Tuatara's state and cache directories and the directory of fetched packages, at
their standard paths, each a native name ending in /."
  (cons (tuatara.io:path-join (tuatara.io:data-home) "tuatara/packages/") (tuatara.io:standard-own-directories)))

(defun own-directory-place-p (written real)
  "True when WRITTEN, a path from the root, is in Tuatara's state or cache directory,
or the directory of fetched packages, at its standard path, and REAL, where it
really is, lies in that directory too. No setting makes a directory one of
these, and none that holds your home directory is one."
  (flet ((real (path) (tuatara.io:clean-path (tuatara.io:real-path-so-far (tuatara.io:without-end-slash path)))))
    (let ((named (find-if (lambda (top) (tuatara.io:path-within-p written top)) (own-directory-tops))))
      (and named
           (let ((top (real named)))
             (and (not (tuatara.io:path-within-p (real (tuatara.io:native (user-homedir-pathname))) top))
                  (tuatara.io:path-within-p real top)))))))

(defun written-while-unread-p (written real)
  "True when the place WRITTEN, really at REAL, is written though an entry has not
been read: in Tuatara's configuration, where the entry is mended, both by its
name and where it really is (CONFIGURATION-PLACE-P), or in one of its own
directories (OWN-DIRECTORY-PLACE-P)."
  (or (and (configuration-place-p written) (configuration-place-p real))
      (own-directory-place-p written real)))

(defun held-by-name (look written unread)
  "The mark that holds WRITTEN, a path from the root, told by its names alone, or
NIL: that of UNREAD, an entry nothing can read, or of LOOK (UNLISTED-MARK). None for
a place marked by its names, whose own mark says more, nor for one named in a
directory of Tuatara's own, as where that is must be looked at."
  (and (not (named-mark look written))
       (not (configuration-place-p written))
       (notany (lambda (top) (tuatara.io:path-within-p written top)) (own-directory-tops))
       (or unread (unlisted-mark look written))))

(defun question-possible-p ()
  "True when a question can be put to you now: on the editor's thread, in a command
you gave, not in a timer's work, someone there to answer it (SOMEONE-TO-ASK-P),
the init file read, the editor not being ended."
  (and (tuatara.command:on-editor-thread-p) tuatara.command:*command-running*
       (someone-to-ask-p (running-editor)) (not (ending-p))
       (not tuatara.io:*own-directories-held-back*)
       t))

(defun far-drive-answers-p (kept place)
  "True when the drive mounted at PLACE answers, asked by a program of its own
\(PATH-ANSWERS-P); one that did not in the last minute is not asked again."
  (let ((before (assoc place (kept-places-silent kept) :test #'equal)))
    (cond ((and before (< (tuatara.runtime:seconds-since (cdr before)) 60)) nil)
          ((if (tuatara.command:on-editor-thread-p)
               (wait-for-look (lambda () (path-answers-p place))
                              (format nil "Waiting for the drive of ~a" (abbreviated-path place)))
               (path-answers-p place)))
          (t (note-silent-drive kept place) nil))))

(defun settle-waiting (look written asking)
  "Have each entry of LOOK that waits for a far drive followed there, or written by
on your word, before WRITTEN, a place elsewhere, is written: a drive that
answers is stepped onto; for one that does not you are asked, once in a session
for each entry and drive, and it is stepped onto once it answers again. The mark
of the first entry still not known, when you say no or cannot be asked
\(QUESTION-POSSIBLE-P, never with ASKING :TRIED, nor without ASKING, when no drive
is tried either); NIL once none is left."
  (loop with kept = (places-look-kept look) and passed = '()
        for waiting = (find-if-not (lambda (waiting) (member waiting passed :test #'eq)) (unsettled-entries look))
        while waiting
        do (destructuring-bind (entry before parts mount
                                &aux (place (third mount)) (agreed (cons (kept-entry-given entry) mount)))
               waiting
             ;; the drive itself is asked: the place the entry waits at may be the directory it is mounted in
             (declare (ignore before parts))
             (cond ((and asking (not (ending-p)) (far-drive-answers-p kept place)) (follow-waiting look mount))
                   ((member agreed (kept-places-agreed kept) :test #'equal) (push waiting passed))
                   ((and (eq asking t) (question-possible-p) (written-by-silent-drive-p entry place written))
                    (sb-ext:atomic-update (kept-places-agreed kept) (lambda (before) (cons agreed before))))
                   (t (return (make-place-mark :unknown place (kept-entry-given entry))))))))

(defun written-by-silent-drive-p (entry place written)
  "Ask whether WRITTEN is written though ENTRY leads through PLACE, on a drive that
does not answer: true for yes."
  (y-or-n-p* (format nil "Write ~a with a drive of evidence not answering?"
                     (tuatara.io:fit-name (tuatara.io:native-file-name written) :most 30))
             :details (let ((*print-pretty* nil))
                        (format nil "The drive of ~a does not answer or gives errors. The entry ~s of ~
                                     *evidence-directories* leads through it, and a link there may lead back to ~
                                     where this is written: ~
                                     ~a~%~%y  writes, and does not ask again for this entry and drive in this ~
                                     session~%n  ~
                                     writes nothing"
                                (abbreviated-path place) (kept-entry-given entry) (abbreviated-path written)))))

(defun place-mark-of (path &key dirfd fd (follow t) (wait t))
  "The PLACE-MARK that keeps PATH, a path here, from being written, or NIL when
nothing does. Told by PATH as written and by each place on the way it leads, by
where the thing open as file descriptor (FD), or the directory open as DIRFD,
really is, without them and with FOLLOW by where a link at its end leads too,
and by the other names of the file there. With WAIT NIL, for what only shows it,
or :KNOWN, for the copy of changes not saved, an entry waiting for a far drive
keeps nothing, and nothing is asked; with NIL the other names of the file keep
nothing either.
With :BRIEFLY such an entry does, and nothing is asked or waited for; with :TRIED
the drive is waited for some seconds, and nothing is asked.
What cannot be looked at keeps it."
  (let ((kept (kept-places-now)) (follow (and follow (null dirfd) (null fd))))
    (when kept
      (let ((written (absolute-native path)) (mark nil))
        (handler-case
            (let* ((entry (find :unread (kept-places-entries kept) :key #'kept-entry-kind))
                   (unread (and entry (make-place-mark :unread "/" (kept-entry-given entry) (kept-entry-why entry))))
                   (look (places-look-now kept))
                   ;; before a link on the way is read, which may be evidence itself
                   (held (held-by-name look written unread)))
              (flet ((told ()
                       (multiple-value-bind (found reached)
                           ;; by its names first: no link in evidence is read on the way
                           (if (named-mark look written) (values nil written) (way-mark look written follow))
                         (let* ((directory (and dirfd (tuatara.io:fd-real-path dirfd)))
                                (real (cond (fd (or (tuatara.io:fd-real-path fd) reached))
                                            (directory (tuatara.io:path-join directory
                                                                             (tuatara.io:native-file-name written)))
                                            (t reached))))
                           (values (or (named-mark look written) found
                                       (named-mark look (tuatara.io:without-end-slash real))
                                       (cond (dirfd (open-directory-mark look dirfd))
                                             ((and fd (eq :directory (tuatara.io:fd-kind fd)))
                                              (open-directory-mark look fd))
                                             (fd nil)
                                             ;; by the system's own way there, which names may not tell: through the
                                             ;; root of another mount namespace (/proc/PID/root)
                                             (t (some (lambda (path)
                                                        (tuatara.io:call-with-directory-held
                                                         (tuatara.io:parent-path path)
                                                         (lambda (held) (open-directory-mark look held))))
                                                      (remove-duplicates (list written reached) :test #'string=)))))
                                   real)))))
                (when held (return-from place-mark-of held))
                (multiple-value-bind (found real) (told)
                  (let ((far (far-mount look real)))
                    (when (and far (null found) (find far (places-look-waiting look) :key #'fourth :test #'equal))
                      (follow-waiting look far)
                      (setf found (told))))
                  (setf mark
                        (or found
                            (let ((held (or unread (unlisted-mark look written) (unlisted-mark look real))))
                              (and held (not (written-while-unread-p written real)) held))
                            (and (member wait '(t :tried :briefly)) (unsettled-entries look)
                                 (not (own-directory-place-p written real))
                                 (or (settle-waiting look written (case wait ((t :tried) wait)))
                                     (if (places-look-fresh-p look)
                                         ;; a link followed just now may have marked it
                                         (values (told))
                                         ;; the disk may have changed while you were asked
                                         (place-mark-of path :dirfd dirfd :fd fd :follow follow :wait wait))))
                            (let ((stamp (if fd (tuatara.io:fd-stamp fd written)
                                             (tuatara.io:path-stamp real :follow nil))))
                              ;; once every drive that answers was followed, as a directory there may be evidence too;
                              ;; what only shows it does not go through all evidence for it
                              (and wait stamp (second-name-mark look stamp real))))))))
          (error (e)
            (setf mark (make-place-mark :failed written nil (princ-to-string e)))))
        (cond ((not (eq kept (kept-places-now)))
               ;; the setting changed meanwhile: what it says now is asked
               (place-mark-of path :dirfd dirfd :fd fd :follow follow :wait wait))
              (mark)
              ;; the system follows a link before it takes a .. after it
              ((and (null dirfd) (null fd))
               (let ((led (path-led-back path)))
                 (and led (string/= written (absolute-native led)) (place-mark-of led :follow follow :wait wait)))))))))

(defparameter *kept-tree-directories* 200000
  "The most directories of a tree gone through before it is deleted or moved
\(TREE-MARK-OF): a larger one is refused while an evidence directory is set.")

(defun tree-mark-of (directory)
  "The PLACE-MARK that keeps DIRECTORY, a path here, from being deleted, moved or
renamed as a whole, or NIL: its own (PLACE-MARK-OF), that of a marked directory in
it, by any name or mounted there, of a file in it that has another name in a
marked directory, of a link in it that an entry matches, or of what is held in
it. Links in it are not followed. Every
directory of it is gone through; one that cannot be, and a drive of another
machine mounted in it, keeps it.
Complexity: an examination of each entry of the tree."
  (or (place-mark-of directory :follow nil)
      (let ((kept (kept-places-now)) (left *kept-tree-directories*))
        (when kept
          (handler-case
              (let* ((look (places-look-now kept)) (real (real-directory-name directory)) (whole nil)
                     (far (far-mount look real)))
                (flet ((failed (control &rest arguments)
                         (return-from tree-mark-of
                           (make-place-mark :failed real nil (apply #'format nil control arguments))))
                       (in-tree-p (place) (within-directory-p place (list real))))
                  (dolist (mark (alexandria:hash-table-values (kept-places-marks kept)))
                    (when (and (in-tree-p (place-mark-directory mark)) (examined-p (place-mark-directory mark))
                               (tuatara.io:path-stamp (place-mark-directory mark) :follow nil))
                      (return-from tree-mark-of mark)))
                  ;; part of one that could not be listed mounted in the tree
                  (dolist (mount (places-look-mounts look))
                    (let* ((place (tuatara.io:without-end-slash (third mount)))
                           (mark (and (in-tree-p place) (unlisted-mark look place))))
                      (when mark (return-from tree-mark-of mark))))
                  (setf whole
                        (walk-directory
                         (tuatara.io:slash-ended real)
                         (lambda (there relative entry)
                           (declare (ignore relative))
                           (let* ((stamp (fifth entry)) (name (first entry))
                                  (place (if entry (concatenate 'string there name)
                                             (tuatara.io:without-end-slash there)))
                                  (mark (cond ((null entry) (decf left) nil)
                                              ((null stamp)
                                               (and (tuatara.io:path-stamp place :follow nil)
                                                    (failed "~a could not be examined" (abbreviated-path place))))
                                              ((eq :directory (tuatara.io:stamp-kind stamp))
                                               (when (and (not far) (far-mount look place))
                                                 (failed "a drive of another machine is mounted at ~a"
                                                         (abbreviated-path place)))
                                               (or (named-mark look place)
                                                   (inode-mark look stamp
                                                               (lambda ()
                                                                 (getf (tuatara.io:path-times place) :born)))))
                                              ;; a link an entry matches, which leads to its evidence
                                              ((and (eq :symlink (tuatara.io:stamp-kind stamp))
                                                    (named-mark look place)))
                                              (t (second-name-mark look stamp place)))))
                             (when mark (return-from tree-mark-of mark))
                             t))
                         :list (lambda (there)
                                 (give-up-look-when-ending)
                                 (multiple-value-bind (entries why)
                                     (tuatara.io:directory-entries there :stamps t :links nil)
                                   (when (and why (tuatara.io:path-stamp there :follow nil))
                                     (failed "~a cannot be listed: ~a" (abbreviated-path there) why))
                                   entries))
                         :limit left :cancel (tuatara.runtime:current-job-cancel)))
                  (cond ((not (eq kept (kept-places-now))) (tree-mark-of directory))
                        (whole nil)
                        ((car (tuatara.runtime:current-job-cancel)) (failed "it was stopped"))
                        (t (failed "it has more than ~:d directories (*kept-tree-directories*)"
                                   *kept-tree-directories*)))))
            (error (e) (make-place-mark :failed directory nil (princ-to-string e))))))))

;;; In words

(defun place-mark-words (mark)
  "Why nothing is written where MARK, a PLACE-MARK, keeps it, a clause as every
refusal says it."
  (let ((*print-pretty* nil) (entry (place-mark-entry mark)) (why (place-mark-why mark))
        (directory (and (place-mark-directory mark)
                        (abbreviated-path (tuatara.io:slash-ended (place-mark-directory mark))))))
    (ecase (place-mark-kind mark)
      (:marked (format nil "~a is an evidence directory (*evidence-directories*: ~s), and nothing is written in it"
                       directory entry))
      (:second-name
       (if why
           (format nil "the file has other names, and whether one is in an evidence directory could not be ~
                         told: ~a" why)
           (format nil "the file has another name in the evidence directory ~a (*evidence-directories*: ~s), and ~
                        would change there too" directory entry)))
      (:unread (format nil "an entry of *evidence-directories* cannot be read (~s: ~a), and nothing but Tuatara's own ~
                            files is written until it is mended" entry why))
      (:unlisted (format nil "~a could not be looked through for the evidence directories of ~s: ~a"
                         directory entry why))
      (:unknown (format nil "the drive of ~a does not answer or gives errors, and the entry ~s of ~
                             *evidence-directories* may lead from there to where this is written; a save you give ~
                             yourself asks" directory entry))
      (:failed (format nil "whether it is in an evidence directory could not be told: ~a" why)))))

(defun place-refusal (path &key dirfd fd (follow t) (wait t))
  "Why nothing may be written at PATH, in words, or NIL when it may
\(PLACE-MARK-OF)."
  (let ((mark (place-mark-of path :dirfd dirfd :fd fd :follow follow :wait wait)))
    (and mark (place-mark-words mark))))

(defun tree-refusal (directory)
  "Why DIRECTORY is not deleted, moved or renamed as a whole, in words, or NIL
\(TREE-MARK-OF)."
  (let ((mark (tuatara.io:with-places-looked-at-once () (tree-mark-of directory))))
    (and mark (place-mark-words mark))))

(defun evidence-place (path &key (follow t))
  "The evidence directory the file or directory at PATH is in, a native name ending in
/, and the entry of *EVIDENCE-DIRECTORIES* that names it, as written; with FOLLOW,
where a link at the end of PATH leads counts too. NIL when it is in none, and
then a third value: why nothing may be written there all the same, in words, or
NIL when it may: a file with another name in evidence, or a drive an entry leads
through that does not answer, which is waited for some seconds, or that it is on
another machine (/ssh:HOST:/path), whose places are not told here. Looks at the
disk, and asks nothing."
  (let ((mark (and (not (remote-name-p path)) (place-mark-of path :follow follow :wait :tried))))
    (cond ((remote-name-p path)
           (values nil nil "it is on another machine, where evidence is told as a file is opened or written"))
          ((null mark) nil)
          ((eq :marked (place-mark-kind mark))
           (values (tuatara.io:slash-ended (place-mark-directory mark)) (place-mark-entry mark) nil))
          (t (values nil nil (place-mark-words mark))))))

;;; Asked by the rest of the editor

(defmethod tuatara.io:host-writing-refusal ((host defaults-host) path &key dirfd fd follow wait)
  "Why nothing may be written at PATH: something in *EVIDENCE-DIRECTORIES* keeps
it (PLACE-REFUSAL); asked before anything is written, from the moment the
defaults are loaded. With PATH NIL, true when that names any directory."
  (if path
      (place-refusal path :dirfd dirfd :fd fd :follow follow :wait wait)
      (and (kept-places-now) t)))

(defmethod tuatara.io:host-tree-writing-refusal ((host defaults-host) directory)
  "Why DIRECTORY is not deleted, moved or renamed as a whole (TREE-REFUSAL). On
the editor's thread it is gone through on another and waited for, the editor
reading keys (WAIT-FOR-LOOK)."
  (cond ((null (kept-places-now)) nil)
        ((tuatara.command:on-editor-thread-p)
         (wait-for-look (lambda () (tree-refusal directory))
                        (format nil "Looking through ~a for evidence directories" (abbreviated-path directory))))
        (t (tree-refusal directory))))

(defmethod tuatara.io:host-ask-before-writing ((host defaults-host) path)
  "Why nothing is written at PATH: an entry of *EVIDENCE-DIRECTORIES* leads through
a drive that does not answer, and you said no (SETTLE-WAITING). Nothing is looked
at while no drive of another machine is mounted, nor where nobody can be asked."
  (let ((kept (kept-places-now)))
    (when (and kept (question-possible-p)
               (some (lambda (mount) (eq :remote (tuatara.io:mount-type-class (or (fourth mount) "")))) (mounts-shown)))
      (let* ((written (absolute-native path))
             ;; a look that fails is told of by the write, which has one of its own
             (look (handler-case (places-look-now kept) (error () nil)))
             (mark (and look (unsettled-entries look) (not (named-mark look written))
                        (notany (lambda (top) (tuatara.io:path-within-p written top)) (own-directory-tops))
                        (settle-waiting look written t))))
        (and mark (place-mark-words mark))))))

(defparameter *tree-answer-seconds* 5
  "How many seconds DIRECTORY-HOLDS-EVIDENCE-P goes by what it found last.")

(defun directory-holds-evidence-p (directory &key anew)
  "Words saying why nothing is written in DIRECTORY as a whole (TREE-REFUSAL), as
when it is, is in or holds an evidence directory, or NIL: for what only reads,
or is about to run a program there. Kept *TREE-ANSWER-SECONDS* seconds; with
ANEW it is looked for as the disk stands now. On the editor's thread the look
is made in the background and waited for a tenth of a second. While a longer
one goes on, the answer is the one before, or, when there is none and with
ANEW, that it is being looked through, with :LOOKING as a second value: ask
again. The next to ask with ANEW is given what that look found. NIL at once
when *EVIDENCE-DIRECTORIES* names no directory."
  (let ((kept (kept-places-now)))
    (when kept
      (let* ((name (written-directory-name directory))
             (answer (alexandria:ensure-gethash name (kept-places-trees kept) (make-tree-answer)))
             (ended (tree-answer-ended answer)))
        (flet ((look ()
                 (let ((words (tree-refusal name)))
                   ;; what was kept elsewhere while it was otherwise is worked out again
                   (when (and (tree-answer-ended answer) (not (eq (null words) (null (tree-answer-words answer)))))
                     (next-evidence-generation))
                   (setf (tree-answer-words answer) words
                         (tree-answer-ended answer) (get-internal-real-time))
                   words)))
          (cond ((and ended (< (tuatara.runtime:seconds-since ended) *tree-answer-seconds*)
                      (or (not anew) (shiftf (tree-answer-owed-p answer) nil)))
                 (tree-answer-words answer))
                ((not (tuatara.command:on-editor-thread-p)) (look))
                (t (unless (and (tree-answer-thread answer) (sb-thread:thread-alive-p (tree-answer-thread answer)))
                     (setf (tree-answer-thread answer)
                           (tuatara.runtime:make-guarded-thread #'look :name "tuatara evidence holding")))
                   (let ((words (sb-thread:join-thread (tree-answer-thread answer) :timeout 1/10 :default :looking)))
                     (cond ((not (eq words :looking)) words)
                           ((and ended (not anew)) (tree-answer-words answer))
                           (t (when anew (setf (tree-answer-owed-p answer) t))
                              (values (format nil "~a is being looked through for evidence directories"
                                              (abbreviated-path name))
                                      :looking)))))))))))

(defvar *writing-told* (make-hash-table :test 'equal :synchronized t)
  "What SAY-WRITING-ONCE has said so far, each once.")

(defun say-writing-once (words)
  "Say WORDS, something you should know of in writing a file or keeping one
as evidence, in the echo area and *Messages*, the first time only."
  (unless (gethash words *writing-told*)
    (setf (gethash words *writing-told*) t)
    (message "~a" words)))

(defmethod tuatara.io:host-say-writing ((host defaults-host) words)
  "Say WORDS of a file written, the first time only (SAY-WRITING-ONCE)."
  (say-writing-once words))
