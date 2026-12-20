;;;; lisp/files/evidence.lisp --- Evidence directories: every file in them opened safely, and nothing written in them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; *EVIDENCE-DIRECTORIES* names the directories whose files are evidence: a path
;;;; with * and ** in it, a directory's name, or a pattern for case directories with
;;;; the directory of evidence in each. A file is evidence when a directory on its
;;;; real path, links followed and a drive mounted twice seen under both its
;;;; names, is one of them; everything below it is too. Such a file opens
;;;; safely however it is opened, and the editor writes nothing there: the
;;;; core asks EVIDENCE-WRITING-REFUSAL before every file it writes, makes,
;;;; renames or deletes (TUATARA.IO:HOST-WRITING-REFUSAL), told where the
;;;; directory it opened really is. Names are compared without regard to case, as
;;;; some drives store them. Each directory's answer is kept until the setting
;;;; changes or the directory is another one (a drive mounted over it); with no
;;;; directory named, nothing is looked at. COPY-FROM-EVIDENCE copies files out,
;;;; each checked by its SHA-256, with a log beside the copies.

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
\\[check-health], and until it is mended every file but those of Tuatara's own
configuration directory (~/.config/tuatara/, where the init file is) counts as
evidence: it opens safely and nothing is written, the mode line saying why.
\\[describe-evidence] says whether a file is evidence and by which entry;
\\[copy-from-evidence] copies files out of one, each checked by its SHA-256.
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

;;; The entries as read

(define-record (evidence-entry (:constructor make-evidence-entry (given kind pattern withins then)) (:copier nil))
  "An entry of *EVIDENCE-DIRECTORIES* as it is read. GIVEN is the entry as it was
written. KIND is :GLOB, :NAME or :REGEX. PATTERN is the globs (as written, and
with their fixed directories at the front where they really are), the name, or the
scanner. WITHINS is the directory it is held to as written and where it really is
\(each with no / at its end), or NIL. THEN is the names of the directories below a
matched one that are the evidence. TARGETS is the real paths of the directories
that links it matches lead to (ENTRY-LINK-TARGETS), learnt in the background
and as they are met. LINKS is how they were looked for. Names are kept in
Unicode's composed form (NFC-NAME)."
  (given nil :documentation "The entry of *EVIDENCE-DIRECTORIES* as written.")
  (kind nil :documentation "What kind of entry it is: :GLOB, :NAME or :REGEX.")
  (pattern nil :documentation "The globs, the directory's name or the scanner of the entry.")
  (withins nil :documentation "The directory the entry is held to, as written and where it really is, or NIL.")
  (then nil :documentation "The names of the directories below a matched one that are the evidence.")
  (targets '() :documentation "The real paths of the directories that links the entry matches lead to.")
  (links nil
         :documentation "How the links the entry matches were looked for: NIL not yet, :WHOLE, :CAPPED (not
all of its directories), :ANYWHERE (not looked for; it may match anywhere)."))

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
  (let ((real (tuatara.io:real-path-so-far (tuatara.io:native (tuatara.io:expand-path path)))))
    (if (zerop (length real)) "/" real)))

(defun glob-fixed-end (glob)
  "Where the directories at the front of GLOB that hold none of * ? [ \\ end:
the position of the / after the last of them, or GLOB's length when it holds
none of them at all."
  (let ((special (position-if (lambda (c) (find c "*?[\\")) glob)))
    (if special
        (or (position #\/ glob :end special :from-end t) 0)
        (length glob))))

(defun read-glob-entry (given)
  "GIVEN, a directory's path with * and ** in it, read as an evidence entry, its
glob kept as written and with its fixed front where it really is, the whole
of it followed when it holds no * ? or [ (a link named as the evidence
directory counts as the directory it leads to); an error saying why it cannot be."
  (when (zerop (length (string-trim " " given)))
    (refuse "an empty path names no directory"))
  (unless (or (char= (char given 0) #\/) (char= (char given 0) #\~))
    (refuse "~s is not a path from the root or from ~~/" given))
  ;; a directory on another machine, kept as written, nothing here asked
  (when (remote-name-p given)
    (multiple-value-bind (host path) (remote-name-parts given)
      (unless (uiop:string-prefix-p "/" path)
        (refuse "~s is not a path from the root there" given))
      (return-from read-glob-entry
        (make-evidence-entry given :glob (list (nfc-name (remote-name host (if (string= path "/")
                                                                                path
                                                                                (string-right-trim "/" path)))))
                             nil nil))))
  (let* ((glob (nfc-name (written-directory-name given)))
         (end (glob-fixed-end glob))
         (front (if (plusp end) (string-right-trim "/" (nfc-name (real-directory-name (subseq glob 0 end)))) "")))
    (make-evidence-entry given :glob (remove-duplicates (list glob (concatenate 'string front (subseq glob end)))
                                                        :test #'string=)
                         nil nil)))

(defun read-directory-within (within)
  "The directory :within names, WITHIN, as written and where it really is; an
error when it is not a path from the root or from ~/."
  (unless (and (stringp within) (plusp (length within)) (find (char within 0) "/~"))
    (refuse ":within ~s is not a directory's path from the root or from ~~/" within))
  (remove-duplicates (list (nfc-name (written-directory-name within)) (nfc-name (real-directory-name within)))
                     :test #'string=))

(defun read-list-entry (given)
  "GIVEN, a list beginning with :name or :regex, read as an evidence entry; an
error saying why it cannot be. A regular expression matches a directory's
whole name: it is read as \\A(?:RE)\\z."
  (unless (and (keywordp (first given)) (evenp (length given)))
    (refuse "~s is not :name or :regex followed by keywords and their values" given))
  (loop for (key) on given by #'cddr
        unless (member key '(:name :regex :within :then))
          do (refuse "~s is none of :name, :regex, :within and :then" key))
  (let ((name (getf given :name)) (regex (getf given :regex))
        (within (getf given :within)) (then (getf given :then)))
    (when (and name regex) (refuse "an entry has :name or :regex, not both"))
    (let ((withins (and within (read-directory-within within))))
      (cond (name
             (unless (and (stringp name) (plusp (length name)) (not (find #\/ name)))
               (refuse ":name ~s is not the name of one directory" name))
             (when then (refuse ":then goes with :regex"))
             (make-evidence-entry given :name (nfc-name name) withins nil))
            (regex
             (unless (stringp regex) (refuse ":regex ~s is not a string" regex))
             (handler-case (tuatara.syntax:compile-pattern regex :case-fold t)
               (error (e) (refuse ":regex ~s cannot be used: ~a" regex e)))
             (let ((scanner (tuatara.syntax:compile-pattern (format nil "\\A(?:~a)\\z" regex) :case-fold t))
                   (names (and then
                               (if (and (stringp then) (plusp (length then)) (char/= (char then 0) #\/))
                                   (mapcar #'nfc-name
                                           (remove ""
                                                   (uiop:split-string (string-right-trim "/" then) :separator "/")
                                                   :test #'string=))
                                   (refuse ":then ~s is not a directory's name, or path, inside the one matched"
                                           then)))))
               (when (intersection names '("." "..") :test #'string=)
                 (refuse ":then ~s leads out of the directory matched" then))
               (make-evidence-entry given :regex scanner withins names)))
            (t (refuse "~s has neither :name nor :regex" given))))))

(defun read-evidence-entry (given)
  "GIVEN, an entry of *EVIDENCE-DIRECTORIES*, as an EVIDENCE-ENTRY, the links it
matches not looked for yet (EVIDENCE-KEEPER does, in the background); an
error saying why it cannot be read."
  (cond ((stringp given) (read-glob-entry given))
        ((consp given) (read-list-entry given))
        (t (refuse "~s is neither a directory's path nor a list beginning with :name or :regex" given))))

;;; The setting in force

(define-record (evidence-rules (:constructor make-evidence-rules (setting copy entries problems)) (:copier nil))
  "*EVIDENCE-DIRECTORIES* as read: SETTING, its value, and COPY, a copy of it, to
tell when it changes; ENTRIES, those read (EVIDENCE-ENTRY); PROBLEMS, each
\(GIVEN . WHY) for an entry that could not be; DIRECTORIES, each directory's answer
by its real path (DIRECTORY-EVIDENCE); HOLDING, each directory's answer of
DIRECTORY-HOLDS-EVIDENCE-P; LINKED, true once the links its entries match have
been looked for (EVIDENCE-KEEPER); FORGOTTEN, how many times DIRECTORIES and
HOLDING were emptied (FORGET-KEPT-ANSWERS), so that an answer worked out
before is not kept after."
  (setting nil :documentation "The value of *EVIDENCE-DIRECTORIES* the rules were read from.")
  (copy nil :documentation "A copy of the value the rules were read from.")
  (entries nil :documentation "The entries read.")
  (problems nil :documentation "The entries not read, each (GIVEN . WHY).")
  (directories (make-hash-table :test 'equal :synchronized t)
               :documentation "Each directory's answer so far, by its real path.")
  (holding (make-hash-table :test 'equal :synchronized t)
           :documentation "Each directory's answer of DIRECTORY-HOLDS-EVIDENCE-P so far.")
  (linked nil :documentation "True once the links the entries match have been looked for.")
  (forgotten 0 :documentation "How many times the answers kept have been dropped."))

(defvar *evidence-rules* nil
  "*EVIDENCE-DIRECTORIES* as last read (EVIDENCE-RULES), or NIL.")

(defvar *evidence-generation* (list 0)
  "A cons whose car counts how many times *EVIDENCE-DIRECTORIES* has been read
anew: a buffer's answer (BUFFER-EVIDENCE) stands while it is the same.")

(defun evidence-generation ()
  "How many times *EVIDENCE-DIRECTORIES* has been read anew so far, for answers
kept elsewhere to be looked at again when it changes; NIL while it names no
directory."
  (and (evidence-rules) (car *evidence-generation*)))

(defvar *evidence-lock* (sb-thread:make-mutex :name "tuatara evidence directories")
  "Held while *EVIDENCE-DIRECTORIES* is read anew.")

(defvar *mounts-changed* nil
  "True once the drives mounted are known to have changed and the rules not yet
read again for it (NOTE-MOUNTS-CHANGED).")

(defvar *evidence-keeper-waits* (list '())
  "A cons whose car holds the cancels of the waits of the threads keeping
rules (WAIT-FOR-MOUNTS), one ending among them: STOP-WORK on one wakes its
thread at once (WAKE-EVIDENCE-KEEPER).")

(defun wake-evidence-keeper ()
  "Wake the threads keeping rules (EVIDENCE-KEEPER) from their waits, to read
them again or to end; each then looks at what has changed. Any thread may
call it."
  (sb-thread:barrier (:memory))
  (dolist (wait (car *evidence-keeper-waits*))
    (tuatara.runtime:stop-work wait)))

(defun note-mounts-changed ()
  "Have the rules in force read again, as when a drive is mounted or taken away:
the thread keeping them (EVIDENCE-KEEPER) is woken to do it."
  (setf *mounts-changed* t)
  (wake-evidence-keeper))

(defun read-evidence-rules (value)
  "VALUE, a value of *EVIDENCE-DIRECTORIES*, read as EVIDENCE-RULES, the links its
entries match not looked for yet: quick, on whichever thread asks."
  (let ((entries '()) (problems '()))
    (if (alexandria:proper-list-p value)
        (dolist (given value)
          (handling-errors-reported ("reading the evidence directory ~s" given)
              (push (read-evidence-entry given) entries)
            (error (e) (push (cons given (princ-to-string e)) problems))))
        (push (cons value "the setting is no list of entries") problems))
    (make-evidence-rules value (copy-tree value) (nreverse entries) (nreverse problems))))

(defun next-evidence-generation ()
  "Begin a new generation of the rules (EVIDENCE-GENERATION), whichever thread asks."
  (sb-ext:atomic-incf (car *evidence-generation*)))

(defun publish-evidence-rules (rules)
  "Put RULES in force, then begin a new generation, every answer kept
elsewhere looked at again, and wake a thread keeping other rules to end. A
reader that finds the new generation finds RULES in force too."
  (publish *evidence-rules* rules)
  (next-evidence-generation)
  (wake-evidence-keeper))

(defun add-entry-targets (entry targets)
  "Make the directories TARGETS (real paths) evidence by ENTRY too; true when
one of them was not before."
  (sb-thread:with-recursive-lock (*evidence-lock*)
    (let ((new (set-difference targets (evidence-entry-targets entry) :test #'string-equal)))
      (when new
        (publish (evidence-entry-targets entry) (append new (evidence-entry-targets entry)))
        t))))

(defun link-evidence-rules (rules)
  "Look for the links the entries of RULES match (ENTRY-LINK-TARGETS), and
once found put them in force: what was kept of each directory dropped, and,
when RULES are those in force, a new generation begun (rules not yet in force
begin theirs as they are put in force)."
  (dolist (entry (evidence-rules-entries rules))
    (multiple-value-bind (targets how) (entry-link-targets entry)
      (add-entry-targets entry targets)
      (setf (evidence-entry-links entry) how)))
  (forget-kept-answers rules)
  (setf (evidence-rules-linked rules) t))

(defun forget-kept-answers (rules)
  "Drop every answer RULES keep, of each directory (DIRECTORY-EVIDENCE) and of
holding (DIRECTORY-HOLDS-EVIDENCE-P), counting it, so that an answer worked out
meanwhile is not kept (KEEP-ANSWER); for the rules in force, a new generation
is begun, so that what is kept elsewhere by generation is worked out again
too."
  (sb-ext:with-locked-hash-table ((evidence-rules-holding rules))
    (incf (evidence-rules-forgotten rules))
    (clrhash (evidence-rules-directories rules))
    (clrhash (evidence-rules-holding rules)))
  (when (eq *evidence-rules* rules)
    (next-evidence-generation)))

(defun keep-answer (rules table key value since)
  "Keep VALUE for KEY in TABLE, one of RULES' tables, unless the answers were
dropped since SINCE, the count of FORGET-KEPT-ANSWERS when it was worked out
from. Returns VALUE."
  (sb-ext:with-locked-hash-table ((evidence-rules-holding rules))
    (when (= since (evidence-rules-forgotten rules))
      (setf (gethash key table) value)))
  value)

(defun wait-for-mounts (fd ready-p)
  "Wait, asleep, until the system says the drives mounted changed, told by the
file of them open as file descriptor (FD), or NIL when it could not be opened,
or until the thread is woken (WAKE-EVIDENCE-KEEPER); not at all while
READY-P, a function of none, is true, which is asked once the wait can be
woken. A change the system tells of is noted (*MOUNTS-CHANGED*). Nothing is
read: the system marks the open file (+POLLPRI+, +POLLERR+) when a drive is
mounted or taken away."
  (let ((cancel (list nil)))
    (sb-ext:atomic-update (car *evidence-keeper-waits*) (lambda (waits) (cons cancel waits)))
    (unwind-protect
         (unless (funcall ready-p)
           (tuatara.runtime:stoppable-work (cancel)
             (if fd
                 (when (logtest (logior +pollpri+ +pollerr+)
                                (tuatara.runtime:stoppable (tuatara.io:poll-fd fd +pollpri+ nil)))
                   (setf *mounts-changed* t))
                 (tuatara.runtime:stoppable (loop (sleep 3600))))))
      (sb-ext:atomic-update (car *evidence-keeper-waits*) (lambda (waits) (remove cancel waits))))))

(defun evidence-keeper (rules)
  "The work of the thread that keeps RULES, those in force: the links their
entries match looked for, then a wait for the drives mounted to change
\(WAIT-FOR-MOUNTS); when they do, the rules read again here, links and all,
and put in force in one step, the old ones serving meanwhile. Ends once
other rules are in force, or none, or the setting names no directory."
  (unless (evidence-rules-linked rules)
    (link-evidence-rules rules))
  (let ((fd (ignoring-errors-reported ("opening ~a" *mounts-info-file*)
              (tuatara.io:open-for-reading *mounts-info-file* nil :accept '(:regular)))))
    (unwind-protect
         (loop
           (wait-for-mounts fd (lambda () (or *mounts-changed* (not (eq *evidence-rules* rules)))))
           (unless (and *evidence-directories* (eq *evidence-rules* rules)) (return))
           (when (shiftf *mounts-changed* nil)
             (let ((fresh (read-evidence-rules (evidence-rules-setting rules))))
               (link-evidence-rules fresh)
               (sb-thread:with-mutex (*evidence-lock*)
                 (unless (eq *evidence-rules* rules) (return))
                 (publish-evidence-rules fresh))
               (setf rules fresh))))
      (tuatara.runtime:close-fd-quietly fd "~a" *mounts-info-file*))))

(defvar *evidence-keeper* nil
  "The thread keeping the rules in force (EVIDENCE-KEEPER), or NIL.")

(defvar *evidence-saving* nil
  "True while the program is being saved: no thread keeping the rules is
started then (STOP-EVIDENCE-KEEPER).")

(defun start-evidence-keeper (rules)
  "Have a thread of its own keep RULES (EVIDENCE-KEEPER); none while the
program is being saved (*EVIDENCE-SAVING*)."
  (unless *evidence-saving*
    (setf *evidence-keeper*
          (tuatara.runtime:make-guarded-thread (lambda () (evidence-keeper rules))
                                               :name "tuatara evidence directories"))))

(defun evidence-rules ()
  "*EVIDENCE-DIRECTORIES* as read now (EVIDENCE-RULES), read again when it was
changed: quickly, on whichever thread asks, the links its entries match and
the drives mounted then followed in the background (EVIDENCE-KEEPER), which
reads them again when the drives change, and is started again should it
have ended. NIL at once when it names no directory; the rules read before are
then let go of, and the thread keeping them ends."
  (let ((value *evidence-directories*))
    (if (null value)
        (when *evidence-rules*
          (sb-thread:with-mutex (*evidence-lock*)
            (setf *evidence-rules* nil))
          (wake-evidence-keeper)
          nil)
        (let ((rules *evidence-rules*))
          (if (and rules (eq value (evidence-rules-setting rules)) (equal value (evidence-rules-copy rules)))
              (progn
                (let ((keeper *evidence-keeper*))
                  (unless (and keeper (sb-thread:thread-alive-p keeper))
                    (sb-thread:with-mutex (*evidence-lock*)
                      (let ((keeper *evidence-keeper*))
                        (unless (and keeper (sb-thread:thread-alive-p keeper))
                          (start-evidence-keeper rules))))))
                rules)
              (sb-thread:with-mutex (*evidence-lock*)
                (let ((rules *evidence-rules*))
                  (if (and rules (eq value (evidence-rules-setting rules)) (equal value (evidence-rules-copy rules)))
                      rules
                      (let ((fresh (read-evidence-rules value)))
                        (publish-evidence-rules fresh)
                        (start-evidence-keeper fresh)
                        fresh)))))))))

(defun stop-evidence-keeper ()
  "Let go of the rules in force and wait, a few seconds at most, for the
thread keeping them to end, none started again until the saved program
starts (*EVIDENCE-SAVING*): none runs while the program is saved."
  (setf *evidence-saving* t
        *evidence-rules* nil)
  (wake-evidence-keeper)
  (let ((keeper *evidence-keeper*))
    (when (and keeper (sb-thread:thread-alive-p keeper))
      (ignoring-errors-reported ("waiting for the evidence keeper to end")
        (sb-thread:join-thread keeper :timeout 5 :default nil))))
  (setf *evidence-keeper* nil))

(defun evidence-saved ()
  "In the saved program as it starts: threads keeping the rules may be started again."
  (setf *evidence-saving* nil))

(pushnew 'stop-evidence-keeper sb-ext:*save-hooks*)
(pushnew 'evidence-saved sb-ext:*init-hooks*)

(defun evidence-problems-words ()
  "What is wrong with the entries of *EVIDENCE-DIRECTORIES*, a sentence each; NIL
when nothing is."
  (let ((rules (evidence-rules)))
    (and rules
         (loop for (given . why) in (evidence-rules-problems rules)
               collect (let ((*print-pretty* nil))
                         (format nil "*evidence-directories*: ~s cannot be read: ~a; every file but Tuatara's ~
                                      own configuration counts as evidence until it is mended"
                                 given why))))))

(defun configuration-directories ()
  "Tuatara's own configuration directories, as native names: the one
CONFIG-PATH names and the init file's (CONFIG-FILE), each as written and where
it really is, links followed."
  (let ((written (remove-duplicates (list (config-path "")
                                          (tuatara.io:parent-path (tuatara.io:native (config-file))))
                                    :test #'string=)))
    (remove-duplicates (append written
                               (loop for directory in written
                                     for real = (ignore-errors (tuatara.io:real-path directory))
                                     when real collect real))
                       :test #'string=)))

(defun unread-evidence-entry (rules &optional path)
  "The first entry of RULES, *EVIDENCE-DIRECTORIES* as read, that could not be
read, as (GIVEN . WHY); NIL when every one was, or when PATH, given, is in
Tuatara's own configuration directory (CONFIGURATION-DIRECTORIES), so that the
entry can be mended in the init file. While there is one, every other file
counts as evidence."
  (and (evidence-rules-problems rules)
       (not (and path
                 (let ((written (absolute-native path)))
                   (some (lambda (directory) (tuatara.io:path-within-p written directory))
                         (configuration-directories)))))
       (first (evidence-rules-problems rules))))

;;; Which directories are evidence

(defun within-directory-p (directory tops)
  "True when DIRECTORY, a path, is one of TOPS or within one, case disregarded."
  (some (lambda (top) (tuatara.io:path-within-p (string-downcase directory) (string-downcase top))) tops))

(defun evidence-entry-matches-p (entry directory)
  "True when DIRECTORY, a directory's path (as written or where it really is) with no
/ at its end, is an evidence directory by ENTRY itself (directories within it are
not looked at here): its path or names as the entry says, or a directory a link
the entry matches leads to."
  (let ((directory (nfc-name directory))
        (withins (evidence-entry-withins entry)))
    (or (member directory (evidence-entry-targets entry) :test #'string-equal)
        (ecase (evidence-entry-kind entry)
          (:glob (some (lambda (glob) (glob-match glob directory :test #'char-equal)) (evidence-entry-pattern entry)))
          (:name (and (string-equal (tuatara.io:native-file-name directory) (evidence-entry-pattern entry))
                      (or (null withins) (within-directory-p directory withins))))
          (:regex (let* ((names (glob-components directory))
                         (then (evidence-entry-then entry))
                         (case (- (length names) (length then) 1)))
                    (and (>= case 0)
                         (every #'string-equal then (nthcdr (1+ case) names))
                         (cl-ppcre:scan (evidence-entry-pattern entry) (nth case names))
                         (or (null withins)
                             (within-directory-p (format nil "/~{~a~^/~}" (subseq names 0 (1+ case))) withins)))))))))

(defparameter *evidence-link-search-directories* 5000
  "The most directories looked through for each entry of *EVIDENCE-DIRECTORIES*, when
it is read, for links it matches (ENTRY-LINK-TARGETS).")

(defun entry-search-root (entry)
  "Where to look for the directories ENTRY matches: its fixed front for a glob
\(where it really is), its :within directory, else NIL (anywhere)."
  (ecase (evidence-entry-kind entry)
    (:glob (let* ((glob (car (last (evidence-entry-pattern entry)))) (end (glob-fixed-end glob)))
             (cond ((= end (length glob)) (tuatara.io:parent-path glob))
                   ((plusp end) (subseq glob 0 end))
                   (t "/"))))
    ((:name :regex) (car (last (evidence-entry-withins entry))))))

(defun entry-link-targets (entry)
  "The real paths of the directories ENTRY matches by a path that goes through
a link: a link named as an evidence directory (~/cases/2026-0001/evidence
leading to a drive's directory), or a directory reached through a link on the
way (~/cases/2026-0001 leading to a drive's directory that holds evidence/),
makes the directory as it really is evidence under its own path too. Looked
for where the entry starts (ENTRY-SEARCH-ROOT), the drives mounted there too,
within *EVIDENCE-LINK-SEARCH-DIRECTORIES* directories, as deep as a glob
without ** can match. A link is followed only where what it leads to can still
hold a match (ENTRY-HOLDING); a directory matched is not entered, so that no
link in evidence is read. NIL for an entry that may match anywhere. As a
second value how they were looked for: :WHOLE, :CAPPED (the directories there
were more) or :ANYWHERE."
  (let ((root (entry-search-root entry)) (found '()) (how (if (entry-search-root entry) :whole :anywhere))
        (through-links (make-hash-table :test 'equal)))
    (when (and root (eq :directory (tuatara.io:path-kind root)))
      ;; the depth counted on the glob the root is taken from, its front where it really is
      (let* ((glob (and (eq (evidence-entry-kind entry) :glob) (car (last (evidence-entry-pattern entry)))))
             (depth (and glob (not (search "**" glob))
                         (max 0 (- (count #\/ glob) (count #\/ (string-right-trim "/" root)))))))
        (unless (walk-directory
                 (tuatara.io:slash-ended root)
                 (lambda (directory relative listed)
                   (declare (ignore relative))
                   (when listed
                     (destructuring-bind (name kind &optional size own &rest rest) listed
                       (declare (ignore size rest))
                       (when (eq kind :directory)
                         (let ((path (concatenate 'string directory name))
                               (through (or (eq own :symlink) (gethash directory through-links))))
                           (cond ((evidence-entry-matches-p entry path)
                                  (when through
                                    (let ((real (ignoring-errors-reported ("finding where ~a really is" path)
                                                  (tuatara.io:real-path path))))
                                      (when (and real (string/= real path))
                                        (pushnew (nfc-name real) found :test #'string=))))
                                  nil)
                                 ((not through) t)
                                 ((not (eq :no (entry-holding entry path)))
                                  (setf (gethash (concatenate 'string path "/") through-links) t)
                                  t)))))))
                 :max-depth depth :no-pseudo t :follow-links t :limit *evidence-link-search-directories*)
          (setf how :capped))))
    (values found how)))

(defvar *mounts* :unread
  "The drives mounted (MOUNTS-SHOWN) while one directory is looked at: read
once when first wanted.")

(defun directory-aliases (directory)
  "The other paths that lead to the directory DIRECTORY (a real path) through a
drive, or a directory of one, mounted in more than one place."
  (when (eq *mounts* :unread)
    (setf *mounts* (ignoring-errors-reported ("reading the drives mounted") (mounts-shown))))
  (let ((here (loop with best = nil
                    for mount in *mounts*
                    when (and (tuatara.io:path-within-p directory (third mount))
                              (or (null best) (> (length (third mount)) (length (third best)))))
                      do (setf best mount)
                    finally (return best))))
    (when here
      (destructuring-bind (device root place &optional type) here
        (declare (ignore type))
        (let ((inside (concatenate 'string
                                   (string-right-trim "/" root)
                                   (subseq directory (length (string-right-trim "/" place))))))
          (loop for (other-device other-root other-place) in *mounts*
                when (and (string= device other-device)
                          (not (and (string= root other-root) (string= place other-place)))
                          (tuatara.io:path-within-p inside other-root))
                  collect (let ((alias (concatenate 'string (string-right-trim "/" other-place)
                                                    (subseq inside (length (string-right-trim "/" other-root))))))
                            (if (zerop (length alias)) "/" alias))))))))

(defun directory-above (directory)
  "The directory DIRECTORY (a path with no / at its end) is in, with no / at its
end: / for one at the root."
  (let ((above (string-right-trim "/" (tuatara.io:parent-path directory))))
    (if (zerop (length above)) "/" above)))

(defvar *aliases-followed* nil
  "True while a directory's other names are looked at, so that theirs are not.")

(defun directory-evidence (rules directory)
  "The evidence directory DIRECTORY (a real path with no / at its end, / for the
root) is, or is within, by RULES, as (EVIDENCE-DIRECTORY . ENTRY), or NIL: by
its own path or any directory above it, or by another path it is mounted at
too. Each directory's answer is kept until RULES change or the directory is
another (a drive mounted over it): one examination of it when kept."
  (let* ((since (evidence-rules-forgotten rules))
         (stamp (tuatara.io:path-stamp directory :failure nil))
         (key (and stamp (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp))))
         (kept (and key (gethash directory (evidence-rules-directories rules)))))
    (if (and kept (equal (cdr kept) key) (not *aliases-followed*))
        (car kept)
        (let ((found (or (let ((entry (find-if (lambda (entry) (evidence-entry-matches-p entry directory))
                                               (evidence-rules-entries rules))))
                           (and entry (cons directory entry)))
                         (and (string/= directory "/")
                              (directory-evidence rules (directory-above directory)))
                         ;; its other names last: by its own, the directory is named as you know it
                         (and (not *aliases-followed*)
                              (let ((*aliases-followed* t))
                                (some (lambda (alias) (directory-evidence rules alias))
                                      (directory-aliases directory)))))))
          (when (and key (not *aliases-followed*))
            (keep-answer rules (evidence-rules-directories rules) directory (cons found key) since))
          found))))

(defun written-evidence-match (rules written &optional (entries (evidence-rules-entries rules)))
  "The evidence directory the place WRITTEN (an absolute path as written, . and ..
taken out) is, or is in, by ENTRIES (as standard those of RULES) and the
names on it alone, the disk not asked: the deepest directory of it an entry
matches, as (EVIDENCE-DIRECTORY . ENTRY), or NIL. A link here named as an
evidence directory is told so however far it leads."
  (loop for end = (length written) then (position #\/ written :end end :from-end t)
        while (and end (plusp end))
        do (let* ((directory (subseq written 0 end))
                  (entry (find-if (lambda (entry) (evidence-entry-matches-p entry directory)) entries)))
             (when entry
               (unless (remote-name-p directory)
                 (learn-link-target rules entry directory))
               (return (cons directory entry))))))

(defun learn-link-target (rules entry directory)
  "When DIRECTORY, an evidence directory by ENTRY of RULES as written, really
is elsewhere, a link on its path or itself a link, make the directory as it
really is evidence by ENTRY too from now on, what is kept of each directory
dropped and, for the rules in force, a new generation begun."
  (let ((real (ignoring-errors-reported ("finding where ~a leads" directory) (tuatara.io:real-path directory))))
    (when (and real (not (string-equal (nfc-name real) (nfc-name directory)))
               (add-entry-targets entry (list (nfc-name real))))
      (forget-kept-answers rules))))

(defun absolute-native (path)
  "PATH as a native name from the root, as the system takes it: a relative
one from the process's own directory, . and .. taken out."
  (let ((name (tuatara.io:native path)))
    (tuatara.io:clean-path (if (and (plusp (length name)) (char= (char name 0) #\/))
                               name
                               (concatenate 'string (tuatara.io:slash-ended (sb-posix:getcwd)) name)))))

(defun place-evidence (rules real)
  "The evidence directory the place at REAL (a real path, its last name not
followed) is, or is in, by RULES, as (EVIDENCE-DIRECTORY . ENTRY), or NIL."
  (or (let ((entry (find-if (lambda (entry) (evidence-entry-matches-p entry real)) (evidence-rules-entries rules))))
        (and entry (cons real entry)))
      (if (eq :directory (tuatara.io:path-kind real :follow nil))
          (directory-evidence rules real)
          (and (string/= real "/")
               (directory-evidence rules (directory-above real))))))

(defun evidence-match (rules real &optional written)
  "The evidence directory the place at REAL (a real path) is, or is in, by RULES,
as (EVIDENCE-DIRECTORY . ENTRY), or NIL; WRITTEN, the place as written
\(ABSOLUTE-NATIVE), is matched too (WRITTEN-EVIDENCE-MATCH)."
  (let ((*mounts* :unread))
    (or (and written (written-evidence-match rules written))
        (place-evidence rules real))))

(defun walked-evidence-match (rules written &key follow)
  "The evidence directory the place WRITTEN (ABSOLUTE-NATIVE) is, or is in, by
RULES, as (EVIDENCE-DIRECTORY . ENTRY), or NIL. Its names are taken one at a
time from the root, and each place is matched (PLACE-EVIDENCE) before a link
there is read and followed (MAP-PATH-PLACES), so that no link in an evidence
directory is ever read: reading one changes its access time. Its last name is
followed too with FOLLOW, as when what it holds is read."
  (let ((*mounts* :unread))
    (map-path-places written (lambda (place stamp)
                               (declare (ignore stamp))
                               (place-evidence rules place))
                     :follow follow)))

(defun evidence-path-p (path &key follow)
  "True when the file or directory at PATH is evidence (*EVIDENCE-DIRECTORIES*):
it is an evidence directory, or within one, by where it really is, links on
the way followed. A link at PATH is judged by its own place, where taking it
away writes nothing in evidence; with FOLLOW, by what it leads to as well, as
when what it holds is read. Two values then: the evidence directory (a native
name ending in /) and the entry of *EVIDENCE-DIRECTORIES* that makes it one,
as written. NIL at once when the setting names no directory. While an entry
cannot be read
\(UNREAD-EVIDENCE-ENTRY), every path an entry read does not match is evidence
too, except those in Tuatara's own configuration directory; the two values
are then the root, /, and that entry. A path on another machine
\(/ssh:HOST:/path) is told here by its name alone, as written, nothing asked
of the server; the work done there asks it too (REMOTE-EVIDENCE)."
  (let ((rules (evidence-rules)))
    (when (and rules path)
      (let* ((remote (remote-name-p path))
             (written (if remote path (absolute-native (tuatara.io:expand-path path))))
             (match (if remote
                        (written-evidence-match rules written)
                        (or (written-evidence-match rules written)
                            (walked-evidence-match rules written :follow follow))))
             (unread (unread-evidence-entry rules (and (not remote) written))))
        (cond (match (values (tuatara.io:slash-ended (car match)) (evidence-entry-given (cdr match))))
              (unread (values "/" (car unread))))))))

(defun evidence-words (directory entry)
  "Why nothing is written in DIRECTORY, an evidence directory made one by ENTRY of
*EVIDENCE-DIRECTORIES*, as every refusal of it says it; for an entry that cannot
be read, that nothing is written anywhere until it is mended."
  (let ((*print-pretty* nil)
        (unread (let ((rules (evidence-rules)))
                  (and rules (assoc entry (evidence-rules-problems rules) :test #'equal)))))
    (if unread
        (format nil "an entry of *evidence-directories* cannot be read (~s: ~a), and nothing but Tuatara's own ~
                     configuration is written until it is mended"
                entry (cdr unread))
        (format nil "~a is an evidence directory (*evidence-directories*: ~s), and nothing is written in it"
                (abbreviated-path directory) entry))))

(defun evidence-refusal (operation path)
  "The words refusing OPERATION (a verb phrase, \"save\") on PATH, as every
refusal of a write in an evidence directory says them: NIL when PATH is no
evidence (EVIDENCE-PATH-P)."
  (multiple-value-bind (directory entry) (evidence-path-p path)
    (and directory
         (princ-to-string
          (make-condition 'tuatara.io:writing-refused
                          :operation operation
                          :path (abbreviated-path
                                 (tuatara.io:clean-path (tuatara.io:native (tuatara.io:expand-path path))))
                          :reason (evidence-words directory entry))))))

(defun evidence-writing-refusal (path &key dirfd fd (follow t))
  "Why nothing may be written at PATH, the words of EVIDENCE-WORDS, when it is
evidence. The answer is told by the path as written (a relative one taken from
the process's directory, as the system takes it). It is also told by where the
thing open as file descriptor (FD), or the directory open as DIRFD with PATH's
name in it, really is, else by where PATH leads: a link at its end by its own
place and, with FOLLOW, by what it leads to as well. NIL when it is not. With
PATH NIL, true when *EVIDENCE-DIRECTORIES* names any directory. The core asks
this before it writes \(TUATARA.IO:HOST-WRITING-REFUSAL)."
  (let* ((rules (evidence-rules))
         (unread (and rules path (unread-evidence-entry rules path))))
    (cond ((null rules) nil)
          ((null path) t)
          (unread (evidence-words "/" (car unread)))
          (t (let* ((written (absolute-native path))
                    (real (or (and fd (tuatara.io:fd-real-path fd))
                              (and dirfd (let ((directory (tuatara.io:fd-real-path dirfd)))
                                           (and directory (concatenate 'string (string-right-trim "/" directory) "/"
                                                                    (tuatara.io:native-file-name written)))))))
                    (match (if real
                               (evidence-match rules real written)
                               (or (written-evidence-match rules written)
                                   (walked-evidence-match rules written :follow follow)))))
               (and match (evidence-words (car match) (evidence-entry-given (cdr match)))))))))

;;; Directories holding evidence

(defparameter *evidence-holding-search-directories* 5000
  "The most directories looked through to tell whether a directory holds an evidence
directory (DIRECTORY-HOLDS-EVIDENCE-P) where the entries alone cannot tell: one
with more, not all looked through, counts as holding one.")

(defun glob-holding (glob directory)
  "What the glob GLOB of an entry says of DIRECTORY (a path from the root, no / at
its end) holding a directory it matches. The answer is :YES when a directory it names
exactly, with nothing special in it, is within DIRECTORY and there. It is :NO when
it can match nothing within DIRECTORY. Otherwise it is the directory to look through,
the deeper of DIRECTORY and the glob's fixed front, and how deep the glob reaches
below it \(NIL for any depth, with **)."
  (let ((end (glob-fixed-end glob)))
    (cond ((= end (length glob))
           (if (and (within-directory-p glob (list directory)) (tuatara.io:path-kind glob)) :yes :no))
          (t (let* ((front (if (plusp end) (subseq glob 0 end) "/"))
                    (pattern (glob-components (subseq glob end)))
                    (deep (if (find "**" pattern :test #'string=) nil (length pattern))))
               (cond ((within-directory-p front (list directory)) (values front deep))
                     ((within-directory-p directory (list front))
                      (let ((below (glob-components (subseq directory (length (string-right-trim "/" front)))))
                            (left pattern))
                        (dolist (name below (if left (values directory (and deep (length left))) :yes))
                          (cond ((null left) (return :yes))
                                ((string= (first left) "**") (return (values directory nil)))
                                ((glob-match (first left) (nfc-name name) :test #'char-equal) (pop left))
                                (t (return :no))))))
                     (t :no)))))))

(defun entry-holding (entry directory)
  "What ENTRY says of DIRECTORY (a path from the root, no / at its end) holding
an evidence directory: :YES, :NO, or the directories to look through, each (ROOT .
DEPTH), DEPTH NIL for any depth. Told from the entry and the links found for
it alone; the disk is asked only whether a directory it names exactly is there."
  (if (some (lambda (target) (within-directory-p target (list directory))) (evidence-entry-targets entry))
      :yes
      (ecase (evidence-entry-kind entry)
        (:glob (let ((looks '()))
                 (dolist (glob (evidence-entry-pattern entry) (or looks :no))
                   (multiple-value-bind (answer deep) (glob-holding glob directory)
                     (cond ((eq answer :yes) (return :yes))
                           ((stringp answer) (push (cons answer deep) looks)))))))
        ((:name :regex)
         (let ((withins (evidence-entry-withins entry)))
           (if (null withins)
               (list (cons directory nil))
               (or (loop for within in withins
                         when (within-directory-p within (list directory)) collect (cons within nil)
                         when (within-directory-p directory (list within)) collect (cons directory nil))
                   :no)))))))

(defun search-holding (rules looks)
  "Look through LOOKS, each (ROOT . DEPTH), for a directory an entry of RULES
is, or is in, an evidence directory of RULES, by its path, the paths it is
mounted at too and the links learnt (DIRECTORY-EVIDENCE),
*EVIDENCE-HOLDING-SEARCH-DIRECTORIES* directories at most in all, links not
followed: the words saying which (EVIDENCE-WORDS), words saying not all
could be looked through, or NIL."
  (let ((left *evidence-holding-search-directories*))
    (dolist (look looks nil)
      (destructuring-bind (root . deep) look
        (when (eq :directory (tuatara.io:path-kind root :follow nil))
          (let ((found nil) (entered 0))
            (unless (walk-directory (tuatara.io:slash-ended root)
                                    (lambda (directory relative listed)
                                      (declare (ignore relative))
                                      (cond (found nil)
                                            ((null listed)
                                             (incf entered)
                                             (let ((match (let ((*mounts* :unread))
                                                            (directory-evidence rules
                                                                                (string-right-trim "/" directory)))))
                                               (when match (setf found match)))
                                             t)
                                            (t t)))
                                    :max-depth deep :limit left)
              (unless found
                (return (format nil "~a has more than ~:d directories to look through for evidence directories ~
                                (*evidence-holding-search-directories*)"
                                (abbreviated-path root) *evidence-holding-search-directories*))))
            (when found
              (return (evidence-words (car found) (evidence-entry-given (cdr found)))))
            (decf left entered)))))))

(defun rules-settled-p (rules)
  "True when RULES alone tell whether a directory holds an evidence directory: the
links every entry matches have been looked for, all of them."
  (and (evidence-rules-linked rules)
       (every (lambda (entry) (eq (evidence-entry-links entry) :whole)) (evidence-rules-entries rules))))

(defun directory-holds-evidence-p (directory)
  "Words saying which evidence directory DIRECTORY is, or holds within it, or NIL.
The answer comes from the entries of *EVIDENCE-DIRECTORIES* and the links found for
them \(ENTRY-HOLDING), for DIRECTORY by its path, where it really is and the paths
it is mounted at too (DIRECTORY-ALIASES). The disk is looked through
\(SEARCH-HOLDING) where an entry may match below one of them. Unless the entries
settle it (RULES-SETTLED-P: some links not looked for, or not all), DIRECTORY
itself is looked through where it really is. This is done within
*EVIDENCE-HOLDING-SEARCH-DIRECTORIES* directories, and more than that count as holding
one. Kept for each reading of the setting. On the editor's thread a look that
would take time is made in the background, DIRECTORY counting as holding one
meanwhile, said so, with :LOOKING as a second value; a look that fails counts
as holding one, its words saying why. NIL at once when the setting names no
directory."
  (let* ((rules (evidence-rules))
         (unread (and rules (unread-evidence-entry rules (tuatara.io:native (tuatara.io:expand-path directory))))))
    (when unread
      (return-from directory-holds-evidence-p (evidence-words "/" (car unread))))
    (when rules
      (let* ((directory (string-right-trim "/" (tuatara.io:native (tuatara.io:expand-path directory))))
             (directory (if (zerop (length directory)) "/" directory))
             (table (evidence-rules-holding rules))
             (since (evidence-rules-forgotten rules))
             (kept (gethash directory table :unknown)))
        (flet ((looking ()
                 (values (format nil "~a is being looked through for evidence directories" (abbreviated-path directory))
                         :looking)))
          (if (not (eq kept :unknown))
              (if (eq kept :looking) (looking) kept)
              (let* ((real (real-directory-name directory))
                     (places (remove-duplicates (append (list directory real)
                                                        (let ((*mounts* :unread)) (directory-aliases real)))
                                                :test #'string=))
                     (looks (if (rules-settled-p rules) '() (list (cons real nil))))
                     (yes nil))
                (dolist (place places)
                  (dolist (entry (evidence-rules-entries rules))
                    (let ((answer (entry-holding entry place)))
                      (cond ((eq answer :yes) (setf yes (evidence-words place (evidence-entry-given entry))))
                            ((consp answer) (setf looks (append looks answer)))))))
                (cond (yes (keep-answer rules table directory yes since))
                      ((null looks) (keep-answer rules table directory nil since))
                      ((not (tuatara.command:on-editor-thread-p))
                       (keep-answer rules table directory (search-holding-or-why rules looks) since))
                      (t (keep-answer rules table directory :looking since)
                         (tuatara.runtime:make-guarded-thread
                          (lambda () (keep-answer rules table directory (search-holding-or-why rules looks) since))
                          :name "tuatara evidence holding")
                         (looking))))))))))

(defun search-holding-or-why (rules looks)
  "What SEARCH-HOLDING says of LOOKS by RULES; when the look fails (a directory
taken away meanwhile), words saying so, which count as holding an evidence
directory."
  (handler-case (search-holding rules looks)
    (error (e) (format nil "the directories could not all be looked through for evidence directories: ~a" e))))

(defvar *writing-told* (make-hash-table :test 'equal :synchronized t)
  "What SAY-WRITING-ONCE has said so far, each once.")

(defun say-writing-once (words)
  "Say WORDS, something you should know of in writing a file or keeping one
as evidence, in the echo area and *Messages*, the first time only."
  (unless (gethash words *writing-told*)
    (setf (gethash words *writing-told*) t)
    (message "~a" words)))

(defmethod tuatara.io:host-writing-refusal ((host defaults-host) path &key dirfd fd follow)
  "Why nothing may be written at PATH: it is in an evidence directory
\(EVIDENCE-WRITING-REFUSAL); asked before anything is written, from the moment
the defaults are loaded."
  (evidence-writing-refusal path :dirfd dirfd :fd fd :follow follow))

(defmethod tuatara.io:host-tree-writing-refusal ((host defaults-host) directory)
  "Why DIRECTORY is not deleted, moved or renamed as a whole: it is or holds an
evidence directory (DIRECTORY-HOLDS-EVIDENCE-P), told from the setting without
opening every directory of the tree; refused too while that is being looked
through in the background."
  (values (directory-holds-evidence-p directory)))

(defmethod tuatara.io:host-say-writing ((host defaults-host) words)
  "Say WORDS of a file written, the first time only (SAY-WRITING-ONCE)."
  (say-writing-once words))

;;; Buffers of evidence

(defvar *evidence-answers-came* nil
  "True when an answer of BUFFER-EVIDENCE worked out in the background has
come since EVIDENCE-TICK last looked at the buffers.")

(defun buffer-evidence (buffer)
  "The evidence directory BUFFER's file is in, or NIL, worked out once for each
file it visits and reading of *EVIDENCE-DIRECTORIES* (EVIDENCE-PATH-P): what the
mode line asks on every redisplay; a buffer saved as a file elsewhere is
told of its new one. :UNKNOWN when it could not be told, said once: the file
is then shown and kept as evidence. On the editor's thread, a file on a
drive of another machine (PATH-MOUNT-CLASS) is looked at in the background,
so that a server not answering never holds the editor up: :LOOKING
meanwhile, which counts as evidence too. NIL at once when the setting names
no directory."
  (when *evidence-directories*
    (let ((file (tuatara.buffer:buffer-file buffer))
          (kept (tuatara.buffer:buffer-local buffer :evidence)))
      (when file
        (evidence-rules)
        (if (and kept (eql (first kept) (car *evidence-generation*)) (equal (second kept) file))
            (cddr kept)
            ;; the generation read before the answer is worked out, so that rules coming in meanwhile have it
            ;; worked out again
            (let* ((generation (car *evidence-generation*))
                   (native (tuatara.io:native file)))
              (flet ((answer ()
                       (handler-case (evidence-path-p native :follow t)
                         (error (e)
                           (say-writing-once
                            (format nil "Whether ~a is evidence cannot be told, so it counts as evidence: ~a"
                                    (abbreviated-path file) e))
                           :unknown))))
                (if (and (tuatara.command:on-editor-thread-p) (eq (path-mount-class native) :remote))
                    (let ((kept (list* generation file :looking))
                          (editor *editor*))
                      (setf (tuatara.buffer:buffer-local buffer :evidence) kept)
                      (tuatara.runtime:make-guarded-thread
                       (lambda ()
                         (setf (cddr kept) (answer)
                               *evidence-answers-came* t)
                         (when editor (wake-editor editor)))
                       :name "tuatara evidence of a file")
                      :looking)
                    (let ((directory (answer)))
                      (setf (tuatara.buffer:buffer-local buffer :evidence) (list* generation file directory))
                      directory)))))))))

(defun evidence-mode-line (editor buffer)
  "Mode line function, just before the buffer's name: Evidence, in
:mode-line-evidence, for a file in an evidence directory (*EVIDENCE-DIRECTORIES*);
Evidence: setting unread for every file while an entry of it cannot be read."
  (declare (ignore editor))
  (let ((directory (buffer-evidence buffer)))
    (and directory
         (list (if (and (equal directory "/") *evidence-rules* (unread-evidence-entry *evidence-rules*))
                   " Evidence: setting unread "
                   " Evidence ")
               :mode-line-evidence))))

(defvar *evidence-inodes* (list nil)
  "What is known of the files that have more than one name and are in evidence
directories, for the rules in force: (RULES . STATE), STATE :LOOKING while a
thread of its own goes through the directories, then (COMPLETE . TABLE), TABLE
holding (DEVICE . INODE) of each such file found, COMPLETE true when every
directory of every entry was gone through.")

(defvar *evidence-inodes-lock* (sb-thread:make-mutex :name "tuatara evidence inodes")
  "Held while *EVIDENCE-INODES* is changed.")

(defparameter *evidence-health-directories* 20000
  "The most directories \\[check-health] looks through for each entry of
*EVIDENCE-DIRECTORIES*, to say whether it matches any.")

(defun look-for-evidence-inodes (rules)
  "Go through the directories the entries of RULES make evidence and note the
files with more than one name: a cons of whether every directory was gone
through and a table of (DEVICE . INODE). At most *EVIDENCE-HEALTH-DIRECTORIES*
directories are gone through in all, and the look ends once other rules are in
force; either way not every directory counts as gone through."
  (let ((table (make-hash-table :test 'equal)) (whole t) (left *evidence-health-directories*)
        (cancel (list nil)))
    (dolist (entry (evidence-rules-entries rules))
      (if (null (entry-search-root entry))
          (setf whole nil)
          (multiple-value-bind (dirs complete) (entry-directories-found entry)
            (unless complete (setf whole nil))
            (dolist (dir dirs)
              (unless (walk-directory (tuatara.io:slash-ended dir)
                                      (lambda (directory relative there)
                                        (declare (ignore directory relative))
                                        (if (null there)
                                            (progn (decf left)
                                                   (unless (eq *evidence-rules* rules) (setf (car cancel) t)))
                                            (let ((stamp (fifth there)))
                                              (when (and stamp (not (eq (fourth there) :directory))
                                                         (> (tuatara.io:stamp-nlink stamp) 1))
                                                (setf (gethash (cons (tuatara.io:stamp-dev stamp)
                                                                     (tuatara.io:stamp-ino stamp))
                                                               table)
                                                      t))))
                                        t)
                                      :limit (max 0 left) :cancel cancel)
                (setf whole nil))))))
    (cons whole table)))

(defun evidence-inode-p (stamp)
  "True when the file with STAMP, which has more than one name, may be named
in an evidence directory too. That is so when it is one of those found there,
and while they are still looked for or could not all be. The files found are
those under the directories the entries make evidence (ENTRY-DIRECTORIES-FOUND),
those links lead to too. They are looked for by a thread of its own whenever
the rules change, never on the editor's. A directory has no other name: its
count of names counts the directories in it."
  (let ((rules (evidence-rules)))
    (when (and rules (> (tuatara.io:stamp-nlink stamp) 1) (not (eq (tuatara.io:stamp-kind stamp) :directory)))
      (let ((answer (sb-thread:with-mutex (*evidence-inodes-lock*)
                      (unless (eq (car *evidence-inodes*) rules)
                        (setf *evidence-inodes* (cons rules :looking))
                        (let ((state *evidence-inodes*))
                          (tuatara.runtime:make-guarded-thread
                           (lambda ()
                             (let ((found (look-for-evidence-inodes rules)))
                               (sb-thread:with-mutex (*evidence-inodes-lock*)
                                 (when (eq *evidence-inodes* state) (setf (cdr state) found)))))
                           :name "tuatara evidence inodes")))
                      (cdr *evidence-inodes*))))
        (or (eq answer :looking)
            (not (car answer))
            (and (gethash (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)) (cdr answer)) t))))))

(defun evidence-elsewhere-p (buffer)
  "True when BUFFER's file, wherever it is named, has another name that is or
may be in an evidence directory (EVIDENCE-INODE-P): it stays opened safely, as
evidence does."
  (let ((stamp (tuatara.io:buffer-file-stamp buffer)))
    (and stamp (evidence-inode-p stamp))))

(defun may-be-evidence-p (path)
  "True when the file at PATH is evidence (EVIDENCE-PATH-P), the file a link
leads to counting, or has another name that is or may be in an evidence
directory (EVIDENCE-INODE-P): what no view of *FILE-VIEWS* reads in place."
  (or (and (evidence-path-p path :follow t) t)
      (let ((stamp (and (evidence-rules) (tuatara.io:path-stamp path :failure nil))))
        (and stamp (evidence-inode-p stamp)))))

(defun evidence-visit-reason (path)
  "Why the file at PATH opens safely when it is evidence (EVIDENCE-PATH-P), a
phrase; NIL when it is not. A link counts when the file it leads to is
evidence."
  (multiple-value-bind (directory entry) (evidence-path-p path :follow t)
    (and directory
         (let ((*print-pretty* nil)
               (unread (and *evidence-rules* (assoc entry (evidence-rules-problems *evidence-rules*) :test #'equal))))
           (if unread
               (format nil "~a/, every file being evidence while an entry of *evidence-directories* cannot be read ~
                            (~s: ~a)"
                       *in-evidence-words* entry (cdr unread))
               (format nil "~a~a (*evidence-directories*: ~s)" *in-evidence-words* (abbreviated-path directory)
                       entry))))))

(defvar *evidence-directories-seen* (list nil)
  "The value of *EVIDENCE-DIRECTORIES* when the buffers were last told of it, and
a copy of it, as (VALUE . COPY).")

(defvar *evidence-generation-seen* nil
  "The generation of the rules (EVIDENCE-GENERATION) when the buffers were last
looked at for files that became evidence.")

(defun evidence-tick (editor)
  "Tick function: once *EVIDENCE-DIRECTORIES* has changed, say what is wrong with
its entries; once it or the rules read from it have changed (a drive mounted,
a link learnt), or an answer worked out in the background has come
\(BUFFER-EVIDENCE), make each buffer whose file is evidence now, opened before,
read-only, saying so; nothing is written there in any case. The setting is
taken as changed unless it is the very value seen last, its entries as they
were then: one changed in place is noticed too."
  (declare (ignore editor))
  (let ((value *evidence-directories*) (seen *evidence-directories-seen*) (came (shiftf *evidence-answers-came* nil)))
    (unless (and (eq value (car seen)) (equal value (cdr seen)))
      (setf *evidence-directories-seen* (cons value (copy-tree value)))
      (dolist (words (evidence-problems-words)) (message "~a" words)))
    (unless (and (eq seen *evidence-directories-seen*) (eql *evidence-generation-seen* (car *evidence-generation*))
                 (not came))
      (setf *evidence-generation-seen* (car *evidence-generation*))
      (dolist (buffer (copy-list tuatara.buffer:*buffers*))
        (let ((directory (buffer-evidence buffer)))
          ;; a file still being looked at is told of when its answer comes
          (when (and directory (not (eq directory :looking))
                     (not (tuatara.io:safe-visit-p buffer)) (not (buffer-read-only-p buffer)))
            (setf (buffer-read-only-p buffer) t)
            (message "~a is in ~a now: read-only, and nothing is written there"
                     (tuatara.buffer:buffer-name buffer)
                     (if (stringp directory)
                         (format nil "the evidence directory ~a" (abbreviated-path directory))
                         "an evidence directory")))))))
  nil)

(defun evidence-buffer-p (buffer)
  "True when BUFFER's file is evidence, or has another name that is or may be
\(BUFFER-EVIDENCE, EVIDENCE-ELSEWHERE-P)."
  (and (or (buffer-evidence buffer) (evidence-elsewhere-p buffer)) t))

(defun end-safe-visit-words (buffer)
  "What is said of ending BUFFER's safe visit: how to (\\[end-safe-visit]), or
that a file of evidence stays opened safely."
  (if (evidence-buffer-p buffer)
      "it stays so, being evidence"
      (substitute-command-keys "\\[end-safe-visit] opens it as usual")))

;;; Asking

(define-command describe-evidence (:cursors :once)
  "Say whether the file or directory here is evidence, and by which entry of
*EVIDENCE-DIRECTORIES*: a rimu list's entry on the line, a path written at
point, or the buffer's file; a link is evidence when what it leads to is.
A file with more than one name, one of which may be in an evidence directory,
is said to be one maybe. Evidence opens safely, and nothing is written where
it is."
  (let ((path (shown-file (current-buffer) :at-point t)))
    (cond ((null path) (message "Nothing here names a file or directory"))
          ((null *evidence-directories*) (message "No: *evidence-directories* names no directory (off)"))
          (t (multiple-value-bind (directory entry) (evidence-path-p path :follow t)
               (let ((*print-pretty* nil)
                     (stamp (and (null directory) (tuatara.io:path-stamp path :failure nil))))
                 (cond (directory
                        (message "Yes: ~a is in the evidence directory ~a (*evidence-directories*: ~s)"
                                 (abbreviated-path path) (abbreviated-path directory) entry))
                       ((and stamp (eq :regular (tuatara.io:stamp-kind stamp)) (evidence-inode-p stamp))
                        (message "Maybe: ~a has more than one name, and one may be in an evidence directory"
                                 (abbreviated-path path)))
                       (t (message "No: ~a is in no evidence directory" (abbreviated-path path))))))))))

;;; Copying out

(defun copies-log-text (copies directory time)
  "The log written beside copies taken out of an evidence directory into DIRECTORY
at TIME (a universal time): what each was, where from, its size and the
SHA-256 of the original and of the copy, each of COPIES being (FROM TO SIZE
ORIGINAL-SUM COPY-SUM EVIDENCE-DIRECTORY ENTRY). Names are written as a list
shows them (ESCAPE-CONTROLS), so that each line of the log is one line
whatever a name in evidence holds."
  (let ((*print-pretty* nil))
    (with-output-to-string (s)
      (format s "Copied out of evidence by ~a~%" (tuatara:version-line))
      (format s "When: ~a~%Into: ~a~%Files: ~d~%" (tuatara.dates:format-time "%F %T %z" time)
              (escape-controls directory) (length copies))
      (loop for (from to size original copy evidence entry) in copies
            do (format s "~%File: ~a~%  From: ~a~%  Evidence directory: ~a (*evidence-directories*: ~a)~%  ~
                           Size: ~:d octets~%  SHA-256 of the original: ~a~%  SHA-256 of the copy:     ~a~%"
                       (escape-controls (tuatara.io:native-file-name to)) (escape-controls from)
                       (escape-controls evidence) (escape-controls (prin1-to-string entry)) size original copy)))))

(defun write-copies-log (copies directory time)
  "Write the log of COPIES (COPIES-LOG-TEXT) in DIRECTORY, a new file read-only
from the start, copied-from-evidence-DATE-TIME.log, with (2) and so on
before its ending when that is taken; returns its path."
  (multiple-value-bind (fd path)
      (tuatara.io:create-free-file directory (lambda (n)
                                            (tuatara.io:numbered-name
                                             (format nil
                                                     "copied-from-evidence-~a.log"
                                                     (tuatara.dates:format-time "%Y%m%d-%H%M%S" time))
                                             n))
                                   :mode #o400)
    (unwind-protect (tuatara.io:write-octets fd
                                             (tuatara.text:string-octets (copies-log-text copies directory time))
                                             :path path)
      (sb-posix:close fd))
    path))

(defun copy-from-evidence-work (pairs directory cancel logged)
  "Copy each of PAIRS, (FROM . TO), checked (COPY-FILE-CHECKED), on the thread
calling it. Each is told evidence by where the file opened really is (a FROM no
longer evidence by then is refused and stops the copying). Copying stops
between files when CANCEL's car turns true. Then, or when it stops or fails,
the log of those copied is written beside them in DIRECTORY \(WRITE-COPIES-LOG)
and LOGGED is called with its path."
  (let ((copies '()) (time (get-universal-time)))
    (unwind-protect
         (dolist (pair pairs)
           (when (car cancel) (return))
           (destructuring-bind (from . to) pair
             (let ((evidence nil) (entry nil))
               (multiple-value-bind (copy original)
                   (copy-file-checked from to :cancel cancel
                                              :check (lambda (real)
                                                       (setf (values evidence entry) (and real (evidence-path-p real)))
                                                       (unless evidence
                                                         (refuse "~a leads to no evidence directory now ~
                                                                  (*evidence-directories*): nothing copied"
                                                                 (abbreviated-path from)))))
                 (when copy
                   (push (list from to (tuatara.io:stamp-size (tuatara.io:path-stamp to)) original copy evidence entry)
                         copies))))))
      (when copies
        (funcall logged (write-copies-log (reverse copies) directory time))))))

(define-record (evidence-copy (:include tuatara.runtime:job) (:constructor make-evidence-copy (pairs directory))
                             (:copier nil))
  "Files being copied out of evidence, a job: PAIRS, each (FROM . TO), into
DIRECTORY; LOG, the log written beside them once done."
  (pairs nil :documentation "The files being copied, each (FROM . TO).")
  (directory nil :documentation "Where the files are copied to.")
  (log nil :documentation "The log written beside the copies, once done."))

(tuatara.runtime:define-job-words evidence-copy
  :doing "Copying out of evidence"
  :description (format nil "Copying ~:d file~:p out of evidence to ~a"
                       (length (evidence-copy-pairs job)) (abbreviated-path (evidence-copy-directory job)))
  :verb "copy them"
  :left-words "the file under way is taken away")

(defmethod tuatara.runtime:job-take-in ((job evidence-copy))
  "Say how many files were copied out, each checked, and where the log is; or why not."
  (rimu-refresh-lists (list (evidence-copy-directory job)) :below t)
  (let ((log (evidence-copy-log job)))
    (if (and log (eq (tuatara.runtime:job-status job) :done))
        (message "Copied ~:d file~:p to ~a, each copy's SHA-256 checked against its original; the log is ~a"
                 (length (evidence-copy-pairs job))
                 (abbreviated-path (evidence-copy-directory job))
                 (tuatara.io:native-file-name log))
        (message "Not all copied: ~a~@[; the log of those copied is ~a~]"
                 (tuatara.runtime:job-ending-words job) (and log (tuatara.io:native-file-name log))))))

(defun copy-from-evidence-paths (buffer)
  "The files \\[copy-from-evidence] copies from BUFFER: the marked ones in a
rimu list, or the one on the line; else the file at point or BUFFER's own
\(SHOWN-FILE)."
  (if (rimu-list-p buffer)
      (rimu-chosen-paths buffer)
      (let ((path (shown-file buffer :at-point t)))
        (and path (list path)))))

(defun copy-from-evidence-refusal (pairs directory)
  "Why the copies PAIRS, each (FROM . TO), into DIRECTORY must not start, in
words, or NIL: a TO is there already, nothing is written over, or two of
them are the same file name, which the second copy would find there. Complexity:
O(the pairs)."
  (let ((there (remove-if-not (lambda (pair) (tuatara.io:path-kind (cdr pair) :follow nil)) pairs))
        (seen (make-hash-table :test 'equal))
        (twice '()))
    (dolist (pair pairs)
      (let ((name (tuatara.io:native-file-name (cdr pair))))
        (when (eql (incf (gethash name seen 0)) 2) (push name twice))))
    (cond (there
           (format nil "Nothing copied: ~{~a~^, ~} ~:[is~;are~] in ~a already, and nothing is written over"
                   (mapcar (lambda (pair) (tuatara.io:native-file-name (cdr pair))) there)
                   (rest there)
                   (abbreviated-path directory)))
          (twice
           (format nil "Nothing copied: ~{~a~^, ~} would be copied to the same place more than once"
                   (nreverse twice))))))

(define-command copy-from-evidence (:cursors :once)
  "Copy files out of an evidence directory (*EVIDENCE-DIRECTORIES*) to a directory
asked for, which may not be in one: in a rimu list the marked files, or the
one on the line; elsewhere the file at point or the buffer's file, each of
them in an evidence directory. Each copy's SHA-256 is checked against its
original's, and a log beside the copies, copied-from-evidence-DATE-TIME.log,
says of each what it was, where from, its size and both sums, and when.
Nothing there is written over, and directories are not copied: their files
are. Copied in the background."
  (let* ((buffer (current-buffer))
         (paths (copy-from-evidence-paths buffer))
         (no-file (find-if-not (lambda (path) (eq :regular (tuatara.io:path-kind path))) paths))
         (outside (and paths (not no-file) (find-if-not (lambda (path) (evidence-path-p path :follow t)) paths))))
    (cond ((null paths) (message "Nothing here to copy out of evidence"))
          (no-file
           (message "~a is not a file: only files are copied out (mark the files in a directory)"
                    (abbreviated-path no-file)))
          (outside
           (message "~a is in no evidence directory (*evidence-directories*): nothing copied"
                    (abbreviated-path outside)))
          (t
           (let* ((directory (ask-list-question (read-native-path :end " out of evidence to directory: ")
                                     (rimu-question "Copy" paths)
                                     :writing t))
                  (refusal (and directory (evidence-refusal "copy into" directory))))
             (cond ((null directory) (message "Nowhere given: nothing copied"))
                   ((not (eq :directory (tuatara.io:path-kind directory)))
                    (message "~a is no directory: nothing copied" (abbreviated-path directory)))
                   (refusal (message "~a" refusal))
                   (t (let* ((directory (tuatara.io:slash-ended directory))
                             (pairs (mapcar (lambda (path)
                                              (cons path
                                                    (tuatara.io:path-join directory
                                                                          (tuatara.io:native-file-name path))))
                                            paths))
                             (refusal (copy-from-evidence-refusal pairs directory)))
                        (if refusal
                            (message "~a" refusal)
                            (let ((job (make-evidence-copy pairs directory)))
                              (tuatara.runtime:start-job-thread
                               job (lambda (job)
                                     (copy-from-evidence-work pairs directory (tuatara.runtime:job-cancel job)
                                                              (lambda (log) (setf (evidence-copy-log job) log))))
                               :name "tuatara copying out of evidence")
                              (message "Copying ~:d file~:p out of evidence to ~a..."
                                       (length pairs)
                                       (abbreviated-path directory))))))))))))

;;; What check-health says

(defun entry-directories-found (entry)
  "The directories on disk ENTRY of *EVIDENCE-DIRECTORIES* makes evidence, looking
through at most *EVIDENCE-HEALTH-DIRECTORIES* directories below where it starts
\(ENTRY-SEARCH-ROOT), the drives mounted there too, links not followed, a
directory matched not entered; then the directories as they really are that it
matches through links (ENTRY-LINK-TARGETS). Two values, those found and whether
every directory there was looked through. NIL and NIL when there is nowhere to
start from."
  (let ((root (entry-search-root entry)) (found '()))
    (flet ((matched-p (directory)
             (when (evidence-entry-matches-p entry (string-right-trim "/" directory))
               (push directory found))))
      (when (and root (eq :directory (tuatara.io:path-kind root)))
        (let ((whole (walk-directory (tuatara.io:slash-ended root)
                                     (lambda (directory relative listed)
                                       (cond ((null listed)
                                              (when (string= relative "") (matched-p directory))
                                              t)
                                             ;; nothing within a directory matched is entered, the root too
                                             ((member directory found :test #'string=) nil)
                                             ((and (eq (second listed) :directory) (eq (fourth listed) :directory))
                                              (not (matched-p (concatenate 'string directory (first listed) "/"))))))
                                     :no-pseudo t :limit *evidence-health-directories*)))
          (dolist (target (evidence-entry-targets entry))
            (let ((directory (tuatara.io:slash-ended target)))
              (unless (or (member directory found :test #'string-equal)
                          (not (eq :directory (tuatara.io:path-kind target :follow nil))))
                (push directory found))))
          (values (nreverse found) whole))))))

(defun evidence-health-lines ()
  "What \\[check-health] says of *EVIDENCE-DIRECTORIES*, a line each: none (off),
or each entry with the directories it matches on disk, and those not read."
  (let ((rules (evidence-rules)) (*print-pretty* nil))
    (if (null rules)
        (list "Evidence directories: none (off)")
        (append (list (format nil
                              "Evidence directories: ~:d entr~:@p (*evidence-directories*)"
                              (length *evidence-directories*)))
                (loop for entry in (evidence-rules-entries rules)
                      collect (multiple-value-bind (found whole) (entry-directories-found entry)
                                (format nil "  ~s: ~:[matches nothing~;~:*~a~]~:[ (not all looked through)~;~]~@[; ~a~]"
                                        (evidence-entry-given entry)
                                        (and found (format nil "~:d director~:@p, ~a" (length found)
                                                           (names-shown found :most 3 :name-of #'abbreviated-path
                                                                              :separator :words)))
                                        whole
                                        (case (evidence-entry-links entry)
                                          ((nil) "the links it matches still being looked for")
                                          (:capped (format nil "links it matches looked for in ~:d directories only ~
                                                             (*evidence-link-search-directories*); a directory a link ~
                                                             leads to is evidence once the link is written through"
                                                           *evidence-link-search-directories*))
                                          (:anywhere (format nil "it may match anywhere, so links to it are not looked ~
                                                               for (a directory a link leads to is evidence once ~
                                                               the link is written through), and a repository or ~
                                                               project of more than ~:d directories counts as ~
                                                               holding an evidence directory: git's checkout, stash, ~
                                                               pull and the like are refused there, and its language ~
                                                               servers do not start; give it :within"
                                                             *evidence-holding-search-directories*))))))
                (loop for (given . why) in (evidence-rules-problems rules)
                      collect (format nil "  ~s: cannot be read, every file evidence until it is mended: ~a"
                                      given why))))))

(defun install-evidence ()
  "Have the mode line say Evidence for a file in an evidence directory
\(*EVIDENCE-DIRECTORIES*), and the buffers of files that become evidence once the
setting changes made read-only."
  (pushnew 'evidence-mode-line *mode-line-name-functions*)
  (pushnew 'evidence-tick *tick-functions*))

;;; Where copies out of a file go

(define-setting *copy-out-directory* "~/"
  "Where a file made from one you have open is offered when it cannot go
beside that file: the file is evidence (*EVIDENCE-DIRECTORIES*), or nothing
may be written beside it. A file embedded in a PDF saved, the colours of its
lines written out, and the like. You may name another place when asked.
- a directory, ~ standing for your home directory: \"~/\", as standard, or
  \"~/Exports/\". For a file opened over ssh it is on that file's machine:
  its copies stay on the server and nothing is brought here.
- :downloads: your download directory on this machine (the one
  XDG_DOWNLOAD_DIR names in user-dirs.dirs, else ~/Downloads/). For a file
  opened over ssh, its copies are brought here.
Where nothing may be written there, copied-out/ in the state directory, kept
for you alone, is offered, on this machine for a file opened over ssh too."
  :values (or (member :downloads) directory))

(define-setting *copy-out-evidence-directory* :downloads
  "No longer used: *COPY-OUT-DIRECTORY* now says where a file made from one
that is evidence (*EVIDENCE-DIRECTORIES*) is offered. Kept until 1.0 so that
an init file setting it still loads."
  :values (or (member :downloads) directory)
  :obsolete "1.0")

(defun kept-copies-directory ()
  "Where a file made from one you have open goes when nowhere else may be
written: copied-out/ in the state directory, kept for you alone, never swept
as the cache is; made when it is not there."
  (private-state-directory "copied-out/"))

(defun copy-out-source-name (path)
  "The name of the file PATH stands for as you would give it: /ssh:HOST:/path
when PATH is such a name, or the copy here of a file on another machine
\(REMOTE-COPY-NAME); else PATH. Complexity: O(the entries of the cache)."
  (or (and (remote-name-p path) path) (remote-copy-name path) path))

(defun copy-out-directory (path)
  "The directory offered for a file made from the file at PATH, ending in /:
the directory PATH is in, else as *COPY-OUT-DIRECTORY* says when PATH is
evidence (*EVIDENCE-DIRECTORIES*), nothing may be written beside it or PATH is
NIL, else KEPT-COPIES-DIRECTORY. For a file on another machine, named
/ssh:HOST:/path or the copy here of one (COPY-OUT-SOURCE-NAME), both are
places on that machine, /ssh:HOST:/dir/ and /ssh:HOST:~/ (:DOWNLOADS alone
being here). A directory offered is there and may be written in by you
\(TUATARA.IO:WRITABLE-P, REMOTE-DIRECTORY-WRITABLE-P). Asks the disk, or the
server, about each name of PATH, which may take long: on the editor's thread,
ask with COPY-OUT-DIRECTORY-LATER instead. Complexity: O(the names in PATH)."
  (let ((name (and path (copy-out-source-name path))))
    (or (if (and name (remote-name-p name))
            (remote-copy-out-directory name)
            (let ((own (and name (tuatara.io:parent-path name))))
              (flet ((usable (directory) (and directory (tuatara.io:writable-p directory) directory)))
                (or (and own (not (evidence-path-p own)) (usable own))
                    (usable (if (eq *copy-out-directory* :downloads)
                                (tuatara.io:download-directory)
                                (tuatara.io:slash-ended
                                 (tuatara.io:native (tuatara.io:expand-path *copy-out-directory*)))))))))
        (kept-copies-directory))))

(defvar *copy-out-wait* 1/20
  "Seconds copy-out-directory-later waits for the directory before letting the
work go on in the background.")

(defun copy-out-directory-later (path then &key buffer)
  "Work out in the background the directory offered for a file made from the
file at PATH (COPY-OUT-DIRECTORY), then call THEN with it, a native name
ending in /, as the editor's next command, where it may ask where to write.
The work is a job of BUFFER (NIL for none), and THEN is not called once BUFFER
has been killed; when it fails, the echo area says why. Called on the
editor's thread, which never waits on the disk: what is found at once is
asked for before the next key, else when it is found. Returns the job.
Complexity: O(1) on the calling thread."
  (let ((job (work-later buffer "finding where to write"
                         (lambda () (copy-out-directory path))
                         (lambda (directory) (defer-action (lambda () (funcall then directory)))))))
    (take-in-soon job *copy-out-wait* "Finding where to write")
    job))
