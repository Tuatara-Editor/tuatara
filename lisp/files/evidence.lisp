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
;;;; changes or the directory is another one (a drive mounted over it). What was
;;;; learnt by looking through directories (the links entries match, which
;;;; directories hold no evidence, the other names of its files) is never taken
;;;; to stand by itself, since evidence arrives while the editor runs: each
;;;; directory looked through is watched (TUATARA.IO:DIRECTORY-CHANGES-NOTE),
;;;; and one changed since is looked through again. With no directory named,
;;;; nothing is looked at. COPY-FROM-EVIDENCE copies files out, each checked by
;;;; its SHA-256, with a log beside the copies.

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
\\[self-check], and until it is mended every file but those of Tuatara's own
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
  "An entry of *EVIDENCE-DIRECTORIES* as it is read. GIVEN is the entry as it
was written. KIND is :GLOB, :NAME or :REGEX. PATTERN is the globs (as written,
and with their fixed directories at the front where they really are), the name,
or the scanner. WITHINS is the directory it is held to as written and where it
really is (each with no / at its end), or NIL. THEN is the names of the
directories below a matched one that are the evidence. TARGETS is the real paths
of the directories that links it matches lead to (ENTRY-LINK-TARGETS), learnt in
the background and as they are met, and BEYOND the links in its own tree that
lead out of it, where it may match below through them. LINKS is how they were
looked for, and LOOKED the directories looked through for them. Names are kept
in Unicode's composed form (NFC-NAME)."
  (given nil :documentation "The entry of *EVIDENCE-DIRECTORIES* as written.")
  (kind nil :documentation "What kind of entry it is: :GLOB, :NAME or :REGEX.")
  (pattern nil :documentation "The globs, the directory's name or the scanner of the entry.")
  (withins nil :documentation "The directory the entry is held to, as written and where it really is, or NIL.")
  (then nil :documentation "The names of the directories below a matched one that are the evidence.")
  (targets '() :documentation "The real paths of the directories that links the entry matches lead to.")
  (beyond '()
          :documentation "The links in the entry's own tree that lead out of it, each a BEYOND: what it matches
through them is evidence where it really is (BEYOND-EVIDENCE).")
  (links nil
         :documentation "How the links the entry matches were looked for: NIL not yet, :WHOLE, :CAPPED (not
all of its directories), :ANYWHERE (not looked for; it may match anywhere).")
  (looked (make-hash-table :test 'equal)
          :documentation "The directories looked through for links, by name ending in /: each (STAMP DEPTH
THROUGH), its stamp as it was read (SETTLED-STAMP), how many directories below it the entry reaches, NIL for
any, and whether a link led to it. The thread that keeps the rules alone uses it."))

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

(defun read-glob-entry (given)
  "GIVEN, a directory's path with * and ** in it, read as an evidence entry, its
glob kept as written and with its fixed front where it really is, the whole
of it followed when it holds no * ? or [ (a link named as the evidence
directory counts as the directory it leads to); an error saying why it cannot be.
A glob ending in /** is read without it: everything below an evidence directory
is evidence, and so is the directory itself."
  (when (zerop (length (string-trim " " given)))
    (refuse "an empty path names no directory"))
  (unless (or (char= (char given 0) #\/) (char= (char given 0) #\~))
    (refuse "~s is not a path from the root or from ~~/" given))
  (let ((bare (tuatara.io:without-end-slash given)))
    (when (uiop:string-suffix-p bare "/**")
      (return-from read-glob-entry
        (let ((entry (read-glob-entry (subseq bare 0 (- (length bare) 2)))))
          (setf (evidence-entry-given entry) given)
          entry))))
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
  "*EVIDENCE-DIRECTORIES* as read: SETTING, its value, and COPY, a copy of it,
to tell when it changes; ENTRIES, those read (EVIDENCE-ENTRY); PROBLEMS, each
\(GIVEN . WHY) for an entry that could not be; DIRECTORIES, each directory's
answer by its real path (DIRECTORY-EVIDENCE); HOLDING, each directory's answer
of DIRECTORY-HOLDS-EVIDENCE-P; LINKED, true once the links its entries match
have been looked for (EVIDENCE-KEEPER); FORGOTTEN, how many times DIRECTORIES
and HOLDING were emptied (FORGET-KEPT-ANSWERS), so that an answer worked out
before is not kept after; ASKED and ANSWERED, how many looks for new links were
asked for and made (TAKE-IN-NEW-LINKS), ASKED-STAMPS the last of them that
examines what is told only by stamps, LOOKING true while one is made, FAILED
from one that met an error until one is made whole; CHANGES, what has changed in
the directories looked through (TUATARA.IO:DIRECTORY-CHANGES-NOTE), and
MARKS-SEEN, how many changes had been
seen as the generation was last asked (EVIDENCE-GENERATION); CANCEL, which ends
their looks once they leave force; TARGET-KEYS, the directories links lead to by
device and inode, so that one renamed stays evidence."
  (setting nil :documentation "The value of *EVIDENCE-DIRECTORIES* the rules were read from.")
  (copy nil :documentation "A copy of the value the rules were read from.")
  (entries nil :documentation "The entries read.")
  (problems nil :documentation "The entries not read, each (GIVEN . WHY).")
  (directories (make-hash-table :test 'equal :synchronized t)
               :documentation "Each directory's answer so far, by its real path.")
  (holding (make-hash-table :test 'equal :synchronized t)
           :documentation "Each directory's answer of DIRECTORY-HOLDS-EVIDENCE-P so far.")
  (linked nil :documentation "True once the links the entries match have been looked for.")
  (forgotten 0 :documentation "How many times the answers kept have been dropped.")
  (asked 0 :documentation "How many looks for links made since were asked for.")
  (asked-stamps 0 :documentation "The last look asked for that examines the directories told by their stamps too.")
  (answered 0 :documentation "Which of the looks asked for was made last.")
  (looking nil :documentation "True while a look for links made since goes on.")
  (failed nil :documentation "True once a look was cut short by an error, until one is made whole.")
  (changes nil :documentation "What has changed in the directories looked through, or NIL.")
  (cancel (list nil) :documentation "A cons whose car turns true once the rules are no longer in force.")
  (target-keys (make-hash-table :test 'equal :synchronized t)
               :documentation "The entry each directory a link leads to is evidence by, by (DEVICE . INODE).")
  (marks-seen 0 :documentation "How many changes had been seen as the generation was last asked.")
  (unread nil :documentation "Why the last look for files of several names in evidence could not go through
every directory without changing an access time, words naming one, or NIL (LOOK-FOR-EVIDENCE-INODES)."))

(define-record (holding-look (:constructor make-holding-look (asked)) (:copier nil))
  "That a directory was looked through and holds no evidence directory, the
directories looked through noted for it in the rules' changes (SEARCH-HOLDING);
ASKED, when those told by their stamps were last examined."
  (asked 0 :documentation "When the directories told by their stamps were last seen unchanged, in internal real time."))

(define-record (unfinished-look (:constructor make-unfinished-look (words asked)) (:copier nil))
  "That a directory could not be looked through to its end for an evidence
directory: it counts as holding one until it is looked through again."
  (words nil :documentation "Why the directory was not all looked through, a phrase.")
  (asked 0 :documentation "When the look ended, in internal real time."))

(defvar *evidence-rules* nil
  "*EVIDENCE-DIRECTORIES* as last read (EVIDENCE-RULES), or NIL.")

(defvar *evidence-generation* (list 0)
  "A cons whose car counts how many times *EVIDENCE-DIRECTORIES* has been read
anew: a buffer's answer (BUFFER-EVIDENCE) stands while it is the same.")

(defun evidence-generation ()
  "How many times *EVIDENCE-DIRECTORIES* has been read anew so far, or a
directory looked through for it has changed, for answers kept elsewhere to be
looked at again when it changes; NIL while it names no directory.
Complexity: one read of what changed."
  (let ((rules (evidence-rules)))
    (when rules
      (let ((changes (evidence-rules-changes rules)))
        (when changes
          (let ((count (tuatara.io:directory-changes-count changes)))
            (unless (eql count (evidence-rules-marks-seen rules))
              (setf (evidence-rules-marks-seen rules) count)
              (next-evidence-generation)))))
      (car *evidence-generation*))))

(defvar *evidence-lock* (sb-thread:make-mutex :name "tuatara evidence directories")
  "Held while *EVIDENCE-DIRECTORIES* is read anew.")

(defvar *mounts-changed* nil
  "True once the drives mounted are known to have changed and the rules not yet
read again for it (NOTE-MOUNTS-CHANGED).")

(defvar *evidence-looks-lock* (sb-thread:make-mutex :name "tuatara evidence looks")
  "Held while looks for new links are asked for and answered (TAKE-IN-NEW-LINKS).")

(defvar *evidence-looked* (sb-thread:make-waitqueue :name "tuatara evidence looked")
  "Told when a look for new links is over.")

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
    (let ((rules (make-evidence-rules value (copy-tree value) (nreverse entries) (nreverse problems))))
      (setf (evidence-rules-changes rules) (tuatara.io:make-directory-changes))
      rules)))

(defun next-evidence-generation ()
  "Begin a new generation of the rules (EVIDENCE-GENERATION), whichever thread asks."
  (sb-ext:atomic-incf (car *evidence-generation*)))

(defun publish-evidence-rules (rules)
  "Put RULES in force, then begin a new generation, every answer kept
elsewhere looked at again, and wake a thread keeping other rules to end. A
reader that finds the new generation finds RULES in force too. What the rules
before watched is let go of: an answer of theirs still asked counts as changed."
  (let ((before *evidence-rules*))
    (publish *evidence-rules* rules)
    (when before (let-rules-go before)))
  (next-evidence-generation)
  (wake-evidence-keeper)
  ;; nothing more comes of a look asked for by the rules before
  (sb-thread:with-mutex (*evidence-looks-lock*)
    (sb-thread:condition-broadcast *evidence-looked*)))

(defun let-rules-go (rules)
  "End what RULES, no longer in force, watch and look through: their looks stop,
and an answer of theirs still asked counts as changed."
  (setf (car (evidence-rules-cancel rules)) t)
  (when (evidence-rules-changes rules)
    (tuatara.io:directory-changes-close (evidence-rules-changes rules))))

(defun add-entry-targets (rules entry targets)
  "Make the directories TARGETS (real paths) evidence by ENTRY of RULES too, by
their paths and by their devices and inodes, so that one renamed later stays
evidence (DIRECTORY-EVIDENCE); true when one of them was not before."
  (sb-thread:with-recursive-lock (*evidence-lock*)
    (dolist (target targets)
      (let ((stamp (tuatara.io:path-stamp target :failure nil)))
        (when stamp
          (setf (gethash (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp))
                         (evidence-rules-target-keys rules))
                entry))))
    (let ((new (set-difference targets (evidence-entry-targets entry) :test #'string-equal)))
      (when new
        (publish (evidence-entry-targets entry) (append new (evidence-entry-targets entry)))
        t))))

(defun link-evidence-rules (rules &optional (cancel (evidence-rules-cancel rules)))
  "Look for the links the entries of RULES match (ENTRY-LINK-TARGETS), and
once found put them in force: what was kept of each directory dropped, and,
when RULES are those in force, a new generation begun (rules not yet in force
begin theirs as they are put in force). The look stops once the car of CANCEL
turns true. Who waits for it is told (TAKE-IN-NEW-LINKS)."
  (dolist (entry (evidence-rules-entries rules))
    (multiple-value-bind (targets how) (entry-link-targets entry rules cancel)
      (add-entry-targets rules entry targets)
      (setf (evidence-entry-links entry) how)))
  (dolist (entry (evidence-rules-entries rules))
    (follow-beyond rules entry cancel))
  (forget-kept-answers rules)
  (setf (evidence-rules-linked rules) t)
  (sb-thread:with-mutex (*evidence-looks-lock*)
    (sb-thread:condition-broadcast *evidence-looked*)))

(defun forget-kept-answers (rules)
  "Drop every answer RULES keep, of each directory (DIRECTORY-EVIDENCE) and of
holding (DIRECTORY-HOLDS-EVIDENCE-P), counting it, so that an answer worked out
meanwhile is not kept (KEEP-ANSWER); for the rules in force, a new generation
is begun, so that what is kept elsewhere by generation is worked out again
too."
  (sb-ext:with-locked-hash-table ((evidence-rules-holding rules))
    (incf (evidence-rules-forgotten rules))
    (clrhash (evidence-rules-directories rules))
    (when (evidence-rules-changes rules)
      (loop for look being the hash-values of (evidence-rules-holding rules)
            when (holding-look-p look)
              do (tuatara.io:directory-changes-drop (evidence-rules-changes rules) look)))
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

(defun wait-for-mounts (fd ready-p &optional seconds)
  "Wait, asleep, until the system says the drives mounted changed, told by the
file of them open as file descriptor (FD), or NIL when it could not be opened,
or until the thread is woken (WAKE-EVIDENCE-KEEPER), or SECONDS (one at most)
have gone by when given; not at all while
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
                                (tuatara.runtime:stoppable
                                 (tuatara.io:poll-fd fd +pollpri+ (and seconds (round (* 1000 (min seconds 1)))))))
                   (setf *mounts-changed* t))
                 (tuatara.runtime:stoppable (sleep (or seconds 3600))))))
      (sb-ext:atomic-update (car *evidence-keeper-waits*) (lambda (waits) (remove cancel waits))))))

(defparameter *evidence-sweep-seconds* 1/100
  "How long, each second, the thread keeping the evidence rules spends at most
examining the directories told by their stamps (SWEEP-EVIDENCE-STAMPS).")

(defun sweep-evidence-stamps (rules)
  "Examine for *EVIDENCE-SWEEP-SECONDS* the directories told by their stamps
that looks by RULES went through (TUATARA.IO:DIRECTORY-CHANGES-SWEEP), going on
where the last sweep stopped; when one of those the entries went through
changed, have the links made since looked for (LOOK-FOR-NEW-LINKS).
Complexity: at most *EVIDENCE-SWEEP-SECONDS*."
  (let ((changes (evidence-rules-changes rules)))
    (when changes
      (tuatara.io:directory-changes-sweep changes :seconds *evidence-sweep-seconds*)
      (when (tuatara.io:directory-changes-pending-p changes (link-owners rules))
        (sb-thread:with-mutex (*evidence-looks-lock*)
          (when (<= (evidence-rules-asked rules) (evidence-rules-answered rules))
            (incf (evidence-rules-asked rules))))))))

(defun looks-asked-p (rules)
  "True when a look for links by RULES was asked for and is not over."
  (> (evidence-rules-asked rules) (evidence-rules-answered rules)))

(defun looks-over (rules asked failed)
  "Note that the looks for links by RULES asked for, up to the one numbered
ASKED, are over, FAILED true when they met an error, and tell who waits for
them (TAKE-IN-NEW-LINKS)."
  (sb-thread:with-mutex (*evidence-looks-lock*)
    (setf (evidence-rules-failed rules) failed
          (evidence-rules-looking rules) nil
          (evidence-rules-answered rules) asked)
    (sb-thread:condition-broadcast *evidence-looked*)))

(defun rules-read-again (rules)
  "The setting RULES were read from read again, the drives mounted having
changed, links and all, as new rules not yet in force. NIL when a look met an
error: that is told to who waits (LOOKS-OVER), and the change is still to be
taken in, tried again at the next look asked for."
  (let ((asked (evidence-rules-asked rules)) (fresh (read-evidence-rules (evidence-rules-setting rules))))
    (cond ((ignoring-errors-reported ("looking for links to evidence as the drives changed")
             (link-evidence-rules fresh (evidence-rules-cancel rules))
             t)
           fresh)
          (t (let-rules-go fresh)
             (sb-ext:compare-and-swap (symbol-value '*mounts-changed*) nil :failed)
             (looks-over rules asked t)
             nil))))

(defun evidence-keeper (rules)
  "The work of the thread that keeps RULES, those in force: the links their
entries match looked for, then a wait for the drives mounted to change
\(WAIT-FOR-MOUNTS); when they do, the rules read again here, links and all,
and put in force in one step, the old ones serving meanwhile. Links made since
are looked for when asked (TAKE-IN-NEW-LINKS), and, while some directories
the entries or the links out of their trees (LINK-OWNERS) went through are
told by their stamps, once a second those are examined in part
\(SWEEP-EVIDENCE-STAMPS). A look that meets an error is told to who waits for
it, and made again when the next one is asked for. Ends once other rules are in
force, or none, or the setting names no directory."
  (unless (evidence-rules-linked rules)
    (let ((asked (evidence-rules-asked rules)))
      (unless (ignoring-errors-reported ("looking for links to evidence")
                (link-evidence-rules rules)
                t)
        (looks-over rules asked t))))
  (let ((fd (ignoring-errors-reported ("opening ~a" *mounts-info-file*)
              (tuatara.io:open-for-reading *mounts-info-file* nil :accept '(:regular)))))
    (unwind-protect
         (loop
           (wait-for-mounts fd (lambda ()
                                  (or (eq *mounts-changed* t) (not (eq *evidence-rules* rules)) (looks-asked-p rules)))
                            ;; asleep at rest, unless directories looked through are told by their stamps
                            (and (evidence-rules-changes rules)
                                 (some (lambda (owner)
                                         (tuatara.io:directory-changes-polled-p (evidence-rules-changes rules) owner))
                                       (link-owners rules))
                                 1))
           (unless (and *evidence-directories* (eq *evidence-rules* rules)) (return))
           (sweep-evidence-stamps rules)
           (when (or (eq *mounts-changed* t) (and *mounts-changed* (looks-asked-p rules)))
             (setf *mounts-changed* nil)
             (let ((fresh (rules-read-again rules)))
               (when fresh
                 (sb-thread:with-mutex (*evidence-lock*)
                   (unless (eq *evidence-rules* rules)
                     ;; other rules came in force meanwhile: what these watch is let go of
                     (let-rules-go fresh)
                     (return))
                   (publish-evidence-rules fresh))
                 (setf rules fresh))))
           ;; what the drives hold is not known while their change is not taken in: no look tells it all
           (unless *mounts-changed* (look-for-new-links rules)))
      (tuatara.runtime:close-fd-quietly fd "~a" *mounts-info-file*))))

(defun look-for-new-links (rules)
  "Look for the links the entries of RULES match that were made since they were
last looked for (NEW-LINK-TARGETS), when a look is asked for, and tell who
waits for it. One found puts the directory it leads to in force too, what was
kept of each directory dropped (FORGET-KEPT-ANSWERS). When a write asked, the
directories told by their stamps are examined too, every one of them, after it
asked. After a look cut short by an error, every directory is looked through
again (LINK-EVIDENCE-RULES), as what had changed is no longer known."
  (multiple-value-bind (asked stamps)
      (sb-thread:with-mutex (*evidence-looks-lock*)
        (values (evidence-rules-asked rules)
                (> (evidence-rules-asked-stamps rules) (evidence-rules-answered rules))))
    (when (> asked (evidence-rules-answered rules))
      (let ((done nil))
        ;; set before what changed is taken: who finds nothing changed after that finds this
        (setf (evidence-rules-looking rules) t)
        (unwind-protect
             (ignoring-errors-reported ("looking for links to evidence")
               (if (evidence-rules-failed rules)
                   (link-evidence-rules rules)
                   (let ((new nil))
                     (dolist (entry (evidence-rules-entries rules))
                       (when (add-entry-targets rules entry (new-link-targets entry rules :poll stamps)) (setf new t))
                       (when (take-in-beyond-changes rules entry :poll stamps) (setf new t)))
                     (when new (forget-kept-answers rules))))
               (setf done t))
          (looks-over rules asked (not done)))))))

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
            (let ((before (shiftf *evidence-rules* nil)))
              (when before (let-rules-go before))))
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

(defparameter *links-looking-words* "links to evidence directories are being looked for"
  "Why nothing is written while a look for links is not over (TAKE-IN-NEW-LINKS).")

(defparameter *links-examining-words*
  (format nil "links to evidence directories are being looked for in directories the system does not watch ~
               (a network drive, or no watch left)")
  "Why nothing is written while the directories told only by their stamps are
examined for links (TAKE-IN-NEW-LINKS).")

(defparameter *links-failed-words* "links to evidence directories could not be looked for (*Messages* says why)"
  "Why nothing is written after a look for links met an error (TAKE-IN-NEW-LINKS).")

(defun link-owners (rules)
  "What the looks for links by RULES are noted in their changes under: the
entries, and the links out of their trees (FOLLOW-BEYOND)."
  (append (evidence-rules-entries rules)
          (loop for entry in (evidence-rules-entries rules) append (evidence-entry-beyond entry))))

(defparameter *evidence-writing-wait* 600
  "The most seconds a write waits for a look for links to evidence
\(TAKE-IN-NEW-LINKS) before it is refused.")

(defun look-waited-for-p (ready-p brief deadline)
  "Wait until READY-P, a function of none, is true of the looks for links, until
DEADLINE at most; true when it is. On the editor's thread the editor reads keys
once the deadline BRIEF is past, and \\`C-g' gives up the waiting and the
command with it (GIVE-UP-WAITING). In a job stopped meanwhile the waiting ends
within TUATARA.RUNTIME:*STOP-WAIT* seconds, and the job with it
\(TUATARA.RUNTIME:JOB-CHECK-STOP)."
  (flet ((left (deadline) (max 0 (tuatara.runtime:seconds-left deadline)))
         (wait-at-most (seconds)
           (sb-thread:with-mutex (*evidence-looks-lock*)
             (tuatara.runtime:wait-on-until *evidence-looked* *evidence-looks-lock* ready-p seconds))))
    (if (tuatara.command:on-editor-thread-p)
        (or (wait-at-most (left brief))
            (and (plusp (left deadline))
                 (if (wait-until-interruptibly (lambda () (or (funcall ready-p) (not (plusp (left deadline)))))
                                               :message "Looking for links to evidence directories" :grace 0)
                     (funcall ready-p)
                     (give-up-waiting))))
        ;; a tenth of a second at a time: nothing tells here that the job was stopped, or the setting changed
        (let ((stopped nil))
          (loop (when (wait-at-most (min 1/10 (left deadline))) (return t))
                (when (and (not stopped) (car (tuatara.runtime:current-job-cancel)))
                  ;; not at once, for what a stopped job still takes away
                  (setf stopped t
                        deadline (min deadline (tuatara.runtime:deadline-in tuatara.runtime:*stop-wait*))))
                (unless (plusp (left deadline))
                  (when stopped (tuatara.runtime:job-check-stop))
                  (return nil)))))))

(defun take-in-new-links (rules &key writing (wait t))
  "Have the links the entries of RULES match that were made since looked for
before a path is told by them, so that a directory one leads to counts as
evidence by its own name too. Nothing is done while no directory looked
through has had a directory or link made or moved in since
\(TUATARA.IO:DIRECTORY-CHANGES-PENDING-P), nor for entries that may match
anywhere. Directories told only by their stamps (on a network file system, past
TUATARA.IO:*DIRECTORY-CHANGES-MOST*, or where the system gives no watch) are
examined by the thread keeping RULES, never here: for WRITING every one of them
after it asked, so that a link made before it asked is known; for what only
reads, in turn in the background (SWEEP-EVIDENCE-STAMPS), a link made in one
told once that has come round to it. The thread keeping RULES looks and is
waited for: what only reads waits a tenth of a second at most on the editor's
thread, and anywhere with WAIT :BRIEFLY, else two seconds; WRITING waits for the
first look too, *EVIDENCE-WRITING-WAIT* seconds at most. On the editor's thread
the editor reads keys past a fortieth of a second (LOOK-WAITED-FOR-P); with WAIT
:BRIEFLY the waiting ends after a tenth instead. While the editor is being ended
\(ENDING-P) it ends within TUATARA.RUNTIME:*STOP-WAIT* seconds. With WRITING,
words saying why nothing is written when the look is not over by then
\(*LINKS-LOOKING-WORDS*, *LINKS-EXAMINING-WORDS*) or met an error
\(*LINKS-FAILED-WORDS*), or an entry was not looked through whole
\(CAPPED-LINKS-WORDS); else NIL.
Complexity: one read of what changed, when nothing has; with WRITING, one
examination of each directory told by its stamp, on the thread keeping RULES,
shared by the writes that asked before it began."
  (let* ((entries (evidence-rules-entries rules)) (changes (evidence-rules-changes rules))
         (editing (tuatara.command:on-editor-thread-p)) (why nil)
         ;; shorter where keys are read after it, as one command may ask several times
         (brief (tuatara.runtime:deadline-in (if (and writing (eq wait t)) 1/40 1/10)))
         (glancing (and (not writing) (or editing (eq wait :briefly))))
         (deadline (cond (glancing brief)
                         ((not writing) (tuatara.runtime:deadline-in 2))
                         ((and editing (eq wait :briefly)) brief)
                         ;; no command to give up: what is written as the editor is ended does not hold it up
                         ((ending-p) (tuatara.runtime:deadline-in tuatara.runtime:*stop-wait*))
                         (t (tuatara.runtime:deadline-in *evidence-writing-wait*)))))
    (flet ((wait-for (done-p words)
             (unless (look-waited-for-p (lambda ()
                                          (or (funcall done-p) (not (eq *evidence-rules* rules))
                                              (not (eq *evidence-directories* (evidence-rules-setting rules)))))
                                        brief deadline)
               (setf why words))))
      (when (and changes (not *evidence-saving*) (not (eq sb-thread:*current-thread* *evidence-keeper*)))
        (when (and writing (not (evidence-rules-linked rules)) (not (evidence-rules-failed rules)))
          (wait-for (lambda () (or (evidence-rules-linked rules) (evidence-rules-failed rules))) *links-looking-words*))
        ;; a link may have been made behind the first look while that was waited for
        (when (and (null why)
                   (or (evidence-rules-failed rules)
                       (and (evidence-rules-linked rules)
                            (some (lambda (entry) (plusp (hash-table-count (evidence-entry-looked entry)))) entries))))
          (let* ((owners (link-owners rules))
                 (stamps (and writing
                              (some (lambda (owner) (tuatara.io:directory-changes-polled-p changes owner)) owners))))
            (when (or stamps
                      (tuatara.io:directory-changes-pending-p changes owners)
                      ;; asked last: a look going on may have taken what changed, and not yet put it in force
                      (and writing (or (evidence-rules-looking rules) (evidence-rules-failed rules))))
              (let ((asked (sb-thread:with-mutex (*evidence-looks-lock*)
                             ;; one look is waited for once by what waits a tenth of a second, however long it takes
                             (unless (and glancing
                                          (> (evidence-rules-asked rules) (evidence-rules-answered rules)))
                               (let ((asked (incf (evidence-rules-asked rules))))
                                 (when stamps (setf (evidence-rules-asked-stamps rules) asked))
                                 asked)))))
                (when asked
                  (wake-evidence-keeper)
                  (wait-for (lambda () (>= (evidence-rules-answered rules) asked))
                            (if stamps *links-examining-words* *links-looking-words*))))))))
      ;; other rules in force by now are asked in their turn (EVIDENCE-WRITING-REFUSAL)
      (and writing
           (eq *evidence-rules* rules)
           (or why
               (and (evidence-rules-failed rules) *links-failed-words*)
               (capped-links-words rules))))))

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

(defparameter *evidence-link-search-directories* nil
  "The most directories looked through for each entry of *EVIDENCE-DIRECTORIES*,
when it is read, for links it matches (ENTRY-LINK-TARGETS), or NIL for no
limit. While an entry has not been looked through whole, nothing is written
anywhere (TAKE-IN-NEW-LINKS): a link past the limit may lead anywhere.")

(defun capped-links-words (rules)
  "Why nothing is written while an entry of RULES has not been looked through
whole for links (*EVIDENCE-LINK-SEARCH-DIRECTORIES*), or NIL."
  (let ((entry (find :capped (evidence-rules-entries rules) :key #'evidence-entry-links)))
    (and entry
         (format nil "the links ~s matches were not all looked for (*evidence-link-search-directories* ~:d), and one ~
                      may lead here"
                 (evidence-entry-given entry) *evidence-link-search-directories*))))

(defun entry-search-root (entry)
  "Where to look for the directories ENTRY matches: its fixed front for a glob
\(where it really is), its :within directory, else NIL (anywhere)."
  (ecase (evidence-entry-kind entry)
    (:glob (let* ((glob (car (last (evidence-entry-pattern entry)))) (end (glob-fixed-end glob)))
             (cond ((= end (length glob)) (tuatara.io:parent-path glob))
                   ((plusp end) (subseq glob 0 end))
                   (t "/"))))
    ((:name :regex) (car (last (evidence-entry-withins entry))))))

(defvar *mounts* :unread
  "The drives mounted (MOUNTS-SHOWN) while one directory is looked at: read
once when first wanted.")

(defun entries-links-unread (directory)
  "The entries of DIRECTORY, for WALK-DIRECTORY, no link read or followed, so that
the access time of one in evidence is left as it is."
  (ignoring-errors-reported ("listing ~a" directory)
    (tuatara.io:directory-entries directory :stamps t :links nil)))

(defun entries-links-followed (rules directory)
  "The entries of DIRECTORY, for WALK-DIRECTORY, each link followed but where
that would read a link in a directory that is evidence by RULES: one such is
given as a link alone."
  (let ((within :unknown) (*mounts* :unread))
    (flet ((real ()
             (when (eq within :unknown)
               (setf within (and (not (walked-evidence-match rules (tuatara.io:without-end-slash directory) :follow t))
                                 (ignoring-errors-reported ("finding where ~a really is" directory)
                                   (tuatara.io:real-path directory)))))
             within))
      (loop for entry in (entries-links-unread directory)
            for (name kind) = entry
            collect (let* ((place (and (eq kind :symlink) (real) (tuatara.io:path-join (real) name)))
                           (stamp (and place
                                       ;; the link itself may be named as evidence: where it leads is wanted then
                                       (not (map-path-places place
                                                             (lambda (reached stamp)
                                                               (declare (ignore stamp))
                                                               (and (string/= reached place)
                                                                    (place-evidence rules reached)))
                                                             :follow t))
                                       (tuatara.io:path-stamp place :failure nil))))
                      (if stamp
                          (list name (tuatara.io:stamp-kind stamp) (tuatara.io:stamp-size stamp) :symlink stamp)
                          entry))))))

(define-record (beyond (:constructor make-beyond (target link)) (:copier nil))
  "A link in the tree an entry starts in that leads out of it (NOTE-BEYOND)."
  (target nil :documentation "Where the link really leads, a real path with no / at its end.")
  (link nil :documentation "The link's path as it was met.")
  (walked nil :documentation "True once TARGET was gone through for links leading further (FOLLOW-BEYOND)."))

(defun note-beyond (rules entry directory link)
  "Note that LINK, in the tree ENTRY of RULES starts in, leads to DIRECTORY, a
real path out of it: a place in DIRECTORY is evidence when ENTRY matches its
path through LINK (BEYOND-EVIDENCE). The links in DIRECTORY are followed in
turn (FOLLOW-BEYOND)."
  (sb-thread:with-recursive-lock (*evidence-lock*)
    (unless (find directory (evidence-entry-beyond entry) :key #'beyond-target :test #'string=)
      (publish (evidence-entry-beyond entry) (cons (make-beyond directory link) (evidence-entry-beyond entry)))
      (forget-kept-answers rules))))

(defun follow-beyond (rules entry &optional cancel)
  "Go through each directory a link leads to out of the tree ENTRY of RULES
starts in (NOTE-BEYOND) for links leading out of it in turn, so that a chain of
links is followed to its end: each such link's target is noted too. Each
directory gone through is noted in RULES' changes (NOTE-LOOKED), so that one
made there later is followed when asked (LOOK-FOR-NEW-LINKS). / is not gone
through: every place is in it already. Stops once the car of CANCEL turns
true. True when something new was noted."
  (let ((new nil))
    (loop
      (let ((next (find-if-not #'beyond-walked (evidence-entry-beyond entry))))
        (unless next (return new))
        (setf (beyond-walked next) t)
        (unless (string= (beyond-target next) "/")
          (walk-beyond rules entry next (tuatara.io:slash-ended (beyond-link next)) cancel)
          (setf new t))))))

(defun walk-beyond (rules entry beyond top cancel)
  "Go through TOP, a path through the link BEYOND, noting in RULES' changes for
BEYOND each directory gone through and noting each link there that leads out
of every directory ENTRY has noted (NOTE-BEYOND). Links are not entered, nor
is a directory ENTRY matches by its path through the link, so that nothing in
evidence is read and no time of it changes."
  (tuatara.io:walk-directory
   top
   (lambda (directory relative listed)
     (declare (ignore relative))
     (if (null listed)
         (progn (note-looked rules directory beyond) nil)
         (destructuring-bind (name kind &optional size own stamp) listed
           (declare (ignore size stamp))
           (when (eq kind :directory)
             (if (eq own :symlink)
                 (let* ((path (concatenate 'string directory name))
                        (real (ignoring-errors-reported ("finding where ~a really is" path)
                                (tuatara.io:real-path path))))
                   (when (and real
                              (notany (lambda (one) (tuatara.io:path-within-p real (beyond-target one)))
                                      (evidence-entry-beyond entry)))
                     (note-beyond rules entry (nfc-name (tuatara.io:without-end-slash real)) path))
                   nil)
                 (not (evidence-entry-matches-p entry (concatenate 'string directory name))))))))
   :list (lambda (directory) (entries-links-followed rules directory))
   :no-pseudo t :cancel cancel))

(defun take-in-beyond-changes (rules entry &key poll)
  "Go through again what changed in the directories links lead to out of the tree
ENTRY of RULES starts in (WALK-BEYOND), so that a link made there later is
followed; with POLL, those told by their stamps are examined too. True when
something new was noted."
  (let ((changes (evidence-rules-changes rules)) (before (length (evidence-entry-beyond entry))))
    (when changes
      (dolist (beyond (evidence-entry-beyond entry))
        (let ((changed (tuatara.io:directory-changes-take changes beyond :poll poll)))
          (cond ((eq changed :all) (setf (beyond-walked beyond) nil))
                (changed (dolist (directory changed)
                           (when (eq :directory (tuatara.io:path-kind directory))
                             (walk-beyond rules entry beyond (tuatara.io:slash-ended directory) nil)))))))
      (follow-beyond rules entry (evidence-rules-cancel rules))
      (> (length (evidence-entry-beyond entry)) before))))

(defun beyond-evidence (rules real)
  "The evidence directory the place at REAL (a real path) is, or is in, by its
path through a link out of the tree an entry of RULES starts in (NOTE-BEYOND),
as (EVIDENCE-DIRECTORY . ENTRY), or NIL. Where that directory really is is
learnt too (WRITTEN-EVIDENCE-MATCH). What such a link leads to is not evidence
by itself.
Complexity: nothing when no such link was found; else a look at each."
  (dolist (entry (evidence-rules-entries rules))
    (dolist (beyond (evidence-entry-beyond entry))
      (let ((through (beyond-path beyond real)))
        (when through
          (let ((match (written-evidence-match rules through (list entry))))
            (when match (return-from beyond-evidence match))))))))

(defun beyond-path (beyond real)
  "The path through the link BEYOND to REAL, a real path, or NIL when REAL is
not where it leads."
  (let ((top (beyond-target beyond)))
    (when (tuatara.io:path-within-p real top)
      (concatenate 'string (tuatara.io:without-end-slash (beyond-link beyond))
                   (if (string= top "/") real (subseq real (length top)))))))

(defun beyond-places (rules real)
  "The paths through links out of the trees the entries of RULES start in
\(NOTE-BEYOND) by which the directory REAL (a real path) may hold an evidence
directory: its own path through such a link, and the link itself where REAL
holds where it leads."
  (loop for entry in (evidence-rules-entries rules)
        append (loop for beyond in (evidence-entry-beyond entry)
                     for through = (beyond-path beyond real)
                     when through collect through
                     when (and (string/= real (beyond-target beyond))
                               (tuatara.io:path-within-p (beyond-target beyond) real))
                       collect (tuatara.io:without-end-slash (beyond-link beyond)))))

(defun links-matched-below (rules entry top depth through &optional cancel)
  "The real paths of the directories that ENTRY of RULES matches by a path going
through a link, looked for in the directory TOP, a name ending in /, and DEPTH
directories below it, NIL for any; THROUGH is true when a link led to TOP. As a
second value whether all of them were gone through: no more than
*EVIDENCE-LINK-SEARCH-DIRECTORIES* for each entry when it is set, and none more
once the car of CANCEL turns true. Each is noted in the entry's
LOOKED, and in RULES' changes (NOTE-LOOKED), before it is read, and one noted
there that has not changed since is not gone through again. A directory a link
leads to is gone through once, by whichever path. Where ENTRY may match at any
depth, a link out of the tree it starts in is not followed: where it leads is
noted (NOTE-BEYOND)."
  (let* ((looked (evidence-entry-looked entry)) (found '())
         (through-links (make-hash-table :test 'equal))
         (seen (make-hash-table :test 'equal))
         (home (let ((root (entry-search-root entry)))
                 (and root (ignoring-errors-reported ("finding where ~a really is" root)
                             (real-directory-name root)))))
         (whole t))
    (when through (setf (gethash top through-links) t))
    (setf (gethash top looked) (list nil depth through))
    (unless (eq :directory (tuatara.io:path-kind top))
      ;; where it starts may be made later, within the nearest directory there is
      (note-looked rules (loop for place = (tuatara.io:without-end-slash (tuatara.io:parent-path top))
                                 then (tuatara.io:without-end-slash (tuatara.io:parent-path place))
                               until (or (eq :directory (tuatara.io:path-kind place)) (tuatara.io:top-path-p place))
                               finally (return place))
                   entry))
    (when (eq :directory (tuatara.io:path-kind top))
      (setf whole
            (walk-directory
             top
             (lambda (directory relative listed)
               (if (null listed)
                   (progn
                     (note-looked rules directory entry)
                     (setf (gethash (compact-name directory) looked)
                           (list (tuatara.io:settled-stamp directory) (and depth (- depth (count #\/ relative)))
                                 (gethash directory through-links))))
                   (destructuring-bind (name kind &optional size own stamp) listed
                     (declare (ignore size))
                     (when (eq kind :directory)
                       (let* ((path (concatenate 'string directory name))
                              (inner (concatenate 'string path "/"))
                              (through (or (eq own :symlink) (gethash directory through-links)))
                              (kept (first (gethash inner looked))))
                         (cond ((evidence-entry-matches-p entry path)
                                (when through
                                  (let ((real (ignoring-errors-reported ("finding where ~a really is" path)
                                                (tuatara.io:real-path path))))
                                    (when (and real (string/= real path))
                                      (pushnew (nfc-name real) found :test #'string=))))
                                nil)
                               ((and kept stamp (tuatara.io:same-state-p kept stamp)) nil)
                               ((not through) t)
                               ;; a link out of the entry's own tree, where it may match at any depth: noted, not gone
                               ;; through, so that a link to / is not a walk through every drive
                               ((and (eq own :symlink) (null depth)
                                     (let ((real (ignoring-errors-reported ("finding where ~a really is" path)
                                                   (tuatara.io:real-path path))))
                                       (or (null real)
                                           (and home (not (tuatara.io:path-within-p real home))
                                                (progn (note-beyond rules entry
                                                                    (nfc-name (tuatara.io:without-end-slash real)) path)
                                                       t)))))
                                nil)
                               ;; each directory a link leads to is gone through once, whatever the path
                               ((let ((key (let ((at (tuatara.io:path-stamp path :failure nil)))
                                             (and at (cons (tuatara.io:stamp-dev at) (tuatara.io:stamp-ino at))))))
                                  (or (null key) (shiftf (gethash key seen) t)))
                                nil)
                               ((not (eq :no (entry-holding entry path)))
                                (setf (gethash inner through-links) t)
                                t)))))))
             :list (lambda (directory) (entries-links-followed rules directory))
             :max-depth depth :no-pseudo t :follow-links t :cancel cancel
             :limit (and *evidence-link-search-directories*
                         (max 0 (- (1+ *evidence-link-search-directories*) (hash-table-count looked)))))))
    (values found whole)))

(defun entry-link-targets (entry &optional (rules (make-evidence-rules nil nil (list entry) nil)) cancel)
  "The real paths of the directories ENTRY of RULES matches by a path that goes
through a link: a link named as an evidence directory
\(~/cases/2026-0001/evidence leading to a drive's directory), or a directory
reached through a link on the way (~/cases/2026-0001 leading to a drive's
directory that holds evidence/), makes the directory as it really is evidence
under its own path too. Looked for where the entry starts (ENTRY-SEARCH-ROOT),
the drives mounted there too, within *EVIDENCE-LINK-SEARCH-DIRECTORIES*
directories when it is set, as deep as a glob without ** can match, until the
car of CANCEL turns true. A link is followed only where what it leads to can
still hold a match (ENTRY-HOLDING); a directory matched is not entered, so that
no link in evidence is read. NIL for an entry that may match anywhere. As a
second value how they were looked for: :WHOLE, :CAPPED (the directories there
were more, or the look was ended) or :ANYWHERE. The directories gone through are
kept, for NEW-LINK-TARGETS."
  (let ((root (entry-search-root entry)))
    (clrhash (evidence-entry-looked entry))
    (when (evidence-rules-changes rules)
      (tuatara.io:directory-changes-drop (evidence-rules-changes rules) entry))
    (if (or (null root) (remote-name-p root))
        (values '() (if root :whole :anywhere))
        ;; the depth counted on the glob the root is taken from, its front where it really is
        (let ((glob (and (eq (evidence-entry-kind entry) :glob) (car (last (evidence-entry-pattern entry))))))
          (multiple-value-bind (found whole)
              (links-matched-below rules entry (tuatara.io:slash-ended root)
                                   ;; the directories a match is among are entered, not the match
                                   (and glob (not (search "**" glob))
                                        (max 0 (- (length (glob-components glob)) (length (glob-components root)) 1)))
                                   nil cancel)
            (values found (if whole :whole :capped)))))))

(defun note-looked (rules directory owner &optional (what :places))
  "Have RULES' changes tell OWNER of what is made or moved into DIRECTORY from now
on (TUATARA.IO:DIRECTORY-CHANGES-NOTE), WHAT saying which entries count; nothing
for rules that keep none."
  (let ((changes (evidence-rules-changes rules)))
    (when changes (tuatara.io:directory-changes-note changes (compact-name directory) owner :what what))))

(defun new-link-targets (entry rules &key poll)
  "What ENTRY-LINK-TARGETS would find for ENTRY of RULES that it did not then:
only the directories it went through that changed since are gone through again,
told by RULES' changes (TUATARA.IO:DIRECTORY-CHANGES-TAKE), or, when they cannot
tell, by examining each. With POLL, those told by their stamps are examined too.
Complexity: what was made since and a reading of each directory changed; with
POLL, or when the changes cannot tell, one examination for each directory gone
through, at most *EVIDENCE-LINK-SEARCH-DIRECTORIES*."
  (let* ((looked (evidence-entry-looked entry)) (found '())
         (top (let ((root (entry-search-root entry))) (and root (tuatara.io:slash-ended root))))
         (changed (if (evidence-rules-changes rules)
                      (tuatara.io:directory-changes-take (evidence-rules-changes rules) entry :poll poll)
                      :all))
         (again (if (eq changed :all)
                    (loop for (directory . kept) in (alexandria:hash-table-alist looked)
                          unless (tuatara.io:unchanged-since-p directory (first kept)) collect directory)
                    (loop for directory in changed
                          for named = (tuatara.io:slash-ended directory)
                          when (gethash named looked) collect named
                          ;; the nearest directory there was to where the entry starts
                          else when (and top (tuatara.io:path-within-p top named)) collect top))))
    (loop for (directory . kept) in (mapcar (lambda (directory) (cons directory (gethash directory looked)))
                                            (remove-duplicates again :test #'string=))
          ;; one gone through meanwhile, below another, has been seen to
          do (when (and kept (eq kept (gethash directory looked)))
               (destructuring-bind (stamp depth through) kept
                 (declare (ignore stamp))
                 ;; where the entry starts may come later; another directory that is gone is met again from above
                 (if (or (tuatara.io:path-stamp directory :failure nil) (equal directory top))
                     (multiple-value-bind (more whole)
                         (links-matched-below rules entry directory depth through (evidence-rules-cancel rules))
                       (setf found (union more found :test #'string=))
                       (unless whole (setf (evidence-entry-links entry) :capped)))
                     (remhash directory looked)))))
    found))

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
                  collect (tuatara.io:without-end-slash
                           (concatenate 'string (string-right-trim "/" other-place)
                                        (subseq inside (length (string-right-trim "/" other-root)))))))))))

(defun directory-above (directory)
  "The directory DIRECTORY (a path with no / at its end) is in, with no / at its
end: / for one at the root."
  (tuatara.io:without-end-slash (tuatara.io:parent-path directory)))

(defvar *aliases-followed* nil
  "True while a directory's other names are looked at, so that theirs are not.")

(defun directory-evidence (rules directory)
  "The evidence directory DIRECTORY (a real path with no / at its end, / for the
root) is, or is within, by RULES, as (EVIDENCE-DIRECTORY . ENTRY), or NIL: by
its own path, or its device and inode as a directory a link leads to, or any
directory above it, or by another path it is mounted at too. Each directory's
answer is kept until RULES change or the directory is
another (a drive mounted over it): one examination of it when kept."
  (let* ((since (evidence-rules-forgotten rules))
         (stamp (tuatara.io:path-stamp directory :failure nil))
         (key (and stamp (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp))))
         (kept (and key (gethash directory (evidence-rules-directories rules)))))
    (if (and kept (equal (cdr kept) key) (not *aliases-followed*))
        (car kept)
        (let ((found (or (let ((entry (or (find-if (lambda (entry) (evidence-entry-matches-p entry directory))
                                                   (evidence-rules-entries rules))
                                          ;; a directory a link leads to, renamed since
                                          (and key (gethash key (evidence-rules-target-keys rules))))))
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
evidence directory is told so however far it leads; where the topmost one
matched really is, is learnt (LEARN-LINK-TARGET), never that of one within it."
  (let ((deepest nil) (topmost nil))
    (loop for end = (length written) then (position #\/ written :end end :from-end t)
          while (and end (plusp end))
          do (let* ((directory (subseq written 0 end))
                    (entry (find-if (lambda (entry) (evidence-entry-matches-p entry directory)) entries)))
               (when entry
                 (setf topmost (cons directory entry))
                 (unless deepest (setf deepest topmost)))))
    (when (and topmost (not (remote-name-p written)))
      (learn-link-target rules (cdr topmost) (car topmost)))
    deepest))

(defun learn-link-target (rules entry directory)
  "When DIRECTORY, an evidence directory by ENTRY of RULES as written, really
is elsewhere, a link on its path or itself a link, make the directory as it
really is evidence by ENTRY too from now on, what is kept of each directory
dropped and, for the rules in force, a new generation begun. Not looked for when
the directory holding it is evidence, as a link on the way may lead into some:
it is evidence already then, and a link there is not read."
  (let ((real (unless (walked-evidence-match rules (directory-above directory) :follow t)
                (ignoring-errors-reported ("finding where ~a leads" directory) (tuatara.io:real-path directory)))))
    (when (and real (not (string-equal (nfc-name real) (nfc-name directory)))
               (add-entry-targets rules entry (list (nfc-name real))))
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
followed) is, or is in, by RULES, as (EVIDENCE-DIRECTORY . ENTRY), or NIL: by
its path through a link out of an entry's tree too (BEYOND-EVIDENCE)."
  (or (beyond-evidence rules real)
      (let ((entry (find-if (lambda (entry) (evidence-entry-matches-p entry real)) (evidence-rules-entries rules))))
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
it is an evidence directory, or within one, by where it really is, links on the
way followed. A link at PATH is judged by its own place, where taking it away
writes nothing in evidence; with FOLLOW, by what it leads to as well, as when
what it holds is read. Two values then: the evidence directory (a native name
ending in /) and the entry of *EVIDENCE-DIRECTORIES* that makes it one, as
written. NIL at once when the setting names no directory. While an entry cannot
be read (UNREAD-EVIDENCE-ENTRY), every path an entry read does not match is
evidence too, except those in Tuatara's own configuration directory; the two
values are then the root, /, and that entry. A path on another machine
\(/ssh:HOST:/path) is told here by its name alone, as written, nothing asked of
the server; the work done there asks it too (REMOTE-EVIDENCE)."
  (let ((rules (evidence-rules)))
    (when (and rules path)
      (unless (remote-name-p path) (take-in-new-links rules))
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

(defun own-place-p (rules path real follow)
  "True when PATH, absolute, is in Tuatara's state or cache directory at its
standard path (TUATARA.IO:STANDARD-OWN-DIRECTORIES), and what is written there
lands in it: REAL when known tells where that is, else where PATH leads, a link
at its end followed with FOLLOW. A directory a setting names is no such place.
One not named as being in one is not looked at, nor is one RULES tell to be in
evidence, as no link in evidence is read. A directory that your home directory
is in is none of them."
  (flet ((real (path) (tuatara.io:clean-path (tuatara.io:real-path-so-far (tuatara.io:without-end-slash path)))))
    (let ((named (find-if (lambda (top) (tuatara.io:path-within-p path top)) (tuatara.io:standard-own-directories))))
      (and named
           (not (walked-evidence-match rules path :follow follow))
           (let ((top (real named)))
             (and (not (tuatara.io:path-within-p (real (tuatara.io:native (user-homedir-pathname))) top))
                  (tuatara.io:path-within-p (cond (real)
                                                  (follow (real path))
                                                  (t (tuatara.io:path-join
                                                      (real (tuatara.io:parent-path path))
                                                      (tuatara.io:native-file-name
                                                       (tuatara.io:without-end-slash path)))))
                                            top)))))))

(defun evidence-writing-refusal (path &key dirfd fd (follow t) (wait t))
  "Why nothing may be written at PATH, the words of EVIDENCE-WORDS, when it is
evidence. The answer is told by the path as written (a relative one taken from
the process's directory, as the system takes it). It is also told by where the
thing open as file descriptor (FD), or the directory open as DIRFD with PATH's
name in it, really is, else by where PATH leads: a link at its end by its own
place and, with FOLLOW, by what it leads to as well. NIL when it is not. With
PATH NIL, true when *EVIDENCE-DIRECTORIES* names any directory. Links made since
they were last looked for are taken in first; while that is not over, nothing is
written either (TAKE-IN-NEW-LINKS, WAIT as it has it). With WAIT NIL the answer
is told by the links known now, for what writes nothing. So it is told in
Tuatara's state and cache directories at their standard paths (OWN-PLACE-P)
too, and with WAIT :KNOWN, given by the writer of the copy of changes not saved
for that one file (TUATARA.IO:WITH-FILE-AT-ONCE), as these must be written even
as the editor is ended: an entry that names the place, or a link known, refuses
there, but what is written there a moment after a link in an evidence directory
was made to lead to it, or to one it is in, still lands in it. No setting frees
a directory from the wait. The core asks this before it writes
\(TUATARA.IO:HOST-WRITING-REFUSAL)."
  (let* ((rules (evidence-rules))
         (unread (and rules path (unread-evidence-entry rules path)))
         (written (and rules path (absolute-native path))))
    (flet ((real-place ()
             (or (and fd (tuatara.io:fd-real-path fd))
                 (and dirfd (let ((directory (tuatara.io:fd-real-path dirfd)))
                              (and directory (concatenate 'string (string-right-trim "/" directory) "/"
                                                          (tuatara.io:native-file-name written))))))))
      (cond ((null rules) nil)
            ((null path) t)
            (unread (evidence-words "/" (car unread)))
            ((if (or (eq wait :known) (own-place-p rules written (real-place) follow))
                 (progn (take-in-new-links rules :wait :briefly) nil)
                 (if wait
                     (take-in-new-links rules :writing t :wait wait)
                     (progn (take-in-new-links rules) (capped-links-words rules)))))
            ;; the setting was changed meanwhile, or read again: what it says now is not known to these
            ((not (eq rules (evidence-rules)))
             (evidence-writing-refusal path :dirfd dirfd :fd fd :follow follow :wait wait))
            ;; asked again: what it is in may have been moved while the look was waited for
            (t (let* ((real (real-place))
                      (match (if real
                                 (evidence-match rules real written)
                                 (or (written-evidence-match rules written)
                                     (walked-evidence-match rules written :follow follow)))))
                 (and match (evidence-words (car match) (evidence-entry-given (cdr match))))))))))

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

(defun search-holding (rules looks &optional owner)
  "Look through LOOKS, each (ROOT . DEPTH), for a directory an entry of RULES
is, or is in, an evidence directory of RULES, by its path, the paths it is
mounted at too and the links learnt (DIRECTORY-EVIDENCE),
*EVIDENCE-HOLDING-SEARCH-DIRECTORIES* directories at most in all, links not
followed: the words saying which (EVIDENCE-WORDS), words saying not all could be
looked through, with :UNFINISHED as a second value, or NIL. With OWNER, each
directory looked through is noted for it in RULES' changes before it is read
\(NOTE-LOOKED), for the answer to stand only while none of them has changed."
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
                                             (when owner (note-looked rules directory owner))
                                             (let ((match (let ((*mounts* :unread))
                                                            (directory-evidence
                                                             rules (tuatara.io:without-end-slash directory)))))
                                               (when match (setf found match)))
                                             t)
                                            (t t)))
                                    :list #'entries-links-unread :max-depth deep :limit left)
              (unless found
                (return (values (format nil "~a has more than ~:d directories to look through for evidence ~
                                             directories (*evidence-holding-search-directories*)"
                                        (abbreviated-path root) *evidence-holding-search-directories*)
                                :unfinished))))
            (when found
              (return (evidence-words (car found) (evidence-entry-given (cdr found)))))
            (decf left entered)))))))

(defun rules-settled-p (rules)
  "True when RULES alone tell whether a directory holds an evidence directory: the
links every entry matches have been looked for, all of them."
  (and (evidence-rules-linked rules)
       (every (lambda (entry) (eq (evidence-entry-links entry) :whole)) (evidence-rules-entries rules))))

(defparameter *evidence-holding-kept* 5
  "How many seconds it stands that a directory on a network file system holds no
evidence directory, for what only reads there, before the directories looked
through are examined again; and that a directory anywhere could not all be
looked through, before it is tried again.")

(defun holding-look-stands-p (look directory anew rules)
  "True when LOOK, that DIRECTORY holds no evidence directory by RULES, still
holds: no directory looked through has had a directory or link made or moved in
since, as RULES' changes tell (TUATARA.IO:DIRECTORY-CHANGES-PENDING-P). Those on
a network file system, told by their stamps, are examined again no sooner than
*EVIDENCE-HOLDING-KEPT* seconds after the last time unless ANEW is true; with
ANEW on the editor's thread, they are not examined there and the look does not
stand: the directory is looked through again in the background.
Complexity: one read of what changed; for directories told by their stamps,
one examination of each."
  (let ((changes (evidence-rules-changes rules)))
    (cond ((null changes) nil)
          ((tuatara.io:directory-changes-pending-p changes (list look)) nil)
          ((not (tuatara.io:directory-changes-polled-p changes look)) t)
          (t (let ((recent (< (tuatara.runtime:seconds-since (holding-look-asked look)) *evidence-holding-kept*))
                   (far (and (tuatara.command:on-editor-thread-p) (eq (path-mount-class directory) :remote))))
               (cond ((and recent (not anew)) t)
                     ;; on the editor's thread a drive of another machine is not waited for: looked through anew
                     (far nil)
                     ((null (tuatara.io:directory-changes-take changes look))
                      (setf (holding-look-asked look) (get-internal-real-time))
                      t)))))))

(defun directory-holds-evidence-p (directory &key anew)
  "Words saying which evidence directory DIRECTORY is, or holds within it, or
NIL. The answer comes from the entries of *EVIDENCE-DIRECTORIES* and the links
found for them \(ENTRY-HOLDING), for DIRECTORY by its path, where it really is
and the paths it is mounted at too (DIRECTORY-ALIASES). The disk is looked
through (SEARCH-HOLDING) where an entry may match below one of them. Unless the
entries settle it (RULES-SETTLED-P: some links not looked for, or not all),
DIRECTORY itself is looked through where it really is. This is done within
*EVIDENCE-HOLDING-SEARCH-DIRECTORIES* directories, and more than that count as
holding one. That it holds one is kept for each reading of the setting. That not
all could be looked through stands *EVIDENCE-HOLDING-KEPT* seconds, and never
with ANEW: it is then looked through again, still counting as holding one
meanwhile, for the reason known. That it holds none stands only while the
directories looked through are unchanged (HOLDING-LOOK-STANDS-P), examined each
time with ANEW, as before DIRECTORY is deleted, moved or renamed. On the
editor's thread a look is made in the background and waited for a tenth of a
second; one that takes longer goes on, DIRECTORY counting as holding one
meanwhile, said so, with :LOOKING as a second value. A look that fails counts as
holding one, its words saying why. NIL at once when the setting names no
directory."
  (let* ((rules (evidence-rules))
         (unread (and rules (unread-evidence-entry rules (tuatara.io:native (tuatara.io:expand-path directory))))))
    (when unread
      (return-from directory-holds-evidence-p (evidence-words "/" (car unread))))
    (when rules
      (take-in-new-links rules)
      (let* ((directory (tuatara.io:without-end-slash (tuatara.io:native (tuatara.io:expand-path directory))))
             (table (evidence-rules-holding rules))
             (since (evidence-rules-forgotten rules))
             (kept (gethash directory table)))
        (labels ((looking ()
                   (values (format nil "~a is being looked through for evidence directories"
                                   (abbreviated-path directory))
                           :looking))
                 (drop (look)
                   (when (and (holding-look-p look) (evidence-rules-changes rules))
                     (tuatara.io:directory-changes-drop (evidence-rules-changes rules) look)))
                 (look (looks)
                   (let ((holding (make-holding-look (get-internal-real-time))))
                     (multiple-value-bind (words unfinished) (search-holding-or-why rules looks holding)
                       (setf (holding-look-asked holding) (get-internal-real-time))
                       (keep-answer rules table directory
                                    (cond (unfinished (make-unfinished-look words (get-internal-real-time)))
                                          (words)
                                          (t holding))
                                    since)
                       (unless (eq (gethash directory table) holding) (drop holding))
                       (drop kept)
                       ;; what was kept elsewhere while it was otherwise is worked out again
                       (when (if words (holding-look-p kept) (unfinished-look-p kept)) (next-evidence-generation))
                       words))))
          (cond ((stringp kept) kept)
                ((eq kept :looking) (looking))
                (t (multiple-value-bind (words looks) (holding-told rules directory)
                     (cond (words (keep-answer rules table directory words since))
                           ((null looks) nil)
                           ((and (unfinished-look-p kept) (not anew)
                                 (< (tuatara.runtime:seconds-since (unfinished-look-asked kept))
                                    *evidence-holding-kept*))
                            (unfinished-look-words kept))
                           ((and (holding-look-p kept) (holding-look-stands-p kept directory anew rules)) nil)
                           ((not (tuatara.command:on-editor-thread-p)) (look looks))
                           (t (keep-answer rules table directory :looking since)
                              (let ((words (sb-thread:join-thread
                                            (tuatara.runtime:make-guarded-thread
                                             (lambda () (look looks)) :name "tuatara evidence holding")
                                            ;; one that did not end before is not waited for by what only reads
                                            :timeout (if (and (unfinished-look-p kept) (not anew)) 0 1/10)
                                            :default :looking)))
                                (cond ((not (eq words :looking)) words)
                                      ((unfinished-look-p kept) (values (unfinished-look-words kept) :looking))
                                      (t (looking))))))))))))))

(defun holding-told (rules directory)
  "What RULES alone tell of DIRECTORY, a path with no / at its end, holding an
evidence directory: words saying which, or NIL and, as a second value, the
directories to look through for one, each (ROOT . DEPTH) as ENTRY-HOLDING
gives them."
  (let* ((real (real-directory-name directory))
         (places (remove-duplicates (append (list directory real)
                                            (let ((*mounts* :unread)) (directory-aliases real))
                                            (beyond-places rules real))
                                    :test #'string=))
         (looks (if (rules-settled-p rules) '() (list (cons real nil)))))
    (dolist (place places (values nil looks))
      (dolist (entry (evidence-rules-entries rules))
        (let ((answer (entry-holding entry place)))
          (cond ((eq answer :yes)
                 (return-from holding-told (evidence-words place (evidence-entry-given entry))))
                ((consp answer) (setf looks (append looks answer)))))))))

(defun search-holding-or-why (rules looks &optional owner)
  "What SEARCH-HOLDING says of LOOKS by RULES, for OWNER, its two values; when
the look fails (a directory taken away meanwhile), words saying so, which count
as holding an evidence directory, and :UNFINISHED."
  (handler-case (search-holding rules looks owner)
    (error (e)
      (values (format nil "the directories could not all be looked through for evidence directories: ~a" e)
              :unfinished))))

(defvar *writing-told* (make-hash-table :test 'equal :synchronized t)
  "What SAY-WRITING-ONCE has said so far, each once.")

(defun say-writing-once (words)
  "Say WORDS, something you should know of in writing a file or keeping one
as evidence, in the echo area and *Messages*, the first time only."
  (unless (gethash words *writing-told*)
    (setf (gethash words *writing-told*) t)
    (message "~a" words)))

(defmethod tuatara.io:host-writing-refusal ((host defaults-host) path &key dirfd fd follow wait)
  "Why nothing may be written at PATH: it is in an evidence directory
\(EVIDENCE-WRITING-REFUSAL); asked before anything is written, from the moment
the defaults are loaded."
  (evidence-writing-refusal path :dirfd dirfd :fd fd :follow follow :wait wait))

(defmethod tuatara.io:host-tree-writing-refusal ((host defaults-host) directory)
  "Why DIRECTORY is not deleted, moved or renamed as a whole: it is or holds an
evidence directory (DIRECTORY-HOLDS-EVIDENCE-P), told as it stands now from the
setting, the tree looked through only where that cannot tell. On the editor's
thread that is done on another and waited for as a drive slow to answer is, the
editor reading keys (WAIT-FOR-LOOK), for *EVIDENCE-WRITING-WAIT* seconds at
most: refused while it is not over."
  (flet ((look ()
           (let ((deadline (tuatara.runtime:deadline-in *evidence-writing-wait*)))
             (loop (let ((rules (evidence-rules)))
                     (multiple-value-bind (words looking) (directory-holds-evidence-p directory :anew t)
                       (cond ((and (eq looking :looking) (plusp (tuatara.runtime:seconds-left deadline)))
                              (sleep 1/50))
                             ;; none by rules changed meanwhile: told by those of now
                             ((or words (eq rules (evidence-rules))) (return words)))))))))
    (cond ((null (evidence-rules)) nil)
          ((tuatara.command:on-editor-thread-p)
           (wait-for-look #'look (format nil "Looking through ~a for evidence directories"
                                         (abbreviated-path directory))))
          (t (look)))))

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
Evidence: setting unread for every file while an entry of it cannot be read,
and in the buffer telling of the init file (SHOW-INIT-FILE-REPORT)."
  (declare (ignore editor))
  (let* ((directory (buffer-evidence buffer))
         (unread (and *evidence-directories*
                      (or (equal directory "/") (tuatara.buffer:buffer-local buffer :tells-of-init-file))
                      (unread-evidence-entry (evidence-rules)))))
    (and (or directory unread)
         (list (if unread " Evidence: setting unread " " Evidence ") :mode-line-evidence))))

(define-record (inodes-look (:constructor make-inodes-look (rules since)) (:copier nil))
  "What is known of the files in evidence directories that have more than one
name, for RULES as they stood when their answers had been dropped SINCE times."
  (rules nil :documentation "The rules whose directories are looked through.")
  (since 0 :documentation "The count of FORGET-KEPT-ANSWERS of the rules when this was made.")
  (found nil :documentation "What the last look found (LOOK-FOR-EVIDENCE-INODES), or NIL before the first is over.")
  (started 0 :documentation "When the last look that is over began, in nanoseconds as a stamp has its times.")
  (running nil :documentation "True while a thread of its own looks.")
  (look-after 0 :documentation "When a look may begin again at the soonest, in internal real time.")
  (changed 0 :documentation "How many times the directories looked through were seen to have changed.")
  (seen (make-hash-table :test 'equal)
        :documentation "Each file of several names told outside evidence since the last look began, by (DEVICE .
INODE), with its count of names then.")
  (covered 0 :documentation "How many of those times the last look that is over began after."))

(defvar *evidence-inodes* (make-inodes-look nil 0)
  "What is known of the files that have more than one name and are in evidence
directories, for the rules in force.")

(defvar *evidence-inodes-lock* (sb-thread:make-mutex :name "tuatara evidence inodes")
  "Held while *EVIDENCE-INODES* is changed.")

(defparameter *evidence-self-check-directories* 20000
  "The most directories \\[self-check] looks through for each entry of
*EVIDENCE-DIRECTORIES*, to say whether it matches any.")

(defun look-for-evidence-inodes (rules &optional owner)
  "Go through the directories the entries of RULES make evidence and note the
files with more than one name: a cons of whether every directory was gone
through and a table of (DEVICE . INODE). With OWNER, each directory is noted
for it in RULES' changes before it is read, every entry made in it counting
\(NOTE-LOOKED). At most *EVIDENCE-SELF-CHECK-DIRECTORIES*
directories are gone through in all, and the look ends once other rules are in
force; either way not every directory counts as gone through. A directory that
reading would change the access time of (another's, on a drive that keeps
them) is not read at all: not every directory counts as gone through then
either, and RULES keep why (EVIDENCE-RULES-UNREAD)."
  (let ((table (make-hash-table :test 'equal)) (whole t) (left *evidence-self-check-directories*)
        (cancel (list nil)) (unread nil))
    (dolist (entry (evidence-rules-entries rules))
      (if (null (entry-search-root entry))
          (setf whole nil)
          (multiple-value-bind (dirs complete) (entry-directories-found entry)
            (unless complete (setf whole nil))
            (dolist (dir dirs)
              (unless (walk-directory (tuatara.io:slash-ended dir)
                                      (lambda (directory relative there)
                                        (declare (ignore relative))
                                        (if (null there)
                                            (progn (decf left)
                                                   (when owner (note-looked rules directory owner :any))
                                                   (unless (eq *evidence-rules* rules) (setf (car cancel) t)))
                                            (let ((stamp (fifth there)))
                                              (when (and stamp (not (eq (fourth there) :directory))
                                                         (> (tuatara.io:stamp-nlink stamp) 1))
                                                (setf (gethash (cons (tuatara.io:stamp-dev stamp)
                                                                     (tuatara.io:stamp-ino stamp))
                                                               table)
                                                      t))))
                                        t)
                                      :list (lambda (directory)
                                              (multiple-value-bind (entries why)
                                                  (ignoring-errors-reported ("listing ~a" directory)
                                                    (tuatara.io:directory-entries directory :stamps t :links nil
                                                                                            :keep-times t))
                                                (when why
                                                  (setf whole nil)
                                                  (unless unread
                                                    (setf unread (format nil "~a is not read: ~a"
                                                                         (abbreviated-path directory) why))))
                                                entries))
                                      :limit (max 0 left) :cancel cancel)
                (setf whole nil))))))
    (setf (evidence-rules-unread rules) unread)
    (cons whole table)))

(defun several-names-p (stamp)
  "True when the file with STAMP has more than one name (hard links). A directory
has no other name: its count of names counts the directories in it."
  (and (> (tuatara.io:stamp-nlink stamp) 1) (not (eq (tuatara.io:stamp-kind stamp) :directory))))

(defun start-inodes-look (known)
  "Have a thread of its own look for the files of several names in evidence
directories, and put what it finds in KNOWN, an INODES-LOOK; the next look comes
no sooner than twenty times the time this one took."
  (setf (inodes-look-running known) t)
  (tuatara.runtime:make-guarded-thread
   (lambda ()
     (let ((started (tuatara.io:now-nanoseconds)) (start (get-internal-real-time)) (found nil)
           (changed (sb-thread:with-mutex (*evidence-inodes-lock*) (inodes-look-changed known))))
       (unwind-protect (setf found (look-for-evidence-inodes (inodes-look-rules known) known))
         (sb-thread:with-mutex (*evidence-inodes-lock*)
           (when found
             (setf (inodes-look-found known) found
                   (inodes-look-started known) started
                   (inodes-look-covered known) changed))
           (let ((end (get-internal-real-time)))
             (setf (inodes-look-look-after known) (+ end (* 20 (- end start)))
                   (inodes-look-running known) nil))))))
   :name "tuatara evidence inodes"))

(defun evidence-inode-p (stamp)
  "True when the file with STAMP, which has more than one name, may be named in
an evidence directory too. That is so when it is one of those found there, while
they are looked for the first time or when not all could be looked through, and
when an entry was made or moved into a directory looked through since the last
look began (TUATARA.IO:DIRECTORY-CHANGES-TAKE), so that one linked into evidence
later is told. It is so too when the file has changed since the last look
began: a name given to it changes it (its ctime, by the clock of its own file
system), so that a file of evidence given a name outside it is told. A file
told outside evidence before, with as many names now, does not count as
changed for being written (its ctime and modification time alike), but on a
network file system, where what is made in a directory cannot be told. Those found are the files
under the directories the entries make evidence (ENTRY-DIRECTORIES-FOUND), those
links lead to too. They are looked for by a thread of its own, never on the
editor's, whenever the rules change and again for a file changed since."
  (let ((rules (evidence-rules)))
    (when (and rules (several-names-p stamp))
      (sb-thread:with-mutex (*evidence-inodes-lock*)
        (let ((known *evidence-inodes*))
          (unless (and (eq (inodes-look-rules known) rules)
                       (= (inodes-look-since known) (evidence-rules-forgotten rules)))
            (let ((before (inodes-look-rules known)))
              (when (and before (evidence-rules-changes before))
                (tuatara.io:directory-changes-drop (evidence-rules-changes before) known)))
            (setf known (setf *evidence-inodes* (make-inodes-look rules (evidence-rules-forgotten rules)))))
          (destructuring-bind (&optional whole . table) (inodes-look-found known)
            (let* ((changes (evidence-rules-changes rules))
                   (key (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)))
                   (names (tuatara.io:stamp-nlink stamp))
                   (found (and table (gethash key table)))
                   (since (and whole (not found)
                               (progn
                                 (when (and changes (tuatara.io:directory-changes-take changes known :poll nil))
                                   (incf (inodes-look-changed known)))
                                 (or (> (inodes-look-changed known) (inodes-look-covered known))
                                     ;; a tenth of a second for the ticks of the file system's clock
                                     (and (> (tuatara.io:stamp-ctime stamp) (- (inodes-look-started known) 100000000))
                                          ;; changed since the look began, by more than a write to a file told
                                          ;; outside evidence before, with as many names
                                          (or (null changes) (tuatara.io:directory-changes-polled-p changes known)
                                              (let ((seen (gethash key (inodes-look-seen known))))
                                                (or (null seen) (> names seen)
                                                    (/= (tuatara.io:stamp-ctime stamp)
                                                        (tuatara.io:stamp-mtime stamp)))))))))))
              (when (and whole (not found) (not since))
                (setf (gethash key (inodes-look-seen known)) names))
              (when (and (or since (null table))
                         (not (inodes-look-running known))
                         (>= (get-internal-real-time) (inodes-look-look-after known)))
                (start-inodes-look known))
              (and (or found since (not whole)) t))))))))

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
                        (message "Maybe: ~a has more than one name, and one may be in an evidence directory~@[ (~a)~]"
                                 (abbreviated-path path) (evidence-rules-unread (evidence-rules))))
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

;;; What self-check says

(defun entry-directories-found (entry)
  "The directories on disk ENTRY of *EVIDENCE-DIRECTORIES* makes evidence, looking
through at most *EVIDENCE-SELF-CHECK-DIRECTORIES* directories below where it starts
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
                                     :list #'entries-links-unread :no-pseudo t
                                     :limit *evidence-self-check-directories*)))
          (dolist (target (evidence-entry-targets entry))
            (let ((directory (tuatara.io:slash-ended target)))
              (unless (or (member directory found :test #'string-equal)
                          (not (eq :directory (tuatara.io:path-kind target :follow nil))))
                (push directory found))))
          (values (nreverse found) whole))))))

(defun evidence-self-check-lines ()
  "What \\[self-check] says of *EVIDENCE-DIRECTORIES*, a line each: none (off),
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
                                                             (*evidence-link-search-directories*), so nothing is ~
                                                             written anywhere"
                                                           *evidence-link-search-directories*))
                                          (:anywhere (format nil "it may match anywhere, so links to it are not looked ~
                                                               for (a directory a link leads to is evidence once ~
                                                               the link is written through), and a repository or ~
                                                               project of more than ~:d directories counts as ~
                                                               holding an evidence directory: git's checkout, stash, ~
                                                               pull and the like are refused there, and its language ~
                                                               servers do not start; give it :within"
                                                             *evidence-holding-search-directories*))))))
                (and (evidence-rules-unread rules)
                     (list (format nil "  files of several names cannot all be told apart from evidence, so any ~
                                        such file opens safely: ~a"
                                   (evidence-rules-unread rules))))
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
