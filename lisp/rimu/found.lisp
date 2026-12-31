;;;; lisp/rimu/found.lisp --- Rimu lists of files found under a directory: by name or text, and duplicates.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x rimu-find lists the files under a directory whose names match a
;;;; pattern (*.pdf); M-x rimu-find-text those whose text matches; M-x
;;;; rimu-duplicates the files that are the same as another, grouped, or with
;;;; masters marked those that are the same as a master.
;;;; Each is a rimu list like any other, its names the paths from the
;;;; directory searched: marks, C R D, the preview and the columns work on
;;;; them. The walk is Tuatara's own (FILES-UNDER), no find program run, as a
;;;; job of the list with its progress in the mode line; duplicates are files
;;;; of the same size whose SHA-256 sums agree. g r searches again; after an
;;;; operation only the files listed are looked at again. RIMU-SHOW-PATHS
;;;; lists given files, from any directories, on other machines too, in an
;;;; order of its own, as a command shows what it found (a ranking of photos).

(in-package #:tuatara.defaults)

(defun rimu-found-p (buffer)
  "True when the rimu list BUFFER lists files found (\\[rimu-find],
\\[rimu-find-text], \\[rimu-duplicates]) rather than a directory: what was
searched for then, a plist."
  (tuatara.buffer:buffer-local buffer 'rimu-found))

(defun rimu-given-elsewhere-p (buffer)
  "True when the rimu list BUFFER lists files it was given (RIMU-SHOW-PATHS),
some of them on other machines."
  (getf (rimu-found-p buffer) :elsewhere))

(defun rimu-forget-found (buffer)
  "Make the rimu list BUFFER a list of a directory again, no longer of files found."
  (let ((job (tuatara.buffer:buffer-local buffer 'rimu-search)))
    (when job (tuatara.runtime:job-stop job)))
  (setf (tuatara.buffer:buffer-local buffer 'rimu-found) nil
        (tuatara.buffer:buffer-local buffer 'rimu-search) nil))

(defun rimu-found-entry (directory relative)
  "The entry of a list of files found under DIRECTORY (a native name ending
in /) for the one at RELATIVE, its path from there (a directory's ending in
/): a TUATARA.IO:LISTED named by that path; NIL when it is no longer there."
  (let* ((name (string-right-trim "/" relative))
         (path (concatenate 'string directory name))
         (stamp (tuatara.io:path-stamp path :follow nil :failure nil)))
    (when stamp
      (let* ((link (eq (tuatara.io:stamp-kind stamp) :symlink))
             (unread (and link
                          (multiple-value-bind (reason ask)
                              (tuatara.io:links-unread-reason (tuatara.io:parent-path path))
                            (or reason (and ask (funcall ask path nil)))))))
        (multiple-value-bind (target-stamp failure)
            (and link (null unread)
                 (handling-errors-reported ("examining where ~a leads" path)
                     (values (tuatara.io:path-stamp path))
                   (tuatara.io:file-system-error (condition)
                     (values nil (tuatara.io:file-system-error-reason condition)))))
          (tuatara.io:make-listed name (tuatara.text:string-octets name) stamp (tuatara.io:stamp-size stamp) nil nil
                                  target-stamp nil failure unread))))))

(defun rimu-found-entries (directory relatives)
  "The entries of a list of files found under DIRECTORY for those at
RELATIVES, in step (RIMU-FOUND-ENTRY), NIL for each no longer there. Files on
other machines are asked for together (REMOTE-FOUND-ENTRIES), one whose server
tells nothing of it kept as one that could not be examined. Complexity:
O(RELATIVES)."
  (let* ((elsewhere (mapcar (lambda (relative) (remote-name-p (concatenate 'string directory relative))) relatives))
         (entries (and (some #'identity elsewhere)
                       (remote-found-entries directory (loop for relative in relatives
                                                             for there in elsewhere
                                                             when there collect relative)))))
    (loop for relative in relatives
          for there in elsewhere
          collect (if there (pop entries) (rimu-found-entry directory relative)))))

(defun rimu-entry-named (entry name)
  "ENTRY, a TUATARA.IO:LISTED, under NAME, as it was known otherwise."
  (tuatara.io:make-listed name (tuatara.text:string-octets name) (tuatara.io:listed-stamp entry)
                          (tuatara.io:listed-used entry) (tuatara.io:listed-device entry)
                          (tuatara.io:listed-target entry) (tuatara.io:listed-target-stamp entry)
                          (tuatara.io:listed-label entry) (tuatara.io:listed-target-failure entry)
                          (tuatara.io:listed-unread entry)))

(defun rimu-found-renamed (buffer from to)
  "Have the list of files found BUFFER list the file at FROM, renamed TO, both
native paths, where it stood under its new name, once it is read again; true
when it lists that file, each time it does when it was given it more than once.
Only that file is looked at, and one on another machine not until the list is read
again: what was known of it is shown till then. O(entries)."
  (let* ((directory (rimu-list-directory buffer))
         (entries (rimu-listing-entries (rimu-list-listing buffer)))
         (spec (rimu-found-p buffer))
         (listed (remove-if-not (lambda (entry) (string= from (rimu-path directory entry))) entries))
         (entry (and (plusp (length listed))
                     (if (remote-name-p to)
                         (rimu-entry-named (aref listed 0) (subseq to (length directory)))
                         (rimu-found-entry directory (subseq to (length directory))))))
         (same (getf spec :same)))
    (when entry
      (when (getf spec :paths)
        (setf (getf (tuatara.buffer:buffer-local buffer 'rimu-found) :paths)
              (loop for given in (getf spec :paths)
                    collect (if (string= from (car given)) (cons to (cdr given)) given))))
      (when same
        (setf (gethash (tuatara.io:listed-name entry) same)
              (gethash (tuatara.io:listed-name (aref listed 0)) same)))
      (loop for old across listed
            do (setf (aref entries (position old entries :test #'eq)) (copy-structure entry)))
      t)))

(defun rimu-entry-source (buffer entry)
  "Where the rimu list BUFFER reads ENTRY from: the list's own source
\(RIMU-SOURCE), or, in a list of files found here and on other machines, that
of the machine the file is on; NIL for a file on the disk here."
  (or (rimu-source buffer)
      (and entry (rimu-given-elsewhere-p buffer)
           (remote-found-source (rimu-path (rimu-list-directory buffer) entry) (tuatara.io:safe-visit-p buffer)))))

(defun rimu-duplicates-words (entries groups)
  "The line under a list of duplicates saying what it holds: how many files in
how many groups, and what the copies beyond the first of each take."
  (let ((sizes (make-hash-table)) (counts (make-hash-table)))
    (loop for entry across entries
          for group across groups
          do (setf (gethash group sizes) (tuatara.io:stamp-size (tuatara.io:listed-stamp entry)))
             (incf (gethash group counts 0)))
    (if (zerop (length entries))
        "No two files the same"
        (format nil "~:d file~:p the same as another, in ~:d group~:p; the copies take ~a"
                (length entries) (hash-table-count counts)
                (octets-words (loop for group being the hash-keys of counts using (hash-value n)
                                    sum (* (1- n) (gethash group sizes))))))))

(defun rimu-copies-words (entries spec)
  "The line under a list of the copies of masters, ENTRIES, that SPEC looked
for: how many, of which, and what was not looked at."
  (let ((unread (gethash :unread (getf spec :same) 0)))
    (format nil "~:[No file~;~:*~:d file~:p~] the same as ~:[~;one of the ~]~a~@[; ~:d could not be read~]~
                 ~:[; names starting with a dot not looked at~;~]"
            (and (plusp (length entries)) (length entries))
            (rest (getf spec :masters)) (rimu-masters-words (getf spec :masters))
            (and (plusp unread) unread) (getf spec :hidden))))

(defun rimu-copy-cells (directory entries buffer)
  "The texts beside ENTRIES in the rimu list BUFFER of copies of several
masters: the name of the master each is the same as."
  (declare (ignore directory))
  (let ((same (and buffer (getf (rimu-found-p buffer) :same))))
    (map 'simple-vector (lambda (entry)
                          (let ((master (and same (gethash (tuatara.io:listed-name entry) same))))
                            (and master (format nil "same as ~a" (rimu-masters-words (list master))))))
         entries)))

(rimu-set-column :copies 'rimu-copy-cells :place :after
                 :shown (lambda (buffer) (rest (getf (rimu-found-p buffer) :masters)))
                 :documentation "The master each file is the same as, in a list of copies of several masters.")

(defun rimu-grouped-listing (directory pairs words)
  "A RIMU-LISTING of DIRECTORY's entries in groups, PAIRS each (ENTRY . GROUP)
in their order, the line under it WORDS, or what WORDS, a function of the
entries and the groups (two vectors), makes of them."
  (let ((entries (map 'simple-vector #'car pairs))
        (groups (map 'simple-vector #'cdr pairs)))
    (make-rimu-listing directory entries nil nil (if (functionp words) (funcall words entries groups) words) groups)))

(defun rimu-found-words (count spec stopped)
  "The line under a list of COUNT files found by name or text as SPEC says,
STOPPED true when the search was stopped before its end. Files that may hold the
text all the same are said too, their number in the list :UNREAD of SPEC."
  (let ((unread (or (car (getf spec :unread)) 0)))
    (format nil "~:d found: ~a~@[ (stopped)~]~@[; ~:d not searched whole: no text, unreadable or a line too long~]"
            count (rimu-search-what spec) stopped (and (plusp unread) unread))))

(defun rimu-found-again (listing &optional spec)
  "LISTING, a list of files found, with each file looked at again: those gone
left out, and of duplicates the groups left with one file; a group numbered
below 0, of a list in an order of its own (RIMU-SHOW-PATHS), kept whatever
its size, the list keeping the words it was given. A list found by name or
text as SPEC says counts its files again in the line under it."
  (let* ((directory (rimu-listing-directory listing))
         (groups (rimu-listing-groups listing))
         (kept (loop for again in (rimu-found-entries
                                   directory (map 'list #'tuatara.io:listed-name (rimu-listing-entries listing)))
                     for i from 0
                     when again collect (cons again (and groups (aref groups i))))))
    (if groups
        (let* ((counts (let ((table (make-hash-table)))
                         (dolist (k kept table) (incf (gethash (cdr k) table 0)))))
               (left (remove-if (lambda (k) (and (plusp (cdr k)) (< (gethash (cdr k) counts) 2))) kept)))
          (rimu-grouped-listing directory left
                                (cond ((getf spec :masters)
                                       (lambda (entries groups)
                                         (declare (ignore groups))
                                         (rimu-copies-words entries spec)))
                                      ((every #'minusp groups) (rimu-listing-found listing))
                                      (t #'rimu-duplicates-words))))
        (make-rimu-listing directory (map 'simple-vector #'car kept) nil nil
                           (if (member (getf spec :kind) '(:name :text))
                               (rimu-found-words (length kept) spec (rimu-listing-stopped listing))
                               (rimu-listing-found listing))
                           nil (rimu-listing-stopped listing)))))

;;; Finding, as a job of the list

(define-record (rimu-search (:include tuatara.runtime:job)
                            (:constructor make-rimu-search
                                (buffer spec &aux (name-test (let ((pattern (getf spec :pattern)))
                                                               (if (and pattern (tuatara.syntax:case-fold-p pattern))
                                                                   #'char-equal
                                                                   #'char=)))))
                            (:copier nil))
  "Files being found for the rimu list BUFFER, a job (TUATARA.RUNTIME:JOB):
SPEC, what is searched for (RIMU-FOUND-P); NAME-TEST, how a name's
characters are compared with the pattern's, as its case says; SEEN, how many
files were looked at; while duplicates are compared, the car of DONE the
octets summed of TOTAL; LISTING, what was found, once done or stopped;
EVIDENCE, true when files given are evidence on another machine."
  (spec nil :documentation "What RIMU-SEARCH looks for, as RIMU-FOUND-P takes it.")
  (name-test #'char= :documentation "How RIMU-SEARCH compares a name's characters with its pattern's.")
  (seen 0 :documentation "How many files RIMU-SEARCH has looked at.")
  (done (list 0)
        :documentation "A list whose car counts the octets summed so far while RIMU-SEARCH compares duplicates.")
  (total 0 :documentation "How many octets RIMU-SEARCH has to sum while it compares duplicates.")
  (listing nil :documentation "What RIMU-SEARCH found, once it is done or stopped, or NIL.")
  (evidence nil :documentation "True when a file given to RIMU-SEARCH is evidence on another machine."))

(defun rimu-search-what (spec)
  "What SPEC searches for, in words: *.pdf in ~/x, duplicates in ~/x, copies of
kiwi.jpg in ~/x."
  (let ((where (abbreviated-path (getf spec :directory))))
    (ecase (getf spec :kind)
      (:name (format nil "~a in ~a" (getf spec :pattern) where))
      (:text (format nil "files holding ~a in ~a" (getf spec :text) where))
      (:duplicates (format nil "~:[duplicates~;copies of ~:*~a~] in ~a"
                           (and (getf spec :masters) (rimu-masters-words (getf spec :masters))) where))
      (:given (getf spec :words)))))

(defmethod tuatara.runtime:job-percent ((job rimu-search))
  "How much of the files to look through JOB, a search for files, has gone
through, from 0 to 99; NIL while they are counted."
  (and (plusp (rimu-search-total job))
       (tuatara.runtime:running-percent (car (rimu-search-done job)) (rimu-search-total job))))

(tuatara.runtime:define-job-words rimu-search
  :doing (if (plusp (rimu-search-total job)) "Comparing" "Finding")
  :description (format nil "Finding ~a (~:d looked at)"
                       (rimu-search-what (rimu-search-spec job)) (rimu-search-seen job))
  :verb (format nil "find ~a" (rimu-search-what (rimu-search-spec job)))
  :left-words (if (eq (getf (rimu-search-spec job) :kind) :duplicates)
                  "no duplicates listed"
                  "the files found so far listed")
  :at-exit :quiet)

(defmethod tuatara.runtime:job-holds-queue-p ((job rimu-search))
  "False: other work on the list need not wait for a search for files."
  nil)

(defun rimu-search-name (job path relative)
  "True when the file at PATH (RELATIVE its path from the directory searched)
is one JOB looks for by name or by text. A file not found to hold the text, but
not searched whole either (LINES-ON-DISK), is counted in what JOB's :UNREAD
holds, for RIMU-FOUND-WORDS to say."
  (let* ((spec (rimu-search-spec job))
         (directory-p (uiop:string-suffix-p relative "/"))
         (name (tuatara.io:native-file-name relative)))
    (ecase (getf spec :kind)
      (:name (glob-match (getf spec :pattern) name :test (rimu-search-name-test job)))
      (:text (and (not directory-p)
                  (multiple-value-bind (lines unread deep)
                      (lines-on-disk path relative (getf spec :directory) (getf spec :text)
                                     :cancel (rimu-search-cancel job) :most 1 :parallel nil)
                    (when (and unread (not lines) (getf spec :unread))
                      (incf (car (getf spec :unread))))
                    ;; the search ends, saying why, where a file cannot be told of
                    (or lines (and deep (error 'tuatara.runtime:too-deep)))))))))

(defun rimu-search-walk (job root each &key directories)
  "On JOB's thread, call EACH with the path and the path from ROOT of each file
under ROOT, counted as seen, the directories too with DIRECTORIES :ALSO,
names starting with a dot when JOB looks for them."
  (files-under root :limit most-positive-fixnum :hidden (getf (rimu-search-spec job) :hidden)
                    :cancel (rimu-search-cancel job) :directories directories
                    :each (lambda (path relative)
                            (incf (rimu-search-seen job))
                            (funcall each path relative))))

(defparameter *rimu-head-octets* (* 64 1024)
  "How many octets from the start of each file of one size are summed first
by \\[rimu-duplicates]: only files whose starts agree are summed whole.")

(defun rimu-head-sum (path size)
  "The SHA-256 sum of the first *RIMU-HEAD-OCTETS* of the file at PATH, SIZE
octets; NIL when it cannot be read."
  (let ((fd (ignoring-errors-reported ("opening ~a" path) (tuatara.io:open-for-reading path t))))
    (when fd
      (unwind-protect
           (ignoring-errors-reported ("reading the start of ~a" path)
             (octets-sha256 (tuatara.io:read-fd-start fd path size *rimu-head-octets*)))
        (ignoring-errors-reported ("closing ~a" path) (sb-posix:close fd))))))

(defun rimu-same-groups (names sum)
  "NAMES grouped by the sum SUM gives each, a function of a name: the groups
of two or more, those SUM gives NIL left out."
  (let ((by-sum (make-hash-table :test 'equal)))
    (dolist (name names)
      (let ((key (funcall sum name)))
        (when key (push name (gethash key by-sum)))))
    (loop for group being the hash-values of by-sum
          when (rest group) collect (reverse group))))

(defun rimu-files-by-size (job masters)
  "On JOB's thread, the files under the roots JOB searches, a table from a size
to the files of it, each its path from the directory searched: MASTERS, full
names, are among them, and with any only files of the size of one. A file's
other names (hard links) are the file, not copies of it: one is taken. An
empty file holds nothing to free, and is taken only with MASTERS."
  (let* ((spec (rimu-search-spec job))
         (by-size (make-hash-table))
         (seen (make-hash-table :test 'equal)))
    (flet ((take (stamp name)
             (unless (shiftf (gethash (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)) seen) t)
               (push name (gethash (tuatara.io:stamp-size stamp) by-size)))))
      (dolist (master masters)
        (take (or (tuatara.io:path-stamp master :failure nil) (refuse "~a is not there" (escape-controls master)))
              master))
      (dolist (root (getf spec :roots) by-size)
        (let ((prefix (subseq root (length (getf spec :directory)))))
          (rimu-search-walk job root
                            (lambda (path relative)
                              (let ((stamp (tuatara.io:path-stamp path :follow nil :failure nil)))
                                (when (and stamp (eq (tuatara.io:stamp-kind stamp) :regular)
                                           (if masters
                                               (gethash (tuatara.io:stamp-size stamp) by-size)
                                               (plusp (tuatara.io:stamp-size stamp))))
                                  (take stamp (concatenate 'string prefix relative)))))))))))

(defun rimu-find-duplicates (job)
  "On JOB's thread, the files under the roots JOB searches that are the same
as another, as a RIMU-LISTING in groups: files of one size, their first
octets alike (RIMU-HEAD-SUM), then their SHA-256 sums alike; the largest
first. When JOB looks for copies of masters, those that are the same as one,
grouped by it, no master among them; which master each is the same as, and how
many files could not be read, are kept in the table :SAME of what it searches."
  (let* ((spec (rimu-search-spec job))
         (directory (getf spec :directory))
         (masters (getf spec :masters))
         (same (getf spec :same))
         (cancel (rimu-search-cancel job))
         (buffer (make-array (* 1024 1024) :element-type '(unsigned-byte 8)))
         (by-size (rimu-files-by-size job masters))
         (groups '()) (group 0))
    (when same (clrhash same))
    (labels ((master-p (name) (member name masters :test #'string=))
             (path (name) (if (master-p name) name (concatenate 'string directory name)))
             ;; a file that could not be read is counted, as it may be a copy; a master must be read
             (summed (name sum)
               (cond (sum)
                     ((or (null masters) (car cancel)) nil)
                     ((master-p name) (refuse "~a could not be read" (escape-controls name)))
                     (t (incf (gethash :unread same 0)) nil)))
             (alike (names sum)
               (let ((found (rimu-same-groups (sort names #'string<) sum)))
                 (if masters (remove-if-not (lambda (names) (some #'master-p names)) found) found))))
      (let ((same-size (loop for size being the hash-keys of by-size using (hash-value names)
                             when (rest names)
                               nconc (if (> size *rimu-head-octets*)
                                         ;; files that differ early are not read whole
                                         (loop for names in (alike names
                                                                   (lambda (name)
                                                                     (and (not (car cancel))
                                                                          (summed name
                                                                                  (rimu-head-sum (path name) size)))))
                                               collect (cons size names))
                                         (list (cons size names))))))
        (when (car cancel) (return-from rimu-find-duplicates nil))
        (setf (rimu-search-total job) (max 1 (loop for (size . names) in same-size sum (* size (length names)))))
        (dolist (of-size (sort same-size #'> :key #'car))
          (dolist (names (alike (cdr of-size)
                                (lambda (name)
                                  (summed name (file-sha256 (path name) :cancel cancel :done (rimu-search-done job)
                                                                        :buffer buffer)))))
            (when (car cancel) (return-from rimu-find-duplicates nil))
            ;; a group below 0 stays in the list whatever its size
            (if masters (decf group) (incf group))
            (let ((master (find-if #'master-p names)))
              (dolist (name names)
                (let ((entry (and (not (master-p name)) (rimu-found-entry directory name))))
                  (when entry
                    (when master (setf (gethash name same) master))
                    (push (cons entry group) groups)))))))
        (when (car cancel) (return-from rimu-find-duplicates nil))))
    (rimu-grouped-listing directory (nreverse groups)
                          (if masters
                              (lambda (entries groups)
                                (declare (ignore groups))
                                (rimu-copies-words entries spec))
                              #'rimu-duplicates-words))))

(defun rimu-find-given (spec)
  "The files SPEC gives (RIMU-SHOW-PATHS), as a RIMU-LISTING in their groups
and order, those no longer there left out and how many said: nothing is
searched."
  (let* ((directory (getf spec :directory)) (paths (getf spec :paths))
         (listed (loop for (nil . group) in paths
                       for entry in (rimu-found-entries directory (loop for (path) in paths
                                                                        collect (subseq path (length directory))))
                       when entry collect (cons entry group)))
         (gone (- (length paths) (length listed))))
    (rimu-grouped-listing directory listed
                          (if (plusp gone)
                              (format nil "~@[~a; ~]~:d no longer there" (getf spec :words) gone)
                              (getf spec :words)))))

(defun rimu-find-by-name (job)
  "On JOB's thread, the files under the directory JOB searches whose names
or text it looks for (RIMU-SEARCH-NAME), as a RIMU-LISTING."
  (let* ((spec (rimu-search-spec job))
         (directory (getf spec :directory))
         (found '()))
    (when (getf spec :unread) (setf (car (getf spec :unread)) 0))
    (rimu-search-walk job directory (lambda (path relative)
                                      (when (rimu-search-name job path relative)
                                        (let ((entry (rimu-found-entry directory relative)))
                                          (when entry (push entry found)))))
                      :directories (if (eq (getf spec :kind) :name) :also nil))
    (let ((entries (coerce (nreverse found) 'simple-vector))
          (stopped (car (rimu-search-cancel job))))
      (make-rimu-listing directory entries nil nil (rimu-found-words (length entries) spec stopped) nil stopped))))

(defun rimu-search-found (job)
  "Find the files JOB searches for, on its thread: a RIMU-LISTING, or NIL when
stopped while comparing duplicates."
  (let ((spec (rimu-search-spec job)))
    (ecase (getf spec :kind)
      (:duplicates (rimu-find-duplicates job))
      (:given
       (setf (rimu-search-evidence job)
             (and (getf spec :elsewhere) (remote-any-evidence-p (mapcar #'car (getf spec :paths)))))
       (rimu-find-given spec))
      ((:name :text) (rimu-find-by-name job)))))

(defun rimu-start-search (buffer)
  "Find again the files the rimu list BUFFER lists (RIMU-FOUND-P), as a job
of it, the list saying meanwhile that they are being found."
  (let* ((spec (rimu-found-p buffer))
         (old (tuatara.buffer:buffer-local buffer 'rimu-search))
         (job (make-rimu-search buffer spec)))
    (when old (tuatara.runtime:job-stop old))
    (setf (tuatara.buffer:buffer-local buffer 'rimu-search) job
          (tuatara.buffer:buffer-local buffer 'rimu-listing) nil)
    (rimu-show-layout buffer
                      (rimu-reading-layout (getf spec :directory) (format nil "Finding ~a..." (rimu-search-what spec)))
                      nil :fresh t)
    (tuatara.runtime:start-job-thread
     job (lambda (job)
           (let ((listing (rimu-search-found job)))
             (setf (rimu-search-listing job) listing)))
     :name "tuatara rimu search" :details (rimu-search-what spec))
    job))

(defmethod tuatara.runtime:job-take-in ((job rimu-search))
  "Show in its list what JOB found, when the list still waits for it; say how
many, or why there are none."
  (let ((buffer (rimu-search-buffer job)))
    (when (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-local buffer 'rimu-search) job))
      (setf (tuatara.buffer:buffer-local buffer 'rimu-search) nil)
      ;; as a directory of evidence there is listed
      (when (rimu-search-evidence job)
        (setf (tuatara.io:safe-visit-p buffer) t))
      (let ((listing (or (rimu-search-listing job)
                         (make-rimu-listing (getf (rimu-search-spec job) :directory) #() nil nil
                                            (substitute-command-keys
                                             "Nothing listed: stopped; \\<rimu-mode>\\[revert-buffer] looks again")))))
        (setf (tuatara.buffer:buffer-local buffer 'rimu-listing) listing)
        (rimu-update buffer :fresh t)
        (if (eq (rimu-search-status job) :done)
            (message "~a" (rimu-listing-found listing))
            (message "~a" (tuatara.runtime:job-ending-words job)))))))

(defun rimu-show-search (spec name &optional (set-up (constantly nil)))
  "Show a rimu list, called NAME, of the files SPEC describes (RIMU-FOUND-P),
finding them in the background; SET-UP is called with it before it shows. The
list."
  (let ((buffer (rimu-make-list (getf spec :directory) :name name)))
    (setf (tuatara.buffer:buffer-local buffer 'rimu-found) spec)
    (funcall set-up buffer)
    (show-buffer buffer)
    (rimu-start-search buffer)
    buffer))

(defun rimu-show-found (spec name)
  "Show a rimu list, called NAME, of the files SPEC searches for (RIMU-FOUND-P),
finding them in the background; opened safely when the current buffer is."
  (let ((safe (tuatara.io:safe-visit-p (current-buffer))))
    (rimu-show-search spec name
                      (lambda (buffer)
                        (when safe (setf (tuatara.io:safe-visit-p buffer) t))
                        ;; names starting with a dot, when looked for, are shown
                        (when (getf spec :hidden)
                          (setf (tuatara.buffer:buffer-local buffer 'rimu-dotfiles) t))))))

(defun rimu-show-paths (groups &key name words safe (details nil details-p))
  "Show a rimu list, called NAME, of the files of GROUPS, a list of lists of
full native names, in that order: each group after the one before, a line
apart, its files in the order given; the files may stand in any directories,
each named by its path from the one all are in. Files on other machines
\(/ssh:HOST:/path) may be among them; from several machines, or with files
here, all are in /, each named ssh:HOST:/path. WORDS is the line saying what
the list holds; with SAFE it is opened safely (its preview showing files as
they are opened safely, and a file on another machine only from the copy of it
kept here, when one was read); else the preview of a list with files on other
machines is off to begin with. DETAILS, when given, says whether it shows the details
\(\\<rimu-mode>\\[rimu-toggle-details]). It is like any list of files found:
marks, the preview, the operations and the columns work on it, and
\\<rimu-mode>\\[revert-buffer] looks at each file again, keeping the order.
Returns the list."
  (let* ((paths (loop for group in groups
                      for number downfrom -1
                      append (loop for path in group collect (cons path number))))
         (directory (paths-common-directory (mapcar #'car paths)))
         (elsewhere (and (some (lambda (path) (remote-name-p (car path))) paths) t))
         (spec (list :kind :given :directory directory :paths paths :words words :elsewhere elsewhere)))
    (rimu-show-search spec (or name (rimu-buffer-name directory))
                      (lambda (buffer)
                        ;; all on one machine: the list is of that machine, as one of a directory there is
                        (setf (tuatara.buffer:buffer-local buffer 'rimu-rewound) (remote-found-source directory safe))
                        (cond (safe (setf (tuatara.io:safe-visit-p buffer) t))
                              (elsewhere (setf (list-preview-p buffer) nil)))
                        (when details-p
                          (setf (tuatara.buffer:buffer-local buffer 'rimu-details) details))))))

(defun rimu-search-directory (prompt)
  "A directory asked for with PROMPT, from where a question for a path starts
\(PATH-QUESTION-START), as a native name ending in /; NIL when none."
  (let ((chosen (read-native-path prompt)))
    (when (and chosen (remote-name-p chosen))
      (refuse "~a is on another machine: finding works on this computer's files" (escape-controls chosen)))
    (and chosen (directory-name chosen :clean t))))

(define-command rimu-find (:cursors :once)
  "List in a rimu list the files and directories under a directory asked for
whose names match a pattern: * stands for any characters, ? for one
\(*.pdf, report-202?.*); upper and lower case alike unless the pattern has an
upper-case letter. Names starting with a dot and backups are left out; with
\\[universal-argument] first, those starting with a dot are looked in too. The search is
Tuatara's own, in the background (\\[stop-job] stops it); the list works as
any other, its names the paths from that directory, and \\<rimu-mode>\\[revert-buffer]
searches again."
  (let* ((hidden (and (prefix-argument) t))
         (directory (rimu-search-directory "Find in: "))
         (pattern (and directory (read-string "Names matching (*.pdf): "))))
    (when (and pattern (plusp (length pattern)))
      (rimu-show-found (list :kind :name :directory directory :pattern pattern :hidden hidden)
                       (format nil "*Found ~a in ~a*" pattern (abbreviated-path directory))))))

(define-command rimu-find-text (:cursors :once)
  "List in a rimu list the files under a directory asked for whose text
matches what you type, as \\[search-in-files] matches a line: each word a
regular expression or its own characters, all on one line. Files that are not
text are not searched, and the line under the list says how many files were not,
or not whole. Names starting with a dot and backups are left out; with
\\[universal-argument] first, those starting with a dot are looked in too. In the
background (\\[stop-job] stops it); \\<rimu-mode>\\[revert-buffer] searches again."
  (let* ((hidden (and (prefix-argument) t))
         (directory (rimu-search-directory "Find files in: "))
         (text (and directory (read-string "Files holding: "))))
    (when (and text (plusp (length text)))
      (rimu-show-found (list :kind :text :directory directory :text text :hidden hidden :unread (list 0))
                       (format nil "*Found ~a in ~a*" text (abbreviated-path directory))))))

(define-command rimu-duplicates (:cursors :once)
  "List in a rimu list the files that are the same as another, in groups: in
the directories marked in this rimu list, or else under a directory asked
for. Files of the same size are compared by their SHA-256 sums, in the
background, its progress in the mode line (\\[stop-job] stops it); the
largest first. Names starting with a dot and backups are left out; with
\\[universal-argument] first, those starting with a dot are looked in too.
Another name of the same file (a hard link) is no copy of it, and empty files
hold nothing to free: neither is listed. Mark the copies you do not want and
\\<rimu-mode>\\[list-delete-marked] puts them in the trash; the list keeps up,
a group left with one file leaving it. \\[revert-buffer] compares again.

With masters marked in any rimu list (\\<rimu-mode>\\[rimu-mark-master]), list the
copies of them instead: each file whose contents are those of a master, an
empty one too, grouped by master, with several the name of it beside each. No
master is listed, so that marking every line marks copies only. The list says
how many files could not be read, as one of them may be a copy."
  (let* ((hidden (and (prefix-argument) t))
         (buffer (current-buffer))
         (masters (rimu-masters-here :files-only t))
         (marked (and (rimu-list-p buffer) (not (rimu-found-p buffer))
                      (remove-if-not #'rimu-directory-p
                                     (let ((marks (tuatara.buffer:buffer-local buffer 'rimu-marks)))
                                       (and marks (plusp (hash-table-count marks)) (rimu-chosen buffer #\>))))))
         (directory (if marked
                        (rimu-list-directory buffer)
                        (rimu-search-directory (format nil "Find ~:[duplicates~;copies of ~:*~a~] in: "
                                                       (and masters (rimu-masters-words masters)))))))
    (when directory
      (rimu-show-found (list :kind :duplicates :directory directory :hidden hidden
                             :roots (if marked
                                        (mapcar (lambda (entry) (directory-name (rimu-path directory entry) :clean t))
                                                marked)
                                        (list directory))
                             :masters masters :same (and masters (make-hash-table :test 'equal)))
                       (format nil "*~:[Duplicates~;Copies of ~:*~a~] in ~a*"
                               (and masters (rimu-masters-words masters)) (abbreviated-path directory))))))
