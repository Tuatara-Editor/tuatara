;;;; lisp/remote/directories.lisp --- Directories on another machine: listed with rimu, files copied, renamed, deleted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A directory on another machine, /ssh:HOST:/directory/, is listed with rimu as a
;;;; directory of the disk is, read through SFTP (sftp.lisp) on rimu's own thread:
;;;; its names, kinds, sizes and times, where its links lead, and with S the sizes
;;;; of its directories, each walked through the same connection. Nothing else is
;;;; worked out for it: no git column, no preview to begin with, and it is not
;;;; watched for changes. Its files are copied (C), renamed (R) and
;;;; deleted (D, x) through the client, as rimu does those on the disk, a job
;;;; whose every request has *REMOTE-SECONDS*; copies go from here to there,
;;;; from there to here, and between two directories there. A server keeps no
;;;; trash: what is deleted there is deleted for good, after a plain yes. A
;;;; directory of evidence there (*EVIDENCE-DIRECTORIES*, as REMOTE-EVIDENCE tells
;;;; it) is listed opened safely and nothing is written in it, nor is a directory
;;;; holding one deleted or moved.

(in-package #:tuatara.defaults)

;;; Names

(defun remote-directory-name (name)
  "NAME, of a directory on another machine (/ssh:HOST:PATH), as rimu keeps it,
its path worked out by its words (REMOTE-PATH-NORMAL) and ending in /, or
nothing after /ssh:HOST: for the home directory there."
  (multiple-value-bind (host path) (remote-name-parts name)
    (remote-name host (if (string= path "") "" (tuatara.io:slash-ended path)))))

(defun remote-join (directory name)
  "The name of the entry NAME of DIRECTORY, here or on another machine, one /
between them; NAME alone after a /ssh:HOST: naming the home directory there."
  (if (or (uiop:string-suffix-p directory "/") (eql (remote-prefix-length directory) (length directory)))
      (concatenate 'string directory name)
      (concatenate 'string directory "/" name)))

;;; Listed with rimu

(define-record (remote-rimu-source (:constructor make-remote-rimu-source (host)) (:copier nil))
  "Where a rimu list of a directory on another machine reads it. HOST is the
machine, as ssh takes it; EVIDENCE is true once a directory it listed was found
to be evidence (REMOTE-EVIDENCE-WORDS); KEPT-ONLY is true for files found that
are listed opened safely, the preview then showing a file only from the copy
kept here (CALL-WITH-KEPT-REMOTE-COPY)."
  (host "" :type string :read-only t :documentation "The machine SOURCE lists directories of, as ssh takes it.")
  (evidence nil :documentation "True once a directory SOURCE listed was found to be evidence.")
  (kept-only nil :documentation "True when the preview shows the files of SOURCE only from copies kept here."))

(defun remote-found-source (name safe)
  "Where a rimu list of files found reads NAME, a file it lists or the
directory all of them are in, when that is on another machine
\(/ssh:HOST:/path): a REMOTE-RIMU-SOURCE, with SAFE, for a list opened safely,
one that shows only the copies kept here; NIL for a name here."
  (and (remote-name-p name)
       (let ((source (make-remote-rimu-source (remote-name-host name))))
         (setf (remote-rimu-source-kept-only source) safe)
         source)))

(defun remote-listed (name attributes &optional target target-attributes target-failure)
  "An entry of a directory on another machine, NAME with ATTRIBUTES
\(SFTP-TAKE-ATTRIBUTES), as rimu lists one (TUATARA.IO:LISTED); for a link,
TARGET, what it holds, and TARGET-ATTRIBUTES, those of where it leads (NIL:
nowhere, or, with TARGET-FAILURE, why, where the server let nothing be examined)."
  (tuatara.io:make-listed name (tuatara.text:string-octets name) (remote-stamp attributes)
                          (or (getf attributes :size) 0) nil target
                          (and target-attributes (remote-stamp target-attributes)) nil target-failure))

(defun remote-ask-of-each (host directory paths kinds)
  "What the server of HOST answers to a request of each of KINDS (:STAT,
:LSTAT, :READLINK) for each of PATHS, in step with them, each a list of its
answers (SFTP-ASK-EACH). DIRECTORY names what is examined where that fails.
The requests go to the server a lot at a time."
  (let ((answers (call-with-sftp host directory "examine"
                                 (lambda (link)
                                   (sftp-ask-each link
                                                  (loop for path in paths
                                                        nconc (loop for kind in kinds collect (list kind (list path))))
                                                  directory "examine")))))
    (loop for nil in paths
          collect (loop for nil in kinds collect (pop answers)))))

(defun remote-link-details (host directory names)
  "For each of NAMES, links in DIRECTORY on HOST, a path ending in /, what it
holds and the attributes of where it leads, as a list of (TARGET ATTRIBUTES
FAILURE): ATTRIBUTES NIL when it leads nowhere, or to what the server will not
examine, a file in a directory closed to you, FAILURE then the server's reason,
so that one such link costs only its own. The requests go to the server a lot at a time."
  (loop for (readlink stat) in (remote-ask-of-each host directory
                                                   (loop for name in names collect (concatenate 'string directory name))
                                                   '(:readlink :stat))
        for refused = (typep stat 'sftp-refusal)
        collect (list (remote-link-target readlink)
                      (and (not refused) (cdr stat))
                      (and refused (not (remote-missing-p stat)) (tuatara.io:file-system-error-reason stat)))))

(defun remote-attributes-each (names &key failures)
  "The attributes of each of NAMES, files on other machines
\(/ssh:HOST:/path), in step with them, a link's its own; NIL for one that is
not there. The files of one machine are asked for together. Refused when a
server cannot be reached, or tells nothing of a file; with FAILURES, :UNKNOWN
is given for that file, or each of that machine's. Complexity: O(NAMES)."
  (let ((found (make-array (length names) :initial-element nil))
        (hosts '()))
    (loop for name in names
          for i from 0
          do (multiple-value-bind (host path) (remote-name-parts name)
               (let ((asked (or (assoc host hosts :test #'string=) (first (push (list host) hosts)))))
                 (push (cons i (if (string= path "") "." path)) (cdr asked)))))
    (flet ((told (function)
             (handler-bind ((tuatara.io:file-system-error
                              (lambda (condition)
                                (declare (ignore condition))
                                (when failures (return-from told :unknown)))))
               (funcall function))))
      (loop for (host . asked) in (reverse hosts)
            for paths = (mapcar #'cdr asked)
            for answers = (told (lambda () (remote-ask-of-each host (first paths) paths '(:lstat))))
            do (loop for (i) in asked
                     do (setf (aref found i)
                              (if (eq answers :unknown)
                                  :unknown
                                  (let ((answer (first (pop answers))))
                                    (told (lambda () (remote-link-attributes answer)))))))))
    (coerce found 'list)))

(defun remote-found-entries (directory relatives)
  "The entries of a list of files found under DIRECTORY for those at
RELATIVES, their paths from there, all of them on other machines, in step, as
RIMU-FOUND-ENTRY gives one of a file here: NIL for one no longer there, and
one that could not be examined (no stamp) when its server tells nothing of it.
What the links of one machine hold, and where they lead, is asked for
together; when that fails, the connection lost, nothing is told of them, and
that is said. Complexity: O(RELATIVES)."
  (flet ((name (relative) (concatenate 'string directory relative)))
    (let ((attributes (remote-attributes-each (mapcar #'name relatives) :failures t))
          (links (make-hash-table :test 'equal))
          (details (make-hash-table :test 'equal)))
      ;; the links of each machine, then what each holds and where it leads, by its name
      (loop for relative in relatives
            for each in attributes
            when (and (consp each) (eq :symlink (remote-kind each)))
              do (multiple-value-bind (host path) (remote-name-parts (name relative))
                   (push (cons relative path) (gethash host links))))
      (maphash (lambda (host pairs)
                 ;; in the order given
                 (let ((pairs (reverse pairs)))
                   (loop for (relative) in pairs
                         for detail in (handler-case (remote-link-details host "" (mapcar #'cdr pairs))
                                         (tuatara.io:file-system-error (condition)
                                           (message "Where the links on ~a lead could not be read: ~a" host condition)
                                           (let ((why (tuatara.io:file-system-error-reason condition)))
                                             (loop for nil in pairs collect (list nil nil why)))))
                         do (setf (gethash relative details) detail))))
               links)
      (loop for relative in relatives
            for each in attributes
            collect (cond ((null each) nil)
                          ((eq :unknown each)
                           (tuatara.io:make-listed relative (tuatara.text:string-octets relative) nil 0 nil nil nil))
                          ((eq :symlink (remote-kind each))
                           (destructuring-bind (target leads-to failure) (gethash relative details '(nil nil nil))
                             (remote-listed relative each (or target "") leads-to failure)))
                          (t (remote-listed relative each)))))))

(defun remote-link-target (answer)
  "Where a link leads, from ANSWER, the server's answer to a request to read
it (SFTP-ASK-EACH): a name, its control and invisible characters written out
\(ESCAPE-CONTROLS); NIL for a refusal."
  (let ((target (and (consp answer) (eq (car answer) :name) (= 1 (length (cdr answer))) (car (first (cdr answer))))))
    ;; shown, never followed by its words
    (and target (escape-controls target))))

(defun remote-link-attributes (answer)
  "The attributes ANSWER, the server's answer to a request for them
\(SFTP-ASK-EACH), holds; NIL when there is no such file, any other refusal
signalled."
  (if (typep answer 'sftp-refusal)
      (if (remote-missing-p answer) nil (error answer))
      (cdr answer)))

(defun remote-rimu-listing (source directory)
  "DIRECTORY, a directory on another machine as REMOTE-DIRECTORY-NAME writes
it, read into a RIMU-LISTING, its name from the root as the server says it:
. and .. first, then its entries, those past *SFTP-MOST-LISTED* left out and
that said; a name no entry can have (TUATARA.IO:ENTRY-NAME-P) left out. Why
not, in the listing, when it cannot be read. SOURCE, the list's
REMOTE-RIMU-SOURCE, is told when the directory is evidence."
  (multiple-value-bind (host path) (remote-name-parts directory)
    (handler-case
        (let* ((path (if (uiop:string-prefix-p "/" path)
                         path
                         (tuatara.io:slash-ended (remote-real-path host path))))
               (dir (remote-name host path)))
          (when (remote-evidence-words host path)
            (setf (remote-rimu-source-evidence source) t))
          (multiple-value-bind (entries cut) (remote-listing host path)
            (let* ((entries (remove-if-not #'tuatara.io:entry-name-p entries :key #'car))
                   (links (remove-if-not (lambda (entry) (eq :symlink (remote-kind (cdr entry)))) entries))
                   (details (remote-link-details host path (mapcar #'car links)))
                   (here (list :permissions #o40755)))
              (make-rimu-listing
               dir
               (coerce (list* (remote-listed "." here) (remote-listed ".." here)
                              ;; the links are some of the entries, in order, their details in step
                              (mapcar (lambda (entry)
                                        (if (eq entry (first links))
                                            (destructuring-bind (target leads-to failure) (pop details)
                                              (pop links)
                                              (remote-listed (car entry) (cdr entry) (or target "") leads-to failure))
                                            (remote-listed (car entry) (cdr entry))))
                                      entries))
                       'simple-vector)
               nil
               (and cut (format nil "only the first ~:d entries are listed" *sftp-most-listed*))))))
      ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
        (make-rimu-listing directory (vector) nil (princ-to-string condition))))))

(define-setting *remote-preview-size-limit* (* 20 1000 1000)
  "The most octets a PDF, an image or an Office document on another machine may
hold to be shown in the preview of its list (\\<rimu-mode>\\[list-toggle-preview]).
All of it has to come from the server first; the preview of a larger one says
so. Any other file is shown from its start, however large. Raise it on a fast
link to preview larger documents; lower it on a slow one.
- a size: a whole number of octets, or words such as \"50M\"; 20 MB as standard."
  :values (octets 0 *))

(defmethod rimu-source-listing ((source remote-rimu-source) directory)
  "The directory as the server lists it (REMOTE-RIMU-LISTING)."
  (remote-rimu-listing source directory))

(defun remote-start-only-read (host path octets start-only)
  "When only the first START-ONLY octets of the file at PATH on HOST, named
OCTETS in its directory, are to be read: those octets and the file's size, as
two values, read in one request after its size is asked, when it holds more
and is not of a kind whose preview needs all of it (PREVIEW-NEEDS-WHOLE-FILE-P,
by its first 64 KB); else NIL, as when the server does not say its size."
  (when start-only
    (let ((size (getf (remote-attributes host path) :size)))
      (when (and size (> size start-only))
        (let ((head (first (remote-read-stretches host path (list (cons 0 (min size (max start-only 65536))))))))
          (unless (preview-needs-whole-file-p head (tuatara.text:octets-string octets))
            (values (if (> (length head) start-only) (subseq head 0 start-only) head) size)))))))

(defmethod rimu-source-call-with-entry ((source remote-rimu-source) directory octets function
                                        &key cancel start-only)
  "The file read from the server into a copy here readable by you alone, gone
when FUNCTION returns. Refused for a file of evidence, which is not read unasked,
and one larger than *REMOTE-PREVIEW-SIZE-LIMIT*. With START-ONLY, a file larger
than that many octets is read only as far as that unless it is a PDF, an image or an
Office document (PREVIEW-NEEDS-WHOLE-FILE-P), and FUNCTION is given its real size,
which it must not read past START-ONLY of. A source that shows only copies
kept here gives the one kept of the file (CALL-WITH-KEPT-REMOTE-COPY)."
  (multiple-value-bind (host path)
      (remote-name-parts (concatenate 'string directory (tuatara.text:octets-string octets)))
    (let ((*remote-cancel* cancel))
      (when (remote-rimu-source-kept-only source)
        (return-from rimu-source-call-with-entry (call-with-kept-remote-copy host path function)))
      (let ((evidence (or (remote-rimu-source-evidence source) (remote-evidence-words host path))))
        (when evidence
          (refuse "not previewed, as it is evidence~@[: ~a~]" (and (stringp evidence) evidence))))
      (let ((dir (new-private-directory (private-cache-directory "remote/")))
            (whole nil))
        (unwind-protect
             (multiple-value-bind (fd copy)
                 (tuatara.io:create-free-file dir (lambda (n) (declare (ignore n)) "preview"))
               (unwind-protect
                    (multiple-value-bind (head size) (remote-start-only-read host path octets start-only)
                      (if size
                          (tuatara.io:write-octets fd head :path copy)
                          (handler-case (remote-download host path fd :most *remote-preview-size-limit*)
                            (remote-too-large (condition)
                              (refuse "Too large to preview: ~a, the limit is ~a (*remote-preview-size-limit*). ~
                                       RET opens all of it"
                                      (octets-words (remote-too-large-size condition))
                                      (octets-words *remote-preview-size-limit*)))))
                      (setf whole size))
                 (sb-posix:close fd))
               (tuatara.io:call-with-file copy (if whole
                                                   (lambda (fd path size)
                                                     (declare (ignore size))
                                                     (funcall function fd path whole))
                                                   function)))
          (delete-private-directory dir))))))

(defmethod rimu-source-shown ((source remote-rimu-source) buffer)
  "The list opened safely from then on once a directory it listed was found to be evidence."
  (when (remote-rimu-source-evidence source)
    (setf (tuatara.io:safe-visit-p buffer) t)))

(defmethod rimu-source-top ((source remote-rimu-source))
  "The root of the machine."
  (remote-name (remote-rimu-source-host source) "/"))

(defmethod rimu-source-buffer-name ((source remote-rimu-source) directory)
  "HOST: and the directory's name."
  (multiple-value-bind (host path) (remote-name-parts directory)
    (format nil "~a:~a" host (if (string= path "") "" (rimu-buffer-name path)))))

(defmethod rimu-source-taken ((source remote-rimu-source) buffer)
  "The preview off to begin with: each file it shows has to come from the server."
  (setf (list-preview-p buffer) nil))

(defmethod rimu-source-commands ((source remote-rimu-source))
  "Copies, moves within the machine, renames and deletions; the home directory
there, the directory listed before, and the sizes column, read through SFTP."
  '(rimu-copy rimu-move rimu-rename list-delete-marked list-execute rimu-home rimu-last-directory
    rimu-toggle-sizes))

(defmethod rimu-source-home ((source remote-rimu-source))
  "The home directory on the machine, /ssh:HOST:, its path asked of the server as the list reads it."
  (remote-name (remote-rimu-source-host source) ""))

(defmethod rimu-source-refusal-words ((source remote-rimu-source) command)
  "COMMAND works on files here only."
  (format nil "~(~a~) works on files here, not on ~a" command (remote-rimu-source-host source)))

(defun remote-rimu-list (directory &optional safe)
  "The rimu list of DIRECTORY, a directory on another machine as
REMOTE-DIRECTORY-NAME writes it, there is, one opened safely with SAFE, else
one opened as usual; else a new one, for the caller to open safely. A
directory of evidence has one list, opened safely however it is asked for:
when it is evidence by its name (EVIDENCE-PATH-P), and once read when it is
found to be by the server's word (REMOTE-RIMU-LISTING)."
  (or (find-if (lambda (buffer)
                 (let ((source (rimu-source buffer)))
                   (and (remote-rimu-source-p source)
                        (not (rimu-found-p buffer))
                        (not (tuatara.buffer:buffer-local buffer 'rimu-preview-buffer))
                        (equal (rimu-list-directory buffer) directory)
                        (or (eq (and safe t) (and (tuatara.io:safe-visit-p buffer) t))
                            (remote-rimu-source-evidence source)
                            (evidence-path-p directory)))))
               tuatara.buffer:*buffers*)
      (let* ((source (make-remote-rimu-source (remote-name-parts directory)))
             (buffer (rimu-make-list directory :name (rimu-source-buffer-name source directory))))
        (setf (tuatara.buffer:buffer-local buffer 'rimu-rewound) source)
        (rimu-source-taken source buffer)
        (when (evidence-path-p directory)
          (setf (tuatara.io:safe-visit-p buffer) t))
        buffer)))

;;; Copied, moved and deleted

(defparameter *remote-tree-depth* 256
  "The most levels of directories within a directory on another machine looked
through before it is deleted, moved or copied; one deeper is refused.")

(defun remote-or-local-kind (name &key follow)
  "What NAME, here or on another machine, names: a kind as
TUATARA.IO:STAMP-KIND or REMOTE-KIND tells it, a link's own unless FOLLOW, then
that of where it leads; NIL when nothing is there. A second value is true when
the server does not say what is there: the kind is :OTHER then."
  (if (remote-name-p name)
      (multiple-value-bind (host path) (remote-name-parts name)
        (let ((attributes (remote-attributes host path :follow follow)))
          (when attributes
            (let ((kind (remote-kind attributes)))
              (values (or kind :other) (null kind))))))
      (tuatara.io:path-kind name :follow follow)))

(defun remote-name-from-root (name)
  "NAME, of a place on another machine (/ssh:HOST:PATH), with its path from the
root and no / at its end. For a path from the home directory there the server is
asked where that is, so this is for work in the background."
  (multiple-value-bind (host path) (remote-name-parts name)
    (remote-name host (tuatara.io:clean-path
                       (if (uiop:string-prefix-p "/" path)
                           path
                           (tuatara.io:path-join (remote-real-path host "") path))))))

(defun remote-or-local-entries (directory)
  "The entries of DIRECTORY, here or on another machine, . and .. left out, as
a list of (NAME KIND SIZE): KIND as REMOTE-OR-LOCAL-KIND says it, a link not
followed. Refused when the server lists more than *SFTP-MOST-LISTED*, or a
name no entry can have (TUATARA.IO:ENTRY-NAME-P), and, saying why, when a
directory here cannot be read."
  (if (remote-name-p directory)
      (multiple-value-bind (host path) (remote-name-parts directory)
        (multiple-value-bind (entries cut)
            (remote-listing host (if (string= path "") "." (tuatara.io:slash-ended path)))
          (when cut (refuse "~a holds more than ~:d entries" directory *sftp-most-listed*))
          (dolist (entry entries)
            (unless (tuatara.io:entry-name-p (car entry))
              (refuse "~a lists a name no entry can have: ~a" directory (escape-controls (car entry)))))
          (loop for (name . attributes) in entries
                collect (list name (or (remote-kind attributes) :other) (or (getf attributes :size) 0)))))
      (multiple-value-bind (entries reason) (tuatara.io:directory-entries directory)
        (when (and (null entries) reason)
          (refuse "~a cannot be read: ~a" (escape-controls directory) reason))
        (loop for (name nil size own) in entries
              collect (list name own size)))))

(defparameter *remote-copies-most* 256
  "The most files on other machines LOCAL-COPIES copies here at once, whatever
is asked: each copy's entry of the cache is held open until they have all
been used.")

(defun call-taking-copies (user function)
  "Call FUNCTION with a function that gives the native name here of a file
named here or on another machine: the name itself, or the whole copy of a
file there (REMOTE-WHOLE-COPY), its entry of the cache held for USER. The
copies taken are let go of again when FUNCTION fails or is stopped."
  (let ((taken '()) (done nil))
    (unwind-protect
         (multiple-value-prog1
             (funcall function (lambda (name)
                                 (tuatara.runtime:job-check-stop)
                                 (if (remote-name-p name)
                                     (multiple-value-bind (copy directory) (remote-whole-copy user name)
                                       (push directory taken)
                                       copy)
                                     (tuatara.io:native name))))
           (setf done t))
      (unless done
        (dolist (directory taken)
          (stop-using-cache-directory directory user))))))

(defun check-files-to-copy (names)
  "Refuse, saying which, when one of NAMES, files here or on other machines, is
not there or is no plain file, a link there being none; when more than
*REMOTE-COPIES-MOST* are on other machines; and when there is no room here
for copies of those (REMOTE-CHECK-ROOM)."
  (let ((there (remove-if-not #'remote-name-p names)))
    (when (> (length there) *remote-copies-most*)
      (refuse "~:d files on other machines are more than the ~:d read at once"
              (length there) *remote-copies-most*))
    (dolist (name names)
      (unless (remote-name-p name)
        (case (tuatara.io:path-kind name)
          (:regular)
          ((nil) (refuse "~a is not there" (escape-controls name)))
          (t (refuse "~a is not a file" (escape-controls name))))))
    (when there
      (let ((attributes (remote-attributes-each there)))
        (loop for name in there
              for own in attributes
              do (cond ((null own) (refuse "~a is not there" (escape-controls name)))
                       ((not (eq :regular (remote-kind own)))
                        (refuse "~a is not a plain file" (escape-controls name)))))
        (remote-check-room (private-cache-directory "remote/")
                           (loop for own in attributes sum (or (getf own :size) 0)))))))

(defun local-copies (user name take most directory)
  "The files NAME, here or on another machine (/ssh:HOST:/path), stands for,
as native names here, and how many more were left out, two values: NAME
itself, or the whole copy here of a file there (REMOTE-WHOLE-COPY), its entry
of the cache held for USER until USER lets it go (STOP-USING-CACHE); for a
directory, its files that TAKE, a function of an entry's name, takes, sorted
by name, at most MOST of them (NIL for no limit), each likewise, and of a
directory there never more than *REMOTE-COPIES-MOST*. Links, directories
within it and anything else not a plain file when it was listed are left
out; a name here may have been changed into a link since, so read it without
following links. Refused when nothing is at NAME, for what is neither a file
nor a directory, with DIRECTORY for what is not a directory, for a directory
that cannot be read, and for a directory there whose files would leave less
room here than TUATARA.IO:*SNAPSHOT-FREE-MARGIN* (REMOTE-CHECK-ROOM). What
was copied before a failure, or before the job was stopped, is let go of
again. NAME may be a list of names, each of a file: their names here are then
given in step with it, none left out, TAKE, MOST and DIRECTORY not used, and
refused as CHECK-FILES-TO-COPY says. Called in a job's work."
  (flet ((whole-name (name)
           (if (remote-name-p name) name (tuatara.io:native (tuatara.io:expand-path name)))))
    (if (listp name)
        (let ((names (mapcar #'whole-name name)))
          (check-files-to-copy names)
          (values (call-taking-copies user (lambda (here) (mapcar here names))) 0))
        (let ((name (whole-name name)))
          (call-taking-copies
           user
           (lambda (here)
             (case (remote-or-local-kind name)
               ((nil) (refuse "~a is not there" (escape-controls name)))
               (:regular (when directory
                           (refuse "~a is not a directory" (escape-controls name)))
                (values (list (funcall here name)) 0))
               (:directory
                (let* ((listed (sort (loop for entry in (remote-or-local-entries name)
                                           when (and (eq (second entry) :regular) (funcall take (first entry)))
                                             collect entry)
                                     #'string< :key #'first))
                       (most (if (remote-name-p name)
                                 (min (or most *remote-copies-most*) *remote-copies-most*)
                                 most))
                       (kept (if (and most (> (length listed) most)) (subseq listed 0 most) listed)))
                  (when (remote-name-p name)
                    (remote-check-room (private-cache-directory "remote/") (reduce #'+ kept :key #'third)))
                  (values (loop for (entry) in kept collect (funcall here (remote-join name entry)))
                          (- (length listed) (length kept)))))
               (t (refuse "~a is neither a file nor a directory" (escape-controls name))))))))))

(defun local-copies-later (name then &key (buffer (current-buffer)) (take (constantly t)) most directory)
  "Call THEN with the files NAME stands for here, a list of native names, and
how many more were left out, as the editor's next command, where it may ask
something; they are looked for in the background, as a job of BUFFER. For a
file here, NAME itself. For a file on another machine (/ssh:HOST:/path), a
copy here of the whole of it, read into the cache for you alone, as a visit
reads it (a copy kept from an earlier read used when the file there is as it
was, never for evidence); nothing writes or runs the copy, and
REMOTE-COPY-ORIGIN names the file it is the copy of. For a directory, here or
there, its plain files that TAKE, a function of an entry's name, takes,
sorted by name, at most MOST of them, each likewise, links and directories
within it left out (LOCAL-COPIES: of a directory there no more than
*REMOTE-COPIES-MOST*, and only where there is room for them all); with
DIRECTORY, NAME must be a directory. NAME may also be a list of names, each of
a file, here or there: THEN is given their names here in step with it, none
left out, and the reading is refused, saying why, when one is not there or is
no plain file, and when more than *REMOTE-COPIES-MOST* are on other machines.
The copies are held in the cache until
THEN returns, or, when THEN returns a job that reads them (START-JOB-THREAD,
WORK-LATER), until that job has ended and been taken in (WHEN-JOB-TAKEN-IN),
but not a job that one starts in turn. After that the cache keeps them as it
keeps what is no longer in use, a buffer visiting one holding it on. When
the copies cannot be had, the echo area says why and THEN is not called. A
name here may begin with ~. Returns the job reading them, having waited for
it at most *SAVE-WAIT* (TAKE-IN-SOON), so that a quick read is taken in at
once. Complexity: O(1) on the editor's thread, which waits at most
*SAVE-WAIT*."
  (let* ((holder (list :copies name))
         (words (if (listp name) (format nil "~:d file~:p" (length name)) (escape-controls name)))
         (given nil)
         (job (work-later buffer (format nil "reading ~a" words)
                          (lambda () (multiple-value-list (local-copies holder name take most directory)))
                          (lambda (result)
                            (setf given t)
                            (defer-action (lambda ()
                                            (let ((reader nil))
                                              (unwind-protect
                                                   (setf reader (funcall then (first result) (second result)))
                                                (if (tuatara.runtime:job-p reader)
                                                    (tuatara.runtime:when-job-taken-in
                                                     reader (lambda () (stop-using-cache holder)))
                                                    (stop-using-cache holder)))))))
                          :finally (lambda () (unless given (stop-using-cache holder))))))
    (take-in-soon job *save-wait* (format nil "Reading ~a" words))
    job))

(defun remote-copy-down (from to &key most)
  "Copy the file FROM, on another machine, to TO, a new name here, readable
by you alone: read into a new file beside TO, given TO's name once whole,
never over a file there; taken away when the copy fails or is stopped, or the
file system here has no room for it (REMOTE-DOWNLOAD's ROOM). With MOST, a
file the server says holds more octets as it is opened is refused before any
is read, and no more is read than it said (REMOTE-DOWNLOAD)."
  (multiple-value-bind (host path) (remote-name-parts from)
    (multiple-value-bind (fd temporary)
        (tuatara.io:create-free-file (tuatara.io:parent-path to)
                                     (lambda (n) (tuatara.io:part-name (tuatara.io:native-file-name to) n)))
      (let ((done nil))
        (unwind-protect
             (progn (unwind-protect (remote-download host path fd :room temporary :most most) (sb-posix:close fd))
                    (tuatara.io:rename-path temporary to)
                    (setf done t))
          (unless done
            (ignoring-errors-reported ("taking away ~a" temporary) (tuatara.io:remove-file temporary))))))))

(defun remote-upload-from (from to expected &key permissions)
  "Send the file FROM, here, as TO on another machine (REMOTE-UPLOAD), with
PERMISSIONS, a mode, or :KEEP for FROM's own. EXPECTED is given the
attributes of what is at TO, NIL for nothing, and gives the reason to refuse,
or NIL to go on."
  (multiple-value-bind (host path) (remote-name-parts to)
    (let ((fd (tuatara.io:open-for-reading from nil :accept '(:regular))))
      (unwind-protect
           (let ((stamp (tuatara.io:fd-stamp fd from)))
             (apply #'remote-upload host path fd (tuatara.io:stamp-size stamp) :expected expected
                    (and permissions
                         (list :permissions
                               (logand (if (eq permissions :keep) (tuatara.io:stamp-mode stamp) permissions) #o777)))))
        (sb-posix:close fd)))))

(defun remote-copy-up (from to &optional (permissions :keep))
  "Copy the file FROM, here, to TO, a new name on another machine, with
FROM's permissions or PERMISSIONS, a mode, never over a file there
\(REMOTE-UPLOAD)."
  (remote-upload-from from to (lambda (attributes) (and attributes "a file of that name is there"))
                      :permissions permissions))

(defun remote-send-file (from to)
  "Write the file FROM, here, as TO on another machine, over a file of that
name there, never over a directory or anything else (REMOTE-UPLOAD): what an
export made from a file there is sent back beside it as."
  (remote-upload-from from to (lambda (attributes)
                                (and attributes (not (eq (remote-kind attributes) :regular))
                                     "something that is no file is there"))))

(defun read-remote-copied-out-file (name most-octets read)
  "What READ, a function of a native name, gives for a private copy here of
the file NAME names on another machine, /ssh:HOST:/path, taken away after:
for READ-COPIED-OUT-FILE. NIL, with the words saying why, as that function
gives them, when it is not there, is a symbolic link (never followed), no
regular file, or holds more than MOST-OCTETS octets, which is then not
brought here. For work in the background. Complexity: O(the file's size)."
  (multiple-value-bind (host path) (remote-name-parts name)
    (let ((attributes (remote-attributes host path :follow nil))
          (shown (escape-controls (tuatara.io:native-file-name path))))
      (case (and attributes (remote-kind attributes))
        ((nil) (values nil (format nil "~a is not there" shown)))
        (:symlink (values nil (format nil "~a is a symbolic link: not read" shown)))
        (:regular (if (> (or (getf attributes :size) 0) most-octets)
                      (values nil (format nil "~a holds more than ~a: not read" shown
                                          (tuatara.text:octets-words most-octets)))
                      (let ((directory (new-private-directory (private-cache-directory "remote/"))))
                        (unwind-protect
                             (let ((copy (tuatara.io:path-join directory (tuatara.io:native-file-name path))))
                               (remote-copy-down name copy :most most-octets)
                               (funcall read copy))
                          (delete-private-directory directory)))))
        (t (values nil (format nil "~a is not a regular file: not read" shown)))))))

(defun remote-copy-file (from to)
  "Copy the file FROM to TO, a new name, either or both on another machine;
between two on other machines through a private copy here, deleted after, the
permissions those of FROM."
  (cond ((not (and (remote-name-p from) (remote-name-p to)))
         (if (remote-name-p from) (remote-copy-down from to) (remote-copy-up from to)))
        (t (let ((directory (new-private-directory (private-cache-directory "remote/"))))
             (unwind-protect
                  (let ((copy (tuatara.io:path-join directory "copy")))
                    (remote-copy-down from copy)
                    (remote-copy-up copy to
                                    (or (getf (multiple-value-call #'remote-attributes (remote-name-parts from))
                                              :permissions)
                                        :keep)))
               (delete-private-directory directory))))))

(defun remote-copy-tree (from to skip &optional (kind (remote-or-local-kind from)) (depth 0))
  "Copy FROM, a file or a directory with all in it, to the new name TO, either
or both on another machine; a link, and what is neither file nor directory,
left out, SKIP called with its name and words saying why. KIND, what FROM is
\(REMOTE-OR-LOCAL-KIND, asked when not given) is known from the listing of the
directory holding it. A directory more than
*REMOTE-TREE-DEPTH* levels down is refused."
  (tuatara.runtime:job-check-stop)
  (when (> depth *remote-tree-depth*)
    (refuse "~a is more than ~d directories deep to be copied" from *remote-tree-depth*))
  (case kind
    ((nil) (refuse "it is not there"))
    (:directory
     (if (remote-name-p to)
         (multiple-value-bind (host path) (remote-name-parts to) (remote-change host :mkdir path))
         (tuatara.io:make-directory to))
     (loop for (name entry-kind) in (remote-or-local-entries from)
           do (if (and (remote-name-p from) (not (remote-clean-name-p name)))
                  (funcall skip (escape-controls (remote-join from name)) "a name that would not show as it is")
                  (remote-copy-tree (remote-join from name) (remote-join to name) skip entry-kind (1+ depth)))))
    (:regular (remote-copy-file from to))
    (t (funcall skip from (if (eq kind :symlink) "a link" "neither a file nor a directory")))))

(defun remote-check-writing (name operation &key tree)
  "Signal TUATARA.IO:WRITING-REFUSED for OPERATION on NAME, on another
machine, when it is evidence (REMOTE-EVIDENCE), told by its name and where it
really is there (REMOTE-PLACE-NAMES, refused when that is needed and cannot
be found). With TREE, NAME being a directory, it is also signalled when any
directory within it is evidence, links in it not followed, as
TUATARA.IO:CHECK-TREE-WRITING does here. A directory holding evidence is not
deleted, moved or renamed as a whole, nor one whose directories cannot all be
looked through (a listing cut short, more than *REMOTE-TREE-DEPTH* levels).
Looks within only while *EVIDENCE-DIRECTORIES* names some directory."
  (when (kept-places-now)
    (multiple-value-bind (host path) (remote-name-parts name)
      (labels ((check (names)
                 (let ((mark (remote-evidence host names)))
                   (when mark
                     (error 'tuatara.io:writing-refused :operation operation :path name
                            :reason (place-mark-words mark)))))
               (directories (path)
                 ;; the names of the directories within, the rest of the listing let go of
                 (multiple-value-bind (entries cut) (remote-listing host path)
                   (when cut
                     (refuse "~a holds too many entries to be looked through for evidence" (remote-name host path)))
                   (loop for (entry-name . attributes) in entries
                         when (and (eq :directory (remote-kind attributes)) (tuatara.io:entry-name-p entry-name))
                         collect entry-name)))
               (walk (path real depth)
                 (tuatara.runtime:job-check-stop)
                 (when (> depth *remote-tree-depth*)
                   (refuse "~a is more than ~d directories deep to be looked through for evidence" name
                           *remote-tree-depth*))
                 (check (list path real))
                 (dolist (directory (directories path))
                   (walk (concatenate 'string path directory "/") (and real (concatenate 'string real directory "/"))
                         (1+ depth)))))
        (let* ((names (remote-place-names host path))
               (real (second names)))
          (check names)
          (when (and tree (eq :directory (remote-or-local-kind name)))
            (walk (tuatara.io:slash-ended path) (and real (tuatara.io:slash-ended real)) 0)))))))

(defun remote-into-itself-p (from to)
  "True when FROM and TO, places on other machines, are on one machine
\(SSH-MACHINE) and TO is FROM or within it, by their names or where they
really are there."
  (multiple-value-bind (from-host from-path) (remote-name-parts from)
    (multiple-value-bind (to-host to-path) (remote-name-parts to)
      (and (or (string= from-host to-host) (string= (ssh-machine from-host) (ssh-machine to-host)))
           (flet ((into-p (from to)
                    (and from to
                         (let ((from (string-right-trim "/" from)) (to (string-right-trim "/" to)))
                           (or (string= from to) (tuatara.io:path-within-p to from))))))
             (or (into-p from-path to-path)
                 (into-p (remote-place-real-path from-host from-path) (remote-place-real-path to-host to-path))))))))

(defun remote-same-account-p (from-host to-host)
  "True when FROM-HOST and TO-HOST, as ssh takes them, reach one account on one
machine: the same name, or one machine (SSH-MACHINE) and the same user there,
as ssh's configuration gives it (SSH-HOST-SETTINGS)."
  (flet ((user (host) (cdr (assoc "user" (ssh-host-settings host) :test #'string=))))
    (or (string= from-host to-host)
        (and (string= (ssh-machine from-host) (ssh-machine to-host))
             (let ((user (user from-host)))
               (and user (equal user (user to-host))))))))

(defun remote-delete-tree (name &optional (kind (remote-or-local-kind name) given) (depth 0))
  "Delete NAME, on another machine, for good: a file or a link, or a directory
with all in it. KIND, what NAME is (REMOTE-OR-LOCAL-KIND), is asked when not given.
A directory given as one, as by the listing of the directory holding it, is
looked at again just before it is gone into, and one that is a link by then
is deleted as a link, what it leads to left as it is. A directory more than
*REMOTE-TREE-DEPTH* levels down is refused."
  (tuatara.runtime:job-check-stop)
  (when (> depth *remote-tree-depth*)
    (refuse "~a is more than ~d directories deep to be deleted" name *remote-tree-depth*))
  (multiple-value-bind (host path) (remote-name-parts name)
    (case kind
      ((nil) (refuse "it is not there"))
      (:directory
       (let ((now (if given (remote-or-local-kind name) kind)))
         (if (eq now :directory)
             (progn (loop for (entry entry-kind) in (remote-or-local-entries name)
                          do (remote-delete-tree (remote-join name entry) entry-kind (1+ depth)))
                    (remote-change host :rmdir path))
             (remote-delete-tree name now depth))))
      (t (remote-change host :remove path)))))

(defun remote-rimu-work (verb from to skip)
  "Do VERB, one of rimu's (*RIMU-VERBS*), to FROM, and TO, either on another
machine: :COPY (REMOTE-COPY-TREE, SKIP told of what is left out); :MOVE
within one account on one machine (REMOTE-SAME-ACCOUNT-P), a rename there,
never over a name there; :TRASH and :DELETE, deleting for good, as a server
keeps no trash; the others refused. Stopped between requests when the job is
asked to stop, saying what that left: for a copy, its file under way taken
away; for a deletion, what it removed before it stopped, which stays removed.
Nothing is begun that would write in evidence there, delete or move a
directory holding it (REMOTE-CHECK-WRITING), or copy or move a directory into
itself, under any name of its machine."
  (handler-case
      (case verb
        (:copy (when (remote-name-p to)
                 (remote-check-writing to "copy")
                 (when (and (remote-name-p from) (remote-into-itself-p from to))
                   (refuse "it would be copied into itself")))
               (remote-copy-tree from to skip))
        (:move (unless (and (remote-name-p from) (remote-name-p to)
                            (remote-same-account-p (remote-name-parts from) (remote-name-parts to)))
                 (refuse "a move is done within one account on one machine: copy it, then delete it"))
               (remote-check-writing from "move" :tree t)
               (remote-check-writing to "move")
               (when (remote-into-itself-p from to)
                 (refuse "it would be moved into itself"))
               (multiple-value-bind (host path) (remote-name-parts from)
                 (remote-change host :rename path (nth-value 1 (remote-name-parts to)))))
        ((:trash :delete)
         (remote-check-writing from "delete" :tree t)
         (remote-delete-tree from))
        (t (refuse "rimu does not ~a files on another machine" (rimu-verb-words verb :verb))))
    (tuatara.runtime:job-stopped ()
      (refuse "~a" (case verb
                     (:copy "stopped; the file under way taken away")
                     ((:trash :delete) "stopped; what was deleted before stays deleted")
                     (t "stopped"))))))

;;; Sizes

(defun remote-tree-size (host directory &key wanted before-each)
  "The octets the files in DIRECTORY on HOST, a path ending in /, and under it
take, hidden ones too, read a directory at a time through the connection to
HOST (REMOTE-LISTING), nothing run there. Links are not followed. SFTP tells
of no file's identity nor drive, so a file with several names is counted once
for each, and a drive mounted below is counted in. A directory that cannot be
read, or lies more than *REMOTE-TREE-DEPTH* levels down, adds nothing; one of
more than *SFTP-MOST-LISTED* entries adds those listed; so does a name no
entry can have. The second value is true when none of that happened: every
directory below was read whole, and the sum leaves nothing out. WANTED, a
function of no arguments, says whether the sum is still wanted: NIL is given
when it says no, asked before each directory and while the connection is waited
for. Any thread may call it, so it only looks (*REMOTE-CANCEL*). BEFORE-EACH, a
function of no arguments, is called before each directory on the thread that
called this. A connection lost or not answering in time is signalled
\(TUATARA.IO:FILE-SYSTEM-ERROR)."
  (let ((total 0) (whole t) (pending (list (cons directory 0)))
        (*remote-cancel* (if wanted (lambda () (not (funcall wanted))) *remote-cancel*)))
    (loop while pending
          do (destructuring-bind (path . depth) (pop pending)
               (when before-each (funcall before-each))
               (when (and wanted (not (funcall wanted)))
                 (return-from remote-tree-size nil))
               (multiple-value-bind (entries cut)
                   (handler-case (remote-listing host path)
                     (sftp-refusal () (values '() t))
                     (tuatara.runtime:job-stopped (condition)
                       (if (and wanted (not (funcall wanted)))
                           (return-from remote-tree-size nil)
                           (error condition))))
                 ;; a directory refused or listed in part leaves the sum short
                 (when cut (setf whole nil))
                 (dolist (entry entries)
                   (destructuring-bind (name . attributes) entry
                     (if (tuatara.io:entry-name-p name)
                         (case (remote-kind attributes)
                           (:regular (incf total (or (getf attributes :size) 0)))
                           (:directory (if (< depth *remote-tree-depth*)
                                           (push (cons (concatenate 'string path name "/") (1+ depth)) pending)
                                           (setf whole nil))))
                         (setf whole nil)))))))
    (values total whole)))
