;;;; lisp/remote/files.lisp --- Files on another machine visited, saved and read again: /ssh:HOST:/path.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file on another machine is named /ssh:HOST:/path, HOST as ssh takes it.
;;;; Visiting one reads it in the background through SFTP (sftp.lisp) into a
;;;; copy of its own here, in a private directory of the cache, readable by you
;;;; alone; the buffer visits that copy, so that a large file is read in pieces
;;;; as a large file here is, and is named and placed after the file there.
;;;; Saving writes the copy, then sends it to a new file beside the one there,
;;;; given its owner, group and permissions, renamed over it once the file there
;;;; is found as it was read; a file with other names (hard links), or whose
;;;; owner a new file cannot be given, is written over in place instead. Nothing
;;;; runs on such a copy that would read what is around it here: no language
;;;; server, git or build; the settings a file names for
;;;; itself, and the shared program parsing trusted text, only for the servers
;;;; on the trusted list (M-x server-manager). A file of evidence
;;;; (*EVIDENCE-DIRECTORIES* naming /ssh:HOST:/directory/, HOST any name ssh
;;;; takes for that machine, the directory as written or where it really is
;;;; there) opens safely and is never written.
;;;;
;;;; A file larger than a file read whole into memory is shown as soon as
;;;; its first part has arrived, and the rest goes on arriving in the
;;;; background, into a copy of the file's whole size (ARRIVAL): first the
;;;; piece a window wants, then the start and the end, then on from the
;;;; start. A part not here yet shows as being on its way, and fills in when
;;;; it has come. While any of the file is missing its buffer is read-only and
;;;; not saved, its lines are not counted, and nothing reads the whole of it.
;;;;
;;;; The copy is an entry of the cache (cache.lisp), kept after its buffer is
;;;; closed until it has been unused for *CACHE-KEEP*. Visiting the file again
;;;; uses the copy when the file there still has the size and time it had as
;;;; it was read, the copy is as it was left, and its SHA-256 sum is the one
;;;; sha256sum gives there, or, when the server gives none, samples of it
;;;; agree; a read cut off keeps what came, and the next goes on from there,
;;;; the file there unchanged.

(in-package #:tuatara.defaults)

(defconstant +remote-hash-most+ (* 1024 1024)
  "The largest file on another machine whose contents are compared by their
SHA-256 sum before a save writes over it, besides its size and time.")

;;; Names

(defun remote-name-p (name)
  "True when NAME, a path as typed, names a file on another machine: /ssh:HOST:PATH."
  (and (stringp name) (uiop:string-prefix-p "/ssh:" name) (position #\: name :start 5) t))

(defun remote-prefix-length (name)
  "How long the /ssh:HOST: before NAME's path is, when NAME names a file on another machine; else NIL."
  (and (remote-name-p name) (1+ (position #\: name :start 5))))

(defun remote-path-normal (path)
  "PATH, a path on another machine, its . and .. parts and doubled slashes
worked out by its words alone; ~ or ~/ first taken away, a path from the
home directory there; \"\" for that home directory. A / at the end is kept."
  (let* ((path (cond ((string= path "~") "")
                     ((uiop:string-prefix-p "~/" path) (subseq path 2))
                     (t path)))
         (clean (tuatara.io:clean-path path :relative (not (uiop:string-prefix-p "/" path)))))
    (if (and (uiop:string-suffix-p path "/") (not (member clean '("" "/") :test #'string=)))
        (concatenate 'string clean "/")
        clean)))

(defun remote-name-host (name)
  "The machine NAME, /ssh:HOST:PATH, names, HOST as it is written there,
not looked at further."
  (subseq name 5 (1- (remote-prefix-length name))))

(defun remote-name-parts (name)
  "The machine and the path NAME names, /ssh:HOST:PATH, two values: HOST as
ssh takes it, PATH as REMOTE-PATH-NORMAL makes it. Refused, saying why, for
a host ssh could take for something else (HOST-REFUSAL)."
  (let ((host (remote-name-host name)))
    (when (host-refusal host) (refuse "~a" (host-refusal host)))
    (values host (remote-path-normal (subseq name (remote-prefix-length name))))))

(defun place-from (path directory)
  "The place PATH, a path typed, names for one standing in DIRECTORY, a native
name or one on another machine (/ssh:HOST:PATH), or NIL for the
DEFAULT-DIRECTORY. A PATH naming its own machine is itself. Any other is on
the machine of DIRECTORY: from the root there when it begins with /, from the
home directory there when it is ~ or begins with ~/, else from DIRECTORY; a
name /ssh:HOST:PATH there, an absolute pathname here (TUATARA.IO:EXPAND-PATH).
Nothing is asked of the other machine."
  (cond ((remote-name-p path) path)
        ((remote-name-p directory)
         (remote-name (remote-name-host directory)
                      (if (or (uiop:string-prefix-p "/" path) (string= path "~") (uiop:string-prefix-p "~/" path))
                          path
                          (concatenate 'string (subseq directory (remote-prefix-length directory)) path))))
        (t (tuatara.io:expand-path path :directory directory))))

(defun remote-path-directory-and-name (path)
  "PATH, a path on another machine as REMOTE-PATH-NORMAL gives it, parted at
its last /, two values: the directory, ending in /, or \"\" for the home
directory there when PATH has no /; and the name after it."
  (multiple-value-bind (directory name) (tuatara.io:path-directory-and-name path)
    (values (if (and (string= directory "./") (not (uiop:string-prefix-p "./" path))) "" directory) name)))

(defun remote-parent-directory-name (host path)
  "The name of the directory holding PATH on HOST, ending in /."
  (remote-name host (remote-path-directory-and-name path)))

(defun remote-stamp (attributes)
  "ATTRIBUTES of a file on another machine (SFTP-TAKE-ATTRIBUTES) as a
TUATARA.IO:STAMP, as a file here is described."
  (tuatara.io:make-stamp 0 0 (or (getf attributes :size) 0) (* (or (getf attributes :mtime) 0) 1000000000) 1
                         (or (getf attributes :permissions) 0) (or (getf attributes :uid) 0)
                         (or (getf attributes :gid) 0)))

(define-cache-kind "remote" "remote/" "Copies of files on other machines"
  :open (lambda (directory key facts)
          (declare (ignore directory facts))
          (visit-path key)))

(defparameter *remote-candidates-seconds* 5
  "The seconds the candidates of a directory on another machine, read for a
question for a file, are kept to be offered again (REMOTE-CANDIDATES).")

(sb-ext:defglobal **remote-candidates-kept** (make-hash-table :test 'equal :synchronized t)
  "The candidates of the directories on other machines read last, by the
directory's name, each (WHEN . CANDIDATES), WHEN the internal real time they
were read.")

(defun remote-candidates (directory &optional cancel)
  "Completion candidates of the entries of DIRECTORY, a name /ssh:HOST:PATH
ending in /, as DIRECTORY-CANDIDATES gives those of a directory here:
directories first, each with what is known of it; read from the server on
the thread asking, those read for it within *REMOTE-CANDIDATES-SECONDS* given
again instead, older ones let go of as new ones are kept. A name that would
not show as it is (REMOTE-CLEAN-NAME-P), or is no name of one entry, as one
holding a / (TUATARA.IO:ENTRY-NAME-P), is left out. CANCEL, a cons whose car
turns true once they are no longer wanted, stops the reading then, waiting
for the connection too (*REMOTE-CANCEL*), and none are given."
  (let ((*remote-cancel* cancel)
        (kept (gethash directory **remote-candidates-kept**)) (now (get-internal-real-time)))
    (if (and kept (< (- now (car kept)) (* *remote-candidates-seconds* internal-time-units-per-second)))
        (cdr kept)
        (let* ((candidates (handler-case (read-remote-candidates directory)
                             (tuatara.runtime:job-stopped () (return-from remote-candidates '()))))
               (read (get-internal-real-time))
               (oldest (- read (* *remote-candidates-seconds* internal-time-units-per-second))))
          (sb-ext:with-locked-hash-table (**remote-candidates-kept**)
            (maphash (lambda (key value) (when (<= (car value) oldest) (remhash key **remote-candidates-kept**)))
                     **remote-candidates-kept**)
            (setf (gethash directory **remote-candidates-kept**) (cons read candidates)))
          candidates))))

(defun read-remote-candidates (directory)
  "The candidates of REMOTE-CANDIDATES, read from the server, which is never
asked to put a question to you for them (*SSH-MAY-ASK*)."
  (multiple-value-bind (host path) (remote-name-parts directory)
    (let ((now (get-universal-time)) (directories '()) (files '()))
      (dolist (entry (sort (let ((*ssh-may-ask* nil)) (remote-listing host (if (string= path "") "." path)))
                           #'tuatara.text:natural-string-lessp
                           :key #'car))
        (destructuring-bind (name . attributes) entry
          (when (and (remote-clean-name-p name) (tuatara.io:entry-name-p name))
            (let ((fields (stamp-fields (remote-stamp attributes) now)))
              (if (eq (remote-kind attributes) :directory)
                  (push (make-candidate (concatenate 'string name "/") :annotation fields) directories)
                  (push (make-candidate name :annotation fields) files))))))
      (nconc (nreverse directories) (nreverse files)))))

;;; The buffer of a file on another machine

(define-record (remote-file (:constructor make-remote-file (host path)) (:copier nil))
  "What a buffer visiting a copy of a file on another machine knows of it. HOST
is the machine, as ssh takes it, and PATH is the file's path there, from the
root. ATTRIBUTES are those the file had as last read or written there (NIL when
it was not there). SUM is its SHA-256 sum then, when it was small enough
\(+REMOTE-HASH-MOST+). SENT is the content number of the text last there, NIL for
none. EVIDENCE is why it is evidence, or NIL. TRUSTED is true when HOST is a
trusted server. PARTLY is true while a save that failed half-way left the file
there partly written. ARRIVAL is how the file stands as it comes: an ARRIVAL
while part of it has not arrived, NIL once all of it is here. DIRECTORY is the
entry of the cache holding the copy (MAKE-CACHE-ENTRY), or NIL."
  (host "" :type string :read-only t :documentation "The machine holding FILE, as ssh takes it.")
  (path "" :type string :read-only t :documentation "Where FILE is on its machine, from the root.")
  (attributes nil :documentation "FILE's attributes as last read or written, or NIL.")
  (sum nil :documentation "FILE's SHA-256 sum as last read or written, or NIL.")
  (sent nil :documentation "The content number of the text last on FILE's machine, or NIL.")
  (evidence nil :documentation "Why FILE is evidence, in words, or NIL.")
  (trusted nil :documentation "True when FILE's machine is a trusted server.")
  (partly nil :documentation "True while a failed save left FILE partly written there.")
  (arrival nil :documentation "How FILE stands as it arrives, or NIL once all of it is here.")
  (directory nil :documentation "The entry of the cache holding FILE's copy, a directory, or NIL."))

(setf (documentation 'make-remote-file 'function) "A REMOTE-FILE for PATH on HOST.")

(defun buffer-remote (buffer)
  "The REMOTE-FILE BUFFER visits a copy of, or NIL."
  (tuatara.buffer:buffer-local buffer :remote-file))

(defun buffer-remote-name (buffer)
  "The name, /ssh:HOST:/path, of the file on another machine BUFFER visits a copy of, or NIL."
  (let ((remote (buffer-remote buffer)))
    (and remote (remote-name (remote-file-host remote) (remote-file-path remote)))))

(defun remote-file-there (buffer)
  "How the file on another machine BUFFER visits a copy of was as last read or written
there, a list of its size and its time by the clock there, -1 and -1 when it was not
there; NIL when the server does not give both, and for a file here."
  (let* ((remote (buffer-remote buffer)) (attributes (and remote (remote-file-attributes remote))))
    (cond (attributes (let ((size (getf attributes :size)) (time (getf attributes :mtime)))
                        ;; 0 is what a server that keeps no times gives
                        (and size time (plusp time) (list size time))))
          (remote (list -1 -1)))))

(defun remote-file-time (buffer)
  "When the file on another machine BUFFER visits a copy of last changed, as last read or
written there, a universal time; NIL when it was not there or for a file here."
  (let* ((remote (buffer-remote buffer)) (mtime (and remote (getf (remote-file-attributes remote) :mtime))))
    (and mtime (mtime-universal-time (* mtime 1000000000)))))

(defun buffer-visited-name (buffer)
  "The name of the file BUFFER visits as you would give it: /ssh:HOST:/path for
a copy of a file on another machine (BUFFER-REMOTE-NAME), else its native name;
NIL for a buffer with no file."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (and file (or (buffer-remote-name buffer) (tuatara.io:native file)))))

(defun remote-buffer (host path &key except)
  "The live buffer but EXCEPT visiting a copy of PATH on HOST, or of a file being read from there, or NIL."
  (find-if (lambda (buffer)
             (let ((remote (or (buffer-remote buffer) (tuatara.buffer:buffer-local buffer :remote-reading))))
               (and remote (not (eq buffer except))
                    (string= (remote-file-host remote) host) (string= (remote-file-path remote) path))))
           tuatara.buffer:*buffers*))

(defun remote-beside-real-path (host path)
  "PATH, a path on HOST, with the directory holding it made real there (links
followed) and its own name after that, from the root; refused when that
directory is not there."
  (multiple-value-bind (directory name) (tuatara.io:path-directory-and-name path)
    (format nil "~a/~a" (string-right-trim "/" (remote-real-path host directory)) name)))

(defun remote-place-real-path (host path)
  "Where the place PATH, a path on HOST, really is: the directory it is in where
that really is there, with PATH's own name after it, not followed when it
is a link; NIL when that directory is not there. Any other failure is
signalled."
  (let ((path (if (string= path "/") path (string-right-trim "/" path))))
    (handler-case
        (if (member path '("" "/") :test #'string=)
            (remote-real-path host path)
            (remote-beside-real-path host path))
      (sftp-refusal (condition)
        (if (remote-missing-p condition) nil (error condition))))))

(defun remote-machine-entries (host)
  "The entries of *EVIDENCE-DIRECTORIES*, each a KEPT-ENTRY, naming directories on the
machine HOST reaches (/ssh:OTHER:/directory/, OTHER any name ssh takes for it,
SSH-MACHINE)."
  (let ((kept (kept-places-now)) (machine nil))
    (remove-if-not (lambda (entry)
                     (and (eq :remote (kept-entry-kind entry))
                          ;; any name written there, refused or not, is compared
                          (let ((other (remote-name-host (kept-entry-name entry))))
                            (or (string-equal other host)
                                (string= (ssh-machine other) (or machine (setf machine (ssh-machine host))))))))
                   (and kept (kept-places-entries kept)))))

(defun marks-anywhere-p ()
  "True when an entry of *EVIDENCE-DIRECTORIES* may mark a directory anywhere, on any
machine: a pattern without a front."
  (let ((kept (kept-places-now)))
    (and kept (some (lambda (entry) (and (eq :pattern (kept-entry-kind entry)) (null (kept-entry-parts entry))))
                    (kept-places-entries kept)))))

(defun remote-place-names (host path)
  "PATH, a place on HOST, and where it really is there
\(REMOTE-PLACE-REAL-PATH), the names it is told by as evidence. When where it
really is cannot be found, PATH alone; but refused, saying why, when an
entry of *EVIDENCE-DIRECTORIES* names a directory on that machine, as it could not
then be told whether the place is evidence."
  (handler-case (list path (remote-place-real-path host path))
    (tuatara.io:file-system-error (condition)
      (when (remote-machine-entries host)
        (refuse "it could not be told whether ~a is evidence: ~a" (remote-name host path)
                (tuatara.runtime:failure-words condition :said t)))
      (list path))))

(defun remote-evidence-entries (host)
  "The entries of *EVIDENCE-DIRECTORIES* naming directories on the machine HOST reaches
\(REMOTE-MACHINE-ENTRIES), each (PATH . ENTRY) with its path named under HOST, as
written and with the fixed directories at its front where those really are there
\(REMOTE-KEPT-REAL-PATH)."
  (loop for entry in (remote-machine-entries host)
        append (let* ((written (kept-entry-name entry))
                      (glob (subseq written (remote-prefix-length written)))
                      (end (glob-fixed-end glob))
                      (real (and (plusp end) (remote-kept-real-path host (subseq glob 0 end)))))
                 (flet ((named (glob) (cons (nfc-name (remote-name host glob)) entry)))
                   (list* (named glob)
                          (and real
                               (list (named (concatenate 'string (string-right-trim "/" real)
                                                         (subseq glob end))))))))))

(defun remote-evidence (host names)
  "The PLACE-MARK that keeps a place on HOST as evidence by *EVIDENCE-DIRECTORIES*, or
NIL when none does. NAMES are the place's paths there from the root, as written
and where it really is: each is told by its words (REMOTE-NAME-MARK), against the
entries naming directories on the machine HOST reaches under any name of it too,
as written and where they really are there (REMOTE-EVIDENCE-ENTRIES). May ask
the server and run ssh -G: for work in the background."
  (when (kept-places-now)
    (let ((also (remote-evidence-entries host)))
      (some (lambda (name) (remote-name-mark (remote-name host name) also))
            (remove-duplicates (remove nil names) :test #'string=)))))

(defun remote-evidence-words (host path &rest reals)
  "Why PATH on HOST is evidence, in words (PLACE-MARK-WORDS), or NIL: told by
PATH as written, by where it really is there (REMOTE-PLACE-REAL-PATH), and
by REALS, other paths there that lead to it (REMOTE-EVIDENCE). When an
entry names a directory on that machine and where the place, or that directory,
really is cannot be found, words saying it could not be told, so that it is
kept as evidence is. Asks the server only while *EVIDENCE-DIRECTORIES* names
some directory; for work in the background."
  (when (kept-places-now)
    (handler-case
        (let ((mark (remote-evidence host (append (remote-place-names host path) reals))))
          (and mark (place-mark-words mark)))
      ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
        (if (remote-machine-entries host)
            (format nil "it could not be told whether ~a is evidence (~a), so nothing is written there"
                    (remote-name host path) condition)
            (let ((mark (remote-evidence host (list path))))
              (and mark (place-mark-words mark))))))))

(defun remote-directory-evidence-words (host directory)
  "Why DIRECTORY on HOST, ending in / or \"\" for the home directory there, is
evidence, in words, or NIL (REMOTE-EVIDENCE-WORDS): told by its name as
written and by where it really is there, a link to a directory followed to
it. Asks the server: for work in the background."
  (let* ((there (if (string= directory "") "." directory))
         (real (handler-case (remote-real-path host there)
                 (sftp-refusal (condition) (if (remote-missing-p condition) nil (error condition))))))
    (if real
        (remote-evidence-words host there real)
        (remote-evidence-words host there))))

(defun remote-any-evidence-p (names)
  "True when one of NAMES, files here or on other machines, is on another
machine in a directory that is evidence (REMOTE-DIRECTORY-EVIDENCE-WORDS),
each directory asked of once, and when that could not be told. Asks no server
while *EVIDENCE-DIRECTORIES* names no directory; for work in the background."
  (and (kept-places-now)
       (let ((seen (make-hash-table :test 'equal)))
         (loop for name in names
                 thereis (and (remote-name-p name)
                              (multiple-value-bind (host path) (remote-name-parts name)
                                (let ((directory (remote-path-directory-and-name path)))
                                  (and (not (shiftf (gethash (cons host directory) seen) t))
                                       (handler-case (remote-directory-evidence-words host directory)
                                         (tuatara.io:file-system-error () t))))))))))

(defun remote-directory-writable-p (host path)
  "True when PATH on HOST, ending in / or \"\" for the home directory there,
is a directory, links followed, whose permissions let you make a file in it:
one of the account's own (owned as its home directory there is) that its
owner may write in, or one others may; and that is not evidence
\(REMOTE-DIRECTORY-EVIDENCE-WORDS). A directory whose group may write in it
counts as one you may. Asks the server: for work in the background."
  (let ((attributes (remote-attributes host (if (string= path "") "." path))))
    (and attributes (eq (remote-kind attributes) :directory)
         (let ((permissions (or (getf attributes :permissions) 0)) (uid (getf attributes :uid)))
           (or (logtest permissions #o022)
               (and (logtest permissions #o200) uid
                    (eql uid (getf (remote-attributes host ".") :uid)))))
         (null (remote-directory-evidence-words host path)))))

(defun remote-copy-out-directory (name)
  "The directory offered for a file made from NAME, /ssh:HOST:/path, as
COPY-OUT-DIRECTORY offers it: the directory NAME is in, else the one
*COPY-OUT-DIRECTORY* names on HOST, ~ its home there (/ssh:HOST:~/), else
with :DOWNLOADS your download directory here; NIL when none of them is there
and may be written in. Asks the server: for work in the background."
  (multiple-value-bind (host path) (remote-name-parts name)
    (let ((own (remote-path-directory-and-name path))
          (choice *copy-out-directory*))
      (cond ((remote-directory-writable-p host own)
             (remote-name host (if (string= own "") "~/" own)))
            ((eq choice :downloads)
             (let ((downloads (tuatara.io:download-directory)))
               (and downloads (tuatara.io:writable-p downloads) downloads)))
            ((remote-directory-writable-p host (remote-path-normal choice))
             (remote-name host (tuatara.io:slash-ended choice)))))))

(defun remote-text-trusted-p (buffer)
  "True when BUFFER visits a copy of a file on a trusted server, not of evidence."
  (let ((remote (buffer-remote buffer)))
    (and remote (remote-file-trusted remote) (null (remote-file-evidence remote)))))

(defun remote-trusted-p (host)
  "True when HOST is on the list of trusted servers (\\[server-manager])."
  (and (state-list-find *trusted-servers* host) t))

(defun remote-host-known-p (host)
  "True when Tuatara may connect to the machine HOST without asking: it is a
trusted server, or a buffer here visits a file of it already. Complexity:
O(buffers)."
  (or (remote-trusted-p host)
      (some (lambda (buffer)
              (let ((remote (buffer-remote buffer)))
                (and remote (string= (remote-file-host remote) host))))
            tuatara.buffer:*buffers*)))

(defun remote-link-agreed-p (name)
  "True when NAME, a path read from text (a link in a note) rather than typed,
may be visited: a file here always; a file on another machine (/ssh:HOST:PATH)
when Tuatara may connect to HOST without asking (REMOTE-HOST-KNOWN-P), or
you say yes to connecting to it, asked with the whole name in the details. A
text from outside so cannot make Tuatara connect to a machine unasked."
  (or (not (remote-name-p name))
      (let ((host (remote-name-host name)))
        (or (remote-host-known-p host)
            (yes-or-no-p* (format nil "Connect to ~a?" (escape-controls host))
                          :details (format nil "~a~%~%The link leads to a file on that machine. Following it ~
                                                connects there over ssh, which tells the machine your address ~
                                                and offers it your account name and keys.~%"
                                           (escape-controls name)))
            (progn (message "Not followed") nil)))))

(defun remote-find-file-functions (trusted)
  "The functions of TUATARA.BUFFER:*FIND-FILE-FUNCTIONS* run on the copy of a
file from another machine as it is visited: its mode from its name, and with
TRUSTED the settings it names for itself; none that reads what is around the
copy here or remembers it."
  (remove-if-not (lambda (function)
                   (or (eq function 'set-auto-mode) (and trusted (eq function 'take-file-local-settings))))
                 tuatara.buffer:*find-file-functions*))

;;; Reading

(define-record (remote-job (:include tuatara.runtime:job) (:constructor nil) (:copier nil))
  "A file on another machine being read for a buffer, a job: what
REMOTE-READ-JOB, which reads it from the start, and REMOTE-REST-JOB, which
reads what is still to come, both have. REMOTE is the REMOTE-FILE as asked for
\(its path as typed); SAFE is true for a safe visit; PATH is where it is there,
links followed; DIRECTORY, the private directory of its copy here, and COPY, the
copy's path. ARRIVAL, an ARRIVAL, and FD, the open copy, are for a file read in
two parts."
  (remote nil :documentation "The REMOTE-FILE a REMOTE-JOB reads, as asked for.")
  (safe nil :documentation "True when a REMOTE-JOB is a safe visit.")
  (path nil :documentation "The path of the file on the other machine, links followed.")
  (directory nil :documentation "The private directory of the copy of the file here.")
  (copy nil :documentation "The path of the copy here.")
  (arrival nil :documentation "The ARRIVAL for a file read in two parts (REMOTE-EARLY-P).")
  (fd nil :documentation "The open copy (a file descriptor, FD) of a file read in two parts."))

(define-record (remote-read-job (:include remote-job)
                                (:constructor make-remote-read-job (buffer remote safe &optional (role :visit)))
                                (:copier nil))
  "A file on another machine being read for BUFFER from its start, a
REMOTE-JOB. ROLE is what it is read for:
- :VISIT, the first read of a file visited, the whole of it, or only as far
  as opening it needs (REMOTE-EARLY-P), the copy then left open for the rest;
- :AGAIN, a read anew for a buffer visiting it (REMOTE-READ-WHOLE), its copy
  taking the old one's place;
- :COPY, the whole of a file for a command that reads it without visiting it
  (REMOTE-WHOLE-COPY).
KIND is :FILE, :NEW for a file not there yet, or :DIRECTORY. GOT is the ARRIVAL
of what it reads, saying what came should it end early. KEPT is a
KEPT-REMOTE-COPY when a copy kept in the cache from an earlier read is used,
whole or to go on with, else NIL."
  (role :visit :documentation "What REMOTE-READ-JOB reads the file for: :VISIT, :AGAIN or :COPY.")
  (kind nil :documentation "The kind of the file: :FILE, :NEW for a file not there yet, or :DIRECTORY.")
  (got nil :documentation "The ARRIVAL of what REMOTE-READ-JOB reads, or NIL.")
  (kept nil :documentation "The KEPT-REMOTE-COPY REMOTE-READ-JOB uses, or NIL.")
  (replacement nil :documentation "The buffer that took the place of the one saying the file was being read, once one
did: the file's own, or a list of the directory."))

(define-record (remote-rest-job (:include remote-job)
                                (:constructor make-remote-rest-job
                                    (buffer remote role arrival &key safe path copy directory fd first))
                                (:copier nil))
  "The rest of a file on another machine being read for BUFFER into the copy
its first part is in, a REMOTE-JOB. ROLE is what it is read for:
- :REST, a file whose buffer has opened with its first part;
- :WAITING, one whose buffer only says how much has come, the copy opened once
  all of it is here (REMOTE-WAITS-P), as FIRST, the REMOTE-READ-JOB that read
  the first part, would have opened it;
- :RESUME, the parts of a buffer's file that never arrived, once what is here
  is found to be what is there (REMOTE-RESUME)."
  (role :rest :documentation "What REMOTE-REST-JOB reads the rest for: :REST, :WAITING or :RESUME.")
  (first nil :documentation "The REMOTE-READ-JOB that read the first part, for a buffer that waits for all of it.")
  (changed nil :documentation "True once REMOTE-REST-JOB found the file there changed since it was read."))

(define-record (kept-remote-copy (:constructor make-kept-remote-copy (directory copy arrived noted compared))
                                 (:copier nil))
  "A copy of a file on another machine kept in the cache from an earlier read,
found fit to be used again (REMOTE-KEPT-COPY): DIRECTORY, its entry of the
cache; COPY, its path; ARRIVED, :ALL or the stretches (START . END) of it
that came; NOTED, when that was noted, in universal time; COMPARED, how it was
found to hold what the file there holds (REMOTE-COPY-COMPARED)."
  (directory nil :read-only t :documentation "The entry of the cache KEPT-REMOTE-COPY is in.")
  (copy nil :read-only t :documentation "The path of KEPT-REMOTE-COPY.")
  (arrived nil :read-only t :documentation ":ALL, or the stretches of KEPT-REMOTE-COPY that came.")
  (noted nil :read-only t :documentation "When KEPT-REMOTE-COPY was noted, in universal time.")
  (compared nil :read-only t :documentation ":SUM, or words saying how much of KEPT-REMOTE-COPY was compared."))

(tuatara.runtime:define-job-words remote-job
    :doing "Reading"
    :description (let ((remote (remote-job-remote job)))
                   (format nil "Reading ~:[~;the rest of ~]~a" (remote-rest-job-p job)
                           (remote-name (remote-file-host remote) (remote-file-path remote))))
    :verb "read it"
    :left-words "nothing read")

(defun remote-early-p (size job)
  "True when a file of SIZE octets, read by JOB, opens before all of it has
arrived (ARRIVAL): not one read again, which takes the place of its text
whole, and only one too large to be read into memory (*MEMORY-READ-LIMIT*),
as a smaller one shows at once when it has all come. Refused, saying so, for
a size past +REMOTE-MOST-ARRIVING+."
  (when (> size +remote-most-arriving+)
    (refuse "the server says the file holds ~a, more than can be shown" (octets-words size)))
  (and (eq (remote-read-job-role job) :visit) (> size tuatara.io:*memory-read-limit*)))

(defvar *arrival-hook* nil
  "A function called, with no arguments, on the job reading the rest of a
file, after each lot of it has come; NIL for none. Tests use it to hold a
transfer at a known point.")

(defun read-remote-rest (job)
  "The work of JOB, a REMOTE-REST-JOB for the rest of a file that has opened:
read until all of it has arrived, a window's wanted piece first (ARRIVAL),
each lot then no longer read as missing in its buffer's text
\(TUATARA.TEXT:MAPPING-HOLES), unless the buffer is WAITING, and the copy then
noted in the cache as whole (NOTE-REMOTE-COPY). Refused when the file
there is not the one whose first part opened, before (JOB then CHANGED) or
after it is read, or ended sooner than it said, or room here runs short
\(REMOTE-CHECK-ROOM)."
  (let* ((remote (remote-rest-job-remote job))
         (host (remote-file-host remote))
         (path (remote-rest-job-path job))
         (arrival (remote-rest-job-arrival job))
         (then (remote-file-attributes remote))
         (wake (tuatara.runtime:job-wake job))
         (mapping (and (not (eq (remote-rest-job-role job) :waiting))
                       (tuatara.buffer:buffer-mapping (tuatara.runtime:job-buffer job))))
         (lots 0))
    (flet ((check-unchanged (&key torn)
             (let ((now (remote-attributes host path)))
               (unless (and now (eql (getf now :size) (getf then :size)) (eql (getf now :mtime) (getf then :mtime)))
                 (if (and torn mapping)
                     (setf (tuatara.text:mapping-torn mapping) t)
                     (setf (remote-rest-job-changed job) t))
                 (refuse "~a changed on the server as it was being read" (remote-name host path))))))
      (check-unchanged)
      ;; going on with a file that stopped arriving: what is here must still be what is there
      (when (and (eq (remote-rest-job-role job) :resume)
                 (not (remote-copy-matches-safely-p host path (remote-rest-job-copy job) (arrival-arrived arrival))))
        (setf (remote-rest-job-changed job) t)
        (refuse "~a changed on the server since it was read" (remote-name host path)))
      (remote-writing-copy
       (remote-rest-job-directory job)
       (lambda ()
         (remote-download host path (remote-rest-job-fd job)
                          :arrival arrival :room (remote-rest-job-copy job)
                          :on-piece (lambda ()
                                      (when mapping
                                        (setf (tuatara.text:mapping-holes mapping) (arrival-holes arrival)))
                                      (when (zerop (mod (incf lots) 256))
                                        (remote-check-room (remote-rest-job-copy job)
                                                           (tuatara.text:ranges-octets (arrival-holes arrival))))
                                      (let ((wanted (arrival-wanted arrival)))
                                        (when (and wanted (null (arrival-absent arrival (car wanted) (cdr wanted) nil)))
                                          (setf (arrival-wanted arrival) nil)
                                          (when wake (funcall wake))))
                                      (when *arrival-hook* (funcall *arrival-hook*))))))
      (check-unchanged :torn t)
      (note-remote-copy job :all))))

(defun remote-copy-facts (attributes copy arrived)
  "What the cache keeps of COPY, the copy here of a file on another machine
\(NOTE-CACHE-ENTRY): the size, time, owner, group and permissions the file had
there, as ATTRIBUTES give them; the device, inode, size, time and change time
\(ctime) of COPY as it is now; when this was noted; and what of it ARRIVED,
:ALL or the stretches (START . END) here. \"\" when COPY is not there."
  (let ((stamp (tuatara.io:path-stamp copy :follow nil :failure nil)))
    (if (null stamp)
        ""
        (format nil "~{~d ~}~:[~{~d-~d~^,~}~;all~]"
                (list (or (getf attributes :size) 0) (or (getf attributes :mtime) 0) (or (getf attributes :uid) 0)
                      (or (getf attributes :gid) 0) (or (getf attributes :permissions) 0)
                      (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp) (tuatara.io:stamp-size stamp)
                      (tuatara.io:stamp-mtime stamp)
                      (tuatara.io:stamp-ctime stamp) (get-universal-time))
                (eq arrived :all)
                (and (listp arrived) (loop for (start . end) in arrived collect start collect end))))))

(defparameter *remote-copy-fact-names*
  '(:size :mtime :uid :gid :permissions :dev :ino :copy-size :copy-mtime :copy-ctime :noted)
  "The numbers REMOTE-COPY-FACTS writes before what arrived, in order.")

(defun read-remote-copy-facts (facts)
  "What FACTS, written by REMOTE-COPY-FACTS, say: a plist of the numbers
*REMOTE-COPY-FACT-NAMES* names and :ARRIVED, :ALL or the stretches here, in
order, each within the size; NIL for words that say none of it, those an
earlier release wrote among them."
  (let* ((parts (uiop:split-string facts :separator " "))
         (count (length *remote-copy-fact-names*)))
    (when (and (= (length parts) (1+ count)) (every #'digits-word-p (subseq parts 0 count)))
      (let* ((numbers (mapcar #'parse-integer (subseq parts 0 count)))
             (size (first numbers))
             (arrived (nth count parts))
             (stretches (cond ((string= arrived "all") :all)
                              ((string= arrived "") '())
                              (t (loop for range in (uiop:split-string arrived :separator ",")
                                       for dash = (position #\- range)
                                       for start = (and dash (digits-word-p (subseq range 0 dash))
                                                        (parse-integer range :end dash))
                                       for end = (and start (digits-word-p (subseq range (1+ dash)))
                                                      (parse-integer range :start (1+ dash)))
                                       for before = 0 then last
                                       for last = end
                                       unless (and end (<= before start) (< start end) (<= end size))
                                         do (return :none)
                                       collect (cons start end))))))
        (unless (eq stretches :none)
          (append (loop for name in *remote-copy-fact-names* for number in numbers collect name collect number)
                  (list :arrived stretches)))))))

(defun remote-copy-intact-p (copy known)
  "True when COPY, the copy here of a file on another machine, is a regular
file, not a link, as KNOWN (READ-REMOTE-COPY-FACTS) says it was left: the same
device, inode, size, time and change time, which no program can set back
\(TUATARA.IO:SAME-STATE-P)."
  (let ((stamp (tuatara.io:path-stamp copy :follow nil :failure nil)))
    (and stamp (eq (tuatara.io:stamp-kind stamp) :regular)
         (tuatara.io:same-state-p stamp (tuatara.io:make-stamp (getf known :dev) (getf known :ino)
                                                               (getf known :copy-size) (getf known :copy-mtime)
                                                               0 0 0 0 (getf known :copy-ctime))))))

(defun remote-copy-file-name (path)
  "The name the copy here of the file at PATH on another machine has: its own
there, so that programs and modes tell its kind by it, with a _ before one that
Tuatara keeps for a file of its own beside the copy (*OWN-ENTRY-NAMES*)."
  (let ((name (tuatara.io:native-file-name path)))
    (if (member name *own-entry-names* :test #'string=) (concatenate 'string "_" name) name)))

(defun remote-copy-origin (path)
  "The name of the file on another machine, /ssh:HOST:/path, of which PATH, a
native name, is the copy Tuatara read whole, kept for you alone in the cache
directory, when it is as it was as the read ended, not changed since, here or
by a save; else NIL. A program may then read the copy in place of a copy of
its own, asking again once done, and name the file by where it came from."
  (multiple-value-bind (name entry) (remote-copy-name path)
    (let ((known (and name (read-remote-copy-facts (cache-entry-facts entry)))))
      (and known (eq :all (getf known :arrived)) (remote-copy-intact-p path known) name))))

(defun remote-copy-name (path)
  "The name of the file on another machine, /ssh:HOST:/path, of which PATH, a
native name, is the copy here in the cache directory, however it stands now,
and the cache's entry holding it, two values; NIL when PATH is no such copy.
Complexity: O(the entries of the cache), kept in memory."
  (let ((entry (cache-entry-at (tuatara.io:parent-path path))))
    (and entry (string= "remote" (cache-entry-kind entry))
         (string= (tuatara.io:native-file-name path) (remote-copy-file-name (cache-entry-key entry)))
         (values (cache-entry-key entry) entry))))

(defun note-remote-copy (job arrived)
  "Note in the cache what of the copy JOB read has come, ARRIVED, :ALL or the
stretches here, with the file's size and time there, so that it is used again
when the file there is unchanged (REMOTE-KEPT-COPY); for a job reading it again,
whose copy takes the old one's place later, nothing."
  (let ((directory (remote-job-directory job)) (copy (remote-job-copy job)))
    (when (and directory copy (not (and (remote-read-job-p job) (eq (remote-read-job-role job) :again))))
      (note-cache-entry directory :facts (remote-copy-facts (remote-file-attributes (remote-job-remote job))
                                                            copy arrived)))))

(defconstant +remote-sample-ends+ (* 1024 1024)
  "The octets at the start and at the end of a kept copy compared with the file
on its server before the copy is used again (REMOTE-SAMPLE-STRETCHES).")

(defconstant +remote-sample-block+ (* 64 1024)
  "The octets of each block taken at random from a kept copy and compared with
the file on its server before the copy is used again.")

(defparameter *remote-sample-blocks* 16
  "How many blocks taken at random from a kept copy are compared with the file
on its server before the copy is used again.")

(defun remote-sample-stretches (size held)
  "The stretches of a file of SIZE octets compared with its server before a
kept copy of it is used again, each a cons of its start and end, in order: the first and the last
+REMOTE-SAMPLE-ENDS+ octets and *REMOTE-SAMPLE-BLOCKS* blocks at random, each
cut to HELD, :ALL or the stretches of the copy that are here."
  (let ((held (if (eq held :all) (list (cons 0 size)) held))
        (picks '()))
    (flet ((add (start end)
             (loop for (from . to) in held
                   do (let ((a (max start from)) (b (min end to)))
                        (when (< a b) (push (cons a b) picks))))))
      (add 0 (min size +remote-sample-ends+))
      (add (max 0 (- size +remote-sample-ends+)) size)
      (let ((total (tuatara.text:ranges-octets held)))
        (when (plusp total)
          (loop with state = (make-random-state t)
                repeat *remote-sample-blocks*
                do (let ((at (random total state)))
                     (loop for (from . to) in held
                           do (if (< at (- to from))
                                  (return (add (+ from at) (+ from at +remote-sample-block+)))
                                  (decf at (- to from))))))))
      (tuatara.text:merge-ranges picks))))

(defun remote-copy-matches-p (host path copy held)
  "The octets compared, when COPY, a kept copy of the file at PATH on HOST of
which HELD (:ALL or the stretches here) has come, holds what the file there
holds in the stretches REMOTE-SAMPLE-STRETCHES picks, read from the server;
NIL when it does not. A file put back with its old size and time, or written
again within a second, is told by its contents where they are compared. For
work in the background."
  (let* ((size (tuatara.io:stamp-size (tuatara.io:path-stamp copy :follow nil)))
         (stretches (remote-sample-stretches size held))
         (there (remote-read-stretches host path stretches))
         (fd (tuatara.io:open-for-reading copy t :accept '(:regular) :follow nil :arriving t)))
    (unwind-protect
         (and (loop for (start . end) in stretches
                    for theirs in there
                    always (let ((ours (make-array (- end start) :element-type '(unsigned-byte 8))))
                             (and (= (tuatara.io:read-fd-at fd ours start :path copy) (- end start))
                                  (equalp ours theirs))))
              (tuatara.text:ranges-octets stretches))
      (sb-posix:close fd))))

(defun remote-copy-matches-safely-p (host path copy held)
  "REMOTE-COPY-MATCHES-P of HOST, PATH, COPY and HELD, a failure to compare (the
server not answering, the copy gone) taken as a difference: the file is then
read afresh."
  (handler-case (remote-copy-matches-p host path copy held)
    ((or tuatara.io:file-system-error tuatara.runtime:refusal sb-posix:syscall-error) () nil)))

(defun remote-copy-compared (host path copy held)
  "How COPY, a kept copy of the file at PATH on HOST of which HELD (:ALL or
the stretches here) has come, was found to hold what the file there holds:
:SUM when all of it is here and its SHA-256 sum is the one sha256sum gives
there (SERVER-SUM); else words saying how much of it was compared, in the
stretches REMOTE-SAMPLE-STRETCHES picks (REMOTE-COPY-MATCHES-SAFELY-P), and
why the server gave no sum. NIL when they differ, or the comparing fails: the
file is then read afresh. For work in the background."
  (multiple-value-bind (sum why)
      (if (eq held :all)
          (handler-case (server-sum host path)
            (tuatara.runtime:refusal (condition) (values nil (princ-to-string condition))))
          (values nil nil))
    (if sum
        (and (equal sum (file-sha256 copy)) :sum)
        (let ((octets (remote-copy-matches-safely-p host path copy held)))
          (and octets
               (format nil "~a of it compared with the server~@[, which gave no SHA-256 sum: ~a~]"
                       (octets-words octets) why))))))

(defun remote-copy-being-written-p (directory)
  "True when a session is writing the kept copy in DIRECTORY (REMOTE-WRITING-COPY)."
  (tuatara.io:lock-file-held-p (tuatara.io:path-join directory +writing-lock+)))

(defun remote-writing-copy (directory function)
  "Call FUNCTION, of no arguments, holding the lock that says the copy in
DIRECTORY, an entry of the cache, is being written, which no other session's
reuse of it waits on (REMOTE-KEPT-COPY); refused when another holds it."
  (let ((fd (tuatara.io:open-lock-file (tuatara.io:path-join directory +writing-lock+))))
    (unless fd
      (refuse "another session is writing ~a" directory))
    (unwind-protect (funcall function)
      (tuatara.runtime:close-fd-quietly fd "~a" directory))))

(defun remote-unchanged-since-p (known attributes)
  "True when a file on another machine has the size, time, owner, group and
permissions now, as ATTRIBUTES give them, that it had when the copy KNOWN
tells of was read (READ-REMOTE-COPY-FACTS)."
  (every (lambda (name) (eql (getf known name) (getf attributes name)))
         '(:size :mtime :uid :gid :permissions)))

(defun remote-copies-kept-p (host)
  "True when the cache keeps a copy of some file on HOST: without one, its
server need not be asked where a file is. Complexity: O(the cache's entries)."
  (let ((prefix (remote-name host "")))
    (some (lambda (entry) (and (string= "remote" (cache-entry-kind entry))
                               (uiop:string-prefix-p prefix (cache-entry-key entry))))
          (cache-entries-here))))

(defun call-with-kept-remote-copy (host path function)
  "Call FUNCTION as TUATARA.IO:CALL-WITH-FILE does with the copy kept here of
the file at PATH on HOST, read whole earlier, the file's contents not read
again: its server is asked only where it is and whether it has changed.
Refused, saying so, when no whole copy is kept as it was read, or the file
has changed since."
  (let* ((real (and (remote-copies-kept-p host) (remote-kept-real-path host path)))
         (user (list :kept-copy real)))
    (multiple-value-bind (directory facts)
        (and real (find-cache-entry "remote" (remote-name host real) :user user))
      (unless directory
        (refuse "Not read from ~a unasked, as this list is opened safely: RET opens it" host))
      (unwind-protect
           (let ((known (read-remote-copy-facts facts))
                 (copy (tuatara.io:path-join directory (remote-copy-file-name real))))
             (unless (and known (eq :all (getf known :arrived))
                          (not (remote-copy-being-written-p directory))
                          (remote-copy-intact-p copy known))
               (refuse "Not read from ~a unasked, as this list is opened safely: RET opens it" host))
             (unless (remote-unchanged-since-p known (remote-attributes host real))
               (refuse "Changed on ~a since it was read: RET opens it as it is now" host))
             (tuatara.io:call-with-file copy function))
        (stop-using-cache-directory directory user)))))

(defun remote-kept-copy (job key path attributes)
  "The copy of PATH, the file named KEY on another machine, kept in the cache
from an earlier read, for JOB to go on with, a KEPT-REMOTE-COPY, the entry
then used by JOB's buffer. NIL when none is kept, another session is writing
it, the file there is not of the size, time, owner, group and permissions it
had then (ATTRIBUTES give them now), the copy is not as it was left, or what
it holds differs from the file there where they are compared
\(REMOTE-COPY-COMPARED): it is then read afresh, never gone on with."
  (let ((buffer (tuatara.runtime:job-buffer job)))
    (multiple-value-bind (directory facts) (find-cache-entry "remote" key :user buffer)
      (when directory
        (let ((known (read-remote-copy-facts facts))
              (copy (tuatara.io:path-join directory (remote-copy-file-name path)))
              (compared nil))
          ;; let go of the entry unless it is used, however the comparing ends
          (unwind-protect
               (setf compared (and known
                                   (remote-unchanged-since-p known attributes)
                                   (not (remote-copy-being-written-p directory))
                                   (remote-copy-intact-p copy known)
                                   (remote-copy-compared (remote-file-host (remote-read-job-remote job))
                                                         path copy (getf known :arrived))))
            (unless compared
              (stop-using-cache-directory directory buffer)))
          (and compared
               (make-kept-remote-copy directory copy (getf known :arrived) (getf known :noted) compared)))))))

(defun find-remote-file (job)
  "Find where the file JOB, a REMOTE-READ-JOB, asks for is on its server,
links followed, and what it is, noting both in JOB (PATH and KIND), and
whether it is evidence: its attributes there, NIL for a file not there yet.
Refused for what is neither a file nor a directory, for a new file without
a name, and, read for a copy (ROLE :COPY), for what is not itself a plain
file, a link to one too."
  (let* ((remote (remote-read-job-remote job))
         (host (remote-file-host remote))
         (asked (remote-file-path remote))
         (attributes (remote-attributes host (if (string= asked "") "." asked)))
         (copy (and attributes (eq (remote-read-job-role job) :copy)))
         (own (and copy (remote-attributes host (if (string= asked "") "." asked) :follow nil)))
         (path (if attributes
                   (remote-real-path host asked)
                   (remote-beside-real-path host asked))))
    (setf (remote-read-job-path job) path
          (remote-read-job-kind job) (case (remote-kind attributes)
                                       ((nil) (if attributes :file :new))
                                       (:regular :file)
                                       (:directory :directory)
                                       (t (refuse "~a is not a file" (remote-name host path)))))
    ;; a copy is of the entry listed, never of what a link put in its place leads to
    (when (and copy (or (null own) (not (member (remote-kind own) '(nil :regular)))))
      (refuse "~a is not a plain file" (remote-name host asked)))
    (when (and (eq :new (remote-read-job-kind job)) (zerop (length (tuatara.io:native-file-name path))))
      (refuse "~a names no file" (remote-name host path)))
    (setf (remote-file-evidence remote) (remote-evidence-words host asked path))
    attributes))

(defun take-remote-copy-entry (job attributes)
  "Give JOB, a REMOTE-READ-JOB for a file found (FIND-REMOTE-FILE) with
ATTRIBUTES there, the entry of the cache its copy goes in: the copy kept from
an earlier read, when it is fit to be used again (REMOTE-KEPT-COPY) and JOB
reads it for a visit or a copy, not anew; else the entry JOB has, or a new one. A file
opened safely, or one that is or may be evidence, is always read afresh: a
copy kept here never stands in for it, and nothing but SFTP is asked of the
server."
  (let* ((remote (remote-read-job-remote job))
         (key (remote-name (remote-file-host remote) (remote-read-job-path job)))
         (kept (and (member (remote-read-job-role job) '(:visit :copy))
                    (not (remote-read-job-safe job))
                    (not (remote-file-evidence remote))
                    (remote-kept-copy job key (remote-read-job-path job) attributes))))
    (setf (remote-read-job-kept job) kept
          (remote-read-job-directory job) (if kept
                                              (kept-remote-copy-directory kept)
                                              (or (remote-read-job-directory job)
                                                  (make-cache-entry "remote" key key
                                                                    :user (tuatara.runtime:job-buffer job))))
          (remote-file-attributes remote) attributes)))

(defun download-remote-copy (job size)
  "Read the file of SIZE octets JOB has found into its copy, what of a kept
copy came before left as it is: the whole of it, or a large one only as far as
opening it needs (REMOTE-EARLY-P), the copy then its whole size and left open
for the rest (JOB's ARRIVAL and FD). Its attributes as it was read are noted."
  (let* ((remote (remote-read-job-remote job))
         (host (remote-file-host remote))
         (path (remote-read-job-path job))
         (directory (remote-read-job-directory job))
         (kept (remote-read-job-kept job))
         (early (remote-early-p size job))
         (arrival (make-arrival size :opening early :in-order (not early))))
    (multiple-value-bind (fd copy)
        (if kept
            (values (tuatara.io:open-for-writing (kept-remote-copy-copy kept)) (kept-remote-copy-copy kept))
            (tuatara.io:create-free-file
             directory
             (lambda (n) (format nil "~a~:[.~d~;~*~]" (remote-copy-file-name path) (= n 1) n))))
      (setf (remote-read-job-copy job) copy
            (arrival-arrived arrival) (if kept (kept-remote-copy-arrived kept) '())
            (remote-read-job-got job) arrival)
      (flet ((download ()
               (remote-writing-copy directory
                                    (lambda ()
                                      (setf (remote-file-attributes remote)
                                            (remote-download host path fd :arrival arrival :room copy))))))
        (if early
            (progn (setf (remote-read-job-fd job) fd
                         (remote-read-job-arrival job) arrival)
                   (sb-posix:ftruncate fd size)
                   (download))
            (unwind-protect (download)
              (sb-posix:close fd)))))))

(defun read-remote-copy (job)
  "The work of JOB, a REMOTE-READ-JOB: where the file is there found
\(FIND-REMOTE-FILE), and, for a file, read into a copy here, readable by you
alone, in an entry of the cache (TAKE-REMOTE-COPY-ENTRY), its sum taken when
it is small. A copy kept from an earlier read is used, unless the file is
opened safely or is evidence, when the file there is as it was then
\(REMOTE-KEPT-COPY): whole, or gone on with from what came
\(DOWNLOAD-REMOTE-COPY)."
  (let ((attributes (find-remote-file job))
        (remote (remote-read-job-remote job)))
    (when (eq :file (remote-read-job-kind job))
      (take-remote-copy-entry job attributes)
      (let ((kept (remote-read-job-kept job)))
        (if (and kept (eq (kept-remote-copy-arrived kept) :all))
            (setf (remote-read-job-copy job) (kept-remote-copy-copy kept))
            (download-remote-copy job (or (getf attributes :size) 0))))
      (unless (remote-read-job-arrival job)
        (note-remote-copy job :all))
      (when (<= (or (getf (remote-file-attributes remote) :size) 0) +remote-hash-most+)
        (setf (remote-file-sum remote) (file-sha256 (remote-read-job-copy job)))))))

(defun remote-whole-copy (user name)
  "The native name of a copy here of the whole of NAME, a file on another
machine (/ssh:HOST:/path), and the entry of the cache it is in, two values:
read as a visit reads it, into an entry readable by you alone, which USER (a
buffer as a rule) then uses until it lets it go, a copy kept from an earlier
read used when the file there is as it was then, and never for evidence
\(READ-REMOTE-COPY). Nothing is written there. Refused for what is not a
plain file, a link to one too. Called in a job's work; what came of a read
that ends early is kept to be gone on with, as a visit's is. Complexity:
O(the file's size), over the network."
  (multiple-value-bind (host path) (remote-name-parts name)
    (let ((job (make-remote-read-job user (make-remote-file host path) nil :copy))
          (done nil))
      (unwind-protect
           (progn (read-remote-copy job)
                  (unless (eq :file (remote-read-job-kind job))
                    (refuse "~a is not a file" (remote-name host (or (remote-read-job-path job) path))))
                  (setf done t)
                  (values (remote-read-job-copy job) (remote-read-job-directory job)))
        (unless done
          (setf (tuatara.runtime:job-status job) :failed)
          (remote-copy-left job)
          (let ((directory (remote-read-job-directory job)))
            (when (and directory (tuatara.io:path-kind directory))
              (stop-using-cache-directory directory user))))))))

(defun remote-reading-text (name)
  "What the buffer of the file NAME on another machine says while it is read."
  (format nil "Reading ~a...~%" name))

(defun fail-late-visit (buffer name)
  "Fail a play of recorded keys as RIMU-FAIL-LATE does, BUFFER, shown for a visit of the
file NAME, saying only that it is being read, that the rest of it is arriving
\(REMOTE-WAIT-FOR-ARRIVAL), or that it could not be read: the keys after it are for the
file. While keys are recorded, only a file still to come is told of."
  (let ((coming (or (remote-arriving-words buffer)
                    ;; one that has ended and is not taken in yet too
                    (and (find-if #'remote-job-p (tuatara.runtime:jobs-of buffer))
                         (format nil "~a is still being read" name)))))
    (when (or coming (keys-playing-p))
      (rimu-fail-late (or coming (format nil "~a could not be read" name))))))

(defun visit-remote (name safe show)
  "Visit the file NAME on another machine (/ssh:HOST:/path) as VISIT-PATH
visits a file: SAFE for a safe visit, SHOW a function of the buffer. A
buffer visiting it already is shown; else one saying it is being read is
shown at once and the file read in the background (a job, each request
within *REMOTE-SECONDS*), its own buffer taking that one's place once read;
read before this returns, that buffer is returned.
Asked for safely while it is being read for a visit as usual, that read is
stopped and a safe one of its own begun in its place, which takes nothing from
a copy kept here; one open as usual already is shown so, and that is said.
A name ending in /, and one found to be a directory once read, is listed with
rimu (RIMU-SHOW-DIRECTORY). Returns the buffer shown, and true when it
visited the file already."
  (multiple-value-bind (host path) (remote-name-parts name)
    (when (uiop:string-suffix-p name "/")
      (return-from visit-remote (values (rimu-show-directory name :show show :safe safe) nil)))
    (let ((existing (remote-buffer host path)))
      (flet ((begin (buffer)
               ;; read, and shown at once when that is quick: the buffer that took BUFFER's place, else BUFFER
               (let ((job (start-remote-visit buffer (make-remote-file host path) safe)))
                 (funcall show buffer)
                 (take-in-soon job *save-wait* (format nil "Reading ~a" (remote-name host path)))
                 (cond ((live-buffer-p buffer) (fail-late-visit buffer (remote-name host path)) buffer)
                       (t (or (remote-read-job-replacement job) buffer))))))
        (cond ((null existing)
               (let ((buffer (tuatara.buffer:make-buffer
                              (tuatara.buffer:unique-buffer-name
                               (let ((own (tuatara.io:native-file-name path)))
                                 (if (plusp (length own)) own host)))
                              :text (remote-reading-text (remote-name host path)))))
                 (setf (buffer-read-only-p buffer) t
                       (buffer-given-directory buffer) (remote-parent-directory-name host path))
                 (values (begin buffer) nil)))
              ((and safe (tuatara.buffer:buffer-local existing :remote-reading)
                    (notany (lambda (job) (and (remote-job-p job) (remote-job-safe job)))
                            (tuatara.runtime:jobs-of existing)))
               (set-made-text existing (remote-reading-text (remote-name host path)))
               (values (begin existing) t))
              (t
               (funcall show existing)
               (cond ((tuatara.buffer:buffer-local existing :remote-reading)
                      (fail-late-visit existing (remote-name host path)))
                     (safe (say-not-opened-safely existing)))
               (values existing t)))))))

(defun start-remote-visit (buffer remote safe)
  "Start the job reading REMOTE, a file on another machine, for a visit, SAFE
for a safe one, BUFFER saying meanwhile that it is being read, and return the
job. One reading it for BUFFER already is stopped, and what it read is never
shown (REMOTE-READ-SUPERSEDED-P)."
  (dolist (job (tuatara.runtime:jobs-of buffer))
    (when (remote-job-p job) (tuatara.runtime:job-stop job)))
  (setf (remote-file-trusted remote) (remote-trusted-p (remote-file-host remote))
        (tuatara.buffer:buffer-local buffer :remote-reading) remote)
  (let ((job (make-remote-read-job buffer remote safe)))
    (tuatara.runtime:start-job-thread job #'read-remote-copy :name "tuatara remote read")
    job))

(defun remote-read-superseded-p (job)
  "True when the buffer of JOB, which said its file was being read, waits for
another read of it, begun after (START-REMOTE-VISIT)."
  (let* ((buffer (tuatara.runtime:job-buffer job))
         (reading (and (live-buffer-p buffer) (tuatara.buffer:buffer-local buffer :remote-reading))))
    (and reading (not (eq reading (remote-job-remote job))))))

(defun remote-job-name (job)
  "The name of the file JOB, a REMOTE-JOB, reads, /ssh:HOST:/path, its links followed once they are known."
  (let ((remote (remote-job-remote job)))
    (remote-name (remote-file-host remote) (or (remote-job-path job) (remote-file-path remote)))))

(defmethod tuatara.runtime:job-take-in ((job remote-read-job))
  "Show what JOB read in its buffer, or why it could not be read; nothing when
another read of the file took its place there."
  (remote-visit-read-in (and (not (remote-read-superseded-p job)) (tuatara.runtime:job-buffer job))
                        job (remote-job-name job)))

(defmethod tuatara.runtime:job-take-in ((job remote-rest-job))
  "Have the buffer of JOB show the rest of its file, or open the file once all
of it is here, or say why it stopped arriving; nothing when another read of the
file took its place there."
  (let ((buffer (and (not (remote-read-superseded-p job)) (tuatara.runtime:job-buffer job))))
    (if (eq (remote-rest-job-role job) :waiting)
        (remote-arrived-in buffer job (remote-job-name job))
        (remote-rest-in buffer job (remote-job-name job)))))

(defun remote-visit-read-in (buffer job name)
  "Show what JOB, reading NAME for a visit or anew for BUFFER, read in BUFFER,
or why it could not be read."
  (let ((again (eq (remote-read-job-role job) :again)))
    (cond ((not (live-buffer-p buffer))
           (close-remote-copy job)
           (remote-copy-left job))
          ((not (eq (tuatara.runtime:job-status job) :done))
           (close-remote-copy job)
           (remote-copy-left job)
           (if again
               (message "~a was not read again: ~a" name (tuatara.runtime:job-ending-words job))
               (show-reading-result job name nil "~a could not be read: ~a~%")))
          (again (remote-read-again-in buffer job))
          (t (remote-copy-in buffer job)))))

(defun remote-copy-left (job)
  "What is kept of the copy JOB read once its buffer is gone or it ended
before all of it came: a copy read whole, or kept whole from before, stays as
noted; for a job reading a file again, its new copy goes; else what came is
noted in the cache, to be gone on with when the file is next visited
\(NOTE-REMOTE-COPY), and an entry to which nothing came is cleared."
  (let* ((directory (remote-read-job-directory job))
         (copy (remote-read-job-copy job))
         (got (remote-read-job-got job))
         (kept (remote-read-job-kept job))
         (again (eq (remote-read-job-role job) :again)))
    (cond ((or (null directory) (and kept (eq (kept-remote-copy-arrived kept) :all))
               (and (eq (tuatara.runtime:job-status job) :done) (not (remote-read-job-arrival job)) (not again))))
          (again
           (when copy (ignoring-errors-reported ("deleting ~a" copy) (tuatara.io:remove-file-if-there copy))))
          ((and copy got (arrival-arrived got)) (note-remote-copy job (arrival-arrived got)))
          (t (stop-using-cache-directory directory (tuatara.runtime:job-buffer job))
             (ignoring-errors-reported ("clearing ~a" directory) (clear-cache-path directory))))))

(defun remote-when-read (buffer function)
  "When BUFFER says a file on another machine is being read (VISIT-REMOTE),
have FUNCTION called with the buffer that takes its place once the file is
read, and return true; else NIL, nothing kept."
  (when (tuatara.buffer:buffer-local buffer :remote-reading)
    (push function (tuatara.buffer:buffer-local buffer :remote-when-read))
    t))

(defun remote-copy-in (placeholder job)
  "Visit the copy JOB read in a buffer of its own, which takes the place of
PLACEHOLDER, the buffer that said it was being read, in every window, and its
name; a buffer visiting the file already is shown instead. The functions
REMOTE-WHEN-READ kept for PLACEHOLDER are then called with that buffer. A
directory is listed with rimu in its place, and those functions are not called,
for they put point at a place in a file. A copy whose rest is still to come
is read into by a job of the buffer's own, started once the buffer has its name
\(REMOTE-REST-BEGIN); one that waits for all of it (REMOTE-WAITS-P) leaves
PLACEHOLDER saying how much has come (REMOTE-WAIT-FOR-ARRIVAL). Changes auto-saved
that never got to the file there are told of (AUTO-SAVE-VISITED)."
  (let* ((remote (remote-read-job-remote job))
         (host (remote-file-host remote))
         (path (remote-read-job-path job))
         (other (remote-buffer host path :except placeholder)))
    (cond ((and (not other) (remote-waits-p remote job))
           (remote-wait-for-arrival placeholder job))
          ((eq :directory (remote-read-job-kind job))
           (let ((windows (buffer-windows placeholder)))
             (rimu-show-directory (remote-name host path) :safe (remote-read-job-safe job)
                                  :show (lambda (list)
                                          (setf (remote-read-job-replacement job) list)
                                          (dolist (window windows)
                                            (tuatara.display:set-window-buffer
                                             window list :remember nil))))
             (tuatara.buffer:kill-buffer placeholder)))
          (t
           (let ((buffer (if other
                             (progn (close-remote-copy job) other)
                             (remote-visit-copy remote path job)))
                 (name (tuatara.buffer:buffer-name placeholder))
                 (when-read (reverse (tuatara.buffer:buffer-local placeholder :remote-when-read))))
             (setf (remote-read-job-replacement job) buffer)
             (dolist (window (buffer-windows placeholder))
               (tuatara.display:set-window-buffer window buffer :remember nil))
             (tuatara.buffer:kill-buffer placeholder)
             (unless other
               (setf (tuatara.buffer:buffer-name buffer) (tuatara.buffer:unique-buffer-name name))
               (if (remote-read-job-arrival job)
                   (remote-rest-begin buffer job)
                   (auto-save-visited buffer)))
             (dolist (function when-read)
               (funcall function buffer))
             (when (and other (remote-read-job-safe job)) (say-not-opened-safely buffer)))))))

(defun remote-octets-taken-over (buffer)
  "BUFFER, the octets of a file on another machine, has taken the place of the
view that showed it (FILE-VIEW-FALL-TO-OCTETS): read again from there, as what
it holds stands for the file there."
  (let ((remote (buffer-remote buffer)))
    (setf (remote-file-sent remote) (and (remote-file-attributes remote) (tuatara.buffer:buffer-content-number buffer))
          (tuatara.buffer:buffer-local buffer :reread) #'remote-read-again)))

(defun remote-visit-copy (remote path job)
  "The buffer visiting the copy JOB read of PATH, REMOTE's file. It is opened
safely when the visit is safe or the file is evidence. Else it is shown by one
of the views of *SANDBOXED-FILE-VIEWS* when one shows it and all of it has
come (RUN-SANDBOXED-FILE-VIEWS). Else it is opened with only the find-file
functions REMOTE-FIND-FILE-FUNCTIONS gives. One that looks binary is opened in
the hex view (*HEX-VIEW-BINARY-FILES*). It is named and placed after the file
there, and uses its copy's entry of the cache, kept after it is closed
\(MAKE-CACHE-ENTRY). One whose rest is still to come is left for
REMOTE-COPY-IN to have the rest read (REMOTE-REST-BEGIN). The echo area says
how a copy kept from an earlier read was found to hold what the file there
holds (REMOTE-COPY-COMPARED)."
  (let* ((host (remote-file-host remote))
         (directory (or (remote-read-job-directory job)
                        (make-cache-entry "remote" (remote-name host path) (remote-name host path)
                                          :user (tuatara.runtime:job-buffer job))))
         (copy (or (remote-read-job-copy job) (tuatara.io:path-join directory (remote-copy-file-name path))))
         (final (make-remote-file host path))
         (safe (or (remote-read-job-safe job) (remote-file-evidence remote)))
         (arrival (remote-read-job-arrival job))
         (kept (remote-read-job-kept job))
         (said nil)
         (view (and (not safe)
                    (let ((*file-view-said* nil))
                      (prog1 (run-sandboxed-file-views
                               copy #'identity
                               :missing (and arrival (format nil "~a has not all arrived" (remote-name host path))))
                        (setf said *file-view-said*)))))
         (buffer (or view
                     (let ((tuatara.buffer:*find-file-functions*
                             (remote-find-file-functions (remote-file-trusted remote)))
                           ;; read where it is being written: nothing need keep others' changes from it
                           (tuatara.io:*lease-large-files* (and (not arrival) tuatara.io:*lease-large-files*))
                           (tuatara.io:*clone-large-files* (and (not arrival) tuatara.io:*clone-large-files*))
                           (tuatara.io:*snapshot-large-files* (and (not arrival) tuatara.io:*snapshot-large-files*))
                           ;; mapped whatever the limit is now: the rest is not here to read whole
                           (tuatara.io:*memory-read-limit* (if arrival 0 tuatara.io:*memory-read-limit*)))
                       (handler-bind ((serious-condition (lambda (condition)
                                                           (declare (ignore condition))
                                                           (close-remote-copy job))))
                         (tuatara.io:visit-file copy :safe safe))))))
    (tuatara.io:forgetting-visit-unless-done (buffer :when (not view))
      (unless view (show-binary-in-hex buffer))
      (setf (remote-file-attributes final) (remote-file-attributes remote)
            (remote-file-sum final) (remote-file-sum remote)
            (remote-file-evidence final) (remote-file-evidence remote)
            (remote-file-trusted final) (remote-file-trusted remote)
            (remote-file-sent final) (and (remote-file-attributes remote) (tuatara.buffer:buffer-content-number buffer))
            (remote-file-directory final) directory
            (tuatara.buffer:buffer-local buffer :remote-file) final
            (tuatara.buffer:buffer-local buffer :reread) (and (not view) #'remote-read-again)
            (buffer-given-directory buffer) (remote-parent-directory-name host path))
      (use-cache-directory directory buffer)
      (remember-file (remote-name host path) :safe safe)
      (message "~a~:[~*~; (~a)~]~@[: ~a~]" (remote-name host path) (remote-file-attributes remote)
               (octets-words (or (getf (remote-file-attributes remote) :size) 0))
               (cond ((remote-file-evidence remote) (format nil "opened safely; ~a" (remote-file-evidence remote)))
                     ((and kept (eq (kept-remote-copy-arrived kept) :all))
                      (format nil "kept copy from ~a, ~:[~a~;its SHA-256 sum the one the server gives~*~]"
                              (short-time-words (kept-remote-copy-noted kept))
                              (eq (kept-remote-copy-compared kept) :sum) (kept-remote-copy-compared kept)))
                     ((and arrival kept)
                      (format nil "going on from where the last read stopped, ~a; its lines are counted when all ~
                                   of it is here"
                              (kept-remote-copy-compared kept)))
                     (arrival "the rest is still arriving; its lines are counted when all of it is here")
                     ((null (remote-file-attributes remote)) "a new file, made there when saved")
                     (said)))
      buffer)))

(defun close-remote-copy (job)
  "Close the open copy JOB holds for a file read in two parts, when it has one."
  (let ((fd (remote-job-fd job)))
    (when fd
      (setf (remote-job-fd job) nil)
      (sb-posix:close fd))))

(defun start-remote-rest (job)
  "Start JOB, a REMOTE-REST-JOB holding its copy open, and return it."
  (tuatara.runtime:start-job-thread job #'read-remote-rest :name "tuatara remote read")
  job)

(defun hand-on-remote-rest (buffer job role)
  "Start the job of BUFFER reading, of ROLE :REST or :WAITING, the rest of the
file JOB read the first part of into the copy it holds open, which is that job's
no longer (START-REMOTE-REST). Returns the new job."
  (let ((arrival (remote-read-job-arrival job))
        (fd (shiftf (remote-read-job-fd job) nil)))
    (setf (arrival-opening arrival) nil)
    (start-remote-rest
     (make-remote-rest-job buffer (remote-read-job-remote job) role arrival
                           :safe (remote-read-job-safe job) :path (remote-read-job-path job)
                           :copy (remote-read-job-copy job) :directory (remote-read-job-directory job) :fd fd
                           :first (and (eq role :waiting) job)))))

(defun remote-rest-begin (buffer job)
  "BUFFER has opened with the first part of JOB's file: keep it read-only and
uncounted, what has not arrived shown as on its way, and start the job
reading the rest."
  (let* ((remote (buffer-remote buffer))
         (arrival (remote-read-job-arrival job)))
    (setf (remote-file-arrival remote) arrival
          (tuatara.text:mapping-holes (tuatara.buffer:buffer-mapping buffer)) (arrival-holes arrival)
          (tuatara.io:buffer-arriving-p buffer) t
          (tuatara.buffer:buffer-local buffer :read-only-while-arriving) (tuatara.buffer:buffer-read-only-p buffer)
          (tuatara.buffer:buffer-read-only-p buffer) t)
    (tuatara.display:add-replacements buffer :arrival 'remote-hole-replacements)
    (hand-on-remote-rest buffer job :rest)))

(defun remote-waits-p (remote job)
  "True when the copy JOB read the first part of, REMOTE's file, waits until
all of it has come before it opens: one opened before it has all come
\(REMOTE-EARLY-P), not safely nor as evidence, whose first octets are not text
\(TUATARA.IO:BINARY-HEAD-P) or name a kind (TUATARA.IO:OCTETS-KIND). Such a
file is shown by a view of its kind or in the hex view, neither of which can
show it in part; a text file opens at once, its lines filling in as they come."
  (and (remote-read-job-arrival job)
       (not (remote-read-job-safe job))
       (not (remote-file-evidence remote))
       (let ((head (tuatara.io:file-head (remote-read-job-copy job))))
         (or (tuatara.io:binary-head-p head)
             (and head (nth-value 1 (tuatara.io:octets-kind head)) t)))))

(defun remote-arriving-job (buffer)
  "The running job reading the rest of a file for BUFFER, its copy or the
buffer saying how much of it has come, or NIL."
  (find-if #'remote-rest-job-p (jobs-of buffer :running t)))

(defun arrival-amount-words (arrival)
  "How much of ARRIVAL's file is here, in words: 1.2 GB of 21.3 GB."
  (format nil "~a of ~a"
          (octets-words (tuatara.text:ranges-octets (arrival-arrived arrival)))
          (octets-words (arrival-size arrival))))

(defun remote-arriving-words (buffer)
  "Words saying that the file BUFFER shows, or waits for, is still arriving,
and how much of it is here; NIL when none is."
  (let ((job (remote-arriving-job buffer)))
    (when job
      (format nil "~a is still arriving: ~a here"
              (remote-name (remote-file-host (remote-rest-job-remote job)) (remote-rest-job-path job))
              (arrival-amount-words (remote-rest-job-arrival job))))))

(defun remote-missing-words (buffer)
  "Words saying that part of the file BUFFER shows, or waits for, is not here:
still arriving (REMOTE-ARRIVING-WORDS), or stopped before all of it came, with
how much is here and how to get the rest; NIL when all of it is here."
  (or (remote-arriving-words buffer)
      (let* ((remote (buffer-remote buffer))
             (arrival (and remote (remote-file-arrival remote)))
             (mapping (tuatara.buffer:buffer-mapping buffer)))
        (when (or arrival (and mapping (tuatara.text:mapping-holes mapping)))
          (format nil "~a has not all arrived~@[: ~a here~]; visiting it again or ~a goes on with the rest"
                  (buffer-remote-name buffer) (and arrival (arrival-amount-words arrival))
                  (substitute-command-keys "\\[revert-buffer]"))))))

(defun remote-waiting-text (job)
  "The text of the buffer of JOB, reading the rest of a file it waits for,
saying how much has come."
  (format nil "~a is still arriving from ~a: ~a here.~%~%~
               It opens here by itself once all of it has come. Killing this buffer stops~%~
               it; what came is kept, and visiting the file again goes on from there.~%"
          (tuatara.io:native-file-name (remote-rest-job-path job))
          (remote-file-host (remote-rest-job-remote job))
          (arrival-amount-words (remote-rest-job-arrival job))))

(defun remote-wait-for-arrival (placeholder job)
  "Have PLACEHOLDER, the buffer that said JOB's file was being read, say how
much of it has come, kept up to date (REMOTE-ARRIVAL-TICK), while a job of its
own reads the rest; the copy opens in its place once all of it is here
\(REMOTE-ARRIVED-IN)."
  (let ((remote (remote-read-job-remote job)))
    (set-made-text placeholder (remote-waiting-text (hand-on-remote-rest placeholder job :waiting)))
    (message "~a (~a) is arriving; it opens once all of it is here"
             (remote-name (remote-file-host remote) (remote-read-job-path job))
             (octets-words (arrival-size (remote-read-job-arrival job))))))

(defun remote-arrived-in (placeholder job name)
  "The job JOB reading NAME into its copy for PLACEHOLDER, waiting for all of
it, has ended. Once all has come the copy opens in PLACEHOLDER's place as it
would have opened whole (REMOTE-COPY-IN); else what came is noted in the cache
to go on from (NOTE-REMOTE-COPY), and PLACEHOLDER says so, visiting the file
again going on with it."
  (close-remote-copy job)
  (let ((done (eq (tuatara.runtime:job-status job) :done))
        (arrival (remote-rest-job-arrival job)))
    (unless done
      (note-remote-copy job (arrival-arrived arrival)))
    (when (live-buffer-p placeholder)
      (cond (done
             ;; as the job that read the first part would have opened it, had all of it come then
             (let ((first (remote-rest-job-first job)))
               (setf (remote-read-job-arrival first) nil)
               (remote-copy-in placeholder first)))
            (t
             (setf (tuatara.buffer:buffer-local placeholder :remote-reading) nil)
             (stop-using-cache-directory (remote-rest-job-directory job) placeholder)
             (set-made-text placeholder
                            (format nil "~a stopped arriving: ~a.~%~%~a came, and is kept: visiting the ~
                                         file again goes on from there.~%"
                                    name (tuatara.runtime:job-ending-words job) (arrival-amount-words arrival)))))
      (incf tuatara.command:*display-generation*))))

(defun remote-arrival-running-p (buffer)
  "True while a job reads the rest of the file BUFFER visits a copy of."
  (and (remote-arriving-job buffer) t))

(defun remote-hole-replacements (buffer start end)
  "What BUFFER, part of its file not arrived, shows in place of the parts
missing from START below END: each (START END TEXT FACE), as a window takes
them (TUATARA.DISPLAY:ADD-REPLACEMENTS), TEXT saying how much is
on its way, or never came when the transfer ended early."
  (let* ((remote (buffer-remote buffer))
         (arrival (and remote (remote-file-arrival remote)))
         (running (and arrival (remote-arrival-running-p buffer))))
    (when arrival
      (loop for (from . to) in (arrival-holes arrival)
            when (and (< from end) (> to start))
            collect (list from to
                          (format nil "[~a ~:[not arrived~;on its way~]]" (octets-words (- to from)) running)
                          :fold-ellipsis)))))

(defun remote-arrival-over (buffer)
  "All of BUFFER's file is here, or it is read again whole: forget that it
was arriving, shows as its mode has it, and watch its copy from now on."
  (let ((remote (buffer-remote buffer)))
    (when (remote-file-arrival remote)
      (setf (remote-file-arrival remote) nil
            (tuatara.io:buffer-arriving-p buffer) nil
            (tuatara.buffer:buffer-read-only-p buffer)
            (tuatara.buffer:buffer-local buffer :read-only-while-arriving)
            (tuatara.io:buffer-file-stamp buffer) (tuatara.io:path-stamp (tuatara.buffer:buffer-file buffer)))
      (tuatara.display:remove-replacements buffer :arrival))))

(defun remote-rest-in (buffer job name)
  "The job JOB reading the rest of NAME, the file BUFFER shows, has ended.
Once all has come the buffer becomes as a file read whole, its lines counted
next and changes auto-saved for it told of (AUTO-SAVE-VISITED); else it stays,
saying what has arrived, marked incomplete and never written there until read
again, what came noted in the cache to go on from (NOTE-REMOTE-COPY). A job
going on with it that found the file changed there has it read again whole
\(REMOTE-READ-WHOLE)."
  (close-remote-copy job)
  (unless (eq (tuatara.runtime:job-status job) :done)
    (note-remote-copy job (arrival-arrived (remote-rest-job-arrival job))))
  (when (live-buffer-p buffer)
    (cond ((and (eq (remote-rest-job-role job) :resume) (remote-rest-job-changed job))
           (message "~a changed on the server since it was read: reading it again whole" name)
           (remote-read-whole buffer))
          ((eq (tuatara.runtime:job-status job) :done)
           (setf (tuatara.text:mapping-holes (tuatara.buffer:buffer-mapping buffer)) '())
           (remote-arrival-over buffer)
           (parse-afresh buffer)
           (message "All of ~a has arrived" name)
           (auto-save-visited buffer))
          (t (message "~a stopped arriving: ~a; what came shows, and it is not saved until read again ~
                       (\\[revert-buffer])"
                      name (tuatara.runtime:job-ending-words job))))
    (incf tuatara.command:*display-generation*)))

(defun remote-arrival-tick (editor)
  "Tick function: for each buffer whose file is still arriving, tell its job
what a window showing it wants next, the stretch around its point or the start
of the window where it is not here yet, and redraw when more has come; a
buffer waiting for all of its file says how much has come. Wants another call
soon while any is arriving."
  (declare (ignore editor))
  (let ((arriving nil))
    (dolist (job tuatara.runtime:*jobs*)
      (when (and (remote-rest-job-p job) (tuatara.runtime:job-running-p job))
        (let* ((buffer (tuatara.runtime:job-buffer job))
               (arrival (remote-rest-job-arrival job))
               (windows (and (live-buffer-p buffer) (buffer-windows buffer)))
               (arrived (arrival-arrived arrival)))
          (setf arriving t)
          (when (and windows (eq (remote-rest-job-role job) :waiting))
            ;; the words made only when a piece came (a new ARRIVED), drawn when the figures they show changed
            (unless (eq arrived (tuatara.buffer:buffer-local buffer :arrived-seen))
              (setf (tuatara.buffer:buffer-local buffer :arrived-seen) arrived)
              (let ((text (remote-waiting-text job)))
                (unless (equal text (tuatara.buffer:buffer-local buffer :arrived-drawn))
                  (setf (tuatara.buffer:buffer-local buffer :arrived-drawn) text)
                  (set-made-text buffer text)
                  (incf tuatara.command:*display-generation*))))
            (setf windows nil))
          (when windows
            (setf (arrival-wanted arrival)
                  (or (loop for window in windows
                            thereis (or (remote-wanted-stretch arrival (tuatara.display:window-point window))
                                        (remote-wanted-stretch arrival (tuatara.display:window-start window))))
                      (arrival-wanted arrival)))
            (unless (eq arrived (tuatara.buffer:buffer-local buffer :arrived-drawn))
              (setf (tuatara.buffer:buffer-local buffer :arrived-drawn) arrived)
              (incf tuatara.command:*display-generation*))))))
    arriving))

(defun remote-wanted-stretch (arrival position)
  "The stretch (START . END) of ARRIVAL's file to read first for a window
looking at POSITION, about a megabyte from the first piece around it not here
yet, the piece before it when that alone is missing, as at the end of the file,
or NIL when what is there is here."
  (let* ((holes (arrival-holes arrival))
         (hole (or (find-if (lambda (hole)
                              (and (< position (cdr hole)) (< (car hole) (+ position +remote-first-part+))))
                            holes)
                   (find position holes :key #'cdr))))
    (when hole
      (let ((from (max (car hole) (* +sftp-piece+ (floor (min position (1- (cdr hole))) +sftp-piece+)))))
        (cons from (min (cdr hole) (+ from +remote-first-part+)))))))

;;; Saving

(define-record (remote-write-job (:include tuatara.runtime:job)
                                (:constructor make-remote-write-job (buffer remote copy content)) (:copier nil))
  "The copy of a file on another machine being sent there for BUFFER, a job.
REMOTE is its REMOTE-FILE. COPY is the copy's path here. CONTENT is the content
number of the text saved in it. ATTRIBUTES and SUM are the file's there once
written. IN-PLACE is why it was written in place, in words, or NIL when it was
replaced (REMOTE-UPLOAD). WHOLE is true to write it over a file there left
partly written, whatever it is now. SAVED is the STAMP of COPY as saved. PARTLY is true once the job left the file
there partly written."
  (remote nil :documentation "The REMOTE-FILE REMOTE-WRITE-JOB sends.")
  (copy nil :documentation "The path of the copy here that REMOTE-WRITE-JOB sends.")
  (content nil :documentation "The content number of the text saved in the copy.")
  (attributes nil :documentation "The attributes of the file on the other machine once written.")
  (sum nil :documentation "The sum of the file on the other machine once written.")
  (in-place nil
            :documentation "Why the file was written in place, in words, or NIL when it was replaced (REMOTE-UPLOAD).")
  (whole nil :documentation "True when the file is written over one there left partly written, whatever it is now.")
  (saved nil :documentation "The STAMP of the copy here as it was saved, before it was sent.")
  (partly nil :documentation "True once REMOTE-WRITE-JOB left the file there partly written."))

(tuatara.runtime:define-job-words remote-write-job
    :doing "Sending"
    :description (format nil "Sending ~a" (remote-name (remote-file-host (remote-write-job-remote job))
                                                       (remote-file-path (remote-write-job-remote job))))
    :verb "send it"
    :left-words "the file there as it was"
    :at-exit :wait)

(defun being-sent-p (buffer)
  "True while the text BUFFER saved is on its way to the file on another machine it
visits a copy of, not known yet to be there."
  (and (buffer-remote buffer) (find-if #'remote-write-job-p (jobs-of buffer)) t))

(defun saved-not-sent (buffers)
  "Those of BUFFERS whose file is on another machine and whose text was saved to the
copy of it here, but was not sent there and is not on its way: what follows a save
was broken off before the sending began, as by a function of *AFTER-SAVE-FUNCTIONS*
that asks something."
  (remove-if-not (lambda (buffer)
                   (let ((remote (buffer-remote buffer)))
                     (and remote (not (text-only-here-p buffer))
                          (not (eql (remote-file-sent remote) (tuatara.buffer:buffer-saved-number buffer))))))
                 buffers))

(defun text-awaits-sending-p (buffer)
  "True when BUFFER's text was saved but not sent to the other machine its file is on,
nor is on its way there (SAVED-NOT-SENT); not for a file new there with nothing in it."
  (and (saved-not-sent (list buffer))
       (or (remote-file-sent (buffer-remote buffer)) (plusp (tuatara.buffer:buffer-size buffer)))))

(defun remote-changed-words (remote attributes)
  "Why the file of REMOTE, whose attributes there are now ATTRIBUTES (NIL:
not there), may not be written over, in words, or NIL when it is as last
read or written: there or not as it was, of the same size and time."
  (let ((then (remote-file-attributes remote)))
    (cond ((and (null then) attributes) "a file of that name is there now, made since it was opened here")
          ((and then (null attributes)) "it was taken away on the server since it was read")
          ((and then (or (not (eql (getf then :size) (getf attributes :size)))
                         (not (eql (getf then :mtime) (getf attributes :mtime)))))
           "it was changed on the server since it was read"))))

(defun send-remote-copy (job)
  "The work of JOB, a REMOTE-WRITE-JOB. The copy is sent to its file there, made
like it (REMOTE-UPLOAD), only when it is not evidence, told again now
\(REMOTE-EVIDENCE-WORDS), and is as it was read. That means there or not as it
was, of the same size and time, and then, when small enough
\(+REMOTE-HASH-MOST+), of the same contents. The contents are read into a file of
its own beside the copy and taken away after. A job writing it WHOLE over a file
left partly written skips the comparing. A file with other names is not written
in place while *EVIDENCE-DIRECTORIES* names a directory on that machine, as one of them
may be in it. The sum of what was sent is taken likewise."
  (let* ((remote (remote-write-job-remote job))
         (host (remote-file-host remote))
         (path (remote-file-path remote))
         (copy (remote-write-job-copy job))
         (then (remote-file-attributes remote))
         (whole (remote-write-job-whole job))
         (partly (list nil)))
    (let ((why (remote-evidence-words host path)))
      (when why (refuse "~a" why)))
    (unless whole
      (let ((why (remote-changed-words remote (remote-attributes host path :follow nil))))
        (when why (refuse "~a" why))))
    (when (and (not whole) (remote-file-sum remote) then (<= (or (getf then :size) 0) +remote-hash-most+))
      (multiple-value-bind (fd check)
          (tuatara.io:create-free-file (tuatara.io:parent-path copy) (lambda (n) (format nil ".check.~d" n)))
        (unwind-protect
             (progn (unwind-protect (handler-case (remote-download host path fd :most +remote-hash-most+ :room check)
                                      (remote-too-large () (refuse "it was changed on the server since it was read")))
                      (sb-posix:close fd))
                    (unless (equal (file-sha256 check) (remote-file-sum remote))
                      (refuse "it was changed on the server since it was read")))
          (tuatara.io:remove-file check))))
    (let ((fd (tuatara.io:open-for-reading copy nil :accept '(:regular))))
      (unwind-protect
           (let ((size (tuatara.io:stamp-size (tuatara.io:fd-stamp fd copy))))
             ;; told once the write is left, when what it leaves there is known
             (unwind-protect
                 (setf (values (remote-write-job-attributes job) (remote-write-job-in-place job))
                       (remote-upload host path fd size
                                      :permissions (let ((mode (getf then :permissions)))
                                                     (and mode (logand mode #o7777)))
                                      :expected (lambda (attributes)
                                                  (and (not whole) (remote-changed-words remote attributes)))
                                      :like then
                                      :linked-refusal (and (or (remote-machine-entries host) (marks-anywhere-p))
                                                           "one of them may be in an evidence directory")
                                      :partly partly))
               (when (car partly) (setf (remote-write-job-partly job) t)))
             (when (<= size +remote-hash-most+)
               (setf (remote-write-job-sum job) (file-sha256 copy))))
        (sb-posix:close fd)))))

(defun remote-save-refusal (buffer)
  "Why BUFFER, visiting a copy of a file on another machine, is not saved, in
words, or NIL: not all of the file is here, it is evidence, or it is being
sent there already."
  (let ((remote (buffer-remote buffer)))
    (cond ((null remote) nil)
          ((remote-file-arrival remote)
           (format nil "~a is not saved: ~:[only part of it arrived, it is read again with ~a~;it is still arriving~*~]"
                   (tuatara.buffer:buffer-name buffer) (remote-arrival-running-p buffer)
                   (substitute-command-keys "\\[revert-buffer]")))
          ((remote-file-evidence remote)
           (format nil "~a is not saved: ~a" (tuatara.buffer:buffer-name buffer) (remote-file-evidence remote)))
          ((find-if (lambda (job) (remote-write-job-p job)) (jobs-of buffer :running t))
           (format nil "~a is being sent to ~a: save it again once that is done" (tuatara.buffer:buffer-name buffer)
                   (remote-file-host remote))))))

(defun remote-after-save (buffer)
  "After-save function: send the copy BUFFER visits of a file on another
machine there, in the background, the copy noted in the cache as no longer as
read until it is; a buffer saved as a file here visits it from then on, the
file there left. Its text is auto-saved until it is there, however often it was
before: the copy is to hold the text that is not there yet. When the
last save left the file there partly written, it is written over whole only after
a yes; given up, as when the editor ends with no one to ask, it is a no."
  (let ((remote (buffer-remote buffer)))
    (when remote
      (if (not (equal (tuatara.io:parent-path (tuatara.buffer:buffer-file buffer))
                      (remote-file-directory remote)))
          (progn
            (setf (tuatara.buffer:buffer-local buffer :remote-file) nil
                  (tuatara.buffer:buffer-local buffer :reread) nil
                  (buffer-given-directory buffer) nil)
            (stop-using-cache-directory (remote-file-directory remote) buffer))
          (let ((job (make-remote-write-job buffer remote (tuatara.io:native (tuatara.buffer:buffer-file buffer))
                                            (tuatara.buffer:buffer-saved-number buffer))))
            (setf (remote-write-job-saved job) (tuatara.io:buffer-file-stamp buffer))
            (cond ((not (remote-file-partly remote)))
                  ((handler-case
                       (yes-or-no-p* (format nil "Write this text over ~a?" (buffer-remote-name buffer))
                                     :details (list (format nil "The last save left ~a partly written: this text goes ~
                                                                 over it, whatever it holds now."
                                                            (buffer-remote-name buffer))))
                     (quit () nil))
                   (setf (remote-write-job-whole job) t))
                  (t (tuatara.buffer:buffer-mark-saved buffer (or (remote-file-sent remote) -1))
                     (message "~a is not written there: it is still partly written" (buffer-remote-name buffer))
                     (save-given-up buffer)
                     (return-from remote-after-save nil)))
            (note-cache-entry (remote-file-directory remote) :facts "")
            (tuatara.runtime:start-job-thread job #'send-remote-copy :name "tuatara remote write")
            (when (auto-save-wanted-p buffer)
              (ignoring-errors-reported ("auto-saving ~a" (buffer-remote-name buffer)) (start-auto-save buffer)))
            (take-in-soon job *save-wait* (format nil "Sending ~a" (buffer-remote-name buffer))))))))

(defmethod tuatara.runtime:job-take-in ((job remote-write-job))
  "Say how sending JOB's copy went. Once it is there, the auto-saved copy of the
text goes (DELETE-AUTO-SAVE), and those written before it was saved are no longer offered
\(PASS-COPIES-OVER). When it failed, its buffer shows as not saved again, while it holds the
text that was to be sent, the save is given up (SAVE-GIVEN-UP), and it is said
when it left the file there partly written. Either way the sizes rimu kept of the
directories above the file there are forgotten (RIMU-FORGET-SIZES), as one
counted while the copy was sent may be of the file before."
  (let* ((buffer (tuatara.runtime:job-buffer job))
         (remote (remote-write-job-remote job))
         (name (remote-name (remote-file-host remote) (remote-file-path remote))))
    (rimu-forget-sizes (list name))
    (cond ((eq (tuatara.runtime:job-status job) :done)
           (setf (remote-file-attributes remote) (remote-write-job-attributes job)
                 (remote-file-sum remote) (remote-write-job-sum job)
                 (remote-file-sent remote) (remote-write-job-content job)
                 (remote-file-partly remote) nil)
           ;; the copy is as the file there now, unless saved again meanwhile
           (when (and (remote-file-directory remote) (live-buffer-p buffer)
                      (eql (tuatara.buffer:buffer-saved-number buffer) (remote-write-job-content job)))
             (note-cache-entry (remote-file-directory remote)
                               :facts (remote-copy-facts (remote-write-job-attributes job)
                                                         (remote-write-job-copy job) :all)))
           (pass-copies-over buffer (remote-write-job-saved job))
           (unless (and (live-buffer-p buffer) (text-only-here-p buffer))
             (delete-auto-save buffer))
           (message "Wrote ~a~@[ in place: ~a~]" name (remote-write-job-in-place job)))
          (t
           (when (remote-write-job-partly job)
             (setf (remote-file-partly remote) t))
           (when (and (live-buffer-p buffer)
                      (eql (tuatara.buffer:buffer-saved-number buffer) (remote-write-job-content job)))
             (tuatara.buffer:buffer-mark-saved buffer (or (remote-file-sent remote) -1)))
           (message "~a is not written there: ~a~:[~;; the file there is now partly written~]; ~
                     \\[save-buffer] tries again"
                    name (tuatara.runtime:job-ending-words job) (remote-write-job-partly job))
           (when (live-buffer-p buffer) (save-given-up buffer))))))

;;; Reading again

(defun remote-read-again (buffer)
  "Read the file on another machine BUFFER visits a copy of again, in the
background: one that stopped arriving goes on from where it stopped when the
file there is unchanged (REMOTE-RESUME); else it is read again whole
\(REMOTE-READ-WHOLE)."
  (when (remote-arrival-running-p buffer)
    (refuse "~a is still arriving: it can be read again once it has all come" (tuatara.buffer:buffer-name buffer)))
  (let ((remote (buffer-remote buffer)))
    (if (and (remote-file-arrival remote) (remote-file-attributes remote) (remote-file-directory remote))
        (remote-resume buffer)
        (remote-read-whole buffer))))

(defun remote-resume (buffer)
  "Go on reading in the background the parts of the file BUFFER visits a copy
of that never arrived, into that copy, when the file there is as it was; when
it has changed since, it is read again whole (REMOTE-REST-IN)."
  (let ((remote (buffer-remote buffer))
        (copy (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
    (start-remote-rest
     (make-remote-rest-job buffer remote :resume (remote-file-arrival remote)
                           :safe (tuatara.io:safe-visit-p buffer) :path (remote-file-path remote) :copy copy
                           :directory (remote-file-directory remote) :fd (tuatara.io:open-for-writing copy)))
    (message "Going on reading ~a from where it stopped" (buffer-remote-name buffer))))

(defun remote-read-whole (buffer)
  "Read the file on another machine BUFFER visits a copy of again, whole, in
the background, into a new copy that takes the old one's place; then the
buffer is read again from it, one step that undo takes back."
  (let* ((old (buffer-remote buffer))
         (remote (make-remote-file (remote-file-host old) (remote-file-path old)))
         (job (make-remote-read-job buffer remote (tuatara.io:safe-visit-p buffer) :again)))
    (setf (remote-file-trusted remote) (remote-file-trusted old)
          (remote-read-job-directory job) (remote-file-directory old))
    (tuatara.runtime:start-job-thread job #'read-remote-copy :name "tuatara remote read")
    (take-in-soon job *save-wait* (format nil "Reading ~a again" (buffer-remote-name buffer)))))

(defun remote-read-again-in (buffer job)
  "Put the new copy JOB read in the place of the one BUFFER visits, and read BUFFER again from it."
  (let ((remote (buffer-remote buffer)) (new (remote-read-job-remote job)) (copy (remote-read-job-copy job)))
    (cond ((and (null copy) (eq :directory (remote-read-job-kind job)))
           (message "~a is a directory on the server now" (buffer-remote-name buffer)))
          ((null copy)
           (message "~a is not on the server any more" (buffer-remote-name buffer)))
          (t (tuatara.io:rename-path copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)) :replace t)
             (when (remote-file-arrival remote)
               ;; the text before had parts that never came: not to be had back by undo
               (remote-arrival-over buffer)
               (tuatara.io:note-disk-status buffer :stale))
             (tuatara.buffer:widen-buffer buffer)
             ;; read from the new copy here, not from the server again
             (let ((said (let ((reread (tuatara.buffer:buffer-local buffer :reread)))
                           (setf (tuatara.buffer:buffer-local buffer :reread) nil)
                           (unwind-protect (nth-value 1 (reload-buffer buffer))
                             (setf (tuatara.buffer:buffer-local buffer :reread) reread)))))
               (setf (remote-file-attributes remote) (remote-file-attributes new)
                     (remote-file-sum remote) (remote-file-sum new)
                     (remote-file-sent remote) (tuatara.buffer:buffer-content-number buffer))
               (when (remote-file-directory remote)
                 (note-cache-entry (remote-file-directory remote)
                                   :facts (remote-copy-facts (remote-file-attributes new)
                                                             (tuatara.io:native (tuatara.buffer:buffer-file buffer))
                                                             :all)))
               (tuatara.buffer:buffer-mark-saved buffer)
               (parse-afresh buffer)
               (message "Read ~a again~@[; ~a~]" (buffer-remote-name buffer) said))))))

;;; Joined to the rest of the editor

(defun remote-edit-refusal (buffer edits)
  "Before-edit function: refuse an edit of BUFFER while its file is arriving."
  (declare (ignore edits))
  (when (tuatara.io:buffer-arriving-p buffer)
    (refuse "~a has not all arrived, so it cannot be changed yet" (tuatara.buffer:buffer-name buffer))))

(defun remote-mode-line (editor buffer)
  "What the mode line says of a buffer whose file stopped arriving before all
of it came, a state of the buffer; a transfer running shows as any job does."
  (declare (ignore editor))
  (when (and (tuatara.io:buffer-arriving-p buffer) (not (remote-arrival-running-p buffer)))
    "incomplete"))

(defun install-remote-files ()
  "Have the copies of files on other machines sent there when saved, refused a
save when they are evidence, and a large one shown as it arrives."
  (pushnew 'remote-save-refusal *save-refusals*)
  (pushnew 'remote-edit-refusal tuatara.buffer:*before-edit-functions*)
  (pushnew 'remote-arrival-tick *tick-functions*)
  (pushnew 'remote-mode-line *mode-line-functions*)
  (pushnew 'remote-after-save *after-save-functions*)
  (pushnew 'close-remote-links *exit-functions*))
