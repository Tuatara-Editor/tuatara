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
  "Where a rimu list of a directory on another machine reads it: HOST, as ssh
takes it; EVIDENCE, true once a directory it listed was found to be evidence
\(REMOTE-EVIDENCE-WORDS)."
  (host "" :type string :read-only t :documentation "The machine SOURCE lists directories of, as ssh takes it.")
  (evidence nil :documentation "True once a directory SOURCE listed was found to be evidence."))

(defun remote-listed (name attributes &optional target target-attributes)
  "An entry of a directory on another machine, NAME with ATTRIBUTES
\(SFTP-TAKE-ATTRIBUTES), as rimu lists one (TUATARA.IO:LISTED); for a link,
TARGET, what it holds, and TARGET-ATTRIBUTES, those of where it leads (NIL:
nowhere)."
  (tuatara.io:make-listed name (tuatara.text:string-octets name) (remote-stamp attributes)
                          (or (getf attributes :size) 0) nil target
                          (and target-attributes (remote-stamp target-attributes))))

(defun remote-link-details (host directory names)
  "For each of NAMES, links in DIRECTORY on HOST, a path ending in /, what it
holds and the attributes of where it leads (NIL: nowhere), as a list of
\(TARGET . ATTRIBUTES). The requests go to the server a lot at a time."
  (call-with-sftp
   host directory "examine"
   (lambda (link)
     (let ((answers (sftp-ask-each link
                                   (loop for name in names
                                         for path = (concatenate 'string directory name)
                                         collect (list :readlink (list path))
                                         collect (list :stat (list path)))
                                   directory "examine")))
       (loop for (readlink stat) on answers by #'cddr
             collect (cons (remote-link-target readlink) (remote-link-attributes stat)))))))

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
  (cond ((and (consp answer) (eq (car answer) :attrs)) (cdr answer))
        ((typep answer 'sftp-refusal) (if (remote-missing-p answer) nil (error answer)))
        (t (tuatara.frontend:malformed "an answer of another kind where attributes were asked for"))))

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
                   (links (remove-if-not (lambda (entry) (eq :link (remote-kind (cdr entry)))) entries))
                   (details (remote-link-details host path (mapcar #'car links)))
                   (here (list :permissions #o40755)))
              (make-rimu-listing
               dir
               (coerce (list* (remote-listed "." here) (remote-listed ".." here)
                              ;; the links are some of the entries, in order, their details in step
                              (mapcar (lambda (entry)
                                        (if (eq entry (first links))
                                            (let ((detail (pop details)))
                                              (pop links)
                                              (remote-listed (car entry) (cdr entry) (or (car detail) "") (cdr detail)))
                                            (remote-listed (car entry) (cdr entry))))
                                      entries))
                       'simple-vector)
               nil
               (and cut (format nil "only the first ~:d entries are listed" *sftp-most-listed*))))))
      ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
        (make-rimu-listing directory (vector) nil (princ-to-string condition))))))

(define-setting *remote-preview-size-limit* (* 20 1000 1000)
  "The most octets a file on another machine may hold to be shown in the preview
of its list (\\<rimu-mode>\\[list-toggle-preview]).
All of it has to come from the server first. The preview of a larger one says
so. Raise it on a fast link to preview larger files; lower it on a slow one.
- a size: a whole number of octets, or words such as \"50M\"; 20 MB as standard."
  :values (octets 0 *))

(defmethod rimu-source-listing ((source remote-rimu-source) directory)
  "The directory as the server lists it (REMOTE-RIMU-LISTING)."
  (remote-rimu-listing source directory))

(defmethod rimu-source-call-with-entry ((source remote-rimu-source) directory octets function &key cancel)
  "The file read from the server into a copy here readable by you alone, gone
when FUNCTION returns. Refused for a file of evidence, which is not read unasked,
and one larger than *REMOTE-PREVIEW-SIZE-LIMIT*."
  (multiple-value-bind (host path)
      (remote-name-parts (concatenate 'string directory (tuatara.text:octets-string octets)))
    (let ((*remote-cancel* cancel))
      (let ((evidence (or (remote-rimu-source-evidence source) (remote-evidence-words host path))))
        (when evidence
          (refuse "not previewed, as it is evidence~@[: ~a~]" (and (stringp evidence) evidence))))
      (let ((dir (new-private-directory (private-cache-directory "remote/"))))
        (unwind-protect
             (multiple-value-bind (fd copy)
                 (tuatara.io:create-free-file dir (lambda (n) (declare (ignore n)) "preview"))
               (unwind-protect
                    (handler-case (remote-download host path fd :most *remote-preview-size-limit*)
                      (remote-too-large (condition)
                        (refuse "Too large to preview: ~a, the limit is ~a (*remote-preview-size-limit*). ~
                                 RET opens all of it"
                                (octets-words (remote-too-large-size condition))
                                (octets-words *remote-preview-size-limit*))))
                 (sb-posix:close fd))
               (tuatara.io:call-with-file copy function))
          (delete-private-directory dir))))))

(defmethod rimu-source-open ((source remote-rimu-source) buffer entry)
  "A directory listed in its place; a file read from the server and visited as
\\[find-file] visits one, safely when the list was opened safely."
  (let ((path (rimu-path (rimu-list-directory buffer) entry)))
    (if (rimu-directory-p entry)
        (rimu-enter buffer (tuatara.io:slash-ended path))
        (visit-path path :safe (tuatara.io:safe-visit-p buffer)))))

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

(defun remote-rimu-list (directory)
  "The rimu list of DIRECTORY, a directory on another machine as
REMOTE-DIRECTORY-NAME writes it, there is, else a new one, opened safely
when the directory is evidence by its name (EVIDENCE-PATH-P), and once read
when it is found to be by the server's word (REMOTE-RIMU-LISTING)."
  (or (find-if (lambda (buffer)
                 (and (rimu-list-p buffer)
                      (remote-rimu-source-p (rimu-source buffer))
                      (not (tuatara.buffer:buffer-local buffer 'rimu-preview-buffer))
                      (equal (rimu-list-directory buffer) directory)))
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

(defun remote-or-local-kind (name)
  "What NAME, here or on another machine, names, a link not followed:
:DIRECTORY, :FILE, :LINK or :OTHER; NIL when nothing is there."
  (if (remote-name-p name)
      (multiple-value-bind (host path) (remote-name-parts name)
        (let ((attributes (remote-attributes host path :follow nil)))
          (and attributes (or (remote-kind attributes) :other))))
      (local-kind-word (tuatara.io:path-kind name :follow nil))))

(defun local-kind-word (kind)
  "KIND, as TUATARA.IO:PATH-KIND says what a file here is, as the kind of one on
another machine: :DIRECTORY, :FILE, :LINK or :OTHER; NIL for NIL."
  (case kind
    ((nil) nil)
    (:directory :directory)
    (:regular :file)
    (:symlink :link)
    (t :other)))

(defun remote-or-local-entries (directory)
  "The entries of DIRECTORY, here or on another machine, . and .. left out, as
a list of (NAME KIND SIZE): KIND as REMOTE-OR-LOCAL-KIND says it, a link not
followed. Refused when the server lists more than *SFTP-MOST-LISTED*, or a
name no entry can have (TUATARA.IO:ENTRY-NAME-P)."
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
      (loop for (name nil size own) in (tuatara.io:directory-entries directory)
            collect (list name (local-kind-word own) size))))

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
                                     (lambda (n) (format nil ".~a.~d.part" (tuatara.io:native-file-name to) n)))
      (let ((done nil))
        (unwind-protect
             (progn (unwind-protect (remote-download host path fd :room temporary :most most) (sb-posix:close fd))
                    (tuatara.io:rename-path temporary to)
                    (setf done t))
          (unless done
            (ignoring-errors-reported ("taking away ~a" temporary) (tuatara.io:remove-file temporary))))))))

(defun remote-upload-from (from to expected &key keep-permissions)
  "Send the file FROM, here, as TO on another machine (REMOTE-UPLOAD), with
FROM's permissions when KEEP-PERMISSIONS is true. EXPECTED is given the
attributes of what is at TO, NIL for nothing, and gives the reason to refuse,
or NIL to go on."
  (multiple-value-bind (host path) (remote-name-parts to)
    (let ((fd (tuatara.io:open-for-reading from nil :accept '(:regular))))
      (unwind-protect
           (let ((stamp (tuatara.io:fd-stamp fd from)))
             (apply #'remote-upload host path fd (tuatara.io:stamp-size stamp) :expected expected
                    (and keep-permissions (list :permissions (logand (tuatara.io:stamp-mode stamp) #o777)))))
        (sb-posix:close fd)))))

(defun remote-copy-up (from to)
  "Copy the file FROM, here, to TO, a new name on another machine, with
FROM's permissions, never over a file there (REMOTE-UPLOAD)."
  (remote-upload-from from to (lambda (attributes) (and attributes "a file of that name is there"))
                      :keep-permissions t))

(defun remote-send-file (from to)
  "Write the file FROM, here, as TO on another machine, over a file of that
name there, never over a directory or anything else (REMOTE-UPLOAD): what an
export made from a file there is sent back beside it as."
  (remote-upload-from from to (lambda (attributes)
                                (and attributes (not (eq (remote-kind attributes) :file))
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
        (:link (values nil (format nil "~a is a symbolic link: not read" shown)))
        (:file (if (> (or (getf attributes :size) 0) most-octets)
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
between two on other machines through a private copy here, deleted after."
  (cond ((not (and (remote-name-p from) (remote-name-p to)))
         (if (remote-name-p from) (remote-copy-down from to) (remote-copy-up from to)))
        (t (let ((directory (new-private-directory (private-cache-directory "remote/"))))
             (unwind-protect
                  (let ((copy (tuatara.io:path-join directory "copy")))
                    (remote-copy-down from copy)
                    (remote-copy-up copy to))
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
    (:file (remote-copy-file from to))
    (t (funcall skip from (if (eq kind :link) "a link" "neither a file nor a directory")))))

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
  (when (evidence-rules)
    (multiple-value-bind (host path) (remote-name-parts name)
      (labels ((check (names)
                 (multiple-value-bind (directory entry) (remote-evidence host names)
                   (when directory
                     (error 'tuatara.io:writing-refused :operation operation :path name
                            :reason (evidence-words directory entry)))))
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

(defun remote-ssh-user (host)
  "The account name ssh logs in as on HOST, as its configuration gives it (ssh -G), or
NIL when it says none. ssh -G reaches no machine, but is a program run on the
thread asking: not for the editor's own thread."
  (let ((program (and (not (host-refusal host)) (system-ssh))))
    (and program (cdr (assoc "user" (ssh-settings program host) :test #'string=)))))

(defun remote-same-account-p (from-host to-host)
  "True when FROM-HOST and TO-HOST, as ssh takes them, reach one account on one
machine: the same name, or one machine (SSH-MACHINE) and the same user there
\(REMOTE-SSH-USER)."
  (or (string= from-host to-host)
      (and (string= (ssh-machine from-host) (ssh-machine to-host))
           (let ((user (remote-ssh-user from-host)))
             (and user (equal user (remote-ssh-user to-host)))))))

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

(defun remote-tree-size (host directory &key wanted)
  "The octets the files in DIRECTORY on HOST, a path ending in /, and under it
take, hidden ones too, read a directory at a time through the connection to
HOST (REMOTE-LISTING), nothing run there. Links are not followed. SFTP tells
of no file's identity nor drive, so a file with several names is counted once
for each, and a drive mounted below is counted in. A directory that cannot be
read, or lies more than *REMOTE-TREE-DEPTH* levels down, adds nothing; one of
more than *SFTP-MOST-LISTED* entries adds those listed; so does a name no
entry can have. The second value is true when none of that happened: every
directory below was read whole, and the sum leaves nothing out. WANTED, a
function of no arguments, is asked before each directory whether the sum is
still wanted:
NIL is given when it says no; it is asked too while the connection is waited
for, the wait ending once it says no (*REMOTE-CANCEL*). A connection lost or
not answering in time is signalled (TUATARA.IO:FILE-SYSTEM-ERROR)."
  (let ((total 0) (whole t) (pending (list (cons directory 0)))
        (*remote-cancel* (if wanted (lambda () (not (funcall wanted))) *remote-cancel*)))
    (loop while pending
          do (destructuring-bind (path . depth) (pop pending)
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
                           (:file (incf total (or (getf attributes :size) 0)))
                           (:directory (if (< depth *remote-tree-depth*)
                                           (push (cons (concatenate 'string path name "/") (1+ depth)) pending)
                                           (setf whole nil))))
                         (setf whole nil)))))))
    (values total whole)))
