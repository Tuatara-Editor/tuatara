;;;; lisp/files/evidence.lisp --- Files of evidence opened safely, and what is said of them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file that *EVIDENCE-DIRECTORIES* marks, or may mark, opens safely however it
;;;; is opened. The disk is asked as the file is opened (EVIDENCE-MARK); an open
;;;; buffer's answer is kept (BUFFER-EVIDENCE-MARK) until what counts as evidence
;;;; may have changed (EVIDENCE-GENERATION), and a file that is evidence by then
;;;; turns read-only. That nothing is written is told apart from this, anew for
;;;; each write (PLACE-MARK-OF).

(in-package #:tuatara.defaults)

;;; Whether a file is evidence

(defun remote-name-mark (name &optional also)
  "The PLACE-MARK that keeps NAME, a file on another machine (/ssh:HOST:/path), told
by its name alone, nothing asked of the server: by the entries of
*EVIDENCE-DIRECTORIES* as written, and by ALSO, further paths of theirs there,
each (PATH . KEPT-ENTRY). An entry for the root there, /ssh:HOST:/, keeps every
name on HOST. NIL when it is kept by none."
  (let ((kept (kept-places-now)))
    (when kept
      (let* ((entries (kept-places-entries kept))
             (paths (append also (loop for entry in entries
                                       when (eq :remote (kept-entry-kind entry))
                                         collect (cons (kept-entry-name entry) entry)))))
        (or (handler-case
                (flet ((marked (directory &optional (paths paths))
                         (let ((entry (or (cdr (find-if (lambda (path) (path-matches-p (car path) directory)) paths))
                                          (find-if (lambda (entry) (pattern-marks-p entry directory)) entries))))
                           (and entry (make-place-mark :marked directory (kept-entry-given entry))))))
                  (let ((name (nfc-name name)))
                    (or (map-names-up (tuatara.io:without-end-slash name) #'marked)
                        ;; the root there, which going up ends short of; a * as an entry's last name is some
                        ;; directory in it, never itself
                        (let ((paths (remove-if (lambda (path) (uiop:string-suffix-p (car path) "/*")) paths)))
                          (marked (concatenate 'string (subseq name 0 (remote-prefix-length name)) "/") paths)))))
              ;; an expression given up on
              (error (e) (make-place-mark :failed name nil (princ-to-string e))))
            (let ((entry (find :unread entries :key #'kept-entry-kind)))
              (and entry (make-place-mark :unread "/" (kept-entry-given entry) (kept-entry-why entry)))))))))

(defun evidence-mark (path &key follow)
  "The PLACE-MARK by which the file or directory at PATH is evidence, or may be, or
NIL: by its path and where it really is, a link at its end judged by its own
place, with FOLLOW by where it leads too. The other names of a file are not
looked for (SECOND-NAME-OF-EVIDENCE). A drive that does not answer is not waited
for, and what leads through it counts for nothing here. A path on another machine
is told by its name alone (REMOTE-NAME-MARK). NIL at once when
*EVIDENCE-DIRECTORIES* names nothing."
  (when (and path (kept-places-now))
    (if (remote-name-p path)
        (remote-name-mark path)
        (place-mark-of (tuatara.io:native (tuatara.io:expand-path path)) :follow follow :wait nil))))

(defun evidence-path-p (path &key follow)
  "True when the file or directory at PATH is evidence, or may be (EVIDENCE-MARK,
FOLLOW as there). Two values then: the evidence directory it is in, a native name
ending in /, or the root, /, while that cannot be told, and the entry of
*EVIDENCE-DIRECTORIES* it is by, as written."
  (let ((mark (evidence-mark path :follow follow)))
    (and mark
         (values (if (eq :marked (place-mark-kind mark)) (tuatara.io:slash-ended (place-mark-directory mark)) "/")
                 (place-mark-entry mark)))))

(defun held-link-reason (mark)
  "What a link that is not followed is, in words, by MARK, the PLACE-MARK that keeps it."
  (format nil "~a, and to follow it changes its time of access"
          (case (place-mark-kind mark)
            (:marked "a link in evidence")
            (:second-name (format nil "another name of a link in the evidence directory ~a"
                                  (abbreviated-path (tuatara.io:slash-ended (place-mark-directory mark)))))
            (t (format nil "a link that may be evidence (~a)" (place-mark-words mark))))))

(defun link-in-evidence (path)
  "The first link on the way along PATH, its last name too, that lies in an evidence
directory, by where it really is, or NIL. To follow one is to read it, which
changes its time of access; none that lies there is read here. The links that
links outside lead to are on the way too. A link counts as well when a hard link
gives it another name in an evidence directory, or when it cannot be told
whether the directory it is in is one, but for those on the way to Tuatara's own
configuration, state and cache. An evidence directory that is itself a link in a
directory of yours is none: that link is no part of the evidence. As a second
value what the link is, words to put after \"is\". For a place on this machine.
Complexity: a look at each name on the way, once a directory is named as
evidence; for a link of several names the evidence is gone through."
  (when (and (kept-places-now) (not (remote-name-p path)))
    (tuatara.io:with-places-looked-at-once ()
      ;; a .. taken out of the text, as names are shown, and taken as the system does, after a link before it
      (let* ((given (name-from-root (tuatara.io:expand-path path))) (shown (absolute-native given)))
        (multiple-value-bind (link mark) (held-link shown)
          (unless (or link (string= shown given)) (setf (values link mark) (held-link given)))
          (and link (values link (held-link-reason mark))))))))

(defun check-no-link-in-evidence (path)
  "Refuse to go by PATH when a link on the way is, or may be, evidence
\(LINK-IN-EVIDENCE)."
  (multiple-value-bind (link reason) (link-in-evidence path)
    (when link (refuse "~a is ~a: open what it leads to, by its own path" (abbreviated-path link) reason))))

(defmethod tuatara.io:host-check-visiting ((host defaults-host) path)
  "Refuse PATH when it goes by a link in evidence (CHECK-NO-LINK-IN-EVIDENCE)."
  (check-no-link-in-evidence path))

(defmethod tuatara.io:host-links-unread-reason ((host defaults-host) directory)
  "No link in an evidence directory is read, nor any while it cannot be told what is
evidence (EVIDENCE-MARK). A link elsewhere is not followed when one on its way is,
or may be, evidence, itself by a second name too (LINK-IN-EVIDENCE). Complexity:
that of one look at DIRECTORY's place."
  (let ((mark (evidence-mark directory)))
    (if mark
        (held-link-reason mark)
        (values nil (and (kept-places-now)
                         (lambda (path led)
                           (multiple-value-bind (link reason) (link-in-evidence path)
                             (and link
                                  (format nil "~:[~;a link that leads to ~]~a" (or led (string/= link path))
                                          reason)))))))))

(defun second-name-of-evidence (stamp path)
  "The PLACE-MARK of the file at PATH, whose stamp is STAMP, when it has another name
that is or may be in an evidence directory (SECOND-NAME-MARK), or NIL."
  (let ((kept (kept-places-now)))
    (when (and kept stamp (several-names-p stamp))
      (handler-case (second-name-mark (places-look-now kept) stamp path)
        (error (e) (make-place-mark :second-name nil nil (princ-to-string e)))))))

(defun may-be-evidence-p (path)
  "True when the file at PATH is or may be evidence (EVIDENCE-MARK), the file a link
leads to counting, or has another name that is or may be in an evidence
directory: what no view of *FILE-VIEWS* reads in place."
  (and (evidence-reason path nil t) t))

(defun evidence-reason (path &optional stamp look)
  "Why the file at PATH, a full native name, opens safely as evidence, a phrase, or
NIL, and as a second value the kind of reason (TUATARA.IO:SAFE-VISIT-KIND):
:EVIDENCE when it is in an evidence directory, links followed; :HELD when whether
it is cannot be told, as while an entry cannot be read; :SECOND-NAME when, by its STAMP, it has another name
that may be in one. With LOOK and no STAMP, its stamp is looked at, only once
its path has shown it is in none: looking reads the links on the way, which
changes their access times."
  (tuatara.io:with-places-looked-at-once ()
    (let ((mark (evidence-mark path :follow t)))
      (cond ((and mark (eq :marked (place-mark-kind mark)))
             (values (let ((*print-pretty* nil))
                       (format nil "it is in the evidence directory ~a (*evidence-directories*: ~s)"
                               (abbreviated-path (tuatara.io:slash-ended (place-mark-directory mark)))
                               (place-mark-entry mark)))
                     :evidence))
            (mark (values (format nil "it may be evidence: ~a" (place-mark-words mark)) :held))
            ((and (kept-places-now) (not (remote-name-p path))
                  (second-name-of-evidence (or stamp (and look (tuatara.io:path-stamp path :failure nil))) path))
             (values *second-name-words* :second-name))))))

(defun evidence-kind-p (kind)
  "True when KIND, the kind of reason a file opened safely for
\(TUATARA.IO:SAFE-VISIT-KIND), says that it was evidence, or had another name that
might be, when it opened: it stays opened safely whatever becomes of its name."
  (and (member kind '(:evidence :second-name)) t))

(defun evidence-writing-refused (operation path)
  "The WRITING-REFUSED, not signalled, for OPERATION (a verb phrase, \"save\") on
PATH, a place that is kept from being written, or NIL: told by PATH and where it
is (EVIDENCE-MARK), before anything is begun. The write itself asks more."
  (let ((mark (evidence-mark path)))
    (and mark
         (make-condition 'tuatara.io:writing-refused
                         :operation operation
                         :path (abbreviated-path
                                (tuatara.io:clean-path (tuatara.io:native (tuatara.io:expand-path path))))
                         :reason (place-mark-words mark)))))

(defun evidence-refusal (operation path)
  "The words refusing OPERATION (a verb phrase, \"save\") on PATH, a place that is
kept from being written, as every refusal says them, or NIL
\(EVIDENCE-WRITING-REFUSED)."
  (let ((refused (evidence-writing-refused operation path)))
    (and refused (princ-to-string refused))))

;;; Buffers of evidence

(defvar *evidence-answers-came* nil
  "True when an answer of BUFFER-EVIDENCE-MARK worked out in the background has
come since EVIDENCE-TICK last looked at the buffers.")

(defun buffer-evidence-mark (buffer)
  "The PLACE-MARK by which BUFFER's file is or may be evidence (EVIDENCE-MARK, links
followed), or NIL: worked out once for each file it visits and generation of
what counts as evidence (EVIDENCE-GENERATION), so that it may be asked at every
redisplay. On the editor's thread, a file on a drive of another machine
\(PATH-MOUNT-CLASS) is looked at in the background: :LOOKING meanwhile, which
counts as evidence too. NIL at once when *EVIDENCE-DIRECTORIES* names nothing."
  (when *evidence-directories*
    (let ((file (tuatara.buffer:buffer-file buffer))
          (kept (tuatara.buffer:buffer-local buffer :evidence))
          ;; read before the answer is worked out, so that a change meanwhile has it worked out again
          (generation (evidence-generation)))
      (cond ((null file) nil)
            ((and kept (eql (first kept) generation) (equal (second kept) file)) (cddr kept))
            (t (let* ((native (tuatara.io:native file)) (kept (list* generation file :looking)) (editor *editor*))
                 (setf (tuatara.buffer:buffer-local buffer :evidence) kept)
                 (if (and (tuatara.command:on-editor-thread-p) (not (remote-name-p native))
                          (eq (path-mount-class native) :remote))
                     (tuatara.runtime:make-guarded-thread
                      (lambda ()
                        (setf (cddr kept) (evidence-mark native :follow t)
                              *evidence-answers-came* t)
                        (when editor (wake-editor editor)))
                      :name "tuatara evidence of a file")
                     (setf (cddr kept) (evidence-mark native :follow t)))
                 (cddr kept)))))))

(defun buffer-evidence (buffer)
  "The evidence directory BUFFER's file is in, a native name ending in /, links
followed, and the entry of *EVIDENCE-DIRECTORIES* that names it, as written; NIL
when it is in none, or that is not known yet. Kept with the buffer, so it may
be asked at every redisplay."
  (let ((mark (buffer-evidence-mark buffer)))
    (and mark (not (eq mark :looking)) (eq :marked (place-mark-kind mark))
         (values (tuatara.io:slash-ended (place-mark-directory mark)) (place-mark-entry mark)))))

(defun evidence-mode-line (editor buffer)
  "Mode line function, just before the buffer's name, in :mode-line-evidence: that
whether BUFFER's file is evidence cannot be told, and why. The setting is unread
while an entry of *EVIDENCE-DIRECTORIES* cannot be read, said in the buffer
telling of the init file too (SHOW-INIT-FILE-REPORT)."
  (declare (ignore editor))
  (let* ((mark (buffer-evidence-mark buffer))
         (words (if (and *evidence-directories* (tuatara.buffer:buffer-local buffer :tells-of-init-file)
                         (evidence-problems-words))
                    " Evidence: setting unread "
                    (and mark (not (eq mark :looking))
                         (case (place-mark-kind mark)
                           (:marked nil)
                           (:unread " Evidence: setting unread ")
                           (t " Evidence: not known "))))))
    (and words (list words :mode-line-evidence))))

(defun evidence-elsewhere-p (buffer)
  "True when BUFFER's file, wherever it is named, has another name that is or
may be in an evidence directory (SECOND-NAME-OF-EVIDENCE): it stays opened
safely, as evidence does."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (and file (second-name-of-evidence (tuatara.io:buffer-file-stamp buffer) (tuatara.io:native file)) t)))

(defun evidence-buffer-p (buffer)
  "True when BUFFER's file is or may be evidence, or has another name that is or may
be (BUFFER-EVIDENCE-MARK, EVIDENCE-ELSEWHERE-P)."
  (and (or (buffer-evidence-mark buffer) (evidence-elsewhere-p buffer)) t))

(defun end-safe-visit-words (buffer)
  "What is said of ending BUFFER's safe visit: how to (\\[end-safe-visit]), or
that a file of evidence stays opened safely."
  (if (evidence-buffer-p buffer)
      "it stays so, being evidence"
      (substitute-command-keys "\\[end-safe-visit] opens it as usual")))

(defun evidence-problems-words ()
  "What is wrong with entries of *EVIDENCE-DIRECTORIES*, a sentence for each that
cannot be read."
  (let ((kept (kept-places-now)))
    (loop for entry in (and kept (kept-places-entries kept))
          when (eq :unread (kept-entry-kind entry))
            collect (format nil "The entry ~a of *evidence-directories* cannot be read, and every file counts as ~
                                 evidence until it is mended: ~a"
                            (entry-shown (kept-entry-given entry)) (kept-entry-why entry)))))

;;; Files that become evidence while they are open

(defvar *evidence-seen* '()
  "What EVIDENCE-TICK saw when the buffers were last looked at: the entries
\(KEPT-PLACES), the generation, and when the drives mounted were read.")

(defun hold-buffer (buffer mark)
  "Make BUFFER, opened as usual, read-only as its file is or may be evidence now by
MARK, and say so."
  (setf (buffer-read-only-p buffer) t
        ;; told apart from a buffer you made read-only, to be given back
        (tuatara.buffer:buffer-local buffer :held-as-evidence) (not (eq :marked (place-mark-kind mark))))
  (message "~a is ~a now: read-only, and nothing is written there" (tuatara.buffer:buffer-name buffer)
           (if (eq :marked (place-mark-kind mark))
               (format nil "in the evidence directory ~a"
                       (abbreviated-path (tuatara.io:slash-ended (place-mark-directory mark))))
               "or may be in an evidence directory")))

(defun release-buffer (buffer)
  "Have BUFFER visit its file as usual again when it was held only while it could not
be told whether the file is evidence, and nothing else makes it open safely."
  (let ((native (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
    (cond ((shiftf (tuatara.buffer:buffer-local buffer :held-as-evidence) nil)
           ;; it was editable when it was held
           (unless (tuatara.io:safe-visit-p buffer) (setf (buffer-read-only-p buffer) nil)))
          ((and (tuatara.io:safe-visit-p buffer) (eq :held (tuatara.io:safe-visit-kind buffer))
                (not (remote-name-p native)) (not (eq :remote (path-mount-class native)))
                (null (visit-safely-reason native (tuatara.io:buffer-file-stamp buffer))))
           (visit-as-usual buffer)))))

(defun follow-drives-later (kept)
  "Have the entries of KEPT that lead through drives of other machines followed there
in the background, on each drive that answers, so that what a link there marks
on this machine is known before a file is opened, and not at the first write
alone."
  (when (some (lambda (mount) (eq :remote (tuatara.io:mount-type-class (or (fourth mount) "")))) (mounts-shown))
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       (let ((look (take-places-look kept)))
         (dolist (mount (remove-duplicates (mapcar #'fourth (unsettled-entries look)) :test #'equal))
           (when (far-drive-answers-p kept (third mount)) (follow-waiting look mount)))))
     :name "tuatara evidence drives")))

(defun evidence-tick (editor)
  "Tick function: once *EVIDENCE-DIRECTORIES* has changed, say what is wrong with its
entries. Once what counts as evidence may have changed
\(EVIDENCE-GENERATION, a drive mounted), or an answer worked out in the background
has come, make each buffer whose file is or may be evidence now, opened as usual
before, read-only, and one held only until that could be told as it would be
otherwise. Nothing is written there in any case. The setting is taken as changed
when changed in place too.
Complexity: constant while nothing changed; then a question for each buffer."
  (declare (ignore editor))
  (when (or *evidence-directories* *evidence-seen*)
    (let* ((kept (kept-places-now)) (came (shiftf *evidence-answers-came* nil))
           (mounted (and kept (mounts-read-at)))
           (before *evidence-seen*))
      (unless (eq kept (first before))
        (dolist (words (evidence-problems-words)) (message "~a" words)))
      (unless (eql mounted (third before)) (next-evidence-generation))
      (when (and kept (not (and (eq kept (first before)) (eql mounted (third before))))) (follow-drives-later kept))
      (let ((generation (evidence-generation)))
        (setf *evidence-seen* (and kept (list kept generation mounted)))
        (unless (and (eql generation (second before)) (not came))
          (tuatara.io:with-places-looked-at-once ()
            (dolist (buffer (copy-list tuatara.buffer:*buffers*))
              (when (tuatara.buffer:buffer-file buffer)
                (let ((mark (buffer-evidence-mark buffer)))
                  (cond ((eq mark :looking)) ; told of when its answer comes
                        ((null mark) (release-buffer buffer))
                        ((not (or (tuatara.io:safe-visit-p buffer) (buffer-read-only-p buffer)))
                         (hold-buffer buffer mark)))))))))))
  nil)

;;; The entries, and what self-check says of them

(defun unread-links-words (look entry)
  "The words saying that the way of ENTRY, a KEPT-ENTRY, goes by links in evidence,
which are not read, by LOOK, or NIL: what they lead to is not marked by it."
  (let ((links (loop for (of link) in (places-look-unread-links look) when (eq of entry) collect link)))
    (and links
         (format nil (if (rest links)
                         "its way goes by the links ~a, which are in evidence and are not read: name where they lead ~
                          by their own paths"
                         "its way goes by the link ~a, which is in evidence and is not read: name where it leads by ~
                          its own path")
                 (names-shown (sort links #'string<) :most 3 :name-of #'abbreviated-path :separator :words)))))

(defun evidence-entries ()
  "The entries of *EVIDENCE-DIRECTORIES* as they are read, in order, to look for the
directories they mark: each a list of keys and values. :ENTRY is the entry as
written. :KIND is :PATH, :PATTERN (one with ** in it, a name or a regular
expression), :REMOTE (one on another machine, told as a file there is opened or
written) or :UNREAD (every file is evidence until it is mended). :WHY says, in
words, why one is unread, or by which links in evidence the way of another goes,
as they are not read and what they lead to is not marked; else NIL. :PLACES are directories of this
machine: for a path those it marks as far as is known, there now or not; for a
pattern those to look below. :ANYWHERE is true for a pattern that names no
directory to look below, so that it may match anywhere. :MARKS is a function of
a directory's native name, :MARKED when this entry marks it, :FAR when it is on
a drive of another machine, which may not answer, else NIL; it looks at nothing
on the disk, and signals an error when an expression takes too long. :WAITING is
the drive of another machine the entry leads through that has not been looked
at, or NIL. Looks at the disk, so it is called in the background; an error when
the drives mounted cannot be told."
  (let* ((kept (kept-places-now)) (look (and kept (take-places-look kept))))
    (loop for entry in (and kept (kept-places-entries kept))
          collect
          (let ((given (kept-entry-given entry)))
            (list :entry given
                  :kind (kept-entry-kind entry)
                  :why (or (kept-entry-why entry) (unread-links-words look entry))
                  :places (case (kept-entry-kind entry)
                            (:path (loop for mark in (alexandria:hash-table-values (kept-places-marks kept))
                                         when (equal given (place-mark-entry mark))
                                           collect (tuatara.io:slash-ended (place-mark-directory mark))))
                            (:pattern (if (kept-entry-parts entry)
                                          (loop for (real nil of) in (places-look-starts look)
                                                when (eq of entry) collect (tuatara.io:slash-ended real))
                                          (list "/"))))
                  :anywhere (and (eq :pattern (kept-entry-kind entry)) (null (kept-entry-parts entry)))
                  :marks (lambda (directory)
                           (let* ((place (tuatara.io:without-end-slash directory)) (mark (named-mark look place)))
                             (cond ((far-mount look place) :far)
                                   ((and mark (equal given (place-mark-entry mark))) :marked))))
                  :waiting (let ((waiting (find entry (unsettled-entries look) :key #'first)))
                             (and waiting (third (fourth waiting)))))))))

(defun evidence-self-check-lines ()
  "What \\[self-check] says of *EVIDENCE-DIRECTORIES*, a line each: none (off), or how
many entries it has, and those that cannot be read or go by a link in evidence
\(EVIDENCE-ENTRIES)."
  (let* ((kept (kept-places-now)) (entries (and kept (kept-places-entries kept))))
    (flet ((line (given kind why)
             (and why
                  (format nil "  ~a: ~:[~;cannot be read, every file evidence until it is mended: ~]~a"
                          (entry-shown given) (eq :unread kind) why))))
      (if (null kept)
          (list "Evidence directories: none (off)")
          (cons (format nil "Evidence directories: ~:d entr~:@p (*evidence-directories*)" (length entries))
                (remove nil
                        (handler-case (loop for entry in (evidence-entries)
                                            collect (line (getf entry :entry) (getf entry :kind) (getf entry :why)))
                          (error (e)
                            (cons (format nil "  they could not be looked for, and nothing is written until they ~
                                               can: ~a" e)
                                  (loop for entry in entries
                                        collect (line (kept-entry-given entry) (kept-entry-kind entry)
                                                      (kept-entry-why entry))))))))))))

(defun install-evidence ()
  "Have the mode line say when it cannot be told whether a file is evidence, and the
buffers of files that become evidence made read-only."
  (pushnew 'evidence-mode-line *mode-line-name-functions*)
  (pushnew 'evidence-tick *tick-functions*))
