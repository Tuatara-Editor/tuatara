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
each (PATH . KEPT-ENTRY). NIL when it is kept by none."
  (let ((kept (kept-places-now)))
    (when kept
      (let* ((entries (kept-places-entries kept))
             (paths (append also (loop for entry in entries
                                       when (eq :remote (kept-entry-kind entry))
                                         collect (cons (kept-entry-name entry) entry)))))
        (or (handler-case
                (map-names-up (tuatara.io:without-end-slash (nfc-name name))
                              (lambda (directory)
                                (let ((entry (or (cdr (find-if (lambda (path)
                                                                 (path-matches-p (car path) directory))
                                                               paths))
                                                 (find-if (lambda (entry) (pattern-marks-p entry directory))
                                                          entries))))
                                  (and entry (make-place-mark :marked directory (kept-entry-given entry))))))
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

(defun link-in-evidence (path)
  "The first link on the way along PATH, its last name too, that lies in an evidence
directory, or NIL: by where it really is. To follow one is to read it, which
changes its time of access; none that lies there is read here. The links that
links outside lead to are on the way too. An evidence directory that is itself a
link in a directory of yours is none: that link is no part of the evidence. For a
place on this machine.
Complexity: a look at each name on the way, once a directory is named as evidence."
  (let ((kept (kept-places-now)))
    (when (and kept (not (remote-name-p path)))
      (flet ((met (path)
               (map-path-places path
                                (lambda (place stamp)
                                  (and stamp
                                       (eq :symlink (tuatara.io:stamp-kind stamp))
                                       (let ((mark (evidence-mark (directory-above place))))
                                         (and mark (eq :marked (place-mark-kind mark)) place))))
                                :follow t
                                ;; what a pattern marks by its names is known by where it is from now on
                                :onward (lambda (whole) (named-mark (places-look-now kept) whole) nil)
                                :nowhere (constantly nil))))
        (tuatara.io:with-places-looked-at-once ()
          ;; a .. taken out of the text, as names are shown, and taken as the system does, after a link before it
          (let* ((given (name-from-root (tuatara.io:expand-path path))) (shown (absolute-native given)))
            (or (met shown) (and (string/= shown given) (met given)))))))))

(defun check-no-link-in-evidence (path)
  "Refuse to go by PATH when a link on the way is in an evidence directory
\(LINK-IN-EVIDENCE)."
  (let ((link (link-in-evidence path)))
    (when link
      (refuse "~a is a link in evidence, and to follow it changes its time of access: open what it leads to, by its ~
               own path" (abbreviated-path link)))))

(defmethod tuatara.io:host-check-visiting ((host defaults-host) path)
  "Refuse PATH when it goes by a link in evidence (CHECK-NO-LINK-IN-EVIDENCE)."
  (check-no-link-in-evidence path))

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

(defparameter *second-name-words*
  "it has more than one name, and one may be in an evidence directory (*evidence-directories*)"
  "The reason a file with another name that may be in an evidence directory
opens safely (EVIDENCE-REASON).")

(defun evidence-reason (path &optional stamp look)
  "Why the file at PATH, a full native name, opens safely as evidence, a phrase, or
NIL, and as a second value the kind of reason (TUATARA.IO:SAFE-VISIT-KIND):
:EVIDENCE when it is in an evidence directory, links followed; :HELD when whether
it is cannot be told, as while an entry cannot be read; :SECOND-NAME when, by its STAMP, it has another name that may
be in one. With LOOK and no STAMP, its stamp is looked at, only once its path has
shown it is in none: looking reads the links on the way, which changes their
access times."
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

(defun evidence-refusal (operation path)
  "The words refusing OPERATION (a verb phrase, \"save\") on PATH, a place that is
kept from being written, as every refusal says them, or NIL: told by PATH and
where it is (EVIDENCE-MARK), before anything is begun. The write itself asks more."
  (let ((mark (evidence-mark path)))
    (and mark
         (princ-to-string
          (make-condition 'tuatara.io:writing-refused
                          :operation operation
                          :path (abbreviated-path
                                 (tuatara.io:clean-path (tuatara.io:native (tuatara.io:expand-path path))))
                          :reason (place-mark-words mark))))))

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
  (let ((kept (kept-places-now)) (*print-pretty* nil))
    (loop for entry in (and kept (kept-places-entries kept))
          when (eq :unread (kept-entry-kind entry))
            collect (format nil "The entry ~s of *evidence-directories* cannot be read, and every file counts as ~
                                 evidence until it is mended: ~a"
                            (kept-entry-given entry) (kept-entry-why entry)))))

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

;;; What self-check says

(defparameter *evidence-self-check-directories* 20000
  "The most directories \\[self-check] looks through for those one entry of
*EVIDENCE-DIRECTORIES* names.")

(defun entry-directories-found (look entry)
  "The directories on disk that ENTRY, a KEPT-ENTRY, marks, native names ending in /,
and as a second value whether all were looked for. Those of a path are in LOOK.
For a pattern, at most *EVIDENCE-SELF-CHECK-DIRECTORIES*
directories are looked through below its front, no link followed, no drive of
another machine entered, nor a directory it marks."
  (let ((given (kept-entry-given entry)) (found '()) (whole t))
    (flet ((marked-p (directory)
             (let ((mark (named-mark look (tuatara.io:without-end-slash directory))))
               (and mark (equal given (place-mark-entry mark))))))
      (if (eq :path (kept-entry-kind entry))
          (dolist (mark (alexandria:hash-table-values (kept-places-marks (places-look-kept look))))
            (let ((directory (place-mark-directory mark)))
              (when (and (equal given (place-mark-entry mark)) (not (far-mount look directory))
                         (eq :directory (tuatara.io:path-kind directory :follow nil)))
                (push (tuatara.io:slash-ended directory) found))))
          (dolist (top (if (kept-entry-parts entry)
                           (loop for (real nil of) in (places-look-starts look) when (eq of entry) collect real)
                           (list "/")))
            (unless (walk-directory
                     (tuatara.io:slash-ended top)
                     (lambda (directory relative listed)
                       (let ((place (and listed (concatenate 'string directory (first listed) "/"))))
                         (cond ((null listed)
                                (when (and (string= relative "") (marked-p directory)) (push directory found))
                                t)
                               ((member directory found :test #'string=) nil)
                               ((not (and (fifth listed) (eq :directory (tuatara.io:stamp-kind (fifth listed))))) nil)
                               ((far-mount look (tuatara.io:without-end-slash place)) nil)
                               ((marked-p place) (push place found) nil)
                               (t t))))
                     :list (lambda (directory)
                             (ignoring-errors-reported ("listing ~a" directory)
                               (tuatara.io:directory-entries directory :stamps t :links nil :keep-times t)))
                     :no-pseudo t :limit *evidence-self-check-directories*)
              (setf whole nil)))))
    (values (sort (remove-duplicates found :test #'string=) #'string<) whole)))

(defun evidence-entry-line (look entry)
  "What \\[self-check] says of ENTRY, a KEPT-ENTRY: the directories it marks by
LOOK, or why it is not in force."
  (let ((*print-pretty* nil) (kind (kept-entry-kind entry)) (given (kept-entry-given entry)))
    (format nil "  ~s: ~a" given
            (case kind
              (:unread (format nil "cannot be read, every file evidence until it is mended: ~a" (kept-entry-why entry)))
              (:remote "on another machine, looked for as a file there is opened or written")
              (t (multiple-value-bind (found whole) (entry-directories-found look entry)
                   (format nil "~:[matches nothing~;~:*~a~]~:[ (not all looked through)~;~]~@[; ~a~]~@[; ~a~]"
                           (and found (format nil "~:d director~:@p, ~a" (length found)
                                              (names-shown found :most 3 :name-of #'abbreviated-path
                                                                 :separator :words)))
                           whole
                           (and (eq kind :pattern)
                                (format nil "a link it matches counts once it has been met~:[, and no file of several ~
                                             names is written, as it may match anywhere; give it :within~;~]"
                                        (kept-entry-parts entry)))
                           (let ((waiting (find entry (unsettled-entries look) :key #'first)))
                             (and waiting (format nil "it leads through the drive of ~a, which has not been looked at"
                                                  (abbreviated-path (third (fourth waiting)))))))))))))

(defun evidence-self-check-lines ()
  "What \\[self-check] says of *EVIDENCE-DIRECTORIES*, a line each: none (off),
or each entry with the directories it marks on disk, and those not in force."
  (let ((kept (kept-places-now)))
    (if (null kept)
        (list "Evidence directories: none (off)")
        (cons (format nil "Evidence directories: ~:d entr~:@p (*evidence-directories*)"
                      (length (kept-places-entries kept)))
              (handler-case (let ((look (take-places-look kept)))
                              (mapcar (lambda (entry)
                                        ;; an expression given up on is that entry's trouble alone
                                        (handler-case (evidence-entry-line look entry)
                                          (error (e)
                                            (format nil "  ~s: what it marks cannot be told: ~a"
                                                    (kept-entry-given entry) e))))
                                      (kept-places-entries kept)))
                (error (e)
                  (list (format nil "  they could not be looked for, and nothing is written until they can: ~a"
                                e))))))))

(defun install-evidence ()
  "Have the mode line say when it cannot be told whether a file is evidence, and the
buffers of files that become evidence made read-only."
  (pushnew 'evidence-mode-line *mode-line-name-functions*)
  (pushnew 'evidence-tick *tick-functions*))
