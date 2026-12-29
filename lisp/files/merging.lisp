;;;; lisp/files/merging.lisp --- Three files merged into one, conflicts marked, by git merge-file shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; For a program that runs the editor to merge (git mergetool): the file to
;;;; merge into shows the merge of the local, base and remote files with the
;;;; conflicts marked, to be resolved as any marked conflicts are
;;;; (lisp/editing/conflicts.lisp) and saved. merge-file runs in the sandbox
;;;; (TUATARA.IO:SANDBOX-RUN), seeing only the three, read only.

(in-package #:tuatara.defaults)

(defun three-way-merge (local base remote &key cancel)
  "The text of the merge of LOCAL and REMOTE, files, from their common
ancestor BASE (a file, or /dev/null for none), as an octet vector: the lines
changed in one only taken as changed, those changed in both ways between
<<<<<<<, |||||||, ======= and >>>>>>> lines. merge-file, shut in, sees only
the three, read only. Stopped when CANCEL's car turns true; an error saying
why when it cannot be done."
  (multiple-value-bind (output outcome said code)
      (tuatara.io:sandbox-run "git" (list "merge-file" "-p" "--diff3" "-L" "local" "-L" "base" "-L" "remote"
                                          (tuatara.io:real-place local)
                                          (tuatara.io:real-place base)
                                          (tuatara.io:real-place remote))
                              :output-limit *differences-limit*
                              :cancel cancel
                              :ended-well (loop for n from 0 to 127 collect n)
                              :directories (sandbox-shown-paths (list local base remote)))
    ;; a code above 0 counts the conflicts, whose markers are then in the merge: with nothing printed, it
    ;; says that git could not be started
    (unless (and (eq outcome :done) (or (eql code 0) (plusp (length output))))
      (refuse "~a" (sandbox-outcome-words (if (eq outcome :done) :failed outcome) said :label "git merge-file")))
    output))

(define-record (merge-job (:include tuatara.runtime:job)
                          (:constructor make-merge-job (buffer local base remote version)) (:copier nil))
  "The merge of the files LOCAL, BASE and REMOTE being made for BUFFER, a job, begun on
its text of version number VERSION; OCTETS, the merge."
  (local nil :documentation "The path of the local file MERGE-JOB merges.")
  (base nil :documentation "The path of the common base file MERGE-JOB merges from.")
  (remote nil :documentation "The path of the remote file MERGE-JOB merges.")
  (version nil :documentation "The version number of the text of the buffer when MERGE-JOB began.")
  (octets nil :documentation "The octets of the merge MERGE-JOB made, NIL until it is done."))

(tuatara.runtime:define-job-words merge-job
  :doing "Merging"
  :description (format nil "Merging ~a and ~a" (tuatara.io:native-file-name (merge-job-local job))
                       (tuatara.io:native-file-name (merge-job-remote job)))
  :verb "merge"
  :left-words "nothing merged"
  :at-exit :quiet)

(defun merge-resolved-p (path)
  "True when the file PATH, as it is on disk, which is what git reads, has no
marker line of a conflict left in it: no <<<<<<<, ||||||| or >>>>>>> line,
alone or with a name after, in any number. A ======= line alone is no marker
\(a heading underlined in a text is one) and counts only where another kind
is in the file, which is then not resolved all the same. Changes not saved in
its buffer do not count. A file that cannot be read, or is larger than
*DIFFERENCES-LIMIT*, past which no merge is made either, counts as not resolved:
NIL and why, words."
  (handling-errors-reported ("reading ~a" path)
      (progn
        (conflict-map-markers
         (tuatara.text:octets->rope (coerce (tuatara.io:file-octets path :limit *differences-limit*)
                                            'tuatara.text:octets))
         (lambda (kind at)
           (declare (ignore at))
           (unless (char= kind #\=) (return-from merge-resolved-p nil))))
        t)
    (error (e) (values nil (format nil "~a could not be looked through for conflicts: ~a"
                                   (abbreviated-path path) (tuatara.runtime:failure-words e :said t))))))

(defmethod tuatara.runtime:job-take-in ((job merge-job))
  "Put the merge in the buffer, its conflicts marked, and say how many there
are, going to the first; or say why it could not be made, or that the file
was changed meanwhile."
  (let ((buffer (tuatara.runtime:job-buffer job)))
    (when (live-buffer-p buffer)
      (cond ((not (eq (tuatara.runtime:job-status job) :done))
             (message "~a could not be merged: ~a"
                      (tuatara.buffer:buffer-name buffer)
                      (tuatara.runtime:job-ending-words job)))
            ((/= (merge-job-version job) (tuatara.text:version-number (tuatara.buffer:buffer-version buffer)))
             (message "~a was changed meanwhile: the merge is not put in it" (tuatara.buffer:buffer-name buffer)))
            (t
             (let ((rope (tuatara.text:octets->rope (coerce (merge-job-octets job) 'tuatara.text:octets))))
               ;; the conflicts of the file as it was are no more
               (setf (tuatara.buffer:buffer-local buffer 'conflict-list) nil)
               (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) rope)
               (setf (tuatara.buffer:buffer-point buffer) 0)
               (if (conflict-find-all rope)
                   ;; the conflicts are looked for, said, and gone to, at once
                   (conflict-look-through buffer :tell :found :go t)
                   (message "Merged without conflicts: \\[save-buffer] to finish (git reads the file as saved)"))))))))

(defun merge-files-into (local base remote merged)
  "Merge the files LOCAL, BASE and REMOTE in the background into the buffer
visiting MERGED, its conflicts marked and left to resolve; saving it writes
MERGED. The editor, or the client of one running in the background, ends
with the code 0 when the file MERGED, as saved on disk, which is what git
reads, has no conflict marker line left in it (<<<<<<<, ||||||| or >>>>>>>),
else 1, and the client says why when the file could not be read or is larger
than *DIFFERENCES-LIMIT*. A buffer that is read only (a file of evidence) is left as
it is, and that is said."
  (let ((buffer (buffer-visiting merged)))
    (cond ((null buffer) (message "~a could not be opened: nothing merged" (abbreviated-path merged)))
          ((buffer-read-only-p buffer)
           (message "~a is read only: the merge is not put in it" (abbreviated-path merged)))
          (t
           (let ((base (if (tuatara.io:path-kind base) base "/dev/null")))
             (tuatara.runtime:start-job-thread
              (make-merge-job buffer local base remote
                              (tuatara.text:version-number (tuatara.buffer:buffer-version buffer)))
              (lambda (job)
                (setf (merge-job-octets job)
                      (three-way-merge (merge-job-local job) (merge-job-base job) (merge-job-remote job)
                                       :cancel (tuatara.runtime:job-cancel job))))
              :name "tuatara merge"))))
    (push (lambda (client)
            (multiple-value-bind (resolved why) (merge-resolved-p merged)
              (setf (client-exit-code client) (if resolved 0 1))
              (when why (setf (client-exit-words client) why))))
          (client-endings (current-client)))))
