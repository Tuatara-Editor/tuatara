;;;; test/file-failures.lisp --- Every call to the system failing in turn while a file is saved, moved or trashed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each operation of *FILE-OPERATIONS* that could lose a file is done once
;;;; as it is, its calls to the system counted, then again with each of those
;;;; calls failing in turn, alone and with all that come after it. The old
;;;; text or the new must be whole on disk each time, nothing half done said
;;;; to be done, and what is left behind named. No disk is filled: stand-ins
;;;; fail in the calls' place.

(in-package #:tuatara.tests)

(define-test file-failures
  :description "Whatever call to the system fails while a file is saved, backed up, replaced, renamed, moved to
another drive or put in the trash, its old text or its new one is whole on disk, and the failure is said.")

(defun signalled-errno (errno function arguments)
  "Signal ERRNO as a function of SB-POSIX does; FUNCTION and ARGUMENTS, the call not made, are passed over."
  (declare (ignore function arguments))
  (error 'sb-posix:syscall-error :name 'stand-in :errno errno))

(defun returned-errno (value)
  "A stand-in returning VALUE and the errno, which it also leaves where the system does."
  (lambda (errno function arguments)
    (declare (ignore function arguments))
    (sb-alien:set-errno errno)
    (values value errno)))

(defun failed-half-way (errno function arguments)
  "Write or copy half of what ARGUMENTS ask with FUNCTION (WRITE-SAP or COPY-FD-RANGE), then signal ERRNO as the editor
does: a disk that fills up part of the way."
  (let* ((place (if (integerp (second arguments)) 3 2))
         (half (floor (nth place arguments) 2)))
    (when (plusp half)
      (apply function (append (subseq arguments 0 place) (list half) (nthcdr (1+ place) arguments))))
    (tuatara.io::fail "write" "the stand-in's file" errno)))

(defun failed-once-done (errno function arguments)
  "Call FUNCTION with ARGUMENTS, then signal ERRNO as the editor does: a close or a flush that tells of a failed write."
  (apply function arguments)
  (tuatara.io::fail "flush" "the stand-in's file" errno))

(defparameter *failing-calls*
  (list (cons 'sb-posix:open #'signalled-errno)
        (cons 'sb-posix:access #'signalled-errno)
        (cons 'sb-posix:unlink #'signalled-errno)
        (cons 'tuatara.io::openat-octets (returned-errno nil))
        (cons 'tuatara.io::statx-fields (returned-errno nil))
        (cons 'tuatara.io::unlink-entry-at (returned-errno nil))
        (cons 'tuatara.io::link-unnamed-at (returned-errno nil))
        (cons 'tuatara.io::clone-fd (returned-errno nil))
        (cons 'tuatara.io::rename-entry (returned-errno -1))
        (cons 'tuatara.io::%fchmod (returned-errno -1))
        (cons 'tuatara.io::set-fd-modification-time (returned-errno -1))
        (cons 'tuatara.io::write-sap #'failed-half-way)
        (cons 'tuatara.io::copy-fd-range #'failed-half-way)
        (cons 'tuatara.io::flush-fd #'failed-once-done)
        (cons 'tuatara.io::close-written-fd #'failed-once-done))
  "The functions that call the system for a file, each with how it fails: a function of the errno, the function itself
and its arguments. A call the compiler copies into its callers fails by way of the function around it.")

(defun call-with-failing-calls (failing function &optional
                                                   (thread-name (sb-thread:thread-name sb-thread:*current-thread*)))
  "Call FUNCTION with each call of *FAILING-CALLS* made on a thread of THREAD-NAME counted, and failing with the errno
FAILING, a function of its number from 1, gives for it, unless that is NIL. Returns the names of the functions called,
in order, and what FUNCTION returned."
  (let ((calls '()))
    (dolist (row *failing-calls*)
      (destructuring-bind (name . fail) row
        (sb-int:encapsulate name 'failing-in-turn
                            (lambda (original &rest arguments)
                              (let ((errno (and (equal thread-name (sb-thread:thread-name sb-thread:*current-thread*))
                                                (progn (push name calls) (funcall failing (length calls))))))
                                (if errno
                                    (funcall fail errno original arguments)
                                    (apply original arguments)))))))
    (let ((value (unwind-protect (funcall function)
                   (loop for (name) in *failing-calls* do (sb-int:unencapsulate name 'failing-in-turn)))))
      (values (nreverse calls) value))))

(defun texts-under (directory)
  "Every file under DIRECTORY, hidden ones too, as a list of (NAME . TEXT), NAME its path from DIRECTORY."
  (let ((root (tuatara.io:native directory)) (texts '()))
    (labels ((walk (path)
               (dolist (name (directory-names path))
                 (let ((entry (concatenate 'string path name)))
                   (if (eq :directory (tuatara.io:path-kind entry :follow nil))
                       (walk (concatenate 'string entry "/"))
                       (push (cons (subseq entry (length root)) (file-text entry)) texts))))))
      (walk root))
    (sort texts #'string< :key #'car)))

(defun text-at (name texts)
  "The text of the file NAME in TEXTS (TEXTS-UNDER), or NIL."
  (cdr (assoc name texts :test #'string=)))

(defun rope-saved (text path &rest options)
  "Save TEXT, a string, as the file at PATH, OPTIONS those of WRITE-TEXT-FILE."
  (apply #'tuatara.io:write-text-file (tuatara.text:string->rope text) path options))

(defun rimu-replacing (verb from to)
  "Do VERB to the file FROM as rimu does it, over TO, there already. Returns what is told when not all was done, else
NIL."
  (with-messages-said (said)
    (let ((job (tuatara.defaults::rimu-start-operation verb (list (cons from to)) nil :replace t)))
      (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
      (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
      (tuatara.runtime:job-take-in job)
      (and (or (tuatara.defaults::rimu-operation-failed job) (not (eq :done (tuatara.runtime:job-status job))))
           (said)))))

(defparameter *file-operations*
  (let ((old (format nil "old~%~a" (make-string 9000 :initial-element #\o)))
        (new (format nil "new~%~a" (make-string 12000 :initial-element #\n))))
    (flet ((trashed (name text)
             `((,(format nil "data/Trash/files/~a" name) . ,text)
               (,(format nil "data/Trash/info/~a.trashinfo" name) . t))))
      `((:save (("a" . ,old)) (("a" . ,new)) ,(lambda (at) (rope-saved new (funcall at "a"))))
        (:save-anew () (("a" . ,new)) ,(lambda (at) (rope-saved new (funcall at "a"))))
        ;; where the file system has no files without a name
        (:save-named (("a" . ,old)) (("a" . ,new))
         ,(lambda (at) (let ((tuatara.io::*proc-fd-available* nil)) (rope-saved new (funcall at "a")))))
        ;; a file with two names is written where it is, a backup made first
        (:save-in-place (("a" . ,old)) (("a" . ,new) ("other" . ,new))
         ,(lambda (at) (rope-saved new (funcall at "a")))
         ,(lambda (at) (sb-posix:link (funcall at "a") (funcall at "other"))))
        (:save-together (("a" . ,old) ("b" . ,old) ("c" . ,old)) (("a" . ,new) ("b" . ,new) ("c" . ,new))
         ,(lambda (at)
            (let ((results (tuatara.io:write-text-files
                            (loop for name in '("a" "b" "c")
                                  collect (list (funcall at name) :any (lambda () (tuatara.text:string->rope new)))))))
              (format nil "~{~a~}" (loop for (stamp why) in results unless stamp collect why)))))
        (:replace-file (("a" . ,old)) (("a" . ,new)) ,(lambda (at) (tuatara.io:replace-file (funcall at "a") new) nil))
        (:rename (("a" . ,old)) (("b" . ,old))
         ,(lambda (at) (tuatara.io:rename-path (funcall at "a") (funcall at "b")) nil))
        (:rename-over (("a" . ,new) ("b" . ,old)) (("b" . ,new))
         ,(lambda (at) (tuatara.io:rename-path (funcall at "a") (funcall at "b") :replace t) nil))
        (:copy (("a" . ,old)) (("a" . ,old) ("b" . ,old))
         ,(lambda (at) (tuatara.io:copy-path-tree (funcall at "a") (funcall at "b")) nil))
        (:move-across (("d/a" . ,old) ("d/e/b" . ,new)) (("t/d/a" . ,old) ("t/d/e/b" . ,new))
         ,(lambda (at) (move-as-to-another-drive (funcall at "d") (funcall at "t/d")) nil)
         ,(lambda (at) (ensure-directories-exist (funcall at "t/"))))
        (:trash (("a" . ,old)) ,(trashed "a" old) ,(lambda (at) (tuatara.io:trash-path (funcall at "a")) nil))
        (:copy-replacing (("a" . ,new) ("t/a" . ,old)) (("a" . ,new) ("t/a" . ,new) ,@(trashed "a" old))
         ,(lambda (at) (rimu-replacing :copy (funcall at "a") (funcall at "t/a"))) nil "tuatara rimu operation")
        (:move-replacing (("a" . ,new) ("t/a" . ,old)) (("t/a" . ,new) ,@(trashed "a" old))
         ,(lambda (at) (rimu-replacing :move (funcall at "a") (funcall at "t/a"))) nil "tuatara rimu operation"))))
  "What is done to files with each call failing in turn: a name; the files before and those after, each (NAME . TEXT),
TEXT T for any; what does it, a function of a function from a name to its path, returning in words what it tells went
wrong, or anything else; what is made ready besides, a function of the same, or NIL; and the name of the thread it works
on, when not this one.")

(define-test (file-failures new-file-in-place-leaves-no-part)
  ;; a file that was not there, written where it is as its file system refuses the rename, and the disk full part of the
  ;; way: the part is taken away; when it cannot be, or has another name too, that is said, and a file another program
  ;; put in its place is left alone
  (flet ((saved (path &optional meanwhile)
           ;; what the save says, MEANWHILE called with half of the text written
           (let ((half nil))
             (sb-int:encapsulate 'tuatara.io::rename-entry 'refused
                                 (lambda (&rest arguments) (declare (ignore arguments)) (values -1 sb-posix:eperm)))
             (sb-int:encapsulate 'tuatara.io::write-in-place 'begun
                                 (lambda (function &rest arguments) (setf half t) (apply function arguments)))
             (sb-int:encapsulate 'tuatara.io::write-sap 'filled
                                 (lambda (function &rest arguments)
                                   (if half
                                       (handler-bind ((error (lambda (e)
                                                               (declare (ignore e))
                                                               (when meanwhile (funcall meanwhile)))))
                                         (failed-half-way sb-posix:enospc function arguments))
                                       (apply function arguments))))
             (unwind-protect (handler-case (progn (rope-saved "some words of a new file" path) "")
                               (tuatara.io:file-system-error (e) (princ-to-string e)))
               (sb-int:unencapsulate 'tuatara.io::rename-entry 'refused)
               (sb-int:unencapsulate 'tuatara.io::write-in-place 'begun)
               (sb-int:unencapsulate 'tuatara.io::write-sap 'filled)))))
    (with-test-directory (dir)
      (let ((path (namestring (merge-pathnames "new.txt" dir))) (other (namestring (merge-pathnames "other.txt" dir)))
            (words "may hold a part of the text"))
        (let ((said (saved path)))
          (true (search "No space left" said) "~a" said)
          (false (search words said) "~a" said)
          (is equal '() (directory-names dir)))
        ;; another file by then
        (let ((said (saved path (lambda () (put-file other "another") (sb-posix:rename other path)))))
          (false (search words said) "~a" said)
          (is string= "another" (file-text path))
          (is equal '("new.txt") (directory-names dir)))
        (sb-posix:unlink path)
        ;; moved, and another there
        (true (search words (saved path (lambda () (sb-posix:rename path other) (put-file path "another")))))
        (is string= "another" (file-text path))
        (mapc #'sb-posix:unlink (list path other))
        ;; not to be taken away
        (unwind-protect
             (true (search words (saved path (lambda () (sb-posix:chmod (namestring dir) #o500)))))
          (sb-posix:chmod (namestring dir) #o700))
        (is string= "some words o" (file-text path))))))

(defun move-as-to-another-drive (from to)
  "Move FROM to TO, the first rename of the two refused as between two file systems."
  (let ((first t))
    (sb-int:encapsulate 'tuatara.io::rename-checked 'another-drive
                        (lambda (function &rest arguments)
                          (if (shiftf first nil)
                              (tuatara.io::fail "rename" from sb-posix:exdev)
                              (apply function arguments))))
    (unwind-protect (tuatara.io:move-path from to)
      (sb-int:unencapsulate 'tuatara.io::rename-checked 'another-drive))))

(defun wrongs-after (before after told now removal-failed)
  "What is wrong with the files NOW, once an operation that turns BEFORE into AFTER ended, TOLD what it said went wrong
or NIL when it said it was done: words, a list. REMOVAL-FAILED is true when nothing could be taken away again."
  (let ((names (remove-duplicates (mapcar #'car (append before after)) :test #'string=)) (wrongs '()))
    (flet ((as-p (name texts)
             (let ((text (text-at name now)) (wanted (text-at name texts)))
               (if (eq wanted t) text (equal text wanted))))
           (wrong (control &rest arguments) (push (apply #'format nil control arguments) wrongs))
           (told-of-p (name)
             (or (search (file-namestring name) told)
                 (and (search "/Trash/" name) (search "the old in the trash" told)))))
      (cond ((null told)
             (dolist (name names)
               (unless (as-p name after) (wrong "said to be done, but ~a is not as it should be" name))))
            (t (when (string= told "") (wrong "failed with no word"))
               (dolist (name names)
                 (unless (or (as-p name before) (as-p name after)
                             ;; elsewhere, whole, and said where
                             (loop for (other . text) in now
                                   thereis (and (equal text (text-at name before)) (told-of-p other)))
                             (and (search "/info/" name) removal-failed))
                   (wrong "~a is neither the old text nor the new" name)))))
      ;; in the trash, a thing and the note of where it was are there together
      (loop for (name) in now
            for thing = (cl-ppcre:regex-replace "/info/(.*)\\.trashinfo$" name "/files/\\1")
            unless (or (string= thing name) (text-at thing now) removal-failed)
              do (wrong "~a is there for nothing in the trash" name))
      ;; what is not replaced is somewhere, whatever its name
      (loop for (name . text) in before
            when (and (rassoc text after :test #'equal) (not (rassoc text now :test #'equal)))
              do (wrong "the text of ~a is lost" name))
      (loop for (name) in now
            unless (or (member name names :test #'string=) removal-failed (and told (told-of-p name)))
              do (wrong "~a is left behind~:[~; and not said~]" name told)))
    wrongs))

(defun operation-with-failures (operation root &optional at errno on)
  "Do OPERATION, of *FILE-OPERATIONS*, in the new directory ROOT, its call to the system numbered AT failing with ERRNO,
and with ON all after it, none without AT. Returns the functions called, and what is wrong after."
  (destructuring-bind (what before after work &optional ready thread-name) operation
    (declare (ignore what))
    (flet ((at (name) (concatenate 'string root name)))
      (loop for (name . text) in before do (put-file (ensure-directories-exist (at name)) text))
      (when ready (funcall ready #'at))
      (sb-posix:setenv "XDG_DATA_HOME" (at "data/") 1)
      (let ((before (texts-under root)))
        (multiple-value-bind (calls told)
            (apply #'call-with-failing-calls
                   (lambda (n) (and at (if on (>= n at) (= n at)) errno))
                   (lambda ()
                     (handler-case (let ((said (funcall work #'at))) (and (stringp said) (string/= said "") said))
                       (error (e) (princ-to-string e))))
                   (and thread-name (list thread-name)))
          (values calls
                  (wrongs-after before after told (texts-under root)
                                (or on (and at (member (nth (1- at) calls)
                                                       '(sb-posix:unlink tuatara.io::unlink-entry-at)))))))))))

(define-test (file-failures every-call-failing-in-turn)
  ;; each call fails with one of the errnos, drawn from a fixed seed, or with each of them when the environment has
  ;; TUATARA_EVERY_FAILURE
  (with-operations-tree (dir)
    (let ((runs 0) (random (sb-ext:seed-random-state 20261225)) (wrong '())
          (errnos (vector sb-posix:enospc sb-posix:eacces sb-posix:eintr)))
      (flet ((run (operation &rest failing)
               (let ((root (format nil "~arun-~d/" (tuatara.io:native dir) (incf runs))))
                 (ensure-directories-exist root)
                 (unwind-protect (apply #'operation-with-failures operation root failing)
                   (tuatara.io:delete-tree (string-right-trim "/" root) :locked-too t)))))
        (dolist (operation *file-operations*)
          (multiple-value-bind (calls wrongs) (run operation)
            (is equal '() wrongs "~(~a~) with nothing failing" (first operation))
            (true (> (length calls) 2))
            (loop for name in calls
                  for at from 1
                  do (loop for on in '(nil t)
                           do (loop for errno across (if (sb-posix:getenv "TUATARA_EVERY_FAILURE")
                                                         errnos
                                                         (vector (aref errnos (random (length errnos) random))))
                                    for wrongs = (nth-value 1 (run operation at errno on))
                                    when wrongs
                                      do (push (format nil "~(~a~), call ~d, ~(~a~)~:[~; and all after~], ~a: ~
                                                            ~{~a~^; ~}"
                                                       (first operation) at name on (sb-int:strerror errno) wrongs)
                                               wrong)))))))
      (true (> runs 100))
      (false wrong "~{~a~^~%~}" (reverse wrong)))))
