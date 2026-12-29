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
        (cons 'tuatara.io::sync-file-system #'failed-once-done)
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

(defun move-as-to-another-drive (from to &rest options)
  "Move FROM to TO with OPTIONS, those of MOVE-PATH, the first rename of the two refused as between two file systems."
  (let ((first t))
    (sb-int:encapsulate 'tuatara.io::rename-checked 'another-drive
                        (lambda (function &rest arguments)
                          (if (shiftf first nil)
                              (tuatara.io::fail "rename" from sb-posix:exdev)
                              (apply function arguments))))
    (unwind-protect (apply #'tuatara.io:move-path from to options)
      (sb-int:unencapsulate 'tuatara.io::rename-checked 'another-drive))))

(defun time-put-back (path stamp)
  "Give the file at PATH the modification time of STAMP, to the nanosecond."
  (let ((fd (sb-posix:open path sb-posix:o-wronly)))
    (unwind-protect (tuatara.io::set-fd-modification-time fd (tuatara.io:stamp-mtime stamp))
      (sb-posix:close fd))))

(defun call-as-between-drives (function)
  "Call FUNCTION with every rename but that of a finished copy refused as between two file systems."
  (sb-int:encapsulate 'tuatara.io::rename-checked 'drives-apart
                      (lambda (function from &rest arguments)
                        (if (search ".tuatara" from)
                            (apply function from arguments)
                            (tuatara.io::fail "rename" from sb-posix:exdev))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'tuatara.io::rename-checked 'drives-apart)))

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

(defun move-with-changes (from to change &rest options)
  "Move FROM to TO as to another drive, CHANGE, a function of no arguments, called once as the first file is copied.
Returns what the move said went wrong, or NIL, and the names of what it said it left out."
  (let ((left '()))
    (values (handler-case (progn (apply #'move-as-to-another-drive from to
                                        :progress (lambda (octets)
                                                    (declare (ignore octets))
                                                    (when change (funcall (shiftf change nil))))
                                        :skipped (lambda (path words) (declare (ignore words)) (push path left))
                                        options)
                                 nil)
              (tuatara.io:file-system-error (e) (princ-to-string e)))
            (sort left #'string<))))

(define-test (file-failures move-leaves-what-is-put-at-the-new-name)
  ;; another program's file, or directory, at the new name while the copy goes on, the move stopped or not: it stays,
  ;; what was to be moved stays too, and nothing of the copy is left
  (dolist (stopped '(nil t))
    (dolist (put (list (lambda (to) (put-file to "another's"))
                       (lambda (to) (put-file (ensure-directories-exist (concatenate 'string to "/in")) "another's"))))
      (with-test-directory (dir)
        (let* ((root (tuatara.io:native dir)) (cancel (list nil))
               (from (concatenate 'string root "d")) (to (concatenate 'string root "t")))
          (put-file (ensure-directories-exist (concatenate 'string from "/a")) "one")
          (put-file (concatenate 'string from "/b") "two")
          (let ((said (move-with-changes from to (lambda () (funcall put to) (setf (car cancel) stopped))
                                         :cancel cancel)))
            (true said)
            (false (search ".tuatara" said) "~a" said))
          (is equal '("d" "t") (directory-names dir))
          (is equal '(("a" . "one") ("b" . "two")) (texts-under (concatenate 'string from "/")))
          (is equal "another's" (if (eq :directory (tuatara.io:path-kind to))
                                    (file-text (concatenate 'string to "/in"))
                                    (file-text to))))))))

(define-test (file-failures move-leaves-what-changed-meanwhile)
  ;; what is made or changed in a directory once the copying has begun is not deleted with it, and is named; the rest
  ;; is moved, a file of several names too
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir)) (from (concatenate 'string root "d/")) (to (concatenate 'string root "t")))
      (flet ((at (name) (concatenate 'string from name)))
        (dolist (name '("a" "k/gone" "k/two" "k/rewritten" "k/replaced" "m/n/deep" "s/stays"))
          (put-file (ensure-directories-exist (at name)) (format nil "~a, old" name)))
        (sb-posix:link (at "k/two") (at "s/two"))
        (sb-posix:symlink "nowhere" (at "s/link"))
        (ensure-directories-exist (at "empty/"))
        (sleep 0.15)
        (multiple-value-bind (said left)
            ;; what is copied last is changed too: only the names not read yet would be copied as they are by then
            (let ((written (list "k/rewritten" "k/replaced")))
              (move-with-changes
               (string-right-trim "/" from) to
               (let ((change (lambda ()
                               (put-file (at "0-late") "late")
                               (put-file (ensure-directories-exist (at "0-new/in")) "late too"))))
                 (sb-int:encapsulate 'tuatara.io::sync-file-system 'changing
                                     (lambda (function path)
                                       (prog1 (funcall function path)
                                         (when (shiftf written nil)
                                           ;; as long as before, its time put back
                                           (let ((stamp (tuatara.io:path-stamp (at "k/rewritten"))))
                                             (put-file (at "k/rewritten") "k/rewritten, NEW")
                                             (time-put-back (at "k/rewritten") stamp))
                                           (put-file (at "k/other") "k/replaced, NEW")
                                           (sb-posix:rename (at "k/other") (at "k/replaced"))
                                           (put-file (at "m/n/late") "late there")))))
                 change)))
          (sb-int:unencapsulate 'tuatara.io::sync-file-system 'changing)
          (true (search "5 in all" said) "~a" said)
          (is equal (mapcar #'at '("0-late" "0-new" "k/replaced" "k/rewritten" "m/n/late")) left))
        (is equal '(("0-late" . "late") ("0-new/in" . "late too") ("k/replaced" . "k/replaced, NEW")
                    ("k/rewritten" . "k/rewritten, NEW") ("m/n/late" . "late there"))
            (texts-under from))
        (false (tuatara.io:path-stamp (at "s") :follow nil))
        (false (tuatara.io:path-stamp (at "empty") :follow nil))
        (is string= "nowhere" (sb-posix:readlink (concatenate 'string to "/s/link")))
        (is equal '("a" "k/gone" "k/replaced" "k/rewritten" "k/two" "m/n/deep" "s/stays" "s/two")
            (progn (sb-posix:unlink (concatenate 'string to "/s/link"))
                   (mapcar #'car (texts-under (concatenate 'string to "/")))))))))

(define-test (file-failures move-leaves-what-is-made-as-it-deletes)
  ;; a file made in a directory between the reading of its entries and its deletion keeps the directory there
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir)) (from (concatenate 'string root "d/")) (made nil))
      (put-file (ensure-directories-exist (concatenate 'string from "k/a")) "a")
      (put-file (concatenate 'string from "z") "z")
      (sb-int:encapsulate 'tuatara.io::unlink-entry-at 'making
                          (lambda (function &rest arguments)
                            (unless (shiftf made t) (put-file (concatenate 'string from "k/late") "late"))
                            (apply function arguments)))
      (multiple-value-bind (said left)
          (unwind-protect (move-with-changes (string-right-trim "/" from) (concatenate 'string root "t") nil)
            (sb-int:unencapsulate 'tuatara.io::unlink-entry-at 'making))
        (true said)
        (is equal (list (concatenate 'string from "k")) left))
      (is equal '(("d/k/late" . "late") ("t/k/a" . "a") ("t/z" . "z")) (texts-under root)))))

(define-test (file-failures move-leaves-a-changed-file-of-two-names)
  ;; a file of two names, rewritten or replaced once it was copied, its size and time as they were, stays where it
  ;; was; one nothing happened to is moved with all its names, though each deletion changes it
  (dolist (change '(:none :rewritten :replaced))
    (with-test-directory (dir)
      (let* ((root (tuatara.io:native dir)) (from (concatenate 'string root "d/")))
        (flet ((at (name) (concatenate 'string from name)))
          (put-file (ensure-directories-exist (at "f")) "old")
          (sb-posix:link (at "f") (at "g"))
          (sb-posix:link (at "f") (at "h"))
          (sleep 0.15)
          (sb-int:encapsulate 'tuatara.io::sync-file-system 'changing
                              (lambda (function path)
                                (let ((stamp (tuatara.io:path-stamp (at "g"))))
                                  (ecase change
                                    (:none)
                                    (:rewritten (put-file (at "g") "NEW") (time-put-back (at "g") stamp))
                                    (:replaced (put-file (at "other") "NEW") (time-put-back (at "other") stamp)
                                     (sb-posix:rename (at "other") (at "g")))))
                                (funcall function path)))
          (multiple-value-bind (said left)
              (unwind-protect (move-with-changes (string-right-trim "/" from) (concatenate 'string root "t") nil)
                (sb-int:unencapsulate 'tuatara.io::sync-file-system 'changing))
            (is eq (eq change :none) (null said) "~a: ~a" change said)
            (is equal '(("f" . "old") ("g" . "old") ("h" . "old")) (texts-under (concatenate 'string root "t/")))
            (ecase change
              (:none (false (tuatara.io:path-stamp from)))
              (:rewritten (is equal '(("f" . "NEW") ("g" . "NEW") ("h" . "NEW")) (texts-under from)))
              ;; the names of the old one were three when it was copied: that they are two now is a change too
              (:replaced (is equal "NEW" (file-text (at "g")))
               (true (member (at "g") left :test #'string=))))))))))

(define-test (file-failures each-thing-that-tells-a-change-counts)
  ;; on a drive that keeps no change time of its own, or a coarse one, the size and the time of the content tell alone
  (flet ((unchanged-p (&key (ino 7) (size 3) (mtime 100) (ctime 100))
           (let ((copied (tuatara.io::make-copied-entry)))
             (setf (tuatara.io::copied-entry-kind copied) :regular
                   (tuatara.io::copied-entry-size copied) 3
                   (tuatara.io::copied-entry-mtime copied) 100
                   (tuatara.io::copied-entry-ctime copied) 100
                   (tuatara.io::copied-entry-ino copied) 7)
             (tuatara.io::as-copied-p (tuatara.io::make-stamp 1 ino size mtime 2 #o100644 0 0 ctime)
                                      copied (tuatara.io::make-copied-deletion copied)))))
    (true (unchanged-p))
    (false (unchanged-p :size 4))
    (false (unchanged-p :mtime 101))
    (false (unchanged-p :ctime 101))
    (false (unchanged-p :ino 8))))

(define-test (file-failures a-file-just-changed-is-looked-at-again)
  ;; what changed within the last tenth of a second is noted as it is after a wait, as a change in the same tick of
  ;; the clock does not show
  (with-test-directory (dir)
    (let ((path (concatenate 'string (tuatara.io:native dir) "a")) (copied (tuatara.io::make-copied-entry)) (looks 0))
      (put-file path "old")
      (sb-int:encapsulate 'tuatara.io::entry-stamp 'changing
                          (lambda (function &rest arguments)
                            (prog1 (apply function arguments)
                              (when (= 1 (incf looks))
                                (sleep 0.02)
                                (put-file path "NEW")))))
      (unwind-protect (tuatara.io::call-with-parent path (lambda (dirfd name)
                                                           (tuatara.io::stamp-to-copy dirfd name path copied)))
        (sb-int:unencapsulate 'tuatara.io::entry-stamp 'changing))
      (is = (tuatara.io:stamp-ctime (tuatara.io:path-stamp path)) (tuatara.io::copied-entry-ctime copied)))))

(define-test (file-failures move-says-what-it-left-when-a-deletion-fails)
  ;; a directory that cannot be written in ends the deleting half-way: what had changed by then is named all the same,
  ;; and nobody is told that all of it was copied
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir)) (from (concatenate 'string root "d/")))
      (flet ((at (name) (concatenate 'string from name)))
        (dolist (name '("a" "locked/f")) (put-file (ensure-directories-exist (at name)) "old"))
        (sleep 0.15)
        (sb-int:encapsulate 'tuatara.io::sync-file-system 'changing
                            (lambda (function path)
                              (put-file (at "a") "changed")
                              (put-file (at "b") "added")
                              (sb-posix:chmod (at "locked") #o555)
                              (funcall function path)))
        (multiple-value-bind (said left)
            (unwind-protect (move-with-changes (string-right-trim "/" from) (concatenate 'string root "t") nil)
              (sb-int:unencapsulate 'tuatara.io::sync-file-system 'changing)
              (sb-posix:chmod (at "locked") #o700))
          (is equal (list (at "a") (at "b")) left)
          (false (search "all of it" said) "~a" said)
          (true (search "locked" said) "~a" said)
          (true (search "2 in all" said) "~a" said))
        (is equal '(("a" . "changed") ("b" . "added") ("locked/f" . "old")) (texts-under from))))))

(define-test (file-failures move-puts-the-copy-on-the-disk-first)
  ;; the copy, under its name, is put on the disk before anything is deleted; when that fails nothing is
  (dolist (fails '(nil t))
    (with-test-directory (dir)
      (let* ((root (tuatara.io:native dir)) (seen '()))
        (put-file (concatenate 'string root "a") "text")
        (sb-int:encapsulate 'tuatara.io::sync-file-system 'looking
                            (lambda (function path)
                              (push (texts-under root) seen)
                              (funcall function path)
                              (when fails (tuatara.io::fail "put on the disk" path sb-posix:enospc))))
        (let ((said (unwind-protect (move-with-changes (concatenate 'string root "a") (concatenate 'string root "b") nil)
                      (sb-int:unencapsulate 'tuatara.io::sync-file-system 'looking))))
          (is eq fails (and said t) "~a" said))
        (is equal '((("a" . "text") ("b" . "text"))) seen)
        (is equal (if fails '(("a" . "text") ("b" . "text")) '(("b" . "text"))) (texts-under root))))))

(define-test (file-failures many-moves-put-on-the-disk-once)
  ;; files moved together to another drive are put on the disk by one call, one that cannot be moved keeping none back
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir)) (syncs 0)
           (pairs (loop for n below 20
                        for name = (format nil "f~2,'0d" n)
                        do (put-file (concatenate 'string root name) name)
                        collect (cons (concatenate 'string root name) (format nil "~at/~a" root name))))
           (operation (tuatara.defaults::make-rimu-operation :move pairs nil nil nil)))
      (put-file (ensure-directories-exist (concatenate 'string root "t/f07")) "another's")
      (sleep 0.15)
      (sb-int:encapsulate 'tuatara.io::sync-file-system 'counting
                          (lambda (function path) (incf syncs) (funcall function path)))
      (unwind-protect (call-as-between-drives (lambda () (tuatara.defaults::rimu-operate operation pairs)))
        (sb-int:unencapsulate 'tuatara.io::sync-file-system 'counting))
      (is = 1 syncs)
      (is = 20 (tuatara.defaults::rimu-operation-done operation))
      (is = 19 (length (tuatara.defaults::rimu-operation-done-pairs operation)))
      (is = 1 (length (tuatara.defaults::rimu-operation-failed operation)))
      (is equal '("f07" "t") (directory-names dir))
      (is = 20 (length (directory-names (concatenate 'string root "t/")))))))

(define-test (file-failures names-of-one-file-moved-together)
  ;; two names of one file, or two directories sharing files by second names as backups do, moved together to another
  ;; drive: all go, and nothing is said to have changed; what another program did change stays, under each of its names
  (dolist (changed '(nil t))
    (dolist (names '(("f" "g") ("day1/a" "day2/a" "day1/b" "day2/b" "day1/k/c" "day2/k/c")))
      (with-test-directory (dir)
        (flet ((at (name) (concatenate 'string (tuatara.io:native dir) name)))
          (let* ((pairs (loop for name in names
                              for top = (at (subseq name 0 (position #\/ name)))
                              collect (cons top (format nil "~at/~a" (at "") (file-namestring top))) into all
                              finally (return (remove-duplicates all :test #'equal))))
                 (operation (tuatara.defaults::make-rimu-operation :move pairs nil nil nil))
                 (stay (and changed (subseq names 0 2))))
            (ensure-directories-exist (at "t/"))
            (loop for (name other) on names by #'cddr
                  do (put-file (ensure-directories-exist (at name)) "text")
                     (sb-posix:link (at name) (ensure-directories-exist (at other))))
            (sleep 0.15)
            (sb-int:encapsulate 'tuatara.io::sync-file-system 'changing
                                (lambda (function path)
                                  (when changed (append-on-disk (at (first names)) " more"))
                                  (funcall function path)))
            (unwind-protect (call-as-between-drives (lambda () (tuatara.defaults::rimu-operate operation pairs)))
              (sb-int:unencapsulate 'tuatara.io::sync-file-system 'changing))
            (is equal (sort (append (loop for name in stay collect (cons name "text more"))
                                    (loop for name in names collect (cons (concatenate 'string "t/" name) "text")))
                            #'string< :key #'car)
                (texts-under dir))
            (is = (length stay) (length (tuatara.defaults::rimu-operation-failed operation)) "~a"
                (tuatara.defaults::rimu-operation-failed operation))))))))

(define-test (file-failures begun-moves-ended-when-stopped)
  ;; a move of several to another drive stopped after the first: that one is moved whole, the others are left
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (pairs (loop for name in '("a" "b" "c")
                        do (put-file (concatenate 'string root name) name)
                        collect (cons (concatenate 'string root name) (format nil "~at/~a" root name))))
           (operation (tuatara.defaults::make-rimu-operation :move pairs nil nil nil)))
      (ensure-directories-exist (concatenate 'string root "t/"))
      (setf (tuatara.defaults::rimu-operation-wake operation)
            (lambda () (setf (car (tuatara.defaults::rimu-operation-cancel operation)) t)))
      (call-as-between-drives (lambda () (tuatara.defaults::rimu-operate operation pairs)))
      (is equal '(("b" . "b") ("c" . "c") ("t/a" . "a")) (texts-under root))
      (is equal (list (first pairs)) (tuatara.defaults::rimu-operation-done-pairs operation)))))

(define-test (file-failures untrusted-at-its-new-place-from-the-start)
  ;; a file from outside, by the directory it is in or as remembered, and a directory holding one remembered, are
  ;; untrusted at a new name from the moment they have it, however they got it, and whatever went wrong after
  (with-operations-tree (dir)
    (let* ((root (tuatara.io:native dir)) (count 0)
           (tuatara-user:*untrusted-directories* (list (concatenate 'string root "downloads/"))))
      (flet ((untrusted (path) (and (tuatara.defaults::untrusted-path-p path) t)))
        (dolist (apart '(nil t))
          (dolist (verb '(:copy :move :hardlink :trash))
            (dolist (kind '(:place :remembered :holding))
              (unless (or (and (eq verb :hardlink) (or apart (eq kind :holding))) (and apart (eq verb :trash)))
                (let* ((name (format nil "~(~a~)-~d" kind (incf count)))
                       (from (format nil "~a~a/~a" root (if (eq kind :place) "downloads" "mine") name))
                       (to (format nil "~athere-~d" root count))
                       (within (if (eq kind :holding) "/x" "")) (at-once :not-named) (where nil))
                  (put-file (ensure-directories-exist (concatenate 'string from within)) "text")
                  (unless (eq kind :place)
                    (tuatara.defaults::state-list-put
                     tuatara.defaults::*from-outside* (list (concatenate 'string from within "/"))))
                  (flet ((look (function named to &rest arguments)
                           (apply function named to arguments)
                           (setf where to at-once (untrusted (concatenate 'string to within)))
                           to)
                         (work () (tuatara.defaults::rimu-work verb (cons from (and (not (eq verb :trash)) to))
                                                               (list nil))))
                    (sb-int:encapsulate 'tuatara.io::rename-checked 'looking #'look)
                    (sb-int:encapsulate 'tuatara.io:make-hard-link 'looking #'look)
                    (unwind-protect (if apart (call-as-between-drives #'work) (work))
                      (sb-int:unencapsulate 'tuatara.io::rename-checked 'looking)
                      (sb-int:unencapsulate 'tuatara.io:make-hard-link 'looking)))
                  (is eq t at-once "~(~a~) of ~a, ~:[one drive~;two drives~]" verb kind apart)
                  (true (untrusted (concatenate 'string where within)))
                  ;; what is beside it is not
                  (false (untrusted (concatenate 'string where "-beside")))
                  ;; out of the trash again, elsewhere than it was
                  (when (eq verb :trash)
                    (tuatara.defaults::rimu-work :restore (cons where to) (list nil))
                    (true (untrusted (concatenate 'string to within)) "restored, ~a" kind)))))))))))

(define-test (file-failures untrusted-after-a-move-done-in-part)
  ;; a directory holding a file remembered as from outside, moved to another drive while a program adds a file to it:
  ;; that file is untrusted there, and a buffer of one that went follows it
  (with-operations-tree (dir)
    (let* ((root (tuatara.io:native dir)) (tuatara-user:*untrusted-directories* '())
           (from (concatenate 'string root "d")) (to (concatenate 'string root "t")) (tuatara.buffer:*buffers* '()))
      (flet ((at (name) (concatenate 'string from "/" name)) (there (name) (concatenate 'string to "/" name)))
        (dolist (name '("outside" "mine" "changed")) (put-file (ensure-directories-exist (at name)) name))
        (tuatara.defaults::state-list-put tuatara.defaults::*from-outside* (list (at "outside/")))
        (let ((buffer (tuatara.io:visit-file (at "mine"))) (changed (tuatara.io:visit-file (at "changed")))
              (operation (tuatara.defaults::make-rimu-operation :move (list (cons from to)) nil nil nil)))
          (sleep 0.15)
          (sb-int:encapsulate 'tuatara.io::sync-file-system 'changing
                              (lambda (function path)
                                (put-file (at "new") "new")
                                (put-file (at "changed") "changed since")
                                (funcall function path)))
          (unwind-protect (call-as-between-drives
                           (lambda () (tuatara.defaults::rimu-operate operation (list (cons from to)))))
            (sb-int:unencapsulate 'tuatara.io::sync-file-system 'changing))
          (is = 1 (length (tuatara.defaults::rimu-operation-failed operation)))
          (is equal '("changed" "new") (directory-names (at "")))
          (true (tuatara.defaults::untrusted-path-p (there "outside")))
          (false (tuatara.defaults::untrusted-path-p (there "mine")))
          (with-messages-said (said)
            (setf (tuatara.runtime:job-status operation) :done)
            (tuatara.runtime:job-take-in operation)
            (true (search "new" (said))))
          (is string= (there "mine") (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
          (is string= (at "changed") (tuatara.io:native (tuatara.buffer:buffer-file changed))))))))

(define-test (file-failures move-loses-nothing-as-another-program-works)
  ;; trees drawn at random, changed at random while they are moved: every text there at the last change is afterwards
  ;; under its name, in the old place or the new
  (let ((*random-state* (sb-ext:seed-random-state 20261228)) (left-somewhere 0))
    (dotimes (run 40)
      (with-test-directory (dir)
        (let* ((root (tuatara.io:native dir)) (from (concatenate 'string root "d/")) (count 0)
               (names (loop for directory in '("" "k/" "k/l/" "m/")
                            append (loop for letter across "abcd" collect (format nil "~a~a" directory letter))))
               (last nil))
          (labels ((at (name) (concatenate 'string from name))
                   (any () (nth (random (length names)) names))
                   (write-one ()
                     (put-file (ensure-directories-exist (at (any))) (format nil "text ~3,'0d" (incf count))))
                   (change ()
                     (let ((name (any)) (other (any)))
                       (case (random 4)
                         ((0 1) (write-one))
                         (2 (when (tuatara.io:path-stamp (at name)) (sb-posix:rename (at name) (at other))))
                         (3 (when (and (tuatara.io:path-stamp (at name)) (not (tuatara.io:path-stamp (at other))))
                              (sb-posix:link (at name) (at other))))))
                     (setf last (texts-under from))))
            (dolist (directory '("k/l/" "m/")) (ensure-directories-exist (at directory)))
            (dotimes (i 10) (write-one))
            (setf last (texts-under from))
            (let ((said (handler-case
                            (progn (move-as-to-another-drive
                                    (string-right-trim "/" from) (concatenate 'string root "t")
                                    :progress (lambda (octets)
                                                (declare (ignore octets))
                                                (when (zerop (random 4)) (change))))
                                   nil)
                          (tuatara.io:file-system-error (e) (princ-to-string e))))
                  (old (and (tuatara.io:path-stamp from) (texts-under from)))
                  (new (and (tuatara.io:path-stamp (concatenate 'string root "t"))
                            (texts-under (concatenate 'string root "t/")))))
              (when old (incf left-somewhere))
              (is eq (and old t) (and said t) "run ~d: ~a" run said)
              (false (loop for (name . text) in last
                           unless (or (equal text (text-at name old)) (equal text (text-at name new)))
                             collect name)
                     "run ~d lost some" run))))))
    ;; it tried both: some were changed after they were copied, some were not
    (true (< 5 left-somewhere 40) "~d" left-somewhere)))
