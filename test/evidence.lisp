;;;; test/evidence.lisp --- Evidence directories: opened safely, and nothing written in them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test evidence-directories
  :description "Evidence directories: the entries of *evidence-directories* matched by their paths, with * in them or not, links and mounts followed; every write there refused in one wording; files there opened safely, and held while it cannot be told what is evidence; nothing looked at while the setting is empty.")

(defmacro with-evidence-directories ((value) &body body)
  "Run BODY with *EVIDENCE-DIRECTORIES* set to VALUE for every thread, set back after."
  (let ((old (gensym)))
    `(let ((,old tuatara-user:*evidence-directories*))
       (unwind-protect (progn (setf tuatara-user:*evidence-directories* ,value) ,@body)
         (setf tuatara-user:*evidence-directories* ,old)))))

(define-test (evidence-directories nothing-made-or-touched-there-by-rimu)
  (with-operations-tree (dir)
    (let ((time (tuatara.io:stamp-mtime (tuatara.io:path-stamp (namestring (here dir "sub/c.txt"))))))
      (with-evidence-directories ((list (namestring (here dir "sub/"))))
        (dolist (keys (list "a x RET" "a c . t x t RET"
                            (format nil "+ C-a C-k ~a C-j" (rimu-typed (namestring (here dir "sub/x"))))))
          (true (tuatara.frontend.fake:fake-frame-showing (ops-session (here dir "sub/") keys :width 300)
                                                          "evidence directory")
                keys))
        ;; refused whole before it begins: what is elsewhere is left alone too
        (flet ((at (name) (concatenate 'string (tuatara.io:native dir) name)))
          (loop for (verb . names) in '((:touch "a.txt" "sub/c.txt") (:new-file "new" "sub/new")
                                        (:new-directory "new" "sub/new") (:trash "a.txt" "sub/c.txt")
                                        (:delete "a.txt" "sub/c.txt"))
                for pairs = (mapcar (lambda (name) (list (at name))) names)
                for operation = (tuatara.defaults::make-rimu-operation verb pairs nil nil nil)
                for before = (tuatara.io:path-stamp (at "a.txt"))
                do (sleep 0.02)
                   (tuatara.defaults::rimu-operate operation pairs)
                   (true (tuatara.defaults::rimu-operation-refused operation) "~(~a~)" verb)
                   (is = 0 (tuatara.defaults::rimu-operation-done operation))
                   (true (tuatara.io:same-state-p before (tuatara.io:path-stamp (at "a.txt"))) "~(~a~)" verb)
                   (false (tuatara.io:path-stamp (at "new") :failure nil)))))
      (false (tuatara.io:path-stamp (namestring (here dir "sub/x")) :failure nil))
      (is eql time (tuatara.io:stamp-mtime (tuatara.io:path-stamp (namestring (here dir "sub/c.txt"))))))))

(define-test (evidence-directories touching-and-making-there-refused-as-every-command-is)
  ;; the command itself ends in the refusal, its words said once and as they are, though a job looked; a file
  ;; with another name in evidence, told only by the write, too
  (with-operations-tree (dir)
    (sb-posix:link (tuatara.io:native (here dir "sub/c.txt")) (tuatara.io:native (here dir "twin.txt")))
    (with-evidence-directories ((list (namestring (here dir "sub/"))))
      (loop for (list keys) in (list '("sub/" "a x RET") '("sub/" "a c . t x t RET") '("" "a t w i n . t x t RET")
                                     (list "sub/" (format nil "+ C-a C-k ~a C-j"
                                                          (rimu-typed (namestring (here dir "sub/x"))))))
            do (let ((signalled '()) (logged '()))
                 (sb-int:encapsulate 'tuatara.defaults::rimu-touch-or-make 'noted
                                     (lambda (function &rest arguments)
                                       (handler-bind ((error (lambda (condition) (push condition signalled))))
                                         (apply function arguments))))
                 (sb-int:encapsulate 'tuatara.command::log-message 'noted
                                     (lambda (function text &rest arguments)
                                       (push text logged)
                                       (apply function text arguments)))
                 (unwind-protect (ops-session (here dir list) keys :width 300)
                   (sb-int:unencapsulate 'tuatara.command::log-message 'noted)
                   (sb-int:unencapsulate 'tuatara.defaults::rimu-touch-or-make 'noted))
                 (is = 1 (length signalled) "~a" keys)
                 (true (typep (first signalled) 'tuatara.io:writing-refused) "~a" keys)
                 (is equal (list (princ-to-string (first signalled)))
                     (remove-if-not (lambda (text) (search "evidence" text)) logged)
                     "~a" keys))))))

(define-test (evidence-directories visit-that-fails-leaves-no-buffer)
  ;; a file there opened as usual is read-only from the first, and when its visit fails no buffer of it is left
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "seized.txt" dir))) (seen '()))
      (alexandria:write-string-into-file "as found" path)
      (with-evidence-directories ((list (namestring dir)))
        (sb-int:encapsulate 'tuatara.io::note-file-tail 'failing
                            (lambda (original buffer rope)
                              (declare (ignore original rope))
                              (push (and (tuatara.buffer:buffer-read-only-p buffer) (tuatara.io:safe-visit-p buffer))
                                    seen)
                              (error "No room for it.")))
        (unwind-protect (fail (tuatara.io:visit-file path))
          (sb-int:unencapsulate 'tuatara.io::note-file-tail 'failing))
        (is equal '(t) seen)
        (false (tuatara.io:buffer-for-file path))
        (multiple-value-bind (buffer existing) (tuatara.io:visit-file path)
          (false existing)
          (true (tuatara.buffer:buffer-read-only-p buffer))
          (is eq :evidence (tuatara.io:safe-visit-kind buffer))
          (tuatara.buffer:kill-buffer buffer))))))

(defun operation-refusal (job)
  "Why JOB, a rimu operation, did nothing as it would have written in an
evidence directory, once it has ended; NIL when it did not refuse. It is
taken off the jobs, no editor taking it in."
  (when job
    (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10)
    (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
    (tuatara.defaults::rimu-operation-refused job)))

(defmacro with-case-directory ((root evidence work) &body body)
  "Run BODY in a test directory ROOT holding cases/2026-0001/evidence/ (EVIDENCE,
with a.txt and b.pdf in it, and a directory sub/ holding c.txt) and
cases/2026-0001/work/ (WORK), each bound to its native name ending in /."
  `(with-test-directory (,root)
     (let* ((,root (namestring ,root))
            (,evidence (namestring (ensure-directories-exist (merge-pathnames "cases/2026-0001/evidence/sub/" ,root))))
            (,evidence (subseq ,evidence 0 (- (length ,evidence) 4)))
            (,work (namestring (ensure-directories-exist (merge-pathnames "cases/2026-0001/work/" ,root)))))
       (declare (ignorable ,work))
       (put-file (concatenate 'string ,evidence "a.txt") "kept as found")
       (put-file (concatenate 'string ,evidence "b.pdf") "%PDF-1.4 not really")
       (put-file (concatenate 'string ,evidence "sub/c.txt") "deeper")
       (unwind-protect (progn ,@body)
         (kill-buffers-visiting ,root)
         ;; the evidence made writable again, so that the test directory can go
         (setf tuatara-user:*evidence-directories* nil)))))

(defmacro with-invented-places ((place entries &rest names) &body body)
  "Run BODY in a test directory where PLACE, a local function, gives the path of a
name in it, once NAMES are made: a name ending in / a directory, (LINK TARGET) a
symbolic link, any other a file. *EVIDENCE-DIRECTORIES* is ENTRIES, evaluated then."
  (let ((dir (gensym "DIR")))
    `(with-test-directory (,dir)
       (let ((,dir (tuatara.io:native ,dir)))
         (flet ((,place (name) (concatenate 'string ,dir name)))
           (declare (ignorable #',place))
           (dolist (name ',names)
             (if (consp name)
                 (sb-posix:symlink (,place (second name)) (,place (first name)))
                 (let ((path (sb-ext:parse-native-namestring (,place name))))
                   (ensure-directories-exist path)
                   (unless (uiop:string-suffix-p name "/") (put-file path "as found")))))
           (with-evidence-directories (,entries) ,@body))))))

(defun mounts-with-far (drives file)
  "FILE made to hold the table of the drives mounted with DRIVES of other machines,
each (DIRECTORY &optional NUMBERS ROOT): where it is mounted, the drive's numbers
and the directory of it that is."
  (put-file file (format nil "~{~a~%~}~:{~d ~a ~a ~a ~a rw - nfs4 server:/x rw~%~}"
                         (tuatara.defaults::mount-table-lines "/proc/self/mountinfo")
                         (loop for (directory numbers root) in drives
                               for id from 900
                               for place = (string-right-trim "/" directory)
                               collect (list id (fifth (tuatara.defaults::mount-seen
                                                        place (tuatara.defaults::mounts-shown)))
                                             (or numbers (format nil "0:~d" id)) (or root "/") place)))))

(defun mounts-read-before-p (drives)
  "True when a look at the disk is under way on this thread that read the drives mounted before DRIVES
\(MOUNTS-WITH-FAR) were among them."
  (let ((mounts tuatara.defaults::*mounts*))
    (and (consp mounts)
         (notany (lambda (mount)
                   (member (third mount) drives
                           :key (lambda (drive) (string-right-trim "/" (first drive))) :test #'string=))
                 mounts))))

(defmacro with-far-drives ((drives answers &key (looked (gensym)) (fails '(constantly nil))) &body body)
  "Run BODY with DRIVES (MOUNTS-WITH-FAR) taken for drives of other machines. A path
is answered for when the function ANSWERS says so, and examining one that FAILS
is true of gives the error of a drive cut off. LOOKED is bound to a list whose
car holds each path there, a drive's own place too, examined in this process, but not
what a look at the disk begun before the drives were far still examines."
  (let ((before (gensym)) (table (gensym)) (places (gensym)))
    `(let ((,before tuatara.defaults::*mounts-info-file*) (,looked (list '())) (,places ,drives)
           (,table (format nil "/tmp/tuatara-mounts-~d-~36r" (sb-posix:getpid) (random (expt 36 8)))))
       (setf tuatara.defaults::*mounts-info-file* (mounts-with-far ,places ,table))
       (sb-int:encapsulate 'tuatara.defaults::path-answers-p 'far
                           (lambda (function path)
                             (declare (ignore function))
                             (funcall ,answers path)))
       (sb-int:encapsulate 'tuatara.io::statx-fields 'far
                           (lambda (function dirfd name &rest arguments)
                             (when (and (stringp name)
                                        (some (lambda (drive) (tuatara.io:path-within-p name (first drive))) ,places)
                                        (not (mounts-read-before-p ,places)))
                               (push name (car ,looked)))
                             (if (and (stringp name) (funcall ,fails name))
                                 (values nil sb-posix:enotconn)
                                 (apply function dirfd name arguments))))
       (unwind-protect
            (progn
              ;; another thread, such as the one writing state, may have asked of the entries already and followed
              ;; them there while it was no far drive: what it learnt goes
              (setf tuatara-user:*evidence-directories* (copy-tree tuatara-user:*evidence-directories*))
              ,@body)
         (sb-int:unencapsulate 'tuatara.io::statx-fields 'far)
         (sb-int:unencapsulate 'tuatara.defaults::path-answers-p 'far)
         (setf tuatara.defaults::*mounts-info-file* ,before)
         (delete-file ,table)))))

(defmacro with-far-drive ((directory answers looked) &body body)
  "Run BODY with DIRECTORY taken for a drive of another machine, which answers when
ANSWERS is true; LOOKED as WITH-FAR-DRIVES has it."
  `(with-far-drives ((list (list ,directory))
                     ;; what is asked of another place, as the directory the drive is mounted in, is answered
                     (lambda (path) (or ,answers (not (tuatara.io:path-within-p path ,directory))))
                     :looked ,looked)
     ,@body))

(defmacro at-once (form)
  "Test that FORM takes no longer than the editor's thread may wait, and give what it gives."
  (let ((start (gensym)))
    `(let ((,start (get-internal-real-time)))
       (multiple-value-prog1 ,form
         (true (< (- (get-internal-real-time) ,start)
                  (* 15/100 internal-time-units-per-second (machine-slowdown)))
               "~s at once" ',form)))))

(defun second-name-p (path)
  "True when the file at PATH has another name that is or may be in evidence."
  (eq :second-name (nth-value 1 (tuatara.defaults::evidence-reason path nil t))))

(defun evidence-found ()
  "The directories there that the first entry of *EVIDENCE-DIRECTORIES*, a path,
marks (EVIDENCE-ENTRIES), sorted."
  (sort (remove :directory (getf (first (tuatara.defaults::evidence-entries)) :places)
                :key #'tuatara.io:path-kind :test-not #'eq)
        #'string<))

(defun evidence-directory-of (path)
  "The evidence directory PATH is in, or NIL (EVIDENCE-PATH-P)."
  (values (tuatara.defaults::evidence-path-p path)))

(define-test (evidence-directories matched-by-paths-and-stars)
  (with-case-directory (root evidence work)
    (let ((file (concatenate 'string evidence "a.txt"))
          (deeper (concatenate 'string evidence "sub/c.txt")))
      ;; empty: nothing is evidence, and nothing is looked at
      (with-evidence-directories ('())
        (false (evidence-directory-of file))
        (false (tuatara.io:writing-refused-anywhere-p)))
      (dolist (setting (list (list (concatenate 'string root "cases/*/evidence/"))
                             (list evidence)
                             ;; names compared without regard to case
                             (list (concatenate 'string root "CASES/*/Evidence/"))))
        (with-evidence-directories (setting)
          (is string= evidence (evidence-directory-of file) "~s" setting)
          (is string= evidence (evidence-directory-of deeper) "~s" setting)
          (is string= evidence (evidence-directory-of evidence) "the directory itself: ~s" setting)
          (false (evidence-directory-of (concatenate 'string work "notes.org")) "~s" setting)
          (false (evidence-directory-of (concatenate 'string root "cases/2026-0001/")) "~s" setting)
          (true (tuatara.io:writing-refused-anywhere-p))))
      ;; the entry that matched is told as written
      (let ((entry (concatenate 'string root "cases/*/evidence/")))
        (with-evidence-directories (`("/nowhere/*/evidence/" ,entry))
          (is equal entry (nth-value 1 (tuatara.defaults::evidence-path-p file))))))))

(define-test (evidence-directories shown-text-mode-plain-when-safe)
  ;; text of an evidence file shown in a buffer of another kind (an older version, a preview) is
  ;; plain, as the file's own buffer is; outside an evidence directory its name and first line pick the mode
  (with-case-directory (root evidence work)
    (let ((octets (tuatara.text:string-octets (format nil "* heading~%")))
          (shebang (tuatara.text:string-octets (format nil "#!/bin/sh~c~%echo~%" #\Return))))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (is eq 'tuatara.modes:fundamental-mode
            (tuatara.defaults::mode-for-shown-text (concatenate 'string evidence "notes.org") octets))
        (is eq 'tuatara.modes:fundamental-mode
            (tuatara.defaults::mode-for-shown-text (concatenate 'string evidence "run") shebang)))
      (with-evidence-directories ('())
        (is eq 'tuatara.defaults::org-mode
            (tuatara.defaults::mode-for-shown-text (concatenate 'string work "notes.org") octets))
        (isnt eq 'tuatara.modes:fundamental-mode
              (tuatara.defaults::mode-for-shown-text (concatenate 'string work "run") shebang))))))

(define-test (evidence-directories tick-sees-a-change-in-place)
  ;; *evidence-directories* changed in place, the same list: a buffer of a file now in an evidence
  ;; directory is made read-only as for a new value
  (with-case-directory (root evidence work)
    (let ((setting (list (concatenate 'string work "elsewhere/")))
          (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "a.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path (concatenate 'string evidence "a.txt")))
      (unwind-protect
           (with-evidence-directories (setting)
             (tuatara.defaults::evidence-tick nil)
             (false (tuatara.defaults::buffer-read-only-p buffer))
             (setf (first setting) evidence)
             (tuatara.defaults::evidence-tick nil)
             (true (tuatara.defaults::buffer-read-only-p buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence-directories tick-sees-new-rules)
  ;; rules read again with the setting as it was (a drive mounted, a link learnt): a buffer of a file that is
  ;; evidence now is made read-only as for a new setting
  (with-case-directory (root evidence work)
    (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "a.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path (concatenate 'string evidence "a.txt")))
      (unwind-protect
           (with-evidence-directories ((list (concatenate 'string work "elsewhere/")))
             (tuatara.defaults::evidence-tick nil)
             (false (tuatara.defaults::buffer-read-only-p buffer))
             (sb-int:encapsulate 'tuatara.defaults::evidence-mark 'now-evidence
                                 (lambda (function path &rest keys)
                                   (declare (ignore function path keys))
                                   (tuatara.defaults::make-place-mark
                                    :marked (string-right-trim "/" evidence) evidence)))
             (unwind-protect
                  (progn (tuatara.defaults::next-evidence-generation)
                         (tuatara.defaults::evidence-tick nil))
               (sb-int:unencapsulate 'tuatara.defaults::evidence-mark 'now-evidence))
             (true (tuatara.defaults::buffer-read-only-p buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence-directories answer-kept-under-the-generation-it-began-in)
  ;; rules coming in while a buffer's answer is worked out have it worked out again, not kept as of the new ones
  (with-case-directory (root evidence work)
    (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "a.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path (concatenate 'string evidence "a.txt")))
      (unwind-protect
           (with-evidence-directories ((list evidence))
             (sb-int:encapsulate 'tuatara.defaults::evidence-mark 'rules-came-in
                                 (lambda (function path &rest keys)
                                   (declare (ignore function path keys))
                                   (tuatara.defaults::next-evidence-generation)
                                   nil))
             (unwind-protect (false (tuatara.defaults::buffer-evidence buffer))
               (sb-int:unencapsulate 'tuatara.defaults::evidence-mark 'rules-came-in))
             (is string= evidence (tuatara.defaults::buffer-evidence buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence-directories preview-mode-plain-when-safe)
  ;; rimu's preview of an Org note in an evidence directory is plain text; one elsewhere is in Org mode
  (with-case-directory (root evidence work)
    (put-file (concatenate 'string evidence "notes.org") (format nil "* heading~%"))
    (put-file (concatenate 'string work "notes.org") (format nil "* heading~%"))
    (flet ((preview-mode (directory)
             (rimu-session directory '("g f n o t e s . o r g RET" :tick :tick) :preview t :width 120)
             (let ((preview (find-if (lambda (b) (search "notes.org (preview" (tuatara.buffer:buffer-name b)))
                                     tuatara.buffer:*buffers*)))
               (true preview)
               (prog1 (and preview (type-of (tuatara.defaults::buffer-major-mode preview)))
                 (rimu-forget)))))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (is eq 'tuatara.modes:fundamental-mode (preview-mode evidence))
        (is eq 'tuatara.defaults::org-mode (preview-mode work))))))

(define-test (evidence-directories entries-read-or-said)
  ;; an entry that cannot be read is said, and fails closed: while it stands every file is evidence, opened
  ;; safely and never written, the entries read still naming their own directories
  (with-case-directory (root evidence work)
    (with-evidence-directories (`("relative/evidence/" "~other/evidence/" 42
                             ,(concatenate 'string root "cases/*/evidence/")))
      (let ((problems (tuatara.defaults::evidence-problems-words)))
        (is = 3 (length problems))
        (true (every (lambda (words) (search "counts as evidence until it is mended" words)) problems))
        (true (find-if (lambda (words) (search "is not a path from the root" words)) problems)))
      (is string= evidence (evidence-directory-of (concatenate 'string evidence "a.txt")))
      (is eq :evidence (nth-value 1 (tuatara.defaults::evidence-reason (concatenate 'string evidence "a.txt"))))
      (let ((elsewhere (concatenate 'string work "notes.txt")))
        (is string= "/" (evidence-directory-of elsewhere))
        (true (search "cannot be read" (tuatara.defaults::place-refusal elsewhere)))
        (is eq :held (nth-value 1 (tuatara.defaults::evidence-reason elsewhere)))
        (true (tuatara.defaults::directory-holds-evidence-p work))
        ;; but Tuatara's own configuration, where the entry is mended
        (let ((init (tuatara.defaults::config-path "init.lisp")))
          (false (evidence-directory-of init))
          (false (tuatara.defaults::place-refusal init))
          (false (tuatara.defaults::directory-holds-evidence-p (tuatara.defaults::config-path "")))))
      (true (find-if (lambda (line) (search "cannot be read, every file evidence" line))
                     (tuatara.defaults::evidence-self-check-lines))))
    ;; a setting that is no list of entries fails closed too
    (with-evidence-directories ("~/cases/")
      (is string= "/" (evidence-directory-of (concatenate 'string work "notes.txt"))))
    ;; self-check: none (off), or how many entries, the directories they mark not gone through
    (with-evidence-directories ('())
      (is equal '("Evidence directories: none (off)") (tuatara.defaults::evidence-self-check-lines)))
    ;; one that cannot be read, named with why
    (with-evidence-directories ('("~nobody/x/"))
      (destructuring-bind (count unread) (tuatara.defaults::evidence-self-check-lines)
        (is string= "Evidence directories: 1 entry (*evidence-directories*)" count)
        (true (uiop:string-prefix-p "  \"~nobody/x/\": cannot be read, every file evidence until it is mended: " unread))
        (is string= (getf (first (tuatara:evidence-entries)) :why)
            (subseq unread (+ 2 (search ": " unread :from-end nil :start2 (search "mended" unread)))))))
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")
                              ,(concatenate 'string root "nothing/*/here/")))
      (with-functions-replaced ((tuatara.defaults::walk-directory
                                 (lambda (&rest arguments) (declare (ignore arguments)) (error "gone through"))))
        (is equal '("Evidence directories: 2 entries (*evidence-directories*)")
            (tuatara.defaults::evidence-self-check-lines))))
    ;; the disk cannot be looked at: said, and an entry that cannot be read named all the same
    (with-evidence-directories ((list evidence "~nobody/x/"))
      (with-functions-replaced ((tuatara.defaults::take-places-look
                                 (lambda (kept) (declare (ignore kept)) (error "no mounts"))))
        (destructuring-bind (count failed unread) (tuatara.defaults::evidence-self-check-lines)
          (true (search "2 entries" count))
          (true (search "nothing is written until they can: no mounts" failed))
          (true (search "\"~nobody/x/\": cannot be read, every file evidence" unread)))))
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")
                              ,(concatenate 'string root "nothing/*/here/")))
      (is equal (list evidence) (evidence-found)))))

(define-test (evidence-directories entries-told)
  ;; each entry as it is read, with the directories it marks or where to look for them, and a test of one
  (with-invented-places (place '() "cases/1/evidence/a" "cases/2/evidence/" "work/" ("led" "work"))
    (setf tuatara-user:*evidence-directories*
          (list (place "cases/*/evidence/") (place "cases/**/evidence/") (place "led/") '(:name "seized") "~nobody/x/"
                "/ssh:kiwi:/cases/"))
    (destructuring-bind (path pattern led name unread remote) (tuatara:evidence-entries)
      (is equal '(:path :pattern :path :pattern :unread :remote)
          (loop for entry in (list path pattern led name unread remote) collect (getf entry :kind)))
      (is equal (list (place "cases/1/evidence/") (place "cases/2/evidence/")) (sort (getf path :places) #'string<))
      (is equal (list (place "cases/")) (getf pattern :places))
      ;; a link: where it leads
      (true (member (place "work/") (getf led :places) :test #'string=))
      (is equal '("/") (getf name :places))
      (is equal '(nil nil nil t nil nil)
          (loop for entry in (list path pattern led name unread remote) collect (getf entry :anywhere)))
      (is equal '(nil nil) (list (getf unread :places) (getf remote :places)))
      (true (stringp (getf unread :why)))
      (is string= "~nobody/x/" (getf unread :entry))
      (is eq :marked (funcall (getf name :marks) (place "cases/1/seized/")))
      (false (funcall (getf name :marks) (place "work/")))
      (is eq :marked (funcall (getf path :marks) (place "cases/1/evidence/")))
      (false (getf path :waiting)))))

(define-test (evidence-directories links-and-mounts-followed)
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let ((link (concatenate 'string work "link-to-evidence"))
            (file-link (concatenate 'string work "a-link.txt")))
        (sb-posix:symlink (string-right-trim "/" evidence) link)
        (sb-posix:symlink (concatenate 'string evidence "a.txt") file-link)
        ;; through a link to the directory, and through .. on the way
        (is string= evidence (evidence-directory-of (concatenate 'string link "/a.txt")))
        (is string= evidence (evidence-directory-of (concatenate 'string work "../evidence/a.txt")))
        ;; a link elsewhere leading to a file of evidence is the link's own place: taking it away is no write there;
        ;; asked whether it may be written, by path alone, it is judged by where it leads as well
        (false (evidence-directory-of file-link))
        (false (tuatara.io:writing-refusal file-link :follow nil))
        ;; writing through it is: the save goes to where it leads
        (fail (tuatara.io:write-text-file (tuatara.text:string->rope "changed") file-link) 'tuatara.io:writing-refused)
        (is string= "kept as found" (file-text (concatenate 'string evidence "a.txt")))
        ;; a directory opened is judged by where it really is, whatever path led to it
        (let ((fd (sb-posix:open link (logior sb-posix:o-rdonly sb-posix:o-directory))))
          (unwind-protect (true (tuatara.io:writing-refusal (concatenate 'string work "elsewhere.txt") :dirfd fd))
            (sb-posix:close fd))))
      ;; the same directory mounted at a second place is evidence there too, a drive mounted at a name that
      ;; is no UTF-8 (octet E9, an é in Latin-1) read as any other
      (let ((info (concatenate 'string root "mountinfo"))
            (other (namestring (ensure-directories-exist (merge-pathnames "mounted-again/" root)))))
        (alexandria:write-byte-vector-into-file
         (tuatara.text:string-octets
          (format nil "1 0 0:900 / / rw - x x rw~%4 1 0:902 / /mnt/caf~c rw - x x rw~%2 1 0:901 / ~a rw - x x rw~%~
                       3 1 0:901 / ~a rw - x x rw~%"
                  (code-char #xDCE9) (string-right-trim "/" (concatenate 'string root "cases"))
                  (string-right-trim "/" other)))
         info :if-exists :supersede)
        (let ((tuatara.defaults::*mounts-info-file* info))
          (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
            (is string= evidence (evidence-directory-of (concatenate 'string other "2026-0001/evidence/a.txt")))
            (false (evidence-directory-of (concatenate 'string other "2026-0001/work/a.txt")))))))))

(defmacro refused (form)
  "True when FORM signals WRITING-REFUSED saying the evidence rule."
  `(handler-case (progn ,form nil)
     (tuatara.io:writing-refused (e)
       (and (search "is an evidence directory (*evidence-directories*: " (princ-to-string e)) t))))

(defmacro refused-any (form)
  "True when FORM signals WRITING-REFUSED."
  `(handler-case (progn ,form nil) (tuatara.io:writing-refused () t)))

(define-test (evidence-directories directory-renamed-by-the-setting)
  ;; whether a directory holds evidence, and so is not renamed whole, is told from the setting: a
  ;; tree outside every evidence directory is renamed with none of its directories opened
  (with-case-directory (root evidence work)
    (let ((from (concatenate 'string work "tree/"))
          (opened 0))
      (dotimes (i 200)
        (ensure-directories-exist (format nil "~asub~d/" from i)))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (sb-int:encapsulate 'tuatara.io::open-directory-entry 'counting
                            (lambda (function &rest arguments) (incf opened) (apply function arguments)))
        (unwind-protect
             (progn
               (tuatara.io:rename-path from (concatenate 'string work "moved"))
               (is = 0 opened)
               (true (refused (tuatara.io:rename-path (concatenate 'string root "cases/")
                                                      (concatenate 'string root "elsewhere"))))
               ;; nor swapped with another, which moves it as well
               (true (refused (tuatara.io:rename-path (concatenate 'string work "moved")
                                                      (concatenate 'string root "cases")
                                                      :replace :exchange))))
          (sb-int:unencapsulate 'tuatara.io::open-directory-entry 'counting))
        (true (tuatara.io:path-kind (concatenate 'string work "moved/sub0/")))
        (true (tuatara.io:path-kind evidence))))))

(define-test (evidence-directories every-write-refused)
  (with-case-directory (root evidence work)
    (let* ((a (concatenate 'string evidence "a.txt"))
           (outside (put-file (concatenate 'string work "out.txt") "outside"))
           (outside (namestring outside))
           (before (directory-listing-of root)))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (true (refused (tuatara.io:write-text-file (tuatara.text:string->rope "x") a)))
        (true (refused (tuatara.io:write-text-file (tuatara.text:string->rope "x")
                                                   (concatenate 'string evidence "new.txt"))))
        (true (refused (tuatara.io:replace-file a "x")))
        (true (refused (tuatara.io:write-new-file (concatenate 'string evidence "new.txt") "x")))
        (true (refused (tuatara.io:write-private-file (concatenate 'string evidence "new.txt") "x")))
        (true (refused (tuatara.io:copy-regular-file outside (concatenate 'string evidence "in.txt"))))
        (true (refused (tuatara.io:copy-path-tree outside (concatenate 'string evidence "in.txt"))))
        (true (refused (tuatara.io:copy-to-free-name outside evidence "in.txt")))
        (true (refused (tuatara.io:call-with-free-file evidence "in.mbox" (lambda (fd path) (list fd path)))))
        (true (refused (tuatara.io:append-to-file (concatenate 'string evidence "journal") "x")))
        (true (refused (tuatara.io:rename-path a (concatenate 'string work "a.txt"))))
        (true (refused (tuatara.io:rename-path outside (concatenate 'string evidence "out.txt"))))
        (true (refused (tuatara.io:move-path a (concatenate 'string work "a.txt"))))
        (true (refused (tuatara.io:make-directory (concatenate 'string evidence "new/"))))
        (true (refused (tuatara.io:ensure-directories (concatenate 'string evidence "new/deeper/"))))
        (true (refused (tuatara.io:remove-file a)))
        (true (refused (tuatara.io:touch-path a)))
        (true (refused (tuatara.io:make-symbolic-link "/etc/hostname" (concatenate 'string evidence "l"))))
        (true (refused (tuatara.io:make-hard-link outside (concatenate 'string evidence "h"))))
        ;; a second name elsewhere changes the file of evidence too
        (true (refused (tuatara.io:make-hard-link a (concatenate 'string work "h"))))
        (true (operation-refusal
               (tuatara.defaults::rimu-start-operation :hardlink (list (cons a (concatenate 'string work "h2"))) nil)))
        (true (refused (tuatara.io:wipe-file a)))
        (true (refused (tuatara.io:delete-tree a)))
        (true (refused (tuatara.io:trash-path a)))
        (true (refused (tuatara.io:open-scratch-file evidence)))
        (true (refused (tuatara.io:create-free-file evidence (lambda (n) (format nil "f~d" n)))))
        ;; the directory itself, and a directory holding it, are not deleted, moved or renamed
        (true (refused (tuatara.io:delete-tree evidence)))
        (true (refused (tuatara.io:delete-tree (concatenate 'string root "cases/"))))
        (true (refused (tuatara.io:rename-path (concatenate 'string root "cases/2026-0001")
                                               (concatenate 'string root "moved"))))
        (true (refused (tuatara.io:trash-path (concatenate 'string root "cases/"))))
        ;; nor a program let write in it
        (true (refused (tuatara.io::mount-arguments '()
                                                    (list (string-right-trim "/" (concatenate 'string root "cases")))
                                                    '())))
        ;; the editor's own directories are not put there, and a state file's lock is not made there
        (let ((tuatara-user:*cache-directory* evidence))
          (true (refused (tuatara.io:cache-directory))))
        (false (tuatara.io:call-with-state-lock (concatenate 'string evidence "recent") (lambda () t)))
        ;; and it is not writable, so that nothing tries
        (false (tuatara.io:writable-p evidence))
        (false (tuatara.io:writable-p a))
        ;; next to it, all as usual
        (tuatara.io:write-new-file (concatenate 'string work "new.txt") "fine")
        (tuatara.io:copy-regular-file a (concatenate 'string work "copy.txt"))
        (is string= "kept as found" (file-text (concatenate 'string work "copy.txt")))
        (true (tuatara.io:writable-p work)))
      ;; nothing in the evidence changed, nothing added
      (is equal (remove-if (lambda (p) (search "/work/" p)) before)
          (remove-if (lambda (p) (search "/work/" p)) (directory-listing-of root))))))

(defun directory-listing-of (root)
  "Every file and directory under ROOT with its contents, sorted, as strings."
  (let ((found '()))
    (uiop:collect-sub*directories (pathname root) t t
                                  (lambda (dir)
                                    (push (namestring dir) found)
                                    (dolist (file (uiop:directory-files dir))
                                      (push (format nil
                                                    "~a=~a"
                                                    (namestring file)
                                                    (ignore-errors (file-text file))) found))))
    (sort found #'string<)))

(define-test (evidence-directories opened-safely-by-any-command)
  (with-case-directory (root evidence work)
    (with-fresh-state
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((a (concatenate 'string evidence "a.txt")))
          ;; C-x C-f opens it safely by itself, and says why
          (multiple-value-bind (f editor)
              (run-keys (format nil "C-x C-f C-a C-k ~a RET" (key-string a)) :width 700 :height 12)
            (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
              (true (tuatara.io:safe-visit-p b))
              (true (tuatara.buffer:buffer-local b :read-only))
              (true (tuatara.frontend.fake:fake-frame-showing f "a.txt opened safely: it is in the evidence directory"))
              (true (tuatara.frontend.fake:fake-frame-showing f "it stays so, being evidence"))))
          (kill-buffers-visiting root)
          ;; it stays opened safely
          (true (tuatara.frontend.fake:fake-frame-showing
                 (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET" (key-string a))
                           :width 700
                           :height 12)
                 "a.txt stays opened safely: it is in the evidence directory"))
          (kill-buffers-visiting root)
          ;; C-x C-w of a file elsewhere into the evidence directory is refused, said in the one wording
          (let ((f (run-keys (format nil "C-x C-w C-a C-k ~a RET" (key-string (concatenate 'string evidence "w.txt")))
                             :file (concatenate 'string work "w.txt") :width 700 :height 12)))
            (true (tuatara.frontend.fake:fake-frame-showing f "is an evidence directory (*evidence-directories*: "))
            (false (probe-file (concatenate 'string evidence "w.txt")))))))))

(define-test (evidence-directories opened-by-one-look)
  ;; everything asked as a file is opened is told by one look at the disk
  (with-case-directory (root evidence work)
    (let ((file (put-file (concatenate 'string work "w.txt") "text")) (looks 0)
          (here sb-thread:*current-thread*)
          ;; a slow machine takes a look anew when it is a second old
          (tuatara.defaults::*places-look-seconds* 600))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (sb-int:encapsulate 'tuatara.defaults::take-places-look 'counted
                            (lambda (function kept)
                              ;; the list of recent files is written meanwhile, on a thread of its own
                              (when (eq here sb-thread:*current-thread*) (incf looks))
                              (funcall function kept)))
        (unwind-protect
             (tuatara.buffer:kill-buffer (tuatara.defaults::visit-path (namestring file) :show #'identity))
          (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'counted))
        (is = 1 looks)))))

(define-test (evidence-directories other-machines-files-told-by-name)
  ;; a file on another machine, by its name alone: in what an entry there names, in what a pattern without a front
  ;; marks, and anywhere while an entry cannot be read
  (let ((file "/ssh:kiwi:/srv/seized/a.txt"))
    (flet ((kind (setting)
             (with-evidence-directories (setting)
               (let ((mark (tuatara.defaults::evidence-mark file)))
                 (and mark (tuatara.defaults::place-mark-kind mark))))))
      (is eq :marked (kind '("/ssh:kiwi:/srv/seized/")))
      (is eq :marked (kind '("/ssh:kiwi:/srv/*/")))
      (is eq nil (kind '("/ssh:kiwi:/srv/other/" "/srv/seized/")))
      (is eq :unread (kind '("seized/")))
      (is eq :marked (kind '((:name "seized"))))
      (is eq nil (kind '((:name "seized" :within "/srv/"))))
      ;; the root there, with ** after it too: every name there, one from the home directory and the root itself
      (dolist (root '("/ssh:kiwi:/" "/ssh:kiwi:/**"))
        (dolist (name (list "/ssh:kiwi:/srv/seized/a.txt" "/ssh:kiwi:/a" "/ssh:kiwi:/" "/ssh:kiwi:notes/a" "/ssh:kiwi:"))
          (setf file name)
          (is eq :marked (kind (list root)) "~a by ~a" name root))
        (dolist (name '("/ssh:kaka:/srv/a" "/srv/a"))
          (setf file name)
          (is eq nil (kind (list root)) "~a by ~a" name root)))
      ;; any one directory in the root is not the root itself
      (loop for (name . kind) in '(("/ssh:kiwi:/srv/a" . :marked) ("/ssh:kiwi:/srv" . :marked) ("/ssh:kiwi:/")
                                   ("/ssh:kiwi:notes/a"))
            do (setf file name)
               (is eq kind (kind '("/ssh:kiwi:/*/")) "~a" name))
      ;; a machine named without the colon after it
      (setf file "/srv/a")
      (is eq :unread (kind '("/ssh:kiwi"))))))

(define-test (evidence-directories held-until-the-entry-is-mended)
  ;; while an entry cannot be read a file opens safely, the mode line saying why, and one open already turns
  ;; read-only; once it is mended, those no entry marks are as usual
  (with-case-directory (root evidence work)
    (let ((notes (namestring (put-file (concatenate 'string work "notes.txt") "notes")))
          (open (namestring (put-file (concatenate 'string work "open.txt") "open")))
          (seized (concatenate 'string evidence "a.txt")) (tuatara.buffer:*buffers* '()))
      (let ((before (tuatara.io:visit-file open)))
        (with-evidence-directories ('("cases/**/evidence/"))
          (tuatara.defaults::evidence-tick nil)
          (true (tuatara.defaults::buffer-read-only-p before))
          (let ((held (tuatara.io:visit-file notes)) (marked (tuatara.io:visit-file seized)))
            (unwind-protect
                 (progn
                   (dolist (buffer (list held marked))
                     (is eq :held (tuatara.io:safe-visit-kind buffer))
                     (is string= " Evidence: setting unread "
                         (first (tuatara.defaults::evidence-mode-line nil buffer))))
                   (setf tuatara-user:*evidence-directories* (list (concatenate 'string root "cases/**/evidence/")))
                   (tuatara.defaults::evidence-tick nil)
                   (false (tuatara.io:safe-visit-p held))
                   (false (tuatara.defaults::buffer-read-only-p held))
                   (false (tuatara.defaults::buffer-read-only-p before))
                   (true (tuatara.io:safe-visit-p marked))
                   (is string= evidence (tuatara.defaults::buffer-evidence marked))
                   (false (tuatara.defaults::evidence-mode-line nil marked)))
              (mapc #'tuatara.buffer:kill-buffer (list before held marked)))))))))

(define-test (evidence-directories changes-kept-when-a-file-becomes-evidence)
  ;; text typed and not saved, then the directory is named as evidence: the buffer is read-only, its text auto-saved
  (with-case-directory (root evidence work)
    (let ((buffer (tuatara.io:visit-file (concatenate 'string evidence "a.txt"))) (tuatara-user:*auto-save* t))
      (unwind-protect
           (let ((tuatara.buffer:*buffers* (list buffer)))
             (tuatara.buffer:buffer-insert buffer 0 "typed ")
             (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
               (tuatara.defaults::evidence-tick nil)
               (true (tuatara.defaults::buffer-read-only-p buffer))
               (is = 1 (tuatara.defaults::auto-save-every-change :seconds 10))
               (is string= "typed kept as found" (auto-saved-text buffer))
               (is string= "kept as found" (file-text (concatenate 'string evidence "a.txt")))))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence-directories not-opened-by-a-link-in-evidence)
  ;; a link in evidence, at the end or on the way, by a link from outside to it or to its directory, or by a .. after a
  ;; link: refused, safely asked for or not, and listed no more than opened, the link's time of access as it was; a
  ;; link outside that leads to a file or a directory in evidence opens
  (with-invented-places (place (list (place "ev/")) "ev/a.txt" "ev/sub/b.txt" ("ev/l.txt" "ev/a.txt")
                                                    ("ev/way" "ev/sub") ("in" "ev") ("in.txt" "ev/a.txt")
                                                    ("to-link" "ev/l.txt") ("twice" "to-link") ("to-way" "ev/way")
                                                    ("beside" "ev/sub"))
    (dolist (link '("ev/l.txt" "ev/way")) (put-link-access-time-back (place link)))
    (dolist (path '("ev/l.txt" "ev/way/b.txt" "in/l.txt" "in/way/b.txt" "to-link" "twice" "to-way/b.txt"
                    "beside/../l.txt"))
      (dolist (safe '(nil t))
        (fail (tuatara.defaults::visit-path (place path) :safe safe :show #'identity) 'tuatara:refusal "~a" path)
        (fail (tuatara.io:visit-file (place path) :safe safe) 'tuatara:refusal "~a" path)))
    (dolist (path '("ev/way/" "in/way/" "to-way/"))
      (fail (tuatara.defaults::rimu-show-directory (place path)) 'tuatara:refusal "~a" path))
    (dolist (link '("ev/l.txt" "ev/way")) (is = 946684800 (link-access-time (place link)) "~a" link))
    (let ((buffer (tuatara.defaults::visit-path (place "in.txt") :show #'identity)))
      (true (tuatara.io:safe-visit-p buffer))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (evidence-directories rimu-goes-to-no-path-by-a-link-in-evidence)
  ;; g p with a path that ends in a link in evidence, or goes by one: refused before it is seen what is there, the
  ;; link's time of access as it was; a file or a directory there, or by a link outside, is gone to
  (with-invented-places (place (list (place "ev/")) "ev/a.txt" "ev/sub/b.txt" ("ev/l.txt" "ev/a.txt")
                                                    ("ev/way" "ev/sub") ("in" "ev") ("to-way" "ev/way")
                                                    ("beside" "ev/sub"))
    (flet ((went (path)
             (let ((f (ops-session (place "") (format nil "g p ~a C-j" (rimu-typed (place path)))
                                   :width (width-for (place path) 300))))
               (not (tuatara.frontend.fake:fake-frame-showing f "to follow it changes its time of access")))))
      (dolist (link '("ev/l.txt" "ev/way")) (put-link-access-time-back (place link)))
      (dolist (path '("ev/l.txt" "ev/way" "ev/way/" "ev/way/b.txt" "in/l.txt" "to-way/b.txt" "beside/../l.txt"))
        (false (went path) "~a" path)
        (dolist (link '("ev/l.txt" "ev/way"))
          (is = 946684800 (link-access-time (place link)) "~a after ~a" link path)))
      (dolist (path '("ev/a.txt" "ev/sub" "in/a.txt")) (true (went path) "~a" path)))))

(define-test (evidence-directories link-in-evidence-reached-by-a-case-that-is-a-link)
  ;; the first thing asked after the setting is made, by a path no mark is known on yet: refused, the time of access of
  ;; the link in evidence as it was; opened, listed and completed alike
  (with-invented-places (place '() "drive/1/evidence/a.txt" "drive/1/evidence/sub/b.txt" "cases/3/" "far/"
                               ("drive/1/evidence/l.txt" "drive/1/evidence/a.txt")
                               ("drive/1/evidence/way" "drive/1/evidence/sub")
                               ("cases/1" "drive/1") ("cases/3/evidence" "drive/1/evidence")
                               ("out" "cases/1/evidence/l.txt") ("outer" "cases/1/evidence")
                               ("case" "cases/1") ("all" "cases") ("far/case" "cases/1") ("near" "far")
                               ("loop" "loop-2") ("loop-2" "loop"))
    (dolist (link '("l.txt" "way")) (put-link-access-time-back (place (format nil "drive/1/evidence/~a" link))))
    (dolist (entry (list (place "cases/*/evidence/") (place "cases/**/evidence/")
                         (list :name "evidence" :within (place "cases/"))
                         (list :regex "[0-9]" :within (place "cases/") :then "evidence")))
      (flet ((anew () (setf tuatara-user:*evidence-directories* (list (copy-seq entry)))))
        (dolist (path '("cases/1/evidence/l.txt" "cases/3/evidence/l.txt" "out" "outer/l.txt" "outer/way/b.txt"
                        "case/evidence/l.txt" "all/1/evidence/l.txt" "all/3/evidence/way/b.txt"
                        "near/case/evidence/l.txt" "near/../case/evidence/l.txt"))
          (anew)
          (fail (tuatara.defaults::visit-path (place path) :show #'identity) 'tuatara:refusal "~s ~a" entry path))
        (dolist (path '("cases/1/evidence/way/" "cases/3/evidence/way/" "outer/way/" "case/evidence/way/"
                        "all/1/evidence/way/"))
          (anew)
          (fail (tuatara.defaults::rimu-show-directory (place path)) 'tuatara:refusal "~s ~a" entry path)
          (anew)
          (fail (tuatara.defaults::rimu-show-in-project (place path)) 'tuatara:refusal "~s ~a" entry path)
          (anew)
          (is equal '() (tuatara.defaults::directory-candidates (place path) nil) "~s ~a" entry path))
        (dolist (link '("l.txt" "way"))
          (is = 946684800 (link-access-time (place (format nil "drive/1/evidence/~a" link))) "~s ~a" entry link))
        ;; a file there opens safely by each, and is not written
        (dolist (path '("case/evidence/a.txt" "all/1/evidence/a.txt" "near/case/evidence/a.txt" "outer/a.txt"))
          (anew)
          (is eq :refused (change-by (place path)) "~s ~a" entry path)
          (anew)
          (let ((buffer (tuatara.defaults::visit-path (place path) :show #'identity)))
            (true (tuatara.io:safe-visit-p buffer) "~s ~a" entry path)
            (tuatara.buffer:kill-buffer buffer)))
        (is string= "as found" (file-text (place "drive/1/evidence/a.txt")))
        (is eq nil (tuatara.defaults::link-in-evidence (place "loop/x")))))))

(define-test (evidence-directories long-ways-looked-along-soon)
  ;; more links in a row than the system follows, and a link to a path of hundreds of names: an answer within a second
  (with-invented-places (place '() "cases/1/evidence/a" "chain/")
    (loop for i below 300
          do (sb-posix:symlink (format nil "l~d" (1+ i)) (place (format nil "chain/l~d" i))))
    (sb-posix:symlink (format nil "~{~a/~}x" (loop repeat 400 collect "name")) (place "long"))
    (setf tuatara-user:*evidence-directories* (list (place "cases/**/evidence/")))
    (let ((start (get-internal-real-time)))
      (is eq nil (tuatara.defaults::link-in-evidence (place "chain/l0")))
      (is eq nil (tuatara.defaults::link-in-evidence (place "long")))
      (is eq nil (kept-by (place "long")))
      (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))))

(define-test (evidence-directories long-ways-told-in-step-with-their-names)
  ;; a dead link to a path of four times the names takes about four times as long to open, not dozens of times, with
  ;; each kind of entry
  (with-invented-places (place '() "cases/1/evidence/a" "ev/a")
    (dolist (n '(200 800))
      (sb-posix:symlink (format nil "~{~a~^/~}" (loop repeat n collect "a")) (place (format nil "dead~d" n))))
    (dolist (entry (list (place "ev/") (place "cases/**/evidence/") (list :name "evidence" :within (place "cases/"))
                         (list :regex "[0-9]" :within (place "cases/") :then "evidence")))
      (flet ((seconds (n)
               (loop repeat 3
                     minimize (let ((start (thread-cpu-time)))
                                (setf tuatara-user:*evidence-directories* (list (copy-seq entry)))
                                (is eq nil (tuatara.defaults::link-in-evidence (place (format nil "dead~d" n))))
                                (is eq nil (kept-by (place (format nil "dead~d" n))))
                                (/ (- (thread-cpu-time) start) internal-time-units-per-second)))))
        (let ((short (seconds 200)) (long (seconds 800)))
          (true (< long (* 12 (max short 1/200))) "~s: ~,3f s, ~,3f s" entry short long))))))

(defmacro with-looks-taken-again (() &body body)
  "Run BODY, where a look at the disk may be taken again a tenth of a second after
what it was told by changed, on the file system of the tests too."
  `(let ((tuatara.defaults::*change-time-seconds* 1/20)
         (tuatara.defaults::*change-time-file-systems* (cons "overlay" tuatara.defaults::*change-time-file-systems*)))
     ,@body))

;;; A plain model of what is evidence, told from a tree kept in memory, to compare the editor's answers with

(defun model-names (path)
  "The names of PATH, a string, in order."
  (remove "" (uiop:split-string path :separator "/") :test #'string=))

(defun model-path (names)
  "NAMES as a path from the root of a model's tree."
  (format nil "~{/~a~}" names))

(defun model-walk (tree path visit)
  "Go along PATH in TREE, a table of what is at each path (:DIRECTORY or a link's target, a
string), as the system does. VISIT is called with the names of the way as it reads at the
start and after each link and .., up to the next .., and :PART when one is left, else
:WHOLE; and before a link is followed with the names of the directory it is in and :LINK.
Its first true value is returned; else where the way ends, its names, or :LOST past 40
links, above the tree, or for a .. after what is not there."
  (let ((at '()) (left (model-names path)) (links 0))
    (flet ((tell ()
             (let* ((dots (position ".." left :test #'string=))
                    (found (funcall visit (append (reverse at) (subseq left 0 dots)) (if dots :part :whole))))
               (when found (return-from model-walk found)))))
      (tell)
      (loop while left
            do (let* ((name (pop left)) (there (gethash (model-path (reverse (cons name at))) tree)) (turned t))
                 (cond ((string= name "..")
                        ;; out of the tree, or out of what is not there, which the system goes back from to nowhere
                        (unless (and at (eq :directory (gethash (model-path (reverse at)) tree)))
                          (return-from model-walk :lost))
                        (pop at))
                       ((stringp there)
                        (let ((found (funcall visit (reverse at) :link))) (when found (return-from model-walk found)))
                        (when (> (incf links) 40) (return-from model-walk :lost))
                        (setf left (append (model-names there) left))
                        (when (char= #\/ (char there 0)) (setf at '())))
                       (t (push name at) (setf turned nil)))
                 (when turned (tell))))
      (reverse at))))

(defun model-real (tree path)
  "Where PATH in TREE really is, its names, or :LOST."
  (model-walk tree path (constantly nil)))

(defun model-part-p (part name)
  "True when PART, *, [ab] or a name, stands for NAME."
  (cond ((string= part "*") t)
        ((string= part "[ab]") (member name '("a" "b") :test #'string=))
        (t (string= part name))))

(defun model-entry-marks (tree entry passed)
  "What ENTRY, a list of names with * or ** in it, marks in TREE by the disk: a list of
(REAL . PARTS), PARTS the names still to match below the directory whose names are REAL.
PASSED is called with the names of the directory of each link gone by."
  (let ((found '()) (front (subseq entry 0 (position "**" entry :test #'string=))))
    (labels ((go-on (real parts)
               (pushnew (cons real parts) found :test #'equal)
               (when parts
                 (loop for path being the hash-keys of tree using (hash-value what)
                       for names = (model-names path)
                       do (when (and (= (length names) (1+ (length real))) (equal real (butlast names))
                                     (model-part-p (first parts) (first (last names))))
                            (let ((place (if (stringp what)
                                                (model-walk tree path (lambda (names what)
                                                                        (when (eq what :link) (funcall passed names))
                                                                        nil))
                                                names)))
                              (unless (or (eq place :lost)
                                          (not (member (gethash (model-path place) tree) '(nil :directory))))
                                (go-on place (rest parts)))))))))
      (go-on '() front))
    (if (equal front entry)
        found
        ;; of a pattern its front alone is gone to, by what it is called and by where it is
        (cons (cons '() entry)
              (loop for (real . parts) in found
                    unless parts collect (cons real (nthcdr (length front) entry)))))))

(defun model-stands-p (parts names)
  "True when PARTS, ** for any names among them, stand for the first of NAMES and those before them."
  (cond ((null parts) t)
        ((string= (first parts) "**")
         (or (model-stands-p (rest parts) names) (and names (model-stands-p parts (rest names)))))
        (t (and names (model-part-p (first parts) (first names)) (model-stands-p (rest parts) (rest names))))))

(defun model-marked-p (marks names)
  "True when the place of NAMES is in what MARKS (MODEL-ENTRY-MARKS) mark."
  (loop for (real . parts) in marks
          thereis (and (<= (length real) (length names)) (equal real (subseq names 0 (length real)))
                       (model-stands-p parts (nthcdr (length real) names)))))

(defun model-marks (tree entries)
  "What ENTRIES, each (WRITTEN . NAMES), mark in TREE (MODEL-ENTRY-MARKS); :LOST when one
leads on by a link in evidence, which is never read, so that where it leads is not known."
  (let* ((passed '())
         (marks (loop for (nil . names) in entries
                      append (model-entry-marks tree names (lambda (names) (push names passed))))))
    (if (some (lambda (names) (model-marked-p marks names)) passed) :lost marks)))

(defun model-mark (tree marks paths)
  "What is told of PATHS, the ways one path may be read, asked of in turn, by MARKS
(MODEL-ENTRY-MARKS) in TREE: true when it is evidence, :LOST for a way with no end; and
as a second value true when a link on the way is evidence."
  (let ((known marks) (evidence nil) (held nil))
    (labels ((marked-p (names) (model-marked-p known names))
             (learn (names)
               ;; the first directory on the way a name marks is marked where it really is too
               (loop for end from 0 to (length names)
                     do (when (marked-p (subseq names 0 end))
                          (let ((real (model-walk tree (model-path (subseq names 0 end))
                                                  (lambda (names what)
                                                    ;; no link in evidence is read to tell it
                                                    (and (eq what :link) (marked-p names) :lost)))))
                            (unless (eq real :lost) (pushnew (list real) known :test #'equal)))
                          (return t))))
             (visit (names what)
               (cond ((eq what :link) (when (marked-p names) (setf held t)))
                     ((learn names) (when (eq what :whole) (setf evidence t)) nil))))
      (dolist (path paths (values (or evidence held) held))
        (when (eq :lost (model-walk tree path #'visit)) (return (values :lost nil)))))))

(defun random-model-tree (state)
  "A tree of a few directories, files and links made at random from STATE, a table as
MODEL-WALK has it."
  (let ((tree (make-hash-table :test 'equal)))
    (flet ((pick (list) (nth (random (length list) state) list))
           (directories () (sort (loop for path being the hash-keys of tree using (hash-value what)
                                       when (eq what :directory) collect path)
                                 #'string<)))
      (setf (gethash "" tree) :directory)
      (loop repeat (+ 6 (random 10 state))
            do (let ((path (format nil "~a/~a" (pick (directories)) (pick '("a" "b" "c" "ev")))))
                 (unless (or (gethash path tree) (> (length (model-names path)) 4))
                   (setf (gethash path tree) :directory))))
      (loop repeat (1+ (random 6 state))
            do (let ((path (format nil "~a/~a" (pick (directories)) (pick '("a" "b" "ev" "l" "m"))))
                     (to (pick (directories))))
                 (unless (or (gethash path tree) (string= to ""))
                   (setf (gethash path tree)
                         (case (random 4 state)
                           (0 (format nil "~{~a/~}~a" (loop repeat (1- (length (model-names path))) collect "..")
                                      (subseq to 1)))
                           (1 (format nil "~a/~a" to (pick '("a" "ev" "l"))))
                           (t to))))))
      (remhash "" tree)
      tree)))

(defun make-model-on-disk (tree place)
  "Make TREE in the directory PLACE gives paths in."
  (dolist (path (sort (alexandria:hash-table-keys tree) #'string<))
    (let ((what (gethash path tree)) (there (string-right-trim "/" (funcall place (subseq path 1)))))
      (cond ((eq what :directory) (sb-posix:mkdir there #o700))
            ((char= #\/ (char what 0)) (sb-posix:symlink (funcall place (subseq what 1)) there))
            (t (sb-posix:symlink what there))))))

(defun random-model-path (tree state)
  "A path made from STATE of up to six names, .. among them, half of them below something
that is in TREE."
  (let ((there (sort (alexandria:hash-table-keys tree) #'string<)))
    (format nil "~a~{/~a~}" (if (and there (zerop (random 2 state))) (nth (random (length there) state) there) "")
            (loop repeat (1+ (random 5 state))
                  collect (nth (random 9 state) '("a" "b" "c" "ev" "l" "m" "a" "ev" ".."))))))

(defun check-model (tree place entries state count when)
  "Compare what the editor says of COUNT paths made from STATE with the model's answer for
ENTRIES, each (WRITTEN . NAMES), in TREE, made in the directory PLACE gives paths in, the
setting made anew for each question; WHEN says what was done, for a report. How many of
them were evidence, and how many went by a link that is."
  (let ((evidence-count 0) (held-count 0) (marks (model-marks tree entries)))
    (loop repeat (if (eq marks :lost) 0 count)
          do (let* ((path (random-model-path tree state)) (clean (tuatara.io:clean-path path))
                    (there (funcall place (subseq path 1))) (what (list when (mapcar #'first entries) path)))
               (flet ((anew () (setf tuatara-user:*evidence-directories* (copy-tree (mapcar #'first entries)))))
                 (let ((evidence (model-mark tree marks (list path clean path))))
                   (unless (or (eq evidence :lost) (eq :lost (model-real tree path)))
                     (when evidence (incf evidence-count))
                     (anew)
                     (let ((kept (kept-by there)))
                       (unless (eq kept (and evidence :marked)) (is eq (and evidence :marked) kept "~s" what)))))
                 (multiple-value-bind (evidence held) (model-mark tree marks (list clean path))
                   (unless (eq evidence :lost)
                     (when held (incf held-count))
                     (anew)
                     (let ((link (tuatara.defaults::link-in-evidence there)))
                       (unless (eq (and link t) held) (is eq held link "~s, a link" what))))))))
    (values evidence-count held-count)))

(defun model-entries (place state)
  "One to three entries of evidence directories, made from STATE in the directory PLACE gives
paths in, each (WRITTEN . NAMES) as CHECK-MODEL takes them."
  (flet ((written (names) (funcall place (format nil "~{~a~^/~}/" names))))
    (loop repeat (1+ (random 3 state))
          collect (case (random 7 state)
                    (0 (cons (list :name "ev" :within (funcall place "c/")) '("c" "**" "ev")))
                    (1 (cons (list :regex "[ab]" :within (funcall place "") :then "ev") '("**" "[ab]" "ev")))
                    (2 (cons (list :name "ev" :within (funcall place "")) '("**" "ev")))
                    (t (let ((names (nth (random 6 state) '(("*" "ev") ("a" "*" "ev") ("*" "*" "ev") ("a" "**" "ev")
                                                            ("b" "ev") ("*" "a")))))
                         (cons (written names) names)))))))

(defun check-random-model (seed)
  "CHECK-MODEL for a tree, entries and paths made from SEED, and again once a link to a
directory was made in the tree, the first questions then asked with the setting as it
was. How many paths were evidence, and how many went by a link that is."
  (let ((state (sb-ext:seed-random-state seed)))
    (with-invented-places (place '())
      (let* ((tree (random-model-tree state)) (entries (model-entries #'place state)) (linked nil))
        (make-model-on-disk tree #'place)
        (multiple-value-bind (evidence held) (check-model tree #'place entries state 30 (list :seed seed))
          (setf tuatara-user:*evidence-directories* (mapcar #'first entries))
          (sleep 0.06)
          (kept-by (place "a"))
          (loop repeat 60
                until linked
                do (let* ((at (random-model-path tree state)) (to (random-model-path tree state))
                          (above (model-path (butlast (model-names at)))))
                     (when (and (not (search ".." at)) (null (gethash at tree)) (eq :directory (gethash to tree))
                                (or (string= above "") (eq :directory (gethash above tree))))
                       (setf (gethash at tree) to linked at)
                       (sb-posix:symlink (place (subseq to 1)) (place (subseq at 1))))))
          (when linked
            (let ((marks (model-marks tree entries)))
              (loop for at being the hash-keys of tree using (hash-value what)
                    do (when (and (listp marks) (eq what :directory) (eq t (model-mark tree marks (list at))))
                         (let ((kept (kept-by (place (subseq at 1)))))
                           (unless (eq :marked kept)
                             (is eq :marked kept "~s" (list seed linked (mapcar #'first entries) at)))))))
            (check-model tree #'place entries state 15 (list :seed seed :linked linked)))
          (values evidence held))))))

(define-test (evidence-directories as-a-plain-model-says)
  ;; trees, links, entries and paths made at random from a seed: what is evidence, and which paths go by a link that
  ;; is, are as a slow model in memory tells them; so they are after the tree is changed, by a look taken again too
  (with-looks-taken-again ()
    (let ((evidence 0) (held 0))
      (dotimes (seed 30)
        (multiple-value-bind (some links) (check-random-model seed)
          (incf evidence some)
          (incf held links)))
      ;; the comparison is of something
      (true (> evidence 100) "~d" evidence)
      (true (> held 10) "~d" held))))

(define-test (evidence-directories many-directories-of-evidence-told-again-soon)
  ;; with two entries, each directory they match gone through once: a later opening lists none of them again, and its
  ;; look takes a small part of the first one's time, however many there are
  (with-looks-taken-again ()
    (dolist (n '(300 1200))
      (with-invented-places (place '() "work/x")
        (dotimes (i n)
          (dolist (name '("evidence" "seized"))
            (ensure-directories-exist (sb-ext:parse-native-namestring (place (format nil "cases/~d/~a/" i name))))))
        (sleep 0.1)
        (let ((listed 0) (entries (list (place "cases/*/evidence/") (place "cases/*/seized/"))))
          (flet ((seconds (anew)
                   (loop repeat 4
                         minimize (let ((start (thread-cpu-time)))
                                    (when anew (setf tuatara-user:*evidence-directories* (copy-list entries)))
                                    (is eq nil (kept-by (place "work/x")))
                                    (/ (- (thread-cpu-time) start) internal-time-units-per-second)))))
            (let ((first (seconds t)))
              (sb-int:encapsulate 'tuatara.io:directory-names 'counted
                                  (lambda (function &rest arguments)
                                    (incf listed)
                                    (apply function arguments)))
              (let ((later (unwind-protect (seconds nil)
                             (sb-int:unencapsulate 'tuatara.io:directory-names 'counted))))
                (is = 0 listed)
                (true (< (* 2 later) first) "~d: ~,4f s, then ~,4f s" n first later)))
            (is eq :marked (kept-by (place (format nil "cases/~d/seized/new" (1- n))))))))))
  (true t))

(define-test (evidence-directories look-not-taken-again-once-the-disk-changed)
  ;; whatever a look was told by changes, the next question is told of the disk as it is then
  (with-looks-taken-again ()
    (flet ((entries (place) (list (funcall place "cases/*/evidence/") (funcall place "way/ev/"))))
      (macrolet ((after (what change path)
                   `(with-invented-places (place '() "cases/1/evidence/a" "cases/2/x" "cases/3/evidence/" "drive/ev/a"
                                                     "drive/other/a" "far/ev/a" "far/new/evidence/a" "far/box/" "mid/x"
                                                     ("far/box/evidence" "drive/other")
                                                     ("cases/3/evidence/l" "drive/other") ("way" "mid/on")
                                                     ("mid/on" "drive"))
                      (setf tuatara-user:*evidence-directories* (entries #'place))
                      (sleep 0.1)
                      (is eq nil (kept-by (place "mid/x")))
                      (true (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now))
                            "~a: kept" ,what)
                      (is eq nil (kept-by (place ,path)) "~a: before" ,what)
                      ,change
                      (is eq :marked (kept-by (place ,path)) "~a" ,what))))
        (after "a link made in a case" (sb-posix:symlink (place "drive/other") (place "cases/2/evidence"))
               "drive/other/a")
        (after "a case made that is a link" (sb-posix:symlink (place "far/new") (place "cases/9")) "far/new/evidence/a")
        (after "a case renamed in" (sb-posix:rename (place "far/box") (place "cases/box")) "drive/other/a")
        (after "a link on the way made to lead elsewhere"
               (progn (sb-posix:unlink (place "mid/on")) (sb-posix:symlink (place "far") (place "mid/on")))
               "far/ev/a")
        (after "a directory of evidence made a link"
               (progn (sb-posix:rename (place "cases/1/evidence") (place "cases/1/before"))
                      (sb-posix:symlink (place "far/ev") (place "cases/1/evidence")))
               "far/ev/a")
        (after "the directory the way begins with put in place of another"
               (progn (sb-posix:rename (place "cases") (place "cases-before"))
                      (ensure-directories-exist (place "cases/7/"))
                      (sb-posix:symlink (place "far/ev") (place "cases/7/evidence")))
               "far/ev/a")))))

(define-test (evidence-directories look-not-taken-again-where-a-change-may-not-show)
  ;; what changed only just now, a file system whose times cannot be gone by, a directory that cannot be listed
  (with-invented-places (place '() "cases/1/evidence/a" "cases/2/" "work/x")
    (flet ((kept-p ()
             (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
             (is eq nil (kept-by (place "work/x")))
             (and (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now)) t)))
      (with-looks-taken-again ()
        (sleep 0.1)
        (true (kept-p))
        (let ((tuatara.defaults::*change-time-seconds* 600)) (false (kept-p)))
        (let ((tuatara.defaults::*change-time-file-systems* '("vfat"))) (false (kept-p)))
        (sb-posix:chmod (place "cases/2") #o300)
        (sleep 0.1)
        (unwind-protect
             (progn (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
                    (kept-by (place "work/x"))
                    (false (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now))))
          (sb-posix:chmod (place "cases/2") #o700))
        ;; an entry that waits for a far drive
        (with-far-drive ((place "cases/") nil looked)
          (sleep 0.1)
          (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
          (is eq nil (kept-by (place "work/x") :wait nil))
          (false (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now))))))))

(define-test (evidence-directories second-name-of-a-link-in-evidence-not-followed)
  ;; a hard link outside to a link in evidence: opened, listed or written by, it would be read; refused, its time of
  ;; access as it was, while a link of several names elsewhere is followed
  (with-invented-places (place '() "ev/a" "ev/sub/b" "far/x" ("ev/l" "far/x") ("ev/way" "far") ("far/own" "far/x"))
    (loop for (from to) in '(("ev/l" "far/hard") ("ev/way" "hard-way") ("far/own" "far/own-2"))
          do (sb-posix:link (place from) (place to)))
    (dolist (link '("ev/l" "ev/way")) (put-link-access-time-back (place link)))
    (dolist (entry (list (place "ev/") (list :name "ev" :within (place ""))))
      (setf tuatara-user:*evidence-directories* (list entry))
      (dolist (path '("far/hard" "hard-way/x"))
        (fail (tuatara.defaults::visit-path (place path) :show #'identity) 'tuatara:refusal "~s ~a" entry path)
        (is eq :refused (change-by (place path)) "~s ~a" entry path))
      (fail (tuatara.defaults::rimu-show-directory (place "hard-way/")) 'tuatara:refusal)
      (fail (tuatara.io:ensure-directories (place "hard-way/new/")) 'tuatara.io:writing-refused)
      (let ((buffer (tuatara.defaults::visit-path (place "far/own-2") :show #'identity)))
        (false (tuatara.io:safe-visit-p buffer))
        (tuatara.buffer:kill-buffer buffer))
      (is eq :written (change-by (place "far/own"))))
    (dolist (link '("ev/l" "ev/way")) (is = 946684800 (link-access-time (place link)) "~a" link))))

(define-test (evidence-directories link-that-may-be-evidence-not-followed)
  ;; a link in a directory of which it cannot be told: refused, not read; the init file, itself a link and by a link,
  ;; opens all the same to be mended, and so does a file there that is no link
  (with-invented-places (place '() "work/x" "dots/init.lisp" "dots/more.lisp" "cases/1/x" ("w" "work")
                                   ("conf" "dots-way")
                                   ("dots-way" "dots") ("dots/mine.lisp" "dots/init.lisp") ("cases/1/k" "work/x"))
    (let* ((slow (list :regex ".*-.*-.*-.*-.*x")) (long (format nil "~a/" (make-string 250 :initial-element #\-)))
           (config tuatara.defaults::*config-file*))
      (ensure-directories-exist (place long))
      (put-file (place (concatenate 'string long "f")) "as found")
      (sb-posix:symlink (place "work/x") (place (concatenate 'string long "l")))
      (flet ((opens (path)
               (let ((buffer (tuatara.defaults::visit-path (place path) :show #'identity)))
                 (prog1 (or (tuatara.io:safe-visit-kind buffer) :usual) (tuatara.buffer:kill-buffer buffer))))
             (refused (path)
               (put-link-access-time-back (place path))
               (fail (tuatara.defaults::visit-path (place path) :show #'identity) 'tuatara:refusal "~a" path)
               (is = 946684800 (link-access-time (place path)) "~a" path)))
        (unwind-protect
             (progn
               (setf tuatara.defaults::*config-file* (sb-ext:parse-native-namestring (place "conf/mine.lisp")))
               (setf tuatara-user:*evidence-directories* (list "bad"))
               (refused "w")
               (refused "cases/1/k")
               (fail (tuatara.defaults::visit-path (place "w/x") :show #'identity) 'tuatara:refusal)
               (is eq :held (opens "work/x"))
               (is eq :usual (opens "conf/mine.lisp"))
               (is eq :usual (opens "dots/init.lisp"))
               (is eq nil (kept-by (place "conf/mine.lisp")))
               (setf tuatara-user:*evidence-directories* (list slow))
               (refused (concatenate 'string long "l"))
               (is eq :held (opens (concatenate 'string long "f")))
               (is eq :usual (opens "w/x"))
               (unless (zerop (sb-posix:geteuid))
                 (sb-posix:chmod (place "cases/1") #o300)
                 (setf tuatara-user:*evidence-directories* (list (place "cases/*/evid*/")))
                 (sb-posix:symlink (place "cases/1/k") (place "by"))
                 (unwind-protect (progn (refused "cases/1/k")
                                        ;; nor on the way to a write that ends elsewhere
                                        (is eq :refused (change-by (place "by")))
                                        (is = 946684800 (link-access-time (place "cases/1/k")))
                                        (is eq :held (opens "cases/1/x")))
                   (sb-posix:chmod (place "cases/1") #o700))))
          (setf tuatara.defaults::*config-file* config))))))

(define-test (evidence-directories opened-by-a-case-that-is-a-link)
  ;; a case, or its evidence directory, that is itself a link to a drive: files open by that path, safely
  (with-invented-places (place '() "drive/1/evidence/a.txt" "drive/ev/a.txt" "cases/3/"
                               ("cases/1" "drive/1") ("cases/3/evidence" "drive/ev"))
    (dolist (entry (list (place "cases/*/evidence/") (place "cases/**/evidence/")
                         (list :name "evidence" :within (place "cases/"))))
      (setf tuatara-user:*evidence-directories* (list entry))
      (dolist (path '("cases/1/evidence/a.txt" "cases/3/evidence/a.txt"))
        (is eq nil (tuatara.defaults::link-in-evidence (place path)) "~s ~a" entry path)
        (let ((buffer (tuatara.defaults::visit-path (place path) :show #'identity)))
          (true (tuatara.io:safe-visit-p buffer) "~s ~a" entry path)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (evidence-directories far-drive-followed-before-a-file-is-opened)
  ;; what a link on another machine's drive marks here is known once the drive was followed in the background; one
  ;; that does not answer is let be
  (dolist (answers '(t nil))
    (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "back/evidence/a.txt"
                                                                  ("far/2" "back"))
      (with-far-drive ((place "far/") answers looked)
        (let ((tuatara.defaults::*evidence-seen* '()) (tuatara.buffer:*buffers* '()))
          (tuatara.defaults::evidence-tick nil)
          (true (wait-until (lambda () (notany (lambda (thread)
                                                 (equal "tuatara evidence drives" (sb-thread:thread-name thread)))
                                               (sb-thread:list-all-threads)))
                            20))
          (multiple-value-bind (words kind) (tuatara.defaults::evidence-reason (place "back/evidence/a.txt"))
            (is eq (and answers :evidence) kind "~a" words)))))))

(define-test (evidence-directories far-drive-told-whatever-was-asked-before)
  ;; what a test tells of a far drive holds though another thread asked of the entries, and followed them, just before
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "back/evidence/a.txt"
                                                                ("far/2" "back"))
    (is eq :marked (kept-by (place "back/evidence/a.txt")))
    (with-far-drive ((place "far/") nil looked)
      (is eq nil (tuatara.defaults::evidence-reason (place "back/evidence/a.txt")))
      (is equal '() (car looked))
      ;; nor does a look still under way that read the drives before count as one there
      (let ((tuatara.defaults::*mounts* (remove "nfs4" (tuatara.defaults::mounts-shown) :key #'fourth :test #'equal)))
        (tuatara.io:path-stamp (place "far/1/evidence/a")))
      (is equal '() (car looked))
      (let ((tuatara.defaults::*mounts* (tuatara.defaults::mounts-shown)))
        (tuatara.io:path-stamp (place "far/1/evidence/a")))
      (is = 1 (length (car looked))))))

(define-test (evidence-directories setting-changed-after-opening)
  ;; a file opened before its directory was named evidence gets the rule once it is
  (with-case-directory (root evidence work)
    (let ((a (concatenate 'string evidence "a.txt")))
      (multiple-value-bind (f editor)
          (run-keys (list "i x C-g" :wait
                          (lambda ()
                            (setf tuatara-user:*evidence-directories*
                                  (list (concatenate 'string root "cases/*/evidence/"))))
                          :wait "C-x C-s")
                    :file a :width 700 :height 12)
        (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.buffer:buffer-local b :read-only))
          (true (tuatara.frontend.fake:fake-frame-showing f "is in the evidence directory"))
          (true (tuatara.defaults::buffer-evidence b))))
      (is string= "kept as found" (file-text a)))))

(define-test (evidence-directories rimu-and-export-refused)
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      ;; rimu says so before anything is done
      (true (operation-refusal
             (tuatara.defaults::rimu-start-operation :delete (list (list (concatenate 'string evidence "a.txt"))) nil)))
      (true (operation-refusal
             (tuatara.defaults::rimu-start-operation :copy (list (cons (concatenate 'string work "../evidence/a.txt")
                                                                       (concatenate 'string evidence "a2.txt")))
                                                     nil)))
      ;; nor is an archive extracted into it
      (true (operation-refusal
             (tuatara.defaults::rimu-start-operation :extract (list (cons (concatenate 'string work "found.zip")
                                                                          (concatenate 'string evidence "found/")))
                                                     nil)))
      (false (probe-file (concatenate 'string evidence "found/")))
      (true (probe-file (concatenate 'string evidence "a.txt")))
      (kill-buffers-visiting root)
      ;; an Org note elsewhere exporting into it is refused before anything is made
      (let ((note (namestring (put-file (concatenate 'string work "note.org")
                                        (format nil "#+export_file_name: ../evidence/note~%* Heading~%text~%")))))
        (let ((f (run-keys "M-x o r g - e x p o r t - l a t e x RET" :file note :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "is an evidence directory (*evidence-directories*: ")))
        (false (probe-file (concatenate 'string evidence "note.tex")))))))

(define-test (evidence-directories empty-setting-costs-nothing)
  ;; with no directory named, nothing is read from the disk and nothing is made for an answer
  (with-evidence-directories ('())
    (let ((path "/var/tmp/somewhere/file.txt"))
      (flet ((consed (n)
               (let ((before (bytes-consed)))
                 (dotimes (i n)
                   (tuatara.defaults::evidence-path-p path)
                   (tuatara.io:writing-refusal path)
                   (tuatara.io:writing-refused-anywhere-p))
                 (- (bytes-consed) before))))
        (consed 10)
        ;; the least of a few tries, other threads consing meanwhile
        (true (< (loop repeat 5 minimize (- (consed 100000) (consed 10000))) 90000)
              "more than an octet for each question while the setting is empty")))))

(define-test (evidence-directories git-writes-refused-where-a-repository-holds-evidence)
  ;; git's commands that write working files are refused in a repository holding an evidence directory; reading ones run
  (true (tuatara.git::git-writes-work-tree-p '("checkout" "--" "a.txt")))
  (true (tuatara.git::git-writes-work-tree-p '("-c" "x=y" "reset" "--hard")))
  (true (tuatara.git::git-writes-work-tree-p '("stash" "push")))
  (true (tuatara.git::git-writes-work-tree-p '("apply" "--index" "-")))
  (true (tuatara.git::git-writes-work-tree-p '("restore" "--staged" "--worktree" "a.txt")))
  (true (tuatara.git::git-writes-work-tree-p '("a-command-not-known-yet")))
  ;; commit and add run the repository's clean filters on its working files
  (true (tuatara.git::git-writes-work-tree-p '("commit" "-m" "x")))
  (dolist (reading '(("status" "--porcelain") ("log" "-1") ("diff") ("blame" "a.txt") ("apply" "--cached" "-")
                     ("reset" "-q" "--" "a.txt") ("restore" "--staged" "a.txt") ("rm" "--cached" "a.txt")
                     ("stash" "list") ("format-patch" "--stdout" "-1")))
    (false (tuatara.git::git-writes-work-tree-p reading) "~s" reading))
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir)))))
      (scratch-repository dir)
      (git-commit-file dir "evidence/kept.txt" "as found" "Evidence")
      (put-file (merge-pathnames "evidence/kept.txt" dir) "changed meanwhile by another program")
      (with-evidence-directories (`(,evidence))
        (dolist (writing '(("checkout" "--" "evidence/kept.txt") ("reset" "--hard") ("stash") ("clean" "-fdx")
                           ("restore" "evidence/kept.txt")))
          (handler-case (progn (tuatara.git:run-git root writing) (false t "~s ran" writing))
            (tuatara.io:writing-refused (e)
              (true (search "is an evidence directory (*evidence-directories*: " (princ-to-string e)) "~s" writing)
              (true (uiop:string-prefix-p (format nil "git ~a is not run: " (first writing)) (princ-to-string e))))))
        (is string= "changed meanwhile by another program" (file-text (merge-pathnames "evidence/kept.txt" dir)))
        ;; reading runs
        (multiple-value-bind (octets ok) (tuatara.git:run-git root '("status" "--porcelain"))
          (true ok)
          (true (search "evidence/kept.txt" (tuatara.text:octets-string octets)))))
      ;; with the setting empty, as before
      (with-evidence-directories ('())
        (true (nth-value 1 (tuatara.git:run-git root '("checkout" "--" "evidence/kept.txt"))))
        (is string= "as found" (file-text (merge-pathnames "evidence/kept.txt" dir)))))))

(define-test (evidence-directories never-offered-to-write-in)
  ;; a question whose answer is written to never starts in an evidence directory nor offers one first; reading ones still may
  (with-case-directory (root evidence work)
    (with-fresh-state
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((a (concatenate 'string evidence "a.txt")))
          ;; the directory chosen last is evidence: offered for reading, not for writing
          (let ((seen '()))
            (run-keys (list (lambda ()
                              (tuatara.defaults::note-chosen-path evidence :directory t)
                              (setf seen (list (tuatara.defaults::path-question-start)
                                               (tuatara.defaults::path-question-start :writing t)
                                               (tuatara.defaults::writing-start (concatenate 'string evidence "b.pdf"))
                                               (tuatara.defaults::writing-start (concatenate 'string work "x.txt"))))))
                      :file a :width 700 :height 12)
            (destructuring-bind (reading writing moved kept) seen
              (true (search "/evidence/" reading))
              (false (search "/evidence/" writing))
              (is string= (concatenate 'string writing "b.pdf") moved)
              (is string= (concatenate 'string work "x.txt") kept)))
          (kill-buffers-visiting root)
          ;; from a file of evidence: C-x C-w starts elsewhere, C-x C-f where it is
          (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET C-x C-w" (key-string a)) :width 700 :height 12)))
            (let ((screen (tuatara.frontend.fake:fake-frame-with f "Write file: ")))
              (true screen)
              (false (find-if (lambda (row) (and (search "Write file: " row) (search "/evidence/" row))) screen))))
          (kill-buffers-visiting root)
          (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET C-x C-f" (key-string a)) :width 700 :height 12)))
            (true (find-if (lambda (row) (and (search "Find file: " row) (search "/evidence/" row)))
                           (tuatara.frontend.fake:fake-frame-with f "Find file: ")))))))))

(define-test (evidence-directories archive-links-to-evidence-not-made)
  ;; unpacked into the directory holding an evidence directory, an archive's links to evidence are not made,
  ;; though they lead nowhere out of that directory; others are
  (with-case-directory (root evidence work)
    (let ((case (subseq evidence 0 (- (length evidence) (length "evidence/")))))
      (alexandria:write-string-into-file
       (format nil "#mtree~%./e type=link link=evidence/a.txt~%./d type=link link=evidence~%./w type=link link=work~%")
       (concatenate 'string root "spec.mtree"))
      (bsdtar-make (concatenate 'string root "links.tar") "pax" (format nil "@~aspec.mtree" root))
      (with-evidence-directories (`(,evidence))
        (multiple-value-bind (directory left not-made)
            (tuatara.defaults::extract-archive (concatenate 'string root "links.tar") case)
          (declare (ignore directory left))
          (is equal '("d" "e") (sort (copy-list not-made) #'string<))
          (false (tuatara.io:path-kind (concatenate 'string case "e") :follow nil))
          (false (tuatara.io:path-kind (concatenate 'string case "d") :follow nil))
          (is eq :symlink (tuatara.io:path-kind (concatenate 'string case "w") :follow nil)))))))

(define-test (evidence-directories many-archive-links-judged-in-step-with-their-number)
  ;; 60,000 links of an archive: the time grows with their number, not with its square
  (with-test-directory (dir)
    (let ((links (loop for i below 60000 collect (cons (format nil "l~d" i) "nowhere")))
          (start (monotonic-seconds)))
      (with-functions-replaced ((tuatara.defaults::archive-link-allowed-p (constantly nil)))
        (multiple-value-bind (left refused)
            (tuatara.defaults::place-links links (namestring dir) (concatenate 'string (namestring dir) "passing/"))
          (is = 0 (length left))
          (is = 60000 (length refused))))
      (true (< (- (monotonic-seconds) start) (* 4 (machine-slowdown)))))))

(define-test (evidence-directories archive-links-of-two-unpacks-not-combined)
  ;; two unpacks one after the other into work/, beside evidence/: a link whose way runs through a name not
  ;; there yet and then .. is not made, so that what the second makes (q -> .) cannot turn it to evidence
  (with-case-directory (root evidence work)
    (flet ((make (name line)
             (alexandria:write-string-into-file (format nil "#mtree~%~a~%" line)
                                                (concatenate 'string root "spec.mtree") :if-exists :supersede)
             (bsdtar-make (concatenate 'string root name) "pax" (format nil "@~aspec.mtree" root))))
      (make "a.tar" "./p type=link link=q/../evidence/a.txt")
      (make "b.tar" "./q type=link link=.")
      (with-evidence-directories (`(,evidence))
        (is equal '("p") (nth-value 2 (tuatara.defaults::extract-archive (concatenate 'string root "a.tar") work)))
        (is equal '() (nth-value 2 (tuatara.defaults::extract-archive (concatenate 'string root "b.tar") work)))
        (false (tuatara.io:path-kind (concatenate 'string work "p") :follow nil))
        (is eq :symlink (tuatara.io:path-kind (concatenate 'string work "q") :follow nil))))))

(define-test (evidence-directories archive-link-through-a-renamed-directory-not-made)
  ;; a link with .. after a name is not made: once that directory is renamed (rimu R) and a later unpack puts
  ;; a link in its place (sub -> .), it would lead to evidence
  (with-case-directory (root evidence work)
    (flet ((make (name lines)
             (alexandria:write-string-into-file (format nil "#mtree~%~{~a~%~}" lines)
                                                (concatenate 'string root "spec.mtree") :if-exists :supersede)
             (bsdtar-make (concatenate 'string root name) "pax" (format nil "@~aspec.mtree" root))))
      (make "a.tar" '("./sub type=dir mode=0755" "./p type=link link=sub/../evidence"
                      "./up type=link link=../work/sub"))
      (make "b.tar" '("./sub type=link link=."))
      (with-evidence-directories (`(,evidence))
        (is equal '("p") (nth-value 2 (tuatara.defaults::extract-archive (concatenate 'string root "a.tar") work)))
        (is eq :symlink (tuatara.io:path-kind (concatenate 'string work "up") :follow nil))
        (tuatara.io:rename-path (concatenate 'string work "sub") (concatenate 'string work "sub-old"))
        (tuatara.defaults::extract-archive (concatenate 'string root "b.tar") work)
        (false (tuatara.io:path-kind (concatenate 'string work "p") :follow nil))
        (false (tuatara.defaults::evidence-path-p (concatenate 'string work "p") :follow t))))))

(define-test (evidence-directories never-offered-to-write-in-through-a-link)
  ;; a link to an evidence directory, chosen last or offered beside, is no place a question to write starts in,
  ;; nor one it offers first
  (with-case-directory (root evidence work)
    (with-fresh-state
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((link (concatenate 'string work "to-evidence")) (seen '()) (tuatara-user:*last-used-first* t))
          (sb-posix:symlink (string-right-trim "/" evidence) link)
          (run-keys (list (lambda ()
                            (tuatara.defaults::note-chosen-path (concatenate 'string link "/") :directory t)
                            (setf seen (list (tuatara.defaults::path-question-start)
                                             (tuatara.defaults::path-question-start :writing t)
                                             (tuatara.defaults::writing-start (concatenate 'string link "/"))
                                             (tuatara.defaults::chosen-ranks
                                              work (tuatara.defaults::chosen-paths) :writing t)))))
                    :file (concatenate 'string work "x.txt") :width 700 :height 12)
          (destructuring-bind (reading writing offered ranks) seen
            (true (search "/to-evidence/" reading))
            (false (search "/to-evidence/" writing) "~a" writing)
            (false (search "/to-evidence/" offered) "~a" offered)
            (false (gethash "to-evidence/" ranks))))))))

(define-test (evidence-directories named-through-a-link)
  ;; an evidence directory that is a link to a drive's directory protects that directory
  (with-case-directory (root evidence work)
    (let* ((stick (namestring (ensure-directories-exist (merge-pathnames "media/STICK/" root))))
           (link (concatenate 'string root "cases/2026-0002/evidence")))
      (ensure-directories-exist (concatenate 'string root "cases/2026-0002/"))
      (put-file (concatenate 'string stick "found.txt") "on the stick")
      (sb-posix:symlink (string-right-trim "/" stick) link)
      (dolist (setting (list (list link)
                             (list (concatenate 'string root "cases/*/evidence/"))))
        (with-evidence-directories (setting)
          (true (refused (tuatara.io:write-new-file (concatenate 'string stick "new.txt") "x")) "~s" setting)
          (true (refused (tuatara.io:write-new-file (concatenate 'string link "/new.txt") "x")) "~s" setting)
          (true (evidence-directory-of (concatenate 'string stick "found.txt")) "~s" setting)
          (false (probe-file (concatenate 'string stick "new.txt")) "~s" setting)))
      (sb-posix:unlink link))))

(define-test (evidence-directories names-composed-alike)
  ;; a name written with a combining accent is the one written with the letter composed
  (with-case-directory (root evidence work)
    (let ((composed (namestring (ensure-directories-exist (merge-pathnames (format nil "~cvidence/" (code-char #xe9))
                                                                           root)))))
      (with-evidence-directories ((list (format nil "~ae~cvidence/" root (code-char #x301))))
        (is string= composed (evidence-directory-of (concatenate 'string composed "x.txt")))))))

(define-test (evidence-directories refused-by-the-directory-held-open)
  ;; each write asks again by the directory it holds open, so that a directory swapped for a link meanwhile leads
  ;; nowhere
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (kept (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
           (tuatara.runtime:*host*
             (make-answering-host 'tuatara.io:host-writing-refusal
                                  (lambda (path &key dirfd fd follow wait)
                                    (declare (ignore follow wait))
                                    (cond ((null path) t)
                                          ((or dirfd fd) "refused by the directory held open"))))))
      (true (handler-case (progn (tuatara.io:write-new-file (concatenate 'string root "n.txt") "x") nil)
              (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:replace-file kept "x") nil) (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:remove-file kept) nil) (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:touch-path kept) nil) (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:make-directory (concatenate 'string root "d/")) nil)
              (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:make-symbolic-link kept (concatenate 'string root "l")) nil)
              (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:rename-path kept (concatenate 'string root "r.txt")) nil)
              (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:create-free-file root (lambda (n) (format nil "f~d" n))) nil)
              (tuatara.io:writing-refused () t)))
      (true (handler-case (progn (tuatara.io:open-scratch-file root) nil) (tuatara.io:writing-refused () t)))
      (false (tuatara.io:call-with-state-lock (concatenate 'string root "state") (lambda () t)))
      (is string= "kept" (file-text kept))
      (is equal '("kept.txt") (mapcar #'file-namestring (uiop:directory-files dir))))
    ;; a relative path is judged from the process's own directory, as the system takes it
    (let ((here (sb-posix:getcwd)))
      (unwind-protect
           (progn (sb-posix:chdir (namestring dir))
                  (with-evidence-directories ((list (namestring dir)))
                    (true (tuatara.io:writing-refusal "relative.txt"))))
        (sb-posix:chdir here)))))

(define-test (evidence-directories file-with-another-name-in-evidence-not-changed)
  ;; a file with another name in evidence, made before, is changed by none of its names, nor in a directory that may
  ;; not be written in; one whose names are all elsewhere is written in place, keeping them
  (with-case-directory (root evidence work)
    (let ((a (concatenate 'string evidence "a.txt"))
          (other (concatenate 'string work "a-hard.txt"))
          (shut (namestring (ensure-directories-exist (concatenate 'string work "shut/"))))
          (own (put-file (concatenate 'string work "own.txt") "own"))
          (twice (concatenate 'string work "own-twice.txt")))
      (sb-posix:link a other)
      (sb-posix:link a (concatenate 'string shut "a.txt"))
      (sb-posix:link own twice)
      (sb-posix:chmod shut #o500)
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (dolist (name (list other (concatenate 'string shut "a.txt")))
               (true (refused-any (tuatara.io:write-text-file (tuatara.text:string->rope "changed") name)) "~a" name))
             (true (refused-any (tuatara.io:touch-path other)))
             (true (refused-any (tuatara.io:rename-path other (concatenate 'string work "renamed"))))
             (true (refused-any (tuatara.io:delete-tree other)))
             (is string= "kept as found" (file-text a))
             (is = 3 (tuatara.io:stamp-nlink (tuatara.io:path-stamp a)))
             (tuatara.io:write-text-file (tuatara.text:string->rope "changed") twice)
             (is string= "changed" (file-text own)))
        (sb-posix:chmod shut #o700)))))

(define-test (evidence-directories mounts-changed-looked-at-again)
  ;; what is kept of each directory is dropped once the drives mounted change
  (with-case-directory (root evidence work)
    (let* ((info (concatenate 'string root "mountinfo"))
           (other (namestring (ensure-directories-exist (merge-pathnames "mounted-again/" root))))
           (file (concatenate 'string
                              (namestring (ensure-directories-exist (concatenate 'string other "2026-0001/evidence/")))
                              "a.txt"))
           (old-info tuatara.defaults::*mounts-info-file*))
      (put-file info (format nil "1 0 0:900 / / rw - x x rw~%"))
      ;; for every thread: the drives are looked at in the background
      (setf tuatara.defaults::*mounts-info-file* info)
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (false (evidence-directory-of file))
             (put-file info
                       (format nil
                               "1 0 0:900 / / rw - x x rw~%2 1 0:901 / ~a rw - x x rw~%3 1 0:901 / ~a rw - x x rw~%"
                               (string-right-trim "/" (concatenate 'string root "cases"))
                               (string-right-trim "/" other)))

             (is string= evidence (evidence-directory-of file)))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence-directories generation-counted-from-many-threads)
  ;; generations begun by several threads at once are each counted
  (let* ((before (car tuatara.defaults::*evidence-generation*))
         (threads (loop repeat 4
                        collect (sb-thread:make-thread
                                 (lambda () (loop repeat 100000 do (tuatara.defaults::next-evidence-generation)))))))
    (mapc #'sb-thread:join-thread threads)
    (is = (+ before 400000) (car tuatara.defaults::*evidence-generation*))))

(define-test (evidence-directories last-mount-at-a-place-counts)
  ;; of two mounts at one place, as an automount and then its drive, the last is what is seen there
  (with-case-directory (root evidence work)
    (let ((info (concatenate 'string root "mountinfo"))
          (other (namestring (ensure-directories-exist (merge-pathnames "other/2026-0001/evidence/" root))))
          (old-info tuatara.defaults::*mounts-info-file*))
      (put-file info (format nil "1 0 0:900 / / rw - x x rw~%2 1 0:901 / ~a rw - x x rw~%~
                                  3 1 0:902 / ~a rw - autofs x rw~%4 3 0:901 / ~:*~a rw - x x rw~%"
                             (string-right-trim "/" (concatenate 'string root "cases"))
                             (concatenate 'string root "other")))
      (setf tuatara.defaults::*mounts-info-file* info)
      (unwind-protect
           (with-evidence-directories ((list evidence))
             (true (tuatara.io:writing-refusal (concatenate 'string other "a.txt"))))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence-directories no-write-while-the-mounts-cannot-be-read)
  ;; without the table of mounts, whether a place is evidence shown a second time cannot be told
  (with-case-directory (root evidence work)
    (let ((old-info tuatara.defaults::*mounts-info-file*))
      (with-evidence-directories ((list evidence))
        (setf tuatara.defaults::*mounts-info-file* (concatenate 'string root "none"))
        (unwind-protect
             (progn
               (true (handler-case (progn (tuatara.io:write-text-file (tuatara.text:string->rope "x")
                                                                      (concatenate 'string work "new.txt"))
                                          nil)
                       (tuatara.io:file-system-error () t)))
               (false (probe-file (concatenate 'string work "new.txt")))
               ;; asked whether it holds evidence, a directory does: words, no error
               (true (stringp (tuatara.defaults::directory-holds-evidence-p work))))
          (setf tuatara.defaults::*mounts-info-file* old-info))))))

(define-test (evidence-directories mount-seen-as-the-system-finds-it)
  ;; from the root down by what each is mounted in, a later one above hiding what was below it; in a directory made
  ;; the root of a program, which is no mount itself, too
  (flet ((seen (directory &rest mounts)
           (first (tuatara.defaults::mount-seen directory
                                                (loop for (name place id parent) in mounts
                                                      collect (list name "/" place "ext4" id parent))))))
    (let ((root '(root "/" "1" "0")) (below '(below "/m/b" "2" "1")) (above '(above "/m" "3" "1")))
      (is eq 'root (seen "/x" root below above))
      (is eq 'below (seen "/m/b/x" root below))
      (is eq 'above (seen "/m/b/x" root below above))
      (is eq 'last (seen "/m/b/x" root below '(last "/m/b" "4" "2")))
      (is eq 'above (seen "/m/b/x" below above) "no root told")
      (is eq 'own (seen "/m" '(own "/" "1" "1")))
      (is eq nil (seen "/x" below)))))

(define-test (evidence-directories place-that-cannot-be-opened-is-refused)
  ;; asked directory by directory, one that cannot be opened, or whose entries cannot be examined, may hold a place
  ;; nothing is written in
  (with-test-directory (dir)
    (let ((box (namestring (ensure-directories-exist (merge-pathnames "tree/box/" dir))))
          (tree (namestring (merge-pathnames "tree/" dir))))
      (ensure-directories-exist (concatenate 'string box "inner/"))
      (false (tuatara.io::refused-place-within tree))
      (unwind-protect (dolist (mode '(#o300 #o400))
                        (sb-posix:chmod box mode)
                        (true (stringp (tuatara.io::refused-place-within tree)) "~o" mode))
        (sb-posix:chmod box #o700)))))

(define-test (evidence-directories directory-that-cannot-be-listed-may-hold-some)
  ;; a tree with a directory that cannot be read is not moved or deleted, whether an entry could match there or not
  (with-case-directory (root evidence work)
    (let ((case (concatenate 'string root "cases/2026-0002/"))
          (box (concatenate 'string root "cases/2026-0002/box/")))
      (ensure-directories-exist (concatenate 'string box "evidence/"))
      (sb-posix:chmod box #o300)
      (unwind-protect
           (flet ((refused-p (path)
                    (handler-case (progn (tuatara.io:check-tree-writing path "move") nil)
                      (tuatara.io:writing-refused () t))))
             (dolist (entry (list (concatenate 'string root "cases/*/*/evidence/")
                                 (concatenate 'string root "cases/*/evidence/")))
               (with-evidence-directories ((list entry))
                 (true (refused-p case) "~s" entry)
                 ;; listed, but nothing in it may be examined
                 (sb-posix:chmod box #o400)
                 (true (refused-p case) "~s, listed only" entry)
                 (sb-posix:chmod box #o300)))
             (with-evidence-directories ((list (concatenate 'string box "evidence/")))
               (true (refused-p case) "named by its path")))
        (sb-posix:chmod box #o700)))))

(define-test (evidence-directories answer-for-a-tree-kept-some-seconds)
  ;; whether a directory holds evidence is told to what only reads by the last look for some seconds, to what starts a
  ;; program there by the disk as it is; one with more directories than are looked through counts as holding some
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "tree/*/evidence/")))
      (let ((tree (concatenate 'string root "tree/")))
        (flet ((holds (&key anew) (values (tuatara.defaults::directory-holds-evidence-p tree :anew anew))))
          (dolist (name '("a/" "b/" "c/")) (ensure-directories-exist (concatenate 'string tree name)))
          (let ((tuatara.defaults::*kept-tree-directories* 2))
            (true (search "more than 2 directories" (holds)))
            (true (search "more than 2 directories" (holds :anew t)) "still too many: still refused"))
          (true (search "more than 2 directories" (holds)) "kept some seconds for what only reads")
          (false (holds :anew t) "asked anew: looked through again")
          (ensure-directories-exist (concatenate 'string tree "b/evidence/"))
          (false (holds))
          (true (search "is an evidence directory" (holds :anew t)))
          (sb-posix:rename (concatenate 'string tree "b") (concatenate 'string root "b"))
          (true (holds))
          (let ((tuatara.defaults::*tree-answer-seconds* 0))
            (false (holds) "looked through again once those seconds are over")))))))

(define-test (evidence-directories tree-looked-through-in-the-background)
  ;; on the editor's thread: a long look is not waited for, and counts as holding evidence until it has ended; the one
  ;; who asked for the tree as it stands then has the answer, and what only reads goes by the last one meanwhile
  (with-invented-places (place (list (place "ev/")) "ev/a" "tree/a")
    (let ((going (sb-thread:make-semaphore)) (looks 0))
      (flet ((holds (&rest keys)
               (multiple-value-list
                (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t)))
                  (at-once (apply #'tuatara.defaults::directory-holds-evidence-p (place "tree/") keys)))))
             (ended ()
               (wait-until (lambda ()
                             (notany (lambda (thread) (equal "tuatara evidence holding" (sb-thread:thread-name thread)))
                                     (sb-thread:list-all-threads)))
                           10)))
        (sb-int:encapsulate 'tuatara.defaults::tree-refusal 'held
                            (lambda (function directory)
                              (incf looks)
                              (sb-thread:wait-on-semaphore going :timeout 10)
                              (funcall function directory)))
        (unwind-protect
             (progn
               (is eq :looking (second (holds :anew t)))
               (is eq :looking (second (holds :anew t)) "the same look")
               (sb-thread:signal-semaphore going)
               (true (ended))
               (is equal '(nil) (holds :anew t))
               (is eql 1 looks)
               (is eq :looking (second (holds :anew t)) "asked again: looked for again")
               (is equal '(nil) (holds) "what only reads goes by the last answer")
               (sb-thread:signal-semaphore going)
               (true (ended))
               (is eql 2 looks))
          (sb-int:unencapsulate 'tuatara.defaults::tree-refusal 'held)
          (sb-thread:signal-semaphore going 10))))))

(define-test (evidence-directories unknown-answer-counts-as-evidence)
  ;; a file whose place cannot be told is shown and kept as evidence, not as a plain file
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let ((b (tuatara.buffer:make-buffer "unknown-evidence")))
        (unwind-protect
             (progn
               (setf (tuatara.buffer:buffer-file b) (concatenate 'string work "w.txt"))
               (sb-int:encapsulate 'tuatara.defaults::take-places-look 'failing
                                   (lambda (function &rest arguments)
                                     (declare (ignore function arguments))
                                     (error "no answer")))
               (unwind-protect (is string= " Evidence: not known " (first (tuatara.defaults::evidence-mode-line nil b)))
                 (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'failing)))
          (tuatara.buffer:kill-buffer b))))))

(define-test (evidence-directories names-looked-for-to-a-limit)
  ;; the look for files of several names goes through so many directories at most; past it any such file opens safely
  (with-case-directory (root evidence work)
    (dotimes (i 30) (ensure-directories-exist (format nil "~asub~d/" evidence i)))
    (let ((plain (tuatara.io:native (put-file (concatenate 'string work "plain.txt") "plain")))
          (most tuatara.defaults::*kept-names-directories*))
      (sb-posix:link plain (concatenate 'string work "twin.txt"))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (false (second-name-p plain))
        ;; for every thread
        (unwind-protect (progn (setf tuatara.defaults::*kept-names-directories* 10)
                               (true (second-name-p plain)))
          (setf tuatara.defaults::*kept-names-directories* most))))))

(define-test (evidence-directories git-writes-nowhere-in-evidence)
  ;; git's output files, other directories and repositories named, are refused in evidence; hooks off where a repository holds it
  (with-test-directory (dir)
    (let* ((repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
           (ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (inner (namestring (ensure-directories-exist (merge-pathnames "ev/inner/" dir)))))
      (scratch-repository repo)
      (scratch-repository inner)
      (with-evidence-directories ((list ev))
        (dolist (arguments `(("format-patch" "-o" ,ev "-1")
                             ("format-patch" ,(format nil "--output-directory=~a" ev) "-1")
                             ("bundle" "create" ,(concatenate 'string ev "b.bundle") "--all")
                             ("log" ,(format nil "--output=~ax.txt" ev))
                             ("diff" "--output" ,(concatenate 'string ev "d.txt"))
                             ("config" "--file" ,(concatenate 'string ev "cfg") "a.b" "c")
                             ("worktree" "add" ,(concatenate 'string ev "wt"))
                             ("-C" ,inner "status") (,(format nil "--work-tree=~a" ev) "checkout" "--" "a.txt")
                             (,(format nil "--git-dir=~a.git" inner) "log")))
          (true (refused-any (tuatara.git:run-git repo arguments)) "~s" arguments))
        (is equal '("inner") (mapcar (lambda (p) (car (last (pathname-directory p)))) (uiop:subdirectories ev)))
        (true (nth-value 1 (tuatara.git:run-git repo '("log" "-1"))))
        ;; a repository holding evidence: no commit (its filters), its hooks never run
        (let ((holding (namestring dir)))
          (scratch-repository holding)
          (true (refused-any (tuatara.git:run-git holding '("commit" "-m" "x" "--allow-empty"))))
          (is string= (format nil "/dev/null~%")
              (tuatara.text:octets-string (tuatara.git:run-git holding '("config" "--get" "core.hooksPath")))))))))

(define-test (evidence-directories projects-holding-evidence-untrusted)
  ;; a project holding an evidence directory runs no program of its own, trusted or not
  (with-case-directory (root evidence work)
    (let ((tuatara-user:*untrusted-directories* '()))
      (with-evidence-directories ('())
        (true (tuatara.defaults::project-trusted-p root)))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (false (tuatara.defaults::project-trusted-p root))
        (true (tuatara.defaults::project-trusted-p work))))))

(define-test (evidence-directories large-tree-looked-through-quickly)
  ;; whether a project holds evidence is told soon for thousands of directories, and one too large counts as holding
  ;; some, said so
  (with-case-directory (root evidence work)
    (dotimes (i 40)
      (dotimes (j 60)
        (ensure-directories-exist (format nil "~asrc/m~d/p~d/" root i j))))
    (scratch-repository root)
    (flet ((seconds (function)
             (let ((start (monotonic-seconds)))
               (funcall function)
               (- (monotonic-seconds) start))))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let (answer)
          (true (< (seconds (lambda () (setf answer (tuatara.defaults::directory-holds-evidence-p root)))) 1/2))
          (true (search "is an evidence directory" answer)))
        (false (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "src/")))
        (let ((tuatara-user:*untrusted-directories* '()))
          (true (< (seconds (lambda () (tuatara.defaults::project-trusted-p (concatenate 'string root "src/")))) 1/2)))
        (true (< (seconds (lambda () (tuatara.git:run-git root '("status" "--porcelain")))) 5)))
      (with-evidence-directories ('("/nowhere/*/evidence/"))
        (false (tuatara.defaults::directory-holds-evidence-p root)))
      (let ((tuatara.defaults::*kept-tree-directories* 100))
        (with-evidence-directories ('("/nowhere/*/evidence/"))
          (true (search "more than 100 directories"
                        (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "src/")))))))))

(define-test (evidence-directories git-words-never-name-evidence)
  ;; any word given to git that leads into evidence is refused, however its option is written
  (with-test-directory (dir)
    (let* ((repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
           (ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (link (concatenate 'string repo "into-ev")))
      (scratch-repository repo)
      (sb-posix:symlink (string-right-trim "/" ev) link)
      (with-evidence-directories ((list ev))
        (dolist (arguments `(("config" "--fil" ,(concatenate 'string ev "cfg") "a.b" "c")
                             ("config" ,(format nil "-f~acfg" ev) "a.b" "c")
                             ("checkout-index" "-a" ,(format nil "--prefix=~aout/" ev))
                             ("merge-file" ,(concatenate 'string ev "m.txt") "a.txt" "a.txt")
                             ("fast-export" ,(format nil "--export-marks=~amarks" ev) "HEAD")
                             ("pack-objects" ,(concatenate 'string ev "pack"))
                             ("index-pack" "-o" ,(concatenate 'string ev "x.idx") "x.pack")
                             ("bugreport" "-o" ,ev) ("diagnose" "-o" ,ev)
                             ("config" "--file" "into-ev/cfg" "a.b" "c")))
          (true (refused-any (tuatara.git:run-git repo arguments)) "~s" arguments))
        (is equal '() (uiop:directory-files ev))
        (is equal '() (uiop:subdirectories ev))
        ;; the safety options win over the line's own
        (is string= (format nil "false~%")
            (tuatara.text:octets-string (tuatara.git:run-git repo
                                                             '("-c"
                                                               "core.fsmonitor=true"
                                                               "config"
                                                               "--get"
                                                               "core.fsmonitor"))))
        ;; the ! command: no setting on the line, git's own commands only
        (true (tuatara.git::git-command-refusal (list "-c" (format nil "alias.zz=!touch ~ax" ev) "zz")))
        (true (tuatara.git::git-command-refusal '("zz")))
        (false (tuatara.git::git-command-refusal '("log" "--oneline" "-5"))))
      (with-evidence-directories ('())
        (false (tuatara.git::git-command-refusal '("-c" "x.y=z" "zz")))))))

(define-test (evidence-directories directories-written-not-read)
  ;; a directory you may write in but not list (-wx) takes new files, as before, the setting on or off
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (blind (namestring (ensure-directories-exist (merge-pathnames "blind/" dir)))))
      (put-file (concatenate 'string blind "old.txt") "old")
      (sb-posix:chmod blind #o300)
      (unwind-protect
           (dolist (setting (list '() (list (concatenate 'string root "elsewhere/*/evidence/"))))
             (with-evidence-directories (setting)
               (tuatara.io:write-new-file (concatenate 'string blind "new.txt") "new")
               (tuatara.io:write-text-file (tuatara.text:string->rope "saved") (concatenate 'string blind "saved.txt"))
               (tuatara.io:remove-file (concatenate 'string blind "new.txt"))
               (tuatara.io:remove-file (concatenate 'string blind "saved.txt"))
               (is string= "old" (file-text (concatenate 'string blind "old.txt")))))
        (sb-posix:chmod blind #o700)))))

(define-test (evidence-directories holding-seen-through-a-second-mount)
  ;; a repository reached through a second mount of the cases holds their evidence: git writes none of it
  (with-case-directory (root evidence work)
    (let* ((info (concatenate 'string root "mountinfo"))
           (other (namestring (ensure-directories-exist (merge-pathnames "other/" root))))
           (repo (namestring (ensure-directories-exist (concatenate 'string other "2026-0001/evidence/"))))
           (repo (subseq repo 0 (- (length repo) (length "evidence/"))))
           (old-info tuatara.defaults::*mounts-info-file*))
      (scratch-repository repo)
      (git-commit-file repo "evidence/a.txt" "as found" "Evidence")
      (put-file (concatenate 'string repo "evidence/a.txt") "changed by another program")
      (put-file info (format nil "1 0 0:900 / / rw - x x rw~%2 1 0:901 / ~a rw - x x rw~%3 1 0:901 / ~a rw - x x rw~%"
                             (string-right-trim "/" (concatenate 'string root "cases")) (string-right-trim "/" other)))
      (setf tuatara.defaults::*mounts-info-file* info)
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (true (tuatara.io:writing-refusal (concatenate 'string repo "evidence/a.txt")))
             (true (tuatara.defaults::directory-holds-evidence-p repo))
             (true (refused-any (tuatara.git:run-git repo '("checkout" "--" "."))))
             (is string= "changed by another program" (file-text (concatenate 'string repo "evidence/a.txt"))))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence-directories analysts-read-evidence-through-git)
  ;; a reading command may name files of evidence after --; nothing before it may, and the ! command sets nothing
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (ev (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir)))))
      (scratch-repository dir)
      (git-commit-file dir "evidence/x.txt" "found" "Evidence")
      (with-evidence-directories ((list ev))
        (true (nth-value 1 (tuatara.git:run-git root '("log" "--oneline" "--" "evidence/x.txt"))))
        (true (refused-any (tuatara.git:run-git root '("log" "--output=evidence/y" "--" "x.txt"))))
        (true (refused-any (tuatara.git:run-git root '("config" "--file" "evidence/cfg" "--" "a.b" "c"))))
        (false (probe-file (concatenate 'string ev "y")))
        (dolist (words '(("config" "core.hooksPath" "/tmp/hooks") ("config" "--add" "diff.external" "x")
                         ("--exec-path=/tmp" "log") ("-c" "a.b=c" "log") ("--git-dir=/tmp/x" "log")))
          (true (tuatara.git::git-command-refusal words) "~s" words))
        (dolist (words '(("config" "--get" "user.name") ("config" "--list") ("--no-pager" "log" "-1") ("-P" "status")))
          (false (tuatara.git::git-command-refusal words) "~s" words))))))

(define-test (evidence-directories repositories-after-dashes-refused)
  ;; after -- push, fetch and remote name repositories: one in evidence is refused there; config never sets through the ! command
  (with-test-directory (dir)
    (let* ((repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
           (ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (seized (namestring (ensure-directories-exist (merge-pathnames "ev/seized/" dir)))))
      (scratch-repository repo)
      (scratch-repository seized)
      (let ((before (git-output seized "for-each-ref")))
        (with-evidence-directories ((list ev))
          (true (refused-any (tuatara.git:run-git repo (list "push" "--" seized "HEAD:refs/heads/pushed"))))
          (true (refused-any (tuatara.git:run-git repo (list "fetch" "--" seized))))
          (true (refused-any (tuatara.git:run-git repo (list "ls-remote" "--" seized))))
          (dolist (words '(("config" "core.hooksPath" "/tmp/h" "--get") ("config" "--get" "core.hooksPath" "x" "y")
                           ("config" "--list" "core.hooksPath") ("config" "--get" "--add" "a.b" "c")
                           ("config" "a.b" "--list") ("config" "set" "a.b" "c")))
            (true (tuatara.git::git-command-refusal words) "~s" words))
          (dolist (words '(("config" "--get" "core.hooksPath") ("config" "--get-regexp" "core" "hooks")
                           ("config" "list") ("config" "get" "user.name") ("config" "-l")))
            (false (tuatara.git::git-command-refusal words) "~s" words)))
        (is string= before (git-output seized "for-each-ref"))))))

(define-test (evidence-directories saved-as-out-of-evidence)
  ;; a file of evidence saved as a file elsewhere: the buffer visits that file, safely still, writable, no longer marked Evidence
  (with-case-directory (root evidence work)
    (with-fresh-state
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((a (concatenate 'string evidence "a.txt"))
              (copy (concatenate 'string work "a-copy.txt")))
          (multiple-value-bind (f editor)
              (run-keys (format nil "C-x C-f C-a C-k ~a RET C-x C-w C-a C-k ~a RET" (key-string a) (key-string copy))
                        :width 700 :height 12)
            (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
              (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file b)))
              (false (tuatara.defaults::buffer-evidence b))
              ;; still what the evidence held: opened safely, but no longer read-only
              (true (tuatara.io:safe-visit-p b))
              (false (tuatara.buffer:buffer-local b :read-only))
              (false (find-if (lambda (row) (search " Evidence " row)) (last-screen-rows f)))))
          ;; the copy is no evidence: it may be opened as usual
          (true (tuatara.frontend.fake:fake-frame-showing
                 (run-keys "C-x b a - c o p y . t x t RET M-x e n d - s a f e - v i s i t RET" :width 700 :height 12)
                 "a-copy.txt is open as usual now"))
          (is string= "kept as found" (file-text a))
          (is string= "kept as found" (file-text copy)))))))

(define-test (evidence-directories git-refused-in-one-sentence)
  ;; holding evidence never trusts a repository for git: it is looked at only, said at once; a refused write is said in one sentence
  (with-case-directory (root evidence work)
    (scratch-repository root)
    (put-file (concatenate 'string work "notes.txt") "notes")
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (false (tuatara.defaults::project-trusted-p root))
      (let* ((f (run-keys "C-x g" :file (concatenate 'string work "notes.txt") :width 400 :height 20))
             (status (tuatara.git::git-buffer-of (tuatara.git:repository-top root) 'tuatara.git::git-status-mode))
             (first-line (and status (let ((text (tuatara.buffer:buffer-string status)))
                                       (subseq text 0 (or (position #\Newline text) (length text)))))))
        ;; the whole line as the status holds it, however wide the window: the frame shows its start
        (true (tuatara.frontend.fake:fake-frame-showing f "Look only: "))
        (true (uiop:string-prefix-p "Look only: " first-line) "~s" first-line)
        (true (search "is an evidence directory (*evidence-directories*: " first-line) "~s" first-line)
        (false (tuatara.frontend.fake:fake-frame-showing-across-rows f "(y, l or n)")))
      (handler-case (progn (tuatara.git:run-git root '("checkout" "--" ".")) (false t))
        (tuatara.io:writing-refused (e)
          (let ((words (princ-to-string e)))
            (true (uiop:string-prefix-p "git checkout is not run: " words) "~a" words)
            (true (search "is an evidence directory (*evidence-directories*: " words))
            (false (search "Could not" words))))))))

(define-test (evidence-directories read-directory-path-in-the-api)
  ;; every question taking :writing is a name packages may use
  (dolist (name '("READ-PATH" "READ-FILE-PATH" "READ-DIRECTORY-PATH" "READ-NATIVE-PATH" "READ-NEW-NATIVE-PATH"))
    (is eq :external (nth-value 1 (find-symbol name :tuatara)) "~a" name)))

(define-test (evidence-directories link-to-evidence-opens-safely)
  ;; a symbolic link outside the evidence directory to a file in it is evidence too
  (with-case-directory (root evidence work)
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (let ((link (concatenate 'string work "link.txt")))
        (sb-posix:symlink (concatenate 'string evidence "a.txt") link)
        (true (tuatara.defaults::visit-safely-reason link))
        (let ((buffer (tuatara.io:visit-file link)))
          (unwind-protect
               (progn (true (tuatara.io:safe-visit-p buffer))
                      (is eq :evidence (tuatara.io:safe-visit-kind buffer))
                      (true (tuatara.buffer:buffer-local buffer :read-only)))
            (tuatara.buffer:kill-buffer buffer)))))))

(defun atime-of (path)
  "The access time of the file at PATH, in seconds."
  (sb-posix:stat-atime (sb-posix:stat path)))

(define-test (evidence-directories links-through-directories-and-parent-names)
  ;; a directory link and .. on the way: the file opened is evidence, and its access time is not changed
  (with-case-directory (root evidence work)
    (let ((a (concatenate 'string evidence "a.txt")))
      (sb-posix:symlink (string-right-trim "/" (concatenate 'string evidence "sub/")) (concatenate 'string work "dl"))
      (sb-posix:symlink "dl/../a.txt" (concatenate 'string work "dotdot.txt"))
      (sb-posix:utimes a 1000 (- (get-universal-time) 100000))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (let ((buffer (tuatara.io:visit-file (concatenate 'string work "dotdot.txt"))))
          (unwind-protect
               (progn (true (tuatara.io:safe-visit-p buffer))
                      (is string= "kept as found" (tuatara.buffer:buffer-string buffer))
                      (is = 1000 (atime-of a)))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (evidence-directories link-changed-before-it-is-read)
  ;; a buffer of an ordinary file whose link now leads to evidence: read again, it is opened safely
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "link.txt"))
          (plain (put-file (concatenate 'string work "plain.txt") "plain")))
      (sb-posix:symlink (tuatara.io:native plain) link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (let ((buffer (tuatara.io:visit-file link)))
          (unwind-protect
               (progn
                 (false (tuatara.io:safe-visit-p buffer))
                 (sb-posix:unlink link)
                 (sb-posix:symlink (concatenate 'string evidence "a.txt") link)
                 (tuatara.io:revert-buffer-file buffer)
                 (true (tuatara.io:safe-visit-p buffer))
                 (true (tuatara.buffer:buffer-local buffer :read-only))
                 (is string= "kept as found" (tuatara.buffer:buffer-string buffer)))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (evidence-directories links-looked-at-only-when-wanted)
  ;; with no evidence directory, no untrusted directory and nothing kept as come from outside no link is followed
  ;; to decide, but by the check of the cache's copies of outside files, whose links are always followed (left out
  ;; here, as what a run before this one kept as come from outside is)
  (with-test-directory (dir)
    (let ((file (put-file (merge-pathnames "p.txt" dir) "x"))
          (calls 0)
          (here sb-thread:*current-thread*)
          (old tuatara-user:*untrusted-directories*)
          (functions '(tuatara.io:real-path-so-far tuatara.io:real-path tuatara.io:resolve-links)))
      (setf tuatara-user:*untrusted-directories* '())
      (dolist (function functions)
        ;; a thread that kept the rules of a test before may still be ending
        (sb-int:encapsulate function 'counting (lambda (f &rest arguments)
                                                 (when (eq here sb-thread:*current-thread*) (incf calls))
                                                 (apply f arguments))))
      (sb-int:encapsulate 'tuatara.defaults::untrusted-cache-p 'left-out
                          (lambda (f &rest arguments) (declare (ignore f arguments)) nil))
      (sb-int:encapsulate 'tuatara.defaults::state-list-entries 'left-out
                          (lambda (f list &rest arguments)
                            (unless (eq list tuatara.defaults::*from-outside*) (apply f list arguments))))
      (unwind-protect
           (with-evidence-directories ('())
             (false (tuatara.defaults::visit-safely-reason (tuatara.io:native file)))
             (is = 0 calls))
        (dolist (function functions) (sb-int:unencapsulate function 'counting))
        (sb-int:unencapsulate 'tuatara.defaults::untrusted-cache-p 'left-out)
        (sb-int:unencapsulate 'tuatara.defaults::state-list-entries 'left-out)
        (setf tuatara-user:*untrusted-directories* old)))))

(define-test (evidence-directories hard-link-to-evidence)
  ;; another name outside the directory of an evidence file is evidence: opened safely, access time kept;
  ;; an ordinary file with two names is opened as usual
  (with-case-directory (root evidence work)
    (let* ((a (concatenate 'string evidence "a.txt"))
           (hard (concatenate 'string work "hard.txt"))
           (plain (put-file (concatenate 'string work "plain.txt") "plain"))
           (twin (concatenate 'string work "twin.txt")))
      (sb-posix:link a hard)
      (sb-posix:link (tuatara.io:native plain) twin)
      (sb-posix:utimes a 1000 (- (get-universal-time) 100000))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (let ((buffer (tuatara.io:visit-file hard)))
          (unwind-protect
               (progn (true (tuatara.io:safe-visit-p buffer))
                      (is = 1000 (atime-of a)))
            (tuatara.buffer:kill-buffer buffer)))
        (let ((buffer (tuatara.io:visit-file twin)))
          (unwind-protect (false (tuatara.io:safe-visit-p buffer))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (evidence-directories failed-check-opens-safely)
  ;; when the check whether a file opens safely cannot be made, the file opens safely
  (with-test-directory (dir)
    (let ((file (put-file (merge-pathnames "p.txt" dir) "x")))
      (sb-int:encapsulate 'tuatara.defaults::visit-safely-reason 'failing
                          (lambda (f &rest arguments) (declare (ignore f arguments)) (error "no way to tell")))
      (unwind-protect
           (let ((buffer (tuatara.io:visit-file (tuatara.io:native file))))
             (unwind-protect
                  (progn (true (tuatara.io:safe-visit-p buffer))
                         (true (search "no way to tell" (tuatara.io:safe-visit-reason buffer)))
                         (is eq :check-failed (tuatara.io:safe-visit-kind buffer)))
               (tuatara.buffer:kill-buffer buffer)))
        (sb-int:unencapsulate 'tuatara.defaults::visit-safely-reason 'failing)))))

(define-test (evidence-directories untrue-copy-named-whatever-its-name)
  ;; a copy whose sum differs is refused naming it, a ~ in its name written as it is
  (with-test-directory (dir)
    (let* ((a (put-file (merge-pathnames "a.txt" dir) "kept as found"))
           (copy (concatenate 'string (tuatara.io:native dir) "copy ~a ~b.txt"))
           (words (handler-case (progn (tuatara.defaults::copy-file-checked (tuatara.io:native a) copy :sum "0000") nil)
                    (error (e) (princ-to-string e)))))
      (true (typep (nth-value 1 (ignore-errors (tuatara.defaults::copy-file-checked (tuatara.io:native a) copy
                                                                                     :sum "0000")))
                   'tuatara.runtime:refusal))
      (is string= (format nil "the copy at ~a does not have its original's SHA-256: taken away" copy) words)
      (false (probe-file copy) "the untrue copy is taken away"))))

(define-test (evidence-directories link-to-evidence-is-evidence)
  ;; a link to a file of evidence, or to an evidence directory, is evidence wherever it is asked;
  ;; another name made by a hard link may be, and stays opened safely
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "link.txt"))
          (directory-link (concatenate 'string work "dl"))
          (hard (concatenate 'string work "hard.txt")))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") link)
      (sb-posix:symlink (string-right-trim "/" (concatenate 'string evidence "sub/")) directory-link)
      (sb-posix:link (concatenate 'string evidence "a.txt") hard)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        ;; judged by its own place where it is taken away, by what it leads to where that is read
        (false (evidence-directory-of link))
        (is string= evidence (values (tuatara.defaults::evidence-path-p link :follow t)))
        (is string= evidence (values (tuatara.defaults::evidence-path-p directory-link :follow t)))
        (true (tuatara.frontend.fake:fake-frame-showing
               (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET" (key-string link))
                         :width 700 :height 12)
               "link.txt stays opened safely: it is in the evidence directory"))
        (kill-buffers-visiting root)
        (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET"
                                   (key-string hard))
                           :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "hard.txt stays opened safely: it has more than one name")))
        (kill-buffers-visiting root)))))

(defun retarget-link (link target)
  "Have the symbolic link LINK lead to TARGET from now on."
  (sb-posix:unlink link)
  (sb-posix:symlink target link))

(define-test (evidence-directories safe-visit-ended-for-the-file-read)
  ;; end-safe-visit judges the file the buffer read, not where its link leads by then
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "l.txt"))
          (other (concatenate 'string work "r.txt"))
          (plain (tuatara.io:native (put-file (concatenate 'string work "other.txt") "elsewhere"))))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") link)
      (sb-posix:symlink plain other)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        ;; the refusal is looked for in *Messages*: the watcher's word on the changed link may paint over it
        (flet ((refused (file why)
                 (let ((b (find (pathname file)
                                tuatara.buffer:*buffers*
                                :key #'tuatara.buffer:buffer-file
                                :test #'equal)))
                   (true b)
                   (when b
                     (true (search (format nil "~a stays opened safely: ~a" (tuatara.buffer:buffer-name b) why)
                                   (messages-text)))
                     (true (tuatara.io:safe-visit-p b))))))
          ;; opened as evidence, its link then led out and the answers kept forgotten
          (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (key-string link))
                          (lambda ()
                            (retarget-link link plain)
                            (tuatara.defaults::next-evidence-generation))
                          "M-x e n d - s a f e - v i s i t RET")
                    :width 700 :height 12)
          (refused link "it is in the evidence directory")
          ;; opened safely as an ordinary file, its link then led into evidence
          (run-keys (list (format nil "C-u C-x C-f C-a C-k ~a RET" (key-string other))
                          (lambda () (retarget-link other (concatenate 'string evidence "a.txt")))
                          "M-x e n d - s a f e - v i s i t RET")
                    :width 700 :height 12)
          (refused other "its name no longer leads to the file it read"))
        (kill-buffers-visiting root)))))

(defun link-access-time (path)
  "The access time of the link at PATH itself, in seconds."
  (sb-posix:stat-atime (sb-posix:lstat path)))

(defun put-link-access-time-back (path)
  "Set the access time of the link at PATH itself to the start of 2000, before
its change time, so that reading it moves the time even where the file system
moves it only now and then (relatime)."
  (uiop:run-program (list "touch" "-h" "-a" "-d" "@946684800" path)))

(define-test (evidence-directories no-link-in-evidence-read)
  ;; telling whether a path is evidence never reads a link in an evidence directory: that changes its access time
  (with-case-directory (root evidence work)
    (let ((inner (concatenate 'string evidence "inner"))
          (directory-link (concatenate 'string evidence "subl"))
          (link (concatenate 'string work "l.txt"))
          (control (concatenate 'string work "control")))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") inner)
      (sb-posix:symlink (concatenate 'string evidence "sub") directory-link)
      (sb-posix:symlink inner link)
      (sb-posix:symlink link control)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (put-link-access-time-back control)
        (sb-posix:readlink control)
        (if (= 946684800 (link-access-time control))
            (skip "this file system does not move a link's access time when it is read" (true nil))
            (progn
              (dolist (path (list inner directory-link)) (put-link-access-time-back path))
              (is string= evidence (values (tuatara.defaults::evidence-path-p link :follow t)))
              (is string= evidence
                  (values (tuatara.defaults::evidence-path-p (concatenate 'string directory-link "/c.txt"))))
              (true (tuatara.defaults::place-refusal (concatenate 'string directory-link "/new.txt")))
              (is = 946684800 (link-access-time inner))
              (is = 946684800 (link-access-time directory-link))))))))

(define-test (evidence-directories link-into-evidence-judged-by-its-target)
  ;; asked by path alone, a link outside evidence that leads into it is refused, as what writes through it would
  ;; be; taking the link away or renaming it writes nothing in evidence and goes ahead
  (with-case-directory (root evidence work)
    (let ((file-link (concatenate 'string work "to-a.txt"))
          (directory-link (concatenate 'string work "to-evidence"))
          (renamed (concatenate 'string work "renamed")))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") file-link)
      (sb-posix:symlink (string-right-trim "/" evidence) directory-link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (true (tuatara.io:writing-refusal file-link))
        (true (tuatara.io:writing-refusal directory-link))
        (false (tuatara.io:writable-p file-link))
        (false (tuatara.io:writing-refusal file-link :follow nil))
        (tuatara.io:rename-path file-link renamed)
        (is eq :symlink (tuatara.io:path-kind renamed :follow nil))
        (tuatara.io:delete-tree renamed)
        (false (tuatara.io:path-kind renamed :follow nil))
        (is string= "kept as found" (uiop:read-file-string (concatenate 'string evidence "a.txt")))))))

(define-test (evidence-directories starter-config-not-in-evidence)
  ;; a configuration directory under an evidence directory: the starter init file is not
  ;; written there, nor any directory made for it
  (with-test-directory (dir)
    (let ((evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir)))))
      (with-evidence-directories (`(,evidence))
        (multiple-value-bind (written why)
            (tuatara.defaults::write-starter-config (concatenate 'string evidence "config/tuatara/init.lisp"))
          (false written)
          (true (search "evidence" why) "~a" why))
        (false (probe-file (concatenate 'string evidence "config/")))))))

(defmacro with-drive-mounted-at ((directory) &body body)
  "Run BODY with the directory DIRECTORY (a native name with no / at its end)
listed as if a drive were mounted there: its stamp in its parent's listing
gives another device."
  (let ((original (gensym "ORIGINAL")))
    `(let ((,original (fdefinition 'tuatara.io:directory-entries)))
       (with-functions-replaced
           ((tuatara.io:directory-entries
             (lambda (listed &rest keys)
               (mapcar (lambda (entry)
                         (let ((stamp (fifth entry)))
                           (if (and stamp (string= (concatenate 'string (string-right-trim "/" (namestring listed))
                                                                "/" (first entry))
                                                   ,directory))
                               (list* (first entry) (second entry) (third entry) (fourth entry)
                                      (list (tuatara.io:make-stamp (1+ (tuatara.io:stamp-dev stamp))
                                                                   (tuatara.io:stamp-ino stamp)
                                                                   (tuatara.io:stamp-size stamp)
                                                                   (tuatara.io:stamp-mtime stamp)
                                                                   (tuatara.io:stamp-nlink stamp)
                                                                   (tuatara.io:stamp-mode stamp)
                                                                   (tuatara.io:stamp-uid stamp)
                                                                   (tuatara.io:stamp-gid stamp))))
                               entry)))
                       (apply ,original listed keys)))))
         ,@body))))

(define-test (evidence-directories drive-mounted-below-the-start-looked-through)
  ;; mnt/*/evidence/ with a drive at mnt/usb: its evidence directory is found, and a second name of a file
  ;; there, elsewhere on the drive, is told
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (evidence (namestring (ensure-directories-exist (merge-pathnames "mnt/usb/evidence/" dir))))
           (doc (put-file (concatenate 'string evidence "doc") "evidence"))
           (copy (concatenate 'string (namestring (ensure-directories-exist (merge-pathnames "mnt/usb/work/" dir)))
                              "copy")))
      (sb-posix:link (tuatara.io:native doc) copy)
      (with-drive-mounted-at ((concatenate 'string root "mnt/usb"))
        (with-evidence-directories ((list (concatenate 'string root "mnt/*/evidence/")))
          (is equal (list evidence) (evidence-found))
          (true (second-name-p copy)))))))

(define-test (evidence-directories links-found-below-a-front-reached-through-a-link)
  ;; c/*/evidence/ with c a link to real/deep/er/cases: the link cases/1/evidence is met, and the directory it
  ;; leads to is evidence by its own path
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/x/" dir))))
           (cases (namestring (ensure-directories-exist (merge-pathnames "real/deep/er/cases/1/" dir)))))
      (sb-posix:symlink (string-right-trim "/" drive) (concatenate 'string cases "evidence"))
      (sb-posix:symlink (concatenate 'string root "real/deep/er/cases") (concatenate 'string root "c"))
      (with-evidence-directories ((list (concatenate 'string root "c/*/evidence/")))
        (is string= drive (evidence-directory-of (concatenate 'string drive "p")))
        (is equal (list drive) (evidence-found))))))

(define-test (evidence-directories link-learnt-begins-a-generation)
  ;; a link an entry matches, made while a file where it leads is open: once anything asks of the disk the buffer
  ;; is told of it, and turns read-only at the next tick
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/x/" dir))))
           (cases (namestring (ensure-directories-exist (merge-pathnames "cases/1/" dir))))
           (real (put-file (concatenate 'string drive "file") "x"))
           (buffer (tuatara.buffer:make-buffer "file" :file (tuatara.io:expand-path real))))
      (let ((tuatara.buffer:*buffers* (list buffer)))
        (unwind-protect
             (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
               (tuatara.defaults::evidence-tick nil)
               (false (tuatara.defaults::buffer-evidence buffer))
               (sb-posix:symlink (string-right-trim "/" drive) (concatenate 'string cases "evidence"))
               (true (tuatara.defaults::evidence-path-p (concatenate 'string cases "evidence/file") :follow t))
               (is string= drive (tuatara.defaults::buffer-evidence buffer))
               (tuatara.defaults::evidence-tick nil)
               (true (tuatara.defaults::buffer-read-only-p buffer)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (evidence-directories save-as-into-evidence-refused-first)
  ;; saving as a file in an evidence directory that another buffer shows: refused before anything is asked,
  ;; that buffer kept
  (with-case-directory (root evidence work)
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (let* ((a (concatenate 'string evidence "a.txt"))
             (other (tuatara.io:visit-file a))
             (mine (tuatara.buffer:make-buffer "mine" :text "my text"))
             (asked 0))
        (unwind-protect
             (with-functions-replaced ((tuatara.command:yes-or-no-p* (lambda (&rest arguments)
                                                                       (declare (ignore arguments))
                                                                       (incf asked) t))
                                       (tuatara.command:y-or-n-p* (lambda (&rest arguments)
                                                                    (declare (ignore arguments))
                                                                    (incf asked) t)))
               (false (tuatara.defaults::save-buffer-with-care mine :path a))
               (is = 0 asked)
               (true (tuatara.buffer:live-buffer-p other))
               (is string= "kept as found" (file-text a)))
          (tuatara.buffer:kill-buffer mine))))))

(define-test (evidence-directories safe-visit-kept-only-by-evidence-reasons)
  ;; a file opened safely stays so for an evidence reason alone: an untrusted directory whose name holds
  ;; *evidence-directories* keeps nothing safe, and text from standard input, with no file, opens as usual
  (with-test-directory (dir)
    (let* ((odd (concatenate 'string (tuatara.io:native dir) "*evidence-directories*/"))
           (file (concatenate 'string odd "f.txt"))
           (buffer (progn (sb-posix:mkdir odd #o700)
                          (put-file (sb-ext:parse-native-namestring file) "words")
                          (tuatara.io:visit-file file :safe t)))
           (piped (tuatara.buffer:make-buffer "*stdin* of a test" :text "piped text")))
      (unwind-protect
           (progn
             (setf (tuatara.io:safe-visit-p buffer) (format nil "it is in ~a (*untrusted-directories*)" odd))
             (false (tuatara.defaults::safe-visit-kept-reason buffer))
             ;; told by the kind of its reason, never by its words
             (setf (tuatara.io:safe-visit-p buffer)
                   "it is in the evidence directory /x/ (*evidence-directories*: \"/x/\")")
             (false (tuatara.defaults::safe-visit-kept-reason buffer))
             (setf (tuatara.io:safe-visit-p buffer) (cons :evidence "worded in any way"))
             (is string= "worded in any way" (tuatara.defaults::safe-visit-kept-reason buffer))
             (setf (tuatara.io:safe-visit-p buffer) (cons :second-name "worded in any way"))
             (true (tuatara.defaults::safe-visit-kept-reason buffer))
             (setf (tuatara.defaults::buffer-read-only-p piped) t
                   (tuatara.io:safe-visit-p piped) "it came from standard input")
             (tuatara.command:with-buffer-current (piped)
               (tuatara.defaults::end-safe-visit))
             (false (tuatara.io:safe-visit-p piped)))
        (tuatara.buffer:kill-buffer buffer)
        (tuatara.buffer:kill-buffer piped)))))

(define-test (evidence-directories directory-reached-through-a-link-in-the-wildcard)
  ;; cases/*/evidence/ with cases/1 a link to drive/x: drive/x/evidence is evidence by its own path too, refused by
  ;; either name, opened safely through the link and given by EVIDENCE-ENTRIES
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (real (namestring (ensure-directories-exist (merge-pathnames "drive/x/evidence/" dir))))
           (file (put-file (concatenate 'string real "notes.org") "* as seized"))
           (by-link (concatenate 'string root "cases/1/evidence/notes.org")))
      (ensure-directories-exist (merge-pathnames "cases/3/evidence/" dir))
      (sb-posix:symlink "../drive/x" (concatenate 'string root "cases/1"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (is string= real (evidence-directory-of file))
        (true (tuatara.defaults::place-refusal file))
        (refused (tuatara.io:replace-file file "changed"))
        (is string= "* as seized" (file-text file))
        (true (member real (evidence-found) :test #'string=))
        (true (tuatara.defaults::evidence-path-p by-link))
        (let ((buffer (tuatara.io:visit-file by-link)))
          (unwind-protect (true (tuatara.io:safe-visit-p buffer))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (evidence-directories untrusted-asked-without-reading-links-in-evidence)
  ;; whether a file through a link in an evidence directory is untrusted is told without reading that link
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string evidence "latest"))
          (control (concatenate 'string work "control")))
      (sb-posix:symlink "sub" link)
      (sb-posix:symlink "nowhere" control)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (put-link-access-time-back control)
        (sb-posix:readlink control)
        (if (= 946684800 (link-access-time control))
            (skip "this file system does not move a link's access time when it is read" (true nil))
            (dolist (question (list #'tuatara.defaults::untrusted-path-p #'tuatara.defaults::read-here-p
                                    #'tuatara.defaults::visit-safely-reason))
              (put-link-access-time-back link)
              (funcall question (concatenate 'string link "/c.txt"))
              (is = 946684800 (link-access-time link) "~a" question)))))))

(define-test (evidence-directories save-as-a-link-to-evidence-refused-first)
  ;; saving as a name outside evidence that is a link to an evidence file: refused before anything is asked
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "l.txt"))
          (a (concatenate 'string evidence "a.txt")))
      (sb-posix:symlink a link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (let ((mine (tuatara.buffer:make-buffer "mine" :text "my text"))
              (asked 0))
          (unwind-protect
               (with-functions-replaced ((tuatara.command:yes-or-no-p* (lambda (&rest arguments)
                                                                         (declare (ignore arguments))
                                                                         (incf asked) t))
                                         (tuatara.command:y-or-n-p* (lambda (&rest arguments)
                                                                      (declare (ignore arguments))
                                                                      (incf asked) t)))
                 (false (tuatara.defaults::save-buffer-with-care mine :path link))
                 (is = 0 asked)
                 (is string= "kept as found" (file-text a)))
            (tuatara.buffer:kill-buffer mine)))))))

(define-test (evidence-directories remote-file-told-in-the-background)
  ;; whether a file on another machine's drive is evidence is worked out away from the editor's thread, counting
  ;; as evidence meanwhile
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let* ((file (concatenate 'string evidence "a.txt"))
             (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "far.txt")))
             (here sb-thread:*current-thread*)
             (threads '()))
        (setf (tuatara.buffer:buffer-file buffer) file)
        (sb-int:encapsulate 'tuatara.defaults::evidence-mark 'seen
                            (lambda (function &rest arguments)
                              (push sb-thread:*current-thread* threads)
                              (apply function arguments)))
        (unwind-protect
             (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t))
                                       (tuatara.defaults::path-mount-class (constantly :remote)))
               (is eq :looking (tuatara.defaults::buffer-evidence-mark buffer))
               (loop repeat 250 while (eq :looking (tuatara.defaults::buffer-evidence-mark buffer)) do (sleep 0.02))
               (is string= evidence (tuatara.defaults::buffer-evidence buffer))
               (true threads)
               (false (member here threads)))
          (sb-int:unencapsulate 'tuatara.defaults::evidence-mark 'seen)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (evidence-directories copy-out-directory-beside-else-setting)
  ;; a file's copies are offered beside it; in evidence and where it cannot be written, where the setting says
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native (namestring dir)))
           (here (concatenate 'string root "here/"))
           (shut (concatenate 'string root "shut/"))
           (downloads (concatenate 'string root "downloads/"))
           (chosen (concatenate 'string root "chosen/"))
           (kept tuatara-user:*copy-out-directory*))
      (dolist (directory (list here shut downloads chosen)) (ensure-directories-exist directory))
      (sb-posix:chmod shut #o555)
      (with-environment-variable ("XDG_DOWNLOAD_DIR" downloads)
        (unwind-protect
             (flet ((offered (path) (tuatara.defaults::copy-out-directory path)))
               (setf tuatara-user:*copy-out-directory* chosen)
               (is string= here (offered (concatenate 'string here "a.txt")))
               (is string= chosen (offered (concatenate 'string shut "a.txt")))
               (is string= chosen (offered nil))
               (with-evidence-directories ((list here))
                 (is string= chosen (offered (concatenate 'string here "a.txt"))))
               (setf tuatara-user:*copy-out-directory* :downloads)
               (is string= here (offered (concatenate 'string here "a.txt")))
               (is string= downloads (offered (concatenate 'string shut "a.txt")))
               (sb-posix:chmod downloads #o555)
               ;; neither: a directory kept for you, not the cache, whose copies go after a while
               (is string= (tuatara.defaults::kept-copies-directory) (offered (concatenate 'string shut "a.txt"))))
          (setf tuatara-user:*copy-out-directory* kept)
          (sb-posix:chmod shut #o755)
          (sb-posix:chmod downloads #o755))))))

(define-test (evidence-directories directory-filled-after-it-held-none)
  ;; a directory seen to hold no evidence, and evidence made in it later: it is not moved, renamed or deleted, is
  ;; not trusted to start a program
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (tuatara-user:*untrusted-directories* '())
           (case-directory (namestring (ensure-directories-exist (merge-pathnames "cases/x/" dir))))
           (bare (string-right-trim "/" case-directory)))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (false (tuatara.defaults::directory-holds-evidence-p case-directory))
        (true (tuatara.defaults::project-trusted-p case-directory))
        (ensure-directories-exist (concatenate 'string case-directory "evidence/"))
        (let ((proof (put-file (concatenate 'string case-directory "evidence/proof.txt") "proof")))
          (true (refused (tuatara.io:rename-path bare (concatenate 'string root "moved"))))
          (true (refused (tuatara.io:delete-tree bare)))
          (is string= "proof" (file-text proof)))
        (false (tuatara.defaults::project-trusted-p case-directory :anew t))))))

(define-test (evidence-directories root-directory-asked-of)
  ;; whether / holds evidence is told, or that it is too large to tell
  (with-evidence-directories ('("/nowhere/*/evidence/"))
    (let ((tuatara.defaults::*kept-tree-directories* 3))
      (true (search "more than 3 directories" (tuatara.defaults::directory-holds-evidence-p "/"))))))

(define-test (evidence-directories link-in-evidence-not-read-for-deeper-matches)
  ;; with an entry that matches places within an evidence directory too, or that no package has read, no link there is
  ;; read
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string evidence "ev-link"))
          (control (concatenate 'string work "control")))
      (sb-posix:symlink "sub" link)
      (sb-posix:symlink "nowhere" control)
      (put-link-access-time-back control)
      (sb-posix:readlink control)
      (if (= 946684800 (link-access-time control))
          (skip "this file system does not move a link's access time when it is read" (true nil))
          (dolist (entry (list (concatenate 'string evidence "**") '(:regex "^ev.*$")))
            (with-evidence-directories ((list entry))
              (put-link-access-time-back link)
              (true (tuatara.defaults::evidence-path-p (concatenate 'string link "/c.txt")))
              (true (tuatara.defaults::place-refusal (concatenate 'string link "/c.txt")))
              ;; nor as the directories are looked through for files of several names, or the entries told
              (tuatara.defaults::marked-names
               (tuatara.defaults::take-places-look (tuatara.defaults::kept-places-now)) nil)
              (tuatara.defaults::evidence-entries)
              (is = 946684800 (link-access-time link) "~s" entry)))))))

(define-test (evidence-directories link-made-later-followed)
  ;; a link an entry matches, made once the links were looked for, in a directory there then or in a new one: the
  ;; directory it leads to is evidence by its own name at once, and is not written in
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (first (namestring (ensure-directories-exist (merge-pathnames "drive/1/" dir))))
           (second (namestring (ensure-directories-exist (merge-pathnames "drive/2/" dir)))))
      (ensure-directories-exist (merge-pathnames "cases/a/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (false (tuatara.defaults::evidence-path-p (concatenate 'string first "p")))
        (tuatara.io:write-new-file (concatenate 'string first "p") "before")
        (sb-posix:symlink "../../drive/1" (concatenate 'string root "cases/a/evidence"))
        (ensure-directories-exist (merge-pathnames "cases/b/" dir))
        (sb-posix:symlink "../../drive/2" (concatenate 'string root "cases/b/evidence"))
        (true (refused (tuatara.io:write-private-file (concatenate 'string first "p") "changed")))
        (is string= "before" (file-text (concatenate 'string first "p")))
        (true (tuatara.defaults::evidence-path-p (concatenate 'string second "p")))
        (true (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "drive")))))))

(define-test (evidence-directories cases-made-after-the-rules)
  ;; the directory an entry starts from made once the rules were read: its links are followed all the same
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/" dir)))))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (false (tuatara.defaults::evidence-path-p (concatenate 'string drive "p")))
        (ensure-directories-exist (merge-pathnames "cases/a/" dir))
        (sb-posix:symlink "../../drive" (concatenate 'string root "cases/a/evidence"))
        (true (tuatara.defaults::evidence-path-p (concatenate 'string drive "p")))))))

(define-test (evidence-directories hard-link-made-after-the-look)
  ;; a file given a name in evidence, or an evidence file given one outside, once the files of several names were
  ;; looked for: told as possible evidence, and never written on by a mark
  (with-case-directory (root evidence work)
    (let* ((tuatara-user:*untrusted-directories* (list (concatenate 'string root "dl/")))
           (origin (concatenate 'string (namestring (ensure-directories-exist (concatenate 'string root "dl/"))) "z"))
           (known (tuatara.io:native (put-file (concatenate 'string work "known.txt") "known")))
           (into (tuatara.io:native (put-file (concatenate 'string work "into.txt") "into")))
           (out (concatenate 'string work "out.txt")))
      (put-file origin "downloaded")
      (sb-posix:link known (concatenate 'string work "known-2.txt"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (progn
          (false (second-name-p known))
          (sb-posix:link into (concatenate 'string evidence "into.txt"))
          (sb-posix:link (concatenate 'string evidence "b.pdf") out)
          (dolist (path (list into out))
            (true (second-name-p path))
            (let ((before (tuatara.io:path-stamp path)))
              (sleep 1/50)
              (tuatara.defaults::mark-from-outside path origin)
              (true (tuatara.io:same-state-p before (tuatara.io:path-stamp path)))
              (true (tuatara.defaults::untrusted-path-p path))))
          (false (second-name-p known)))))))

(define-test (evidence-directories git-refused-for-evidence-made-just-now)
  ;; a repository asked of a moment ago, an evidence directory then made in it: git clean is refused, git push
  ;; runs without its hooks, and the project is no longer trusted to start a program
  (with-test-directory (dir)
    (let ((repository (namestring (ensure-directories-exist (merge-pathnames "r/" dir)))))
      (uiop:run-program (list "git" "-C" repository "init" "-q") :ignore-error-status t)
      (with-evidence-directories ((list (namestring (merge-pathnames "r/*/evidence/" dir))))
        (false (tuatara.defaults::directory-holds-evidence-p repository))
        (true (tuatara.defaults::project-trusted-p repository))
        (let ((proof (put-file (namestring (ensure-directories-exist (merge-pathnames "r/sub/evidence/proof.txt" dir)))
                               "found")))
          (true (tuatara.git::check-git-writing repository '("push")) "its hooks are left out")
          (fail (tuatara.git::check-git-writing repository '("clean" "-fdx")) tuatara.io:writing-refused)
          (false (tuatara.defaults::project-trusted-p repository :anew t))
          (true (probe-file proof)))))))

(define-test (evidence-directories links-made-one-after-another)
  ;; links an entry matches made one after another, each right after a write was asked about: every directory they
  ;; lead to is refused at once, however soon after the last look
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (ensure-directories-exist (merge-pathnames "cases/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (dotimes (n 10)
          (let ((real (namestring (ensure-directories-exist (merge-pathnames (format nil "real~d/" n) dir)))))
            (ensure-directories-exist (merge-pathnames (format nil "cases/c~d/" n) dir))
            (sb-posix:symlink real (format nil "~acases/c~d/evidence" root n))
            (true (refused (tuatara.io:write-new-file (concatenate 'string real "p") "written")) "link ~d" n)
            (false (probe-file (concatenate 'string real "p")))))))))

(define-test (evidence-directories look-that-failed-refuses)
  ;; a look at the disk ended by an error: the write that asked is refused, saying so, and the next one looks anew
  (with-invented-places (place (list (place "cases/*/evidence/"))
                         "out/f" "plain/f" "cases/a/" ("cases/a/evidence" "out"))
    (let ((failing t))
      (sb-int:encapsulate 'tuatara.defaults::take-places-look 'failing
                          (lambda (function kept) (if failing (error "no memory") (funcall function kept))))
      (unwind-protect
           (progn
             (true (search "could not be told: no memory" (tuatara.defaults::place-refusal (place "plain/f"))))
             (true (search "could not be told: no memory" (tuatara.defaults::tree-refusal (place "plain/"))))
             (setf failing nil)
             (false (tuatara.defaults::place-refusal (place "plain/f")))
             (true (search "is an evidence directory" (tuatara.defaults::place-refusal (place "out/f")))))
        (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'failing)))))

(define-test (evidence-directories glob-looked-through-no-deeper-than-it-reaches)
  ;; cases/*/evidence/ is looked for in each case's directory, not in the directories below them
  (with-test-directory (dir)
    (let ((root (namestring dir)) (listed '()))
      (ensure-directories-exist (merge-pathnames "cases/c1/n1/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (sb-int:encapsulate 'tuatara.io:directory-names 'listed
                            (lambda (function directory &rest more)
                              (push directory listed)
                              (apply function directory more)))
        (unwind-protect (tuatara.defaults::take-places-look (tuatara.defaults::kept-places-now))
          (sb-int:unencapsulate 'tuatara.io:directory-names 'listed))
        (true (member (concatenate 'string root "cases/") listed :test #'string=))
        (false (member (concatenate 'string root "cases/c1/n1/") listed :test #'string=))))))

(define-test (evidence-directories name-given-outside-to-a-file-of-evidence)
  ;; a file of evidence given a second name outside evidence once the files of several names were looked for: told
  ;; as possible evidence under that name
  (with-case-directory (root evidence work)
    (let ((one (tuatara.io:native (put-file (concatenate 'string work "one.txt") "one")))
          (out (concatenate 'string work "out.txt")))
      (sb-posix:link one (concatenate 'string work "two.txt"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (false (second-name-p one))
        (sb-posix:link (concatenate 'string evidence "a.txt") out)
        (true (second-name-p out))))))

(define-test (evidence-directories directory-a-link-led-to-renamed)
  ;; a directory an evidence link leads to, renamed by another program: refused at its new name
  (with-test-directory (dir)
    (let ((root (namestring dir))
          (real (namestring (ensure-directories-exist (merge-pathnames "out/r4/" dir)))))
      (ensure-directories-exist (merge-pathnames "cases/c/" dir))
      (sb-posix:symlink (string-right-trim "/" real) (concatenate 'string root "cases/c/evidence"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (true (refused (tuatara.io:write-new-file (concatenate 'string real "p") "written")))
        (sb-posix:rename (string-right-trim "/" real) (concatenate 'string root "out/r4b"))
        (true (refused (tuatara.io:write-new-file (concatenate 'string root "out/r4b/p") "written")))
        (false (probe-file (concatenate 'string root "out/r4b/p")))))))

(define-test (evidence-directories project-asked-anew-before-its-programs-run)
  ;; a project asked of a moment ago, then given an evidence directory, is not trusted to run its programs
  (with-invented-places (place (list (place "p/*/evidence/")) "p/src/")
    (true (tuatara.defaults::project-trusted-p (place "p/")))
    (ensure-directories-exist (place "p/src/evidence/"))
    (false (tuatara.defaults::project-trusted-p (place "p/") :anew t))
    (false (tuatara.defaults::trusted-when-asked-p (place "p/")))))

(define-test (evidence-directories nothing-done-while-idle)
  ;; evidence directories set and looked through: while nothing is asked, no processor time goes to them
  (with-case-directory (root evidence work)
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (sleep 1/2)
      (let ((before (get-internal-run-time)))
        (sleep 3)
        (let ((used (- (get-internal-run-time) before)))
          (true (< used (* 3/100 internal-time-units-per-second))
                "~,1f ms of processor time in 3 s" (/ used (/ internal-time-units-per-second 1000))))))))

(define-test (evidence-directories copy-of-changes-written-though-a-drive-is-silent)
  ;; the copy of changes not saved is written whichever drives answer; where an entry names its directory it is not
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "copies/")
    (with-far-drive ((place "far/") nil looked)
      (let ((copy (place "copies/a.txt")))
        (at-once (tuatara.defaults::write-auto-save (tuatara.text:string->rope "changes") "/nowhere/a.txt" copy))
        (is string= "changes" (file-text copy))
        (true (refused-any (tuatara.io:write-text-file (tuatara.text:string->rope "more") (place "copies/other"))))
        (setf tuatara-user:*evidence-directories* (list (place "far/*/evidence/") (place "copies/")))
        (fail (tuatara.defaults::write-auto-save (tuatara.text:string->rope "more") "/nowhere/a.txt" copy)
              'tuatara.io:writing-refused)
        (is string= "changes" (file-text copy))))))

(define-test (evidence-directories settings-free-no-directory)
  ;; a link made in evidence a moment ago leads into a directory a setting gives Tuatara: a write there is refused, as
  ;; anywhere else, by the writer of a copy too, but for its own file
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (ours (concatenate 'string root "documents/")))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (flet ((write-behind-link (name)
                 (let ((target (concatenate 'string ours name)))
                   (ensure-directories-exist (concatenate 'string target "/"))
                   (ensure-directories-exist (format nil "~acases/~a/" root name))
                   (sb-posix:symlink target (format nil "~acases/~a/evidence" root name))
                   (fail (tuatara.io:write-text-file (tuatara.text:string->rope "x")
                                                     (concatenate 'string target "/new.txt"))
                         'tuatara.io:writing-refused)
                   (false (probe-file (concatenate 'string target "/new.txt")) "~a" name))))
          (let ((tuatara-user:*auto-save-directory* ours)) (write-behind-link "d1"))
          (let ((tuatara-user:*state-directory* ours)) (write-behind-link "d2"))
          (let ((tuatara-user:*cache-directory* ours)) (write-behind-link "d3"))
          (tuatara.io:with-file-at-once ((concatenate 'string ours "d4/copy"))
            (write-behind-link "d5")))))))

(define-test (evidence-directories only-places-named-as-own-are-looked-at)
  ;; a write elsewhere asks nothing of the drives of Tuatara's own directories: one that does not answer costs
  ;; what is kept on it alone
  (with-invented-places (place (list (place "cases/*/evidence/")) "drive/" "cases/" "plain.txt")
    (let ((asked '()) (drive (place "drive/")))
      (sb-int:encapsulate 'tuatara.io:real-path-so-far 'noted
                          (lambda (function path &rest more)
                            (push (tuatara.io:native path) asked)
                            (apply function path more)))
      (unwind-protect
           (let ((tuatara-user:*auto-save-directory* drive) (tuatara-user:*state-directory* drive)
                 (tuatara-user:*cache-directory* drive))
             (false (tuatara.defaults::place-refusal (place "plain.txt")))
             (false (find-if (lambda (path)
                               (or (search "/drive" path)
                                   (string= path (tuatara.io:without-end-slash
                                                  (tuatara.io:native (user-homedir-pathname))))))
                             asked)))
        (sb-int:unencapsulate 'tuatara.io:real-path-so-far 'noted)))))

(define-test (evidence-directories tree-looked-through-with-the-keys-read)
  ;; in a session: a directory to be deleted is looked through first, saying what for; C-g gives it up
  (with-invented-places (place (list (place "ev/")) "ev/a" "gone/a" "left/a")
    (let ((quit nil))
      (sb-int:encapsulate 'tuatara.defaults::tree-refusal 'slow
                          (lambda (function directory) (sleep 1) (funcall function directory)))
      (unwind-protect
           (let ((f (auto-save-session
                     (list (list :until (lambda ()
                                          (with-functions-replaced ((tuatara.command::pending-quit-p (constantly t)))
                                            (handler-case (tuatara.io:delete-tree (place "left"))
                                              (tuatara.command:quit () (setf quit t))))
                                          t))
                           (list :until (lambda () (tuatara.io:delete-tree (place "gone")) t)))
                     :width 160)))
             (true quit)
             (true (probe-file (place "left/a")))
             (false (probe-file (place "gone/a")))
             (true (tuatara.frontend.fake:fake-frame-showing f "Looking through" "for evidence directories")))
        (sb-int:unencapsulate 'tuatara.defaults::tree-refusal 'slow)))))

(define-test (evidence-directories setting-changed-while-a-write-looks)
  ;; the setting changed while a write looks at the disk by the one before: told by what it says now
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/" "later/f")
    (let ((changed nil))
      (sb-int:encapsulate 'tuatara.defaults::take-places-look 'changing
                          (lambda (function kept)
                            (prog1 (funcall function kept)
                              (unless (shiftf changed t)
                                (setf tuatara-user:*evidence-directories* (list (place "later/")))))))
      (unwind-protect (true (search "is an evidence directory" (tuatara.defaults::place-refusal (place "later/f"))))
        (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'changing)))))

(define-test (evidence-directories stopped-job-looks-no-further)
  ;; a job stopped while its write looks through evidence for the other names of a file: it writes nothing
  (with-case-directory (root evidence work)
    (let ((file (put-file (concatenate 'string work "own.txt") "own")) (cancel (list nil)))
      (sb-posix:link file (concatenate 'string work "twice.txt"))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((tuatara.runtime::*work-cancel* cancel))
          (false (tuatara.defaults::place-refusal file))
          (setf (car cancel) t)
          (true (tuatara.defaults::place-refusal file)))))))

(define-test (evidence-directories tree-looked-through-anew-before-a-delete)
  ;; a directory told a moment ago to hold no evidence directory, given one since: on the editor's thread a delete asks
  ;; anew and is refused, on a drive of another machine too
  (with-invented-places (place (list (place "far/x/*/evidence/")) "far/x/sub/")
    (with-far-drive ((place "far/") t looked)
      (false (tuatara.defaults::directory-holds-evidence-p (place "far/x")))
      (ensure-directories-exist (place "far/x/sub/evidence/"))
      (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t)))
        (true (tuatara.defaults::directory-holds-evidence-p (place "far/x") :anew t))
        (true (tuatara.io:host-tree-writing-refusal tuatara.runtime:*host* (place "far/x")))))))

(define-test (evidence-directories link-to-the-root-in-evidence)
  ;; a link to / inside evidence, as disk images of a system hold: what it leads to is not evidence, and is
  ;; written by its own path; a write through the path inside evidence is refused
  (with-case-directory (root evidence work)
    (sb-posix:symlink "/" (concatenate 'string evidence "root"))
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (false (tuatara.defaults::place-refusal (concatenate 'string work "notes.txt")))
      (false (tuatara.defaults::place-refusal (concatenate 'string root "plain/f")))
      (true (tuatara.defaults::place-refusal (concatenate 'string evidence "root" root "plain/f")))
      (true (refused (tuatara.io:write-new-file (concatenate 'string evidence "root" work "through.txt") "no")))
      (false (probe-file (concatenate 'string work "through.txt"))))))

(define-test (evidence-directories nothing-read-in-evidence-past-a-link-out)
  ;; a link out of the tree to a directory holding evidence and a link in it: the link in evidence is never read
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (inner (concatenate 'string root "big/b1/evidence/lnk"))
           (control (concatenate 'string root "big/control")))
      (ensure-directories-exist (merge-pathnames "cases/c1/" dir))
      (ensure-directories-exist (merge-pathnames "big/b1/evidence/" dir))
      (ensure-directories-exist (merge-pathnames "elsewhere/" dir))
      (sb-posix:symlink (concatenate 'string root "elsewhere") inner)
      (sb-posix:symlink (concatenate 'string root "elsewhere") control)
      (put-link-access-time-back control)
      (sb-posix:readlink control)
      (if (= 946684800 (link-access-time control))
          (skip "this file system does not move a link's access time when it is read" (true nil))
          (progn
            (put-link-access-time-back inner)
            (sb-posix:symlink (concatenate 'string root "big") (concatenate 'string root "cases/c1/out"))
            (with-evidence-directories ((list (concatenate 'string root "cases/**/evidence/")))
              (true (tuatara.defaults::evidence-path-p (concatenate 'string root "cases/c1/out/b1/evidence/x")))
              (is = 946684800 (link-access-time inner))))))))
(defun directory-access-time (path)
  "The access time of the directory at PATH, in seconds."
  (sb-posix:stat-atime (sb-posix:stat path)))

(define-test (evidence-directories another-s-evidence-not-read)
  ;; evidence another owns, where reading cannot leave its access time alone (the system refuses O_NOATIME, as
  ;; for another's file), on a drive that keeps access times: the look for files of several names does not read
  ;; it, a file of several names elsewhere opens safely all the same, and a write refused says why
  (with-case-directory (root evidence work)
    (let ((one (tuatara.io:native (put-file (concatenate 'string work "one.txt") "one")))
          (sub (concatenate 'string evidence "sub")))
      (sb-posix:link one (concatenate 'string work "two.txt"))
      (dolist (directory (list evidence sub))
        (uiop:run-program (list "touch" "-a" "-d" "@946684800" directory)))
      (sb-int:encapsulate 'sb-posix:open 'another-s
                          (lambda (function path flags &rest more)
                            (if (logtest flags tuatara.io::+o-noatime+)
                                (error 'sb-posix:syscall-error :errno sb-posix:eperm :name "open")
                                (apply function path flags more))))
      (unwind-protect
           (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
             (true (second-name-p one))
             (true (search "is not read" (tuatara.defaults::place-refusal one)))
             (is = 946684800 (directory-access-time evidence))
             (is = 946684800 (directory-access-time sub)))
        (sb-int:unencapsulate 'sb-posix:open 'another-s)))))

(define-test (evidence-directories files-open-beside-a-cache-in-evidence)
  ;; a file outside the evidence opens whatever becomes of the cache directory: the standard one not made or there,
  ;; or one a setting names; what the cache holds from outside is told by its name still
  (with-case-directory (root evidence work)
    (let ((file (tuatara.io:native (put-file (concatenate 'string work "notes.txt") "words of my own"))))
      (flet ((opens (case cache)
               (is string= (concatenate 'string cache "remote/")
                   (concatenate 'string (tuatara.io:native (tuatara.io:cache-directory :name-only t)) "remote/") case)
               (true (tuatara.defaults::untrusted-cache-p (concatenate 'string cache "remote/x/a.txt")) "~a" case)
               (true (tuatara.frontend.fake:fake-frame-showing
                      (run-keys (format nil "C-x C-f C-a C-k ~a RET" (key-string file)) :width 120 :height 12)
                      "words of my own")
                     "~a" case)
               (kill-buffers-visiting root)))
        (with-evidence-directories ((list evidence))
          (let ((standard (concatenate 'string evidence "tuatara/")) (tuatara-user:*cache-directory* nil))
            (with-environment-variable ("XDG_CACHE_HOME" evidence)
              (opens "the standard one, not made" standard)
              (false (probe-file standard))
              (sb-posix:mkdir standard #o700)
              (opens "the standard one, there" standard)))
          (let ((tuatara-user:*cache-directory* evidence))
            (opens "one a setting names" evidence)))
        (is equal '("a.txt" "b.pdf" "sub" "tuatara") (sort (mapcar #'first (tuatara.io:directory-entries evidence))
                                                          #'string<))))))

(defun links-read-by (function links)
  "Those of LINKS, paths, whose access time calling FUNCTION moves."
  (dolist (link links) (put-link-access-time-back link))
  (funcall function)
  (loop for link in links unless (= 946684800 (link-access-time link)) collect link))

(define-test (evidence-directories links-listed-or-completed-not-read)
  ;; the names of a directory completed at a prompt, or listed with details, a preview and the lines gone over: no link
  ;; in evidence is read, not one by a link that leads in, nor while an entry cannot be read; elsewhere each is, shown
  ;; as leading where it does
  (with-invented-places (place '() "ev/a.txt" "ev/sub/b.txt" "work/c.txt" "work/sub/d.txt" ("in" "ev")
                                   ("ev/l.txt" "ev/a.txt") ("ev/way" "ev/sub") ("ev/none" "gone")
                                   ("work/l.txt" "work/c.txt") ("work/way" "work/sub") ("work/none" "gone"))
    (let ((kept (mapcar #'place '("ev/l.txt" "ev/way" "ev/none")))
          (read (mapcar #'place '("work/l.txt" "work/way" "work/none"))))
      (flet ((session (&rest keys)
               (lambda ()
                 (run-keys (loop for key in keys append (list key :wait)) :width 160 :height 30)
                 (kill-buffers-visiting (place ""))))
             (typed (name) (format nil "C-a C-k ~a" (key-string (place name)))))
        (put-link-access-time-back (first read))
        (sb-posix:readlink (first read))
        (if (= 946684800 (link-access-time (first read)))
            (skip "this file system does not move a link's access time when it is read" (true nil))
            (loop for (entries evidence) in (list (list (list (place "ev/")) t) (list '("~nobody/x/") t) (list '() nil))
                  do (setf tuatara-user:*evidence-directories* entries)
                     (loop for directory in '("ev/" "in/")
                           do (loop for (words . keys)
                                      in `(("completed" "C-x C-f" ,(typed directory) "w a" "TAB" "C-g")
                                           ("listing chosen" "C-x d" ,(typed directory) "C-g")
                                           ("listed" ,(format nil "C-x d ~a RET" (typed directory)) "P" "j" "j" "j" "j"
                                                     "j" "g r"))
                                    do (is equal (if evidence '() kept)
                                           (links-read-by (apply #'session keys) kept)
                                           "~s ~a ~a" entries directory words)))
                     (is equal (if evidence '() kept)
                         (links-read-by (lambda ()
                                          (dolist (name '("ev/way" "ev/l.txt" "ev/none"))
                                            (tuatara.defaults::rimu-found-entry (place "") name)))
                                        kept)
                         "~s found" entries)
                     ;; a file named by its whole path goes by the rule of opening one
                     (let ((marked (and entries t)))
                       (is equal (if marked '() kept)
                           (links-read-by (lambda ()
                                            (dolist (path kept)
                                              (tuatara.defaults::preview-file-buffer path #'tuatara.buffer:kill-buffer)))
                                          kept)
                           "~s previewed" entries)
                       (is equal (if marked '() kept)
                           (links-read-by (lambda ()
                                            (is equal (if marked '() (last kept))
                                                (tuatara.defaults::gone-recent-files (mapcar #'list kept)))
                                            (let ((gathering (tuatara.defaults::start-recent-file-stamps
                                                              (mapcar #'list kept)))
                                                  (stamps (make-hash-table :test 'equal)))
                                              (true (tuatara.runtime:wait-until
                                                     (lambda ()
                                                       (tuatara.defaults::take-recent-file-stamps gathering stamps)
                                                       (= 3 (hash-table-count stamps)))
                                                     10))))
                                          kept)
                           "~s files visited lately" entries))
                     (is equal (if (equal entries '("~nobody/x/")) '() read)
                         (links-read-by (session "C-x C-f" (typed "work/") "C-g") read) "~s" entries)))))))

(define-test (evidence-directories links-that-lead-to-links-in-evidence-not-followed)
  ;; a link of yours whose way goes by a link in evidence, at its end or before it, at once or by a second link of yours:
  ;; listing or completing beside it reads none there, and the list says so; one that leads to a file of evidence is
  ;; followed as ever
  (with-invented-places (place '() "ev/a.txt" "ev/sub/b.txt" ("ev/l.txt" "ev/a.txt") ("ev/way" "ev/sub") "work/c.txt"
                                   ("work/straight" "ev/a.txt") ("work/own" "work/c.txt") ("work/none" "gone"))
    (loop for (name target) in '(("chain" "../ev/l.txt") ("deep" "../ev/way/b.txt") ("end" "../ev/way/")
                                 ("back" "../ev/way/..") ("second" "chain") ("dot" "../ev/way/."))
          do (sb-posix:symlink target (place (concatenate 'string "work/" name))))
    (sb-posix:symlink (place "ev/l.txt") (place "work/whole"))
    (let ((kept (mapcar #'place '("ev/l.txt" "ev/way")))
          (held '("back" "chain" "deep" "dot" "end" "second" "whole")))
      (put-link-access-time-back (first kept))
      (sb-posix:readlink (first kept))
      (if (= 946684800 (link-access-time (first kept)))
          (skip "this file system does not move a link's access time when it is read" (true nil))
          (loop for entries in (list (list (place "ev/")) '())
                for marked = (and entries t)
                do (setf tuatara-user:*evidence-directories* entries)
                   (flet ((unread (entries)
                            (sort (loop for entry in entries
                                        when (tuatara.io:listed-unread entry)
                                          collect (tuatara.io:native-file-name (tuatara.io:listed-name entry)))
                                  #'string<))
                          (session (&rest keys)
                            (run-keys (loop for key in keys append (list key :wait)) :width 160 :height 30)
                            (kill-buffers-visiting (place ""))))
                     (is equal (if marked '() kept)
                         (links-read-by (lambda ()
                                          (is equal (and marked held)
                                              (unread (tuatara.io:list-directory (place "work/")))))
                                        kept)
                         "~s listed" entries)
                     (dolist (name (and marked (list* "straight" "own" "none" held)))
                       (let ((found '()))
                         (is equal '()
                             (links-read-by (lambda ()
                                              (push (tuatara.defaults::rimu-found-entry
                                                     (place "") (concatenate 'string "work/" name))
                                                    found))
                                            kept)
                             "~a found" name)
                         (is equal (and (member name held :test #'string=) (list name)) (unread found))))
                     (let ((typed (format nil "C-a C-k ~a" (key-string (place "work/")))))
                       (loop for keys in `(("C-x C-f" ,typed "TAB" "C-g") ("C-x d" ,typed "RET" "j" "j" "j" "g r"))
                             do (is equal (if marked '() kept) (links-read-by (lambda () (apply #'session keys)) kept)
                                    "~s ~a" entries (first keys)))))))
      (setf tuatara-user:*evidence-directories* (list (place "ev/")))
      (let ((entry (find "chain" (tuatara.io:list-directory (place "work/"))
                         :key #'tuatara.io:listed-name :test #'string=)))
        (is string= "chain -> (not read, being evidence)" (values (tuatara.defaults::rimu-name-part entry t)))
        (is string= (format nil "chain is a link that leads to a link in evidence, and to follow it changes its ~
                                 time of access: open what it leads to, by its own path")
            (tuatara.defaults::rimu-unopenable-reason entry))))))

(define-test (evidence-directories second-name-of-a-link-in-evidence-not-read-by-listing)
  ;; a link of yours that is a hard link of one in evidence: to read it here is to read it there, so a list, the names
  ;; offered and a list of files found leave it, and say what it is; one of two names of your own is read as ever
  (with-invented-places (place '() "ev/a.txt" "work/" ("ev/l.txt" "ev/a.txt") ("work/own" "ev/a.txt"))
    (sb-posix:link (place "ev/l.txt") (place "work/second"))
    (sb-posix:link (place "work/own") (place "work/own-too"))
    (let ((kept (list (place "ev/l.txt"))) (typed (format nil "C-a C-k ~a" (key-string (place "work/")))))
      (put-link-access-time-back (first kept))
      (sb-posix:readlink (first kept))
      (if (= 946684800 (link-access-time (first kept)))
          (skip "this file system does not move a link's access time when it is read" (true nil))
          (loop for entries in (list (list (place "ev/")) '())
                do (setf tuatara-user:*evidence-directories* entries)
                   (flet ((listed (name)
                            (find name (tuatara.io:list-directory (place "work/"))
                                  :key #'tuatara.io:listed-name :test #'string=))
                          (found () (tuatara.defaults::rimu-found-entry (place "") "work/second")))
                     (loop for (words . function)
                             in (list (cons "listed" (lambda () (listed "second")))
                                      (cons "found" #'found)
                                      (cons "offered" (lambda ()
                                                        (run-keys (list "C-x C-f" :wait typed :wait "TAB" :wait "C-g"))))
                                      (cons "C-x d" (lambda ()
                                                      (run-keys (list "C-x d" :wait typed :wait "RET" :wait "j" "j" "j"
                                                                      :wait))
                                                      (kill-buffers-visiting (place "")))))
                           do (is equal (if entries '() kept) (links-read-by function kept) "~a ~s" words entries))
                     (dolist (entry (list (listed "second") (found)))
                       (is equal (and entries
                                      (format nil "another name of a link in the evidence directory ~a, and to follow it ~
                                                   changes its time of access"
                                              (tuatara.defaults::abbreviated-path (place "ev/"))))
                           (tuatara.io:listed-unread entry)))
                     (dolist (name '("own" "own-too"))
                       (is string= (place "ev/a.txt") (tuatara.io:listed-target (listed name))))))))))

(define-test (evidence-directories links-followed-as-the-way-along-them-says)
  ;; links of yours to made-up places, some by links in evidence: a list leaves out just those LINK-IN-EVIDENCE finds
  ;; one on the way of, asked link by link; every other is told as without the setting
  (with-invented-places (place '() "ev/f" "ev/sub/f" ("ev/l" "ev/f") ("ev/way" "ev/sub") "work/f" "work/sub/f"
                                   ("work/in" "ev") ("work/round" "work/round") ("work/sub/up" "work"))
    (let ((random (sb-ext:seed-random-state 20261227))
          (names #("ev" "work" "sub" "way" "l" "f" "in" "up" "round" ".." "." "" "no")))
      (dotimes (i 300)
        (sb-posix:symlink (format nil "~a~a/~{~a~^/~}" (if (zerop (random 3 random)) (place "") "../")
                                  (aref #("ev" "ev" "work/in" "work") (random 4 random))
                                  (loop repeat (1+ (random 5 random))
                                        collect (aref names (random (length names) random))))
                          (place (format nil "work/~d" i))))
      (flet ((listed (entries)
               (setf tuatara-user:*evidence-directories* entries)
               (tuatara.io:list-directory (place "work/")))
             (facts (entry)
               (list (tuatara.io:listed-name entry) (tuatara.io:listed-target entry)
                     (let ((stamp (tuatara.io:listed-target-stamp entry)))
                       (and stamp (list (tuatara.io:stamp-kind stamp) (tuatara.io:stamp-ino stamp))))
                     (tuatara.io:listed-target-failure entry))))
        (let ((plain (listed '())) (wrong '()) (held 0) (followed 0))
          (loop for entry in (listed (list (place "ev/")))
                for before in plain
                for path = (place (concatenate 'string "work/" (tuatara.io:listed-name entry)))
                do (cond ((tuatara.defaults::link-in-evidence path)
                          (incf held)
                          (unless (tuatara.io:listed-unread entry) (push path wrong)))
                         (t (when (tuatara.io:listed-target-stamp entry) (incf followed))
                            (unless (and (null (tuatara.io:listed-unread entry)) (equal (facts before) (facts entry)))
                              (push path wrong)))))
          (is equal '() wrong)
          (is < held 20)
          (is < followed 20))))))

(define-test (evidence-directories links-not-read-said-plainly)
  ;; a list of evidence says that a link there was not read, and RET that it is not opened and why; never that it leads
  ;; nowhere. Elsewhere a link shows where it leads
  (with-invented-places (place '() "ev/a.txt" ("ev/l.txt" "ev/a.txt") "work/a.txt" ("work/l.txt" "work/a.txt"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (flet ((listed (name)
             (find "l.txt" (tuatara.io:list-directory (place name)) :key #'tuatara.io:listed-name :test #'string=)))
      (let ((entry (listed "ev/")))
        (is equal '(nil nil nil)
            (list (tuatara.io:listed-target entry) (tuatara.io:listed-target-stamp entry)
                  (tuatara.io:listed-target-failure entry)))
        (is string= "l.txt -> (not read, being evidence)" (values (tuatara.defaults::rimu-name-part entry t)))
        (is string= "l.txt" (values (tuatara.defaults::rimu-name-part entry nil)))
        (is eq :rimu-symlink (tuatara.defaults::rimu-name-face entry '()))
        (is string= (format nil "l.txt is a link in evidence, and to follow it changes its time of access: ~
                                 open what it leads to, by its own path")
            (tuatara.defaults::rimu-unopenable-reason entry))
        (is string= (tuatara.io:listed-unread entry)
            (tuatara.io:listed-unread (tuatara.defaults::rimu-found-entry (place "") "ev/l.txt"))))
      (let ((entry (listed "work/")))
        (false (tuatara.io:listed-unread entry))
        (is string= (format nil "l.txt -> ~a" (place "work/a.txt"))
            (values (tuatara.defaults::rimu-name-part entry t)))
        (false (tuatara.defaults::rimu-unopenable-reason entry))))))

(define-test (evidence-directories links-asked-of-once-a-listing)
  ;; what is evidence is asked once for a directory, and not at all for one with no link
  (with-invented-places (place '() "ev/a" "plain/a" ("ev/l" "ev/a") ("ev/m" "ev/a") ("ev/n" "ev/a"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (let ((asked 0))
      (sb-int:encapsulate 'tuatara.io:links-unread-reason 'counted
                          (lambda (function directory) (incf asked) (funcall function directory)))
      (unwind-protect
           (progn (tuatara.io:list-directory (place "ev/"))
                  (is = 1 asked)
                  (tuatara.io:list-directory (place "plain/"))
                  (tuatara.io:list-directory (place "ev/") :links nil)
                  (is = 1 asked))
        (sb-int:unencapsulate 'tuatara.io:links-unread-reason 'counted)))))

(define-test (evidence-directories links-of-a-walk-asked-by-one-look)
  ;; a walk of many directories with links looks at the evidence directories once, not for each; the files of a
  ;; directory and its size are found without asking at all, as links are left out there
  (with-invented-places (place '() "ev/a" "plain/a")
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (dotimes (i 20)
      (let ((directory (place (format nil "plain/~d/" i))))
        (sb-posix:mkdir directory #o700)
        (sb-posix:symlink "/nowhere" (concatenate 'string directory "l"))))
    (let ((looks 0) (asked 0) (entries 0))
      (sb-int:encapsulate 'tuatara.defaults::take-places-look 'counted
                          (lambda (function kept) (incf looks) (funcall function kept)))
      (sb-int:encapsulate 'tuatara.io:links-unread-reason 'counted
                          (lambda (function directory) (incf asked) (funcall function directory)))
      (unwind-protect
           (progn
             (tuatara.io:walk-directory (place "plain/") (lambda (directory relative entry)
                                                           (declare (ignore directory relative))
                                                           (when entry (incf entries))
                                                           t))
             (is = 41 entries)
             (is = 20 asked)
             (is <= 2 looks) ; a second one once the first is old, on a slow machine
             (setf asked 0)
             (is = 1 (length (tuatara.defaults::files-under (place "plain/"))))
             (is = 8 (tuatara.io:tree-size (place "plain/")))
             (is = 0 asked))
        (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'counted)
        (sb-int:unencapsulate 'tuatara.io:links-unread-reason 'counted)))))
