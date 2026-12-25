;;;; test/evidence.lisp --- Evidence directories: opened safely, and nothing written in them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test evidence
  :description "Evidence directories: the entries of *evidence-directories* matched by globs, names and patterns, links and mounts followed; every write there refused in one wording; files there opened safely and marked in the mode line; copies out checked and logged; nothing looked at while the setting is empty.")

(defmacro with-evidence-directories ((value) &body body)
  "Run BODY with *EVIDENCE-DIRECTORIES* set to VALUE for every thread, set back after."
  (let ((old (gensym)))
    `(let ((,old tuatara-user:*evidence-directories*))
       (unwind-protect (progn (setf tuatara-user:*evidence-directories* ,value) ,@body)
         (setf tuatara-user:*evidence-directories* ,old)))))

(define-test (evidence visit-that-fails-leaves-no-buffer)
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

(defun wait-for-evidence-links ()
  "Wait, ten seconds at most, until the links the entries of *EVIDENCE-DIRECTORIES*
match have been looked for in the background."
  (loop repeat 1000
        until (let ((rules (tuatara.defaults::evidence-rules)))
                (or (null rules) (tuatara.defaults::evidence-rules-linked rules)))
        do (sleep 1/100)))

(defun wait-for-evidence-generation (after)
  "Wait, ten seconds at most, until *EVIDENCE-DIRECTORIES* has been read anew since
generation AFTER."
  (loop repeat 1000
        until (> (or (tuatara.defaults::evidence-generation) 0) after)
        do (sleep 1/100)))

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

(defun evidence-directory-of (path)
  "The evidence directory PATH is in, or NIL (EVIDENCE-PATH-P)."
  (values (tuatara.defaults::evidence-path-p path)))

(define-test (evidence matched-by-globs-names-and-patterns)
  (with-case-directory (root evidence work)
    (let ((file (concatenate 'string evidence "a.txt"))
          (deeper (concatenate 'string evidence "sub/c.txt")))
      ;; empty: nothing is evidence, and nothing is looked at
      (with-evidence-directories ('())
        (false (evidence-directory-of file))
        (false (tuatara.io:writing-refused-anywhere-p)))
      (dolist (setting (list (list (concatenate 'string root "cases/*/evidence/"))
                             (list (concatenate 'string root "**/evidence"))
                             (list (list :name "evidence" :within (concatenate 'string root "cases/")))
                             (list (list :name "evidence"))
                             (list (list :regex
                                         "^[0-9]{4}-[0-9]{4}$"
                                         :within (concatenate 'string root "cases/")
                                         :then "evidence"))
                             ;; names compared without regard to case
                             (list (concatenate 'string root "CASES/*/Evidence/"))
                             (list (list :name "EVIDENCE"))))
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
          (is equal entry (nth-value 1 (tuatara.defaults::evidence-path-p file)))))
      ;; a pattern that matches only part of a name, or a directory outside :within, is no evidence
      (with-evidence-directories (`((:regex "^[0-9]{4}$" :within ,(concatenate 'string root "cases/") :then "evidence")
                                (:name "evidence" :within "/nowhere/")))
        (false (evidence-directory-of file))))))

(define-test (evidence shown-text-mode-plain-when-safe)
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

(define-test (evidence tick-sees-a-change-in-place)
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

(define-test (evidence tick-sees-new-rules)
  ;; rules read again with the setting as it was (a drive mounted, a link learnt): a buffer of a file that is
  ;; evidence now is made read-only as for a new setting
  (with-case-directory (root evidence work)
    (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "a.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path (concatenate 'string evidence "a.txt")))
      (unwind-protect
           (with-evidence-directories ((list (concatenate 'string work "elsewhere/")))
             (tuatara.defaults::evidence-tick nil)
             (false (tuatara.defaults::buffer-read-only-p buffer))
             (sb-int:encapsulate 'tuatara.defaults::evidence-path-p 'now-evidence
                                 (lambda (function path &rest keys)
                                   (declare (ignore function path keys))
                                   evidence))
             (unwind-protect
                  (progn (tuatara.defaults::next-evidence-generation)
                         (tuatara.defaults::evidence-tick nil))
               (sb-int:unencapsulate 'tuatara.defaults::evidence-path-p 'now-evidence))
             (true (tuatara.defaults::buffer-read-only-p buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence answer-kept-under-the-generation-it-began-in)
  ;; rules coming in while a buffer's answer is worked out have it worked out again, not kept as of the new ones
  (with-case-directory (root evidence work)
    (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "a.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path (concatenate 'string evidence "a.txt")))
      (unwind-protect
           (with-evidence-directories ((list evidence))
             (wait-for-evidence-links)
             (sb-int:encapsulate 'tuatara.defaults::evidence-path-p 'rules-came-in
                                 (lambda (function path &rest keys)
                                   (declare (ignore function path keys))
                                   (tuatara.defaults::next-evidence-generation)
                                   nil))
             (unwind-protect (false (tuatara.defaults::buffer-evidence buffer))
               (sb-int:unencapsulate 'tuatara.defaults::evidence-path-p 'rules-came-in))
             (is string= evidence (tuatara.defaults::buffer-evidence buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (evidence preview-mode-plain-when-safe)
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

(define-test (evidence entries-read-or-said)
  ;; an entry that cannot be read is said, and fails closed: while it stands every file is evidence, opened
  ;; safely and never written, the entries read still naming their own directories
  (with-case-directory (root evidence work)
    (with-evidence-directories (`("relative/evidence/" (:regex "([" :within "/") (:name "a/b") (:then "x") 42
                             ,(concatenate 'string root "cases/*/evidence/")))
      (let ((problems (tuatara.defaults::evidence-problems-words)))
        (is = 5 (length problems))
        (true (every (lambda (words) (search "counts as evidence until it is mended" words)) problems))
        (true (find-if (lambda (words) (search ":regex \"([\" cannot be used" words)) problems)))
      (is string= evidence (evidence-directory-of (concatenate 'string evidence "a.txt")))
      (let ((elsewhere (concatenate 'string work "notes.txt")))
        (is string= "/" (evidence-directory-of elsewhere))
        (true (search "cannot be read" (tuatara.defaults::evidence-writing-refusal elsewhere)))
        (is eq :evidence (nth-value 1 (tuatara.defaults::evidence-reason elsewhere)))
        (true (tuatara.defaults::directory-holds-evidence-p work))
        ;; but Tuatara's own configuration, where the entry is mended
        (let ((init (tuatara.defaults::config-path "init.lisp")))
          (false (evidence-directory-of init))
          (false (tuatara.defaults::evidence-writing-refusal init))
          (false (tuatara.defaults::directory-holds-evidence-p (tuatara.defaults::config-path "")))))
      (true (find-if (lambda (line) (search "cannot be read, every file evidence" line))
                     (tuatara.defaults::evidence-self-check-lines))))
    ;; a setting that is no list of entries fails closed too
    (with-evidence-directories ("~/cases/")
      (is string= "/" (evidence-directory-of (concatenate 'string work "notes.txt"))))
    ;; self-check: none (off), or each entry with what it matches
    (with-evidence-directories ('())
      (is equal '("Evidence directories: none (off)") (tuatara.defaults::evidence-self-check-lines)))
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")
                              ,(concatenate 'string root "nothing/*/here/")))
      (let ((lines (tuatara.defaults::evidence-self-check-lines)))
        (true (search "2 entries" (first lines)))
        (true (search "1 directory, " (second lines)))
        (true (search "matches nothing" (third lines)))))))

(define-test (evidence links-and-mounts-followed)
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

(define-test (evidence directory-renamed-by-the-setting)
  ;; whether a directory holds evidence, and so is not renamed whole, is told from the setting: a
  ;; tree outside every evidence directory is renamed with none of its directories opened
  (with-case-directory (root evidence work)
    (let ((from (concatenate 'string work "tree/"))
          (opened 0))
      (dotimes (i 200)
        (ensure-directories-exist (format nil "~asub~d/" from i)))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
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

(define-test (evidence every-write-refused)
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

(define-test (evidence opened-safely-and-marked)
  (with-case-directory (root evidence work)
    (with-fresh-recent-files
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (let ((a (concatenate 'string evidence "a.txt")))
          ;; C-x C-f opens it safely by itself, and says why
          (multiple-value-bind (f editor)
              (run-keys (format nil "C-x C-f C-a C-k ~a RET" (key-string a)) :width 700 :height 12)
            (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
              (true (tuatara.io:safe-visit-p b))
              (true (tuatara.buffer:buffer-local b :read-only))
              (true (tuatara.frontend.fake:fake-frame-showing f "a.txt opened safely: it is in the evidence directory"))
              (true (tuatara.frontend.fake:fake-frame-showing f "it stays so, being evidence"))
              ;; Evidence in its own face, before the name
              (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f " Evidence ")
                (let* ((row (position-if (lambda (r) (search " Evidence " r)) screen))
                       (at (search " Evidence " (aref screen row))))
                  (true (find-if (lambda (span)
                                   (and (= (first span) at)
                                        (member :mode-line-evidence (alexandria:ensure-list (third span)))))
                                 (aref spans row)))
                  (true (< at (search "a.txt" (aref screen row))))))))
          (kill-buffers-visiting root)
          ;; it stays opened safely
          (true (tuatara.frontend.fake:fake-frame-showing
                 (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET" (key-string a))
                           :width 700
                           :height 12)
                 "a.txt stays opened safely: it is in the evidence directory"))
          (kill-buffers-visiting root)
          ;; M-x describe-evidence says yes, and by which entry; no for a file beside it
          (let ((f (run-keys (format nil
                                     "C-x C-f C-a C-k ~a RET M-x d e s c r i b e - e v i d e n c e RET"
                                     (key-string a)) :width 700 :height 12)))
            (true (tuatara.frontend.fake:fake-frame-showing f "Yes: "))
            (true (tuatara.frontend.fake:fake-frame-showing f "cases/*/evidence/\")")))
          (kill-buffers-visiting root)
          (true (tuatara.frontend.fake:fake-frame-showing
                 (run-keys "M-x d e s c r i b e - e v i d e n c e RET"
                           :file (namestring (put-file (concatenate 'string work "w.txt") "w"))
                                                                         :width 700 :height 12)
                 "is in no evidence directory"))
          (kill-buffers-visiting root)
          ;; C-x C-w of a file elsewhere into the evidence directory is refused, said in the one wording
          (let ((f (run-keys (format nil "C-x C-w C-a C-k ~a RET" (key-string (concatenate 'string evidence "w.txt")))
                             :file (concatenate 'string work "w.txt") :width 700 :height 12)))
            (true (tuatara.frontend.fake:fake-frame-showing f "is an evidence directory (*evidence-directories*: "))
            (false (probe-file (concatenate 'string evidence "w.txt")))))))))

(define-test (evidence setting-changed-after-opening)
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
          (true (tuatara.frontend.fake:fake-frame-showing f " Evidence "))))
      (is string= "kept as found" (file-text a)))))

(define-test (evidence copy-out-refused-for-names-meeting-in-one-place)
  ;; two files of one name, from different directories, are refused before any is copied
  (with-case-directory (root evidence work)
    (put-file (concatenate 'string evidence "sub/a.txt") "another a")
    (let ((pairs (loop for from in (list (concatenate 'string evidence "a.txt")
                                         (concatenate 'string evidence "sub/a.txt")
                                         (concatenate 'string evidence "b.pdf"))
                       collect (cons from (concatenate 'string work (tuatara.io:native-file-name from))))))
      (true (search "a.txt would be copied to the same place more than once"
                    (tuatara.defaults::copy-from-evidence-refusal pairs work)))
      (false (tuatara.defaults::copy-from-evidence-refusal (list (first pairs) (third pairs)) work))
      (put-file (concatenate 'string work "b.pdf") "there")
      (true (search "b.pdf is in" (tuatara.defaults::copy-from-evidence-refusal (list (third pairs)) work))))))

(define-test (evidence copied-out-checked-and-logged)
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let* ((a (concatenate 'string evidence "a.txt"))
             (b (concatenate 'string evidence "b.pdf"))
             (logged nil))
        (tuatara.defaults::copy-from-evidence-work (list (cons a (concatenate 'string work "a.txt"))
                                                         (cons b (concatenate 'string work "b.pdf")))
                                                   work (list nil) (lambda (log) (setf logged log)))
        (is string= "kept as found" (file-text (concatenate 'string work "a.txt")))
        (true logged)
        (is string= work (tuatara.io:parent-path logged))
        (true (search "copied-from-evidence-" (tuatara.io:native-file-name logged)))
        ;; the log says what, where from, the sums and when; read-only
        (let ((text (file-text logged))
              (sum (tuatara.defaults::file-sha256 a)))
          (true (search (format nil "From: ~a" a) text))
          (true (search (format nil "SHA-256 of the original: ~a" sum) text))
          (true (search (format nil "SHA-256 of the copy:     ~a" sum) text))
          (true (search "Size: 13 octets" text))
          (true (search "When: " text))
          (true (search "Evidence directory: " text))
          (is = #o400 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp logged)))))
        ;; a copy whose sum differs is an error naming it
        (fail (tuatara.defaults::copy-file-checked a (concatenate 'string work "again.txt") :sum "0000") 'error)
        (false (probe-file (concatenate 'string work "again.txt")) "an untrue copy is taken away")
        ;; never into an evidence directory
        (true (tuatara.defaults::evidence-refusal "copy into" evidence))
        (true (refused (tuatara.defaults::copy-file-checked a (concatenate 'string evidence "sub/a.txt"))))
        ;; by the command: a directory asked for in the minibuffer
        (let ((f (run-keys (list (format nil "C-x C-f C-a C-k ~a RET M-x c o p y - f r o m - e v i d e n c e RET C-a C-k ~a RET"
                                         (key-string b) (key-string (namestring (ensure-directories-exist (concatenate 'string work "out/")))))
                                 :wait)
                           :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "each copy's SHA-256 checked against its original"))
          (is string= "%PDF-1.4 not really" (file-text (concatenate 'string work "out/b.pdf"))))
        (kill-buffers-visiting root)
        ;; into evidence by the command: refused, said
        (let ((f (run-keys (format nil
                                   "C-x C-f C-a C-k ~a RET M-x c o p y - f r o m - e v i d e n c e RET C-a C-k ~a RET"
                                   (key-string b) (key-string (concatenate 'string evidence "sub/")))
                           :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "is an evidence directory (*evidence-directories*: "))
          (false (probe-file (concatenate 'string evidence "sub/b.pdf"))))))))

(define-test (evidence rimu-and-export-refused)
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

(define-test (evidence empty-setting-costs-nothing)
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

(define-test (evidence git-writes-refused-where-a-repository-holds-evidence)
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

(define-test (evidence never-offered-to-write-in)
  ;; a question whose answer is written to never starts in an evidence directory nor offers one first; reading ones still may
  (with-case-directory (root evidence work)
    (with-fresh-recent-files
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

(define-test (evidence archive-links-to-evidence-not-made)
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

(define-test (evidence many-archive-links-judged-in-step-with-their-number)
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

(define-test (evidence archive-links-of-two-unpacks-not-combined)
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

(define-test (evidence archive-link-through-a-renamed-directory-not-made)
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

(define-test (evidence never-offered-to-write-in-through-a-link)
  ;; a link to an evidence directory, chosen last or offered beside, is no place a question to write starts in,
  ;; nor one it offers first
  (with-case-directory (root evidence work)
    (with-fresh-recent-files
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

(define-test (evidence named-through-a-link)
  ;; an evidence directory that is a link to a drive's directory protects that directory, however the setting names it
  (with-case-directory (root evidence work)
    (let* ((stick (namestring (ensure-directories-exist (merge-pathnames "media/STICK/" root))))
           (link (concatenate 'string root "cases/2026-0002/evidence")))
      (ensure-directories-exist (concatenate 'string root "cases/2026-0002/"))
      (put-file (concatenate 'string stick "found.txt") "on the stick")
      (sb-posix:symlink (string-right-trim "/" stick) link)
      (dolist (setting (list (list link)
                             (list (concatenate 'string root "cases/*/evidence/"))
                             (list (list :name "evidence" :within (concatenate 'string root "cases/")))
                             (list (list :regex
                                         "^[0-9]{4}-[0-9]{4}$"
                                         :within (concatenate 'string root "cases/")
                                         :then "evidence"))))
        (with-evidence-directories (setting)
          (wait-for-evidence-links)
          (true (refused (tuatara.io:write-new-file (concatenate 'string stick "new.txt") "x")) "~s" setting)
          (true (refused (tuatara.io:write-new-file (concatenate 'string link "/new.txt") "x")) "~s" setting)
          (true (evidence-directory-of (concatenate 'string stick "found.txt")) "~s" setting)
          (false (probe-file (concatenate 'string stick "new.txt")) "~s" setting)))
      (sb-posix:unlink link))))

(define-test (evidence whole-names-composed-alike)
  ;; a pattern matches a directory's whole name, its alternatives in any order; names compared in one Unicode form
  (with-case-directory (root evidence work)
    (let ((file (concatenate 'string evidence "a.txt")))
      (with-evidence-directories (`((:regex
                                 "2026|2026-0001"
                                 :within ,(concatenate 'string root "cases/")
                                 :then "evidence")))
        (is string= evidence (evidence-directory-of file)))
      (with-evidence-directories (`((:regex "2026" :within ,(concatenate 'string root "cases/") :then "evidence")))
        (false (evidence-directory-of file)))
      (let ((composed (namestring (ensure-directories-exist (merge-pathnames (format nil
                                                                                     "~cvidence/"
                                                                                     (code-char #xe9)) root)))))
        (with-evidence-directories (`((:name ,(format nil "e~cvidence" (code-char #x301)) :within ,root)))
          (true (evidence-directory-of (concatenate 'string composed "x.txt"))))))))

(define-test (evidence refused-by-the-directory-held-open)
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

(define-test (evidence other-names-never-written-in-place)
  ;; a file with another name in evidence, made before, is saved as a file of its own, never through the shared file
  (with-case-directory (root evidence work)
    (let ((a (concatenate 'string evidence "a.txt"))
          (other (concatenate 'string work "a-hard.txt"))
          (third (concatenate 'string work "a-third.txt")))
      (sb-posix:link a other)
      (sb-posix:link a third)
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (tuatara.io:write-text-file (tuatara.text:string->rope "changed through another name") other)
        (is string= "kept as found" (file-text a))
        (is string= "changed through another name" (file-text other))
        (is = 2 (tuatara.io:stamp-nlink (tuatara.io:path-stamp a)))
        (true (refused-any (tuatara.io:touch-path third)))
        (is string= "kept as found" (file-text third))))))

(define-test (evidence mounts-changed-looked-at-again)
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
             (wait-for-evidence-links)
             (false (evidence-directory-of file))
             (let ((before (tuatara.defaults::evidence-generation)))
               (put-file info
                         (format nil
                                 "1 0 0:900 / / rw - x x rw~%2 1 0:901 / ~a rw - x x rw~%3 1 0:901 / ~a rw - x x rw~%"
                                 (string-right-trim "/" (concatenate 'string root "cases"))
                                 (string-right-trim "/" other)))
               (tuatara.defaults::note-mounts-changed)
               (wait-for-evidence-generation before)
               (wait-for-evidence-links))
             (is string= evidence (evidence-directory-of file)))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence mounts-not-read-again-at-rest)
  ;; with nothing said of the drives changing, the keeper reads nothing: the rules stay those in force
  (with-case-directory (root evidence work)
    (let ((info (concatenate 'string root "mountinfo"))
          (old-info tuatara.defaults::*mounts-info-file*))
      (put-file info (format nil "1 0 0:900 / / rw - x x rw~%"))
      (setf tuatara.defaults::*mounts-info-file* info)
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (wait-for-evidence-links)
             (let ((before (tuatara.defaults::evidence-generation)))
               (put-file info (format nil "1 0 0:900 / / rw - x x rw~%2 1 0:901 / /mnt rw - x x rw~%"))
               (sleep 2.5)
               (is = before (tuatara.defaults::evidence-generation))))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence generation-counted-from-many-threads)
  ;; generations begun by several threads at once are each counted
  (let* ((before (car tuatara.defaults::*evidence-generation*))
         (threads (loop repeat 4
                        collect (sb-thread:make-thread
                                 (lambda () (loop repeat 100000 do (tuatara.defaults::next-evidence-generation)))))))
    (mapc #'sb-thread:join-thread threads)
    (is = (+ before 400000) (car tuatara.defaults::*evidence-generation*))))

(define-test (evidence failed-holding-look-counts-as-holding)
  ;; a look through a directory that fails leaves words saying so, never "being looked through" for good
  (with-case-directory (root evidence work)
    (with-evidence-directories ('((:name "evidence")))
      (wait-for-evidence-links)
      (sb-int:encapsulate 'tuatara.defaults::search-holding 'failing
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (error "the directory went away")))
      (unwind-protect
           (let ((words (tuatara.defaults::search-holding-or-why (tuatara.defaults::evidence-rules)
                                                                 (list (cons work nil)))))
             (true (search "could not all be looked through" words)))
        (sb-int:unencapsulate 'tuatara.defaults::search-holding 'failing)))))

(define-test (evidence unfinished-holding-look-made-again)
  ;; a directory not all looked through counts as holding evidence only until it can be: asked anew, once
  ;; what was too much is gone; asked by what only reads, some seconds later; one holding a match stays told
  (with-case-directory (root evidence work)
    (with-evidence-directories ('((:name "evidence")))
      (wait-for-evidence-links)
      (let ((tree (concatenate 'string root "tree/"))
            (most tuatara.defaults::*evidence-holding-search-directories*)
            (kept tuatara.defaults::*evidence-holding-kept*))
        (flet ((holds (&key anew) (values (tuatara.defaults::directory-holds-evidence-p tree :anew anew))))
          (unwind-protect
               (progn
                 (dolist (name '("a/" "b/" "c/")) (ensure-directories-exist (concatenate 'string tree name)))
                 (setf tuatara.defaults::*evidence-holding-search-directories* 2)
                 (true (search "more than 2 directories" (holds)))
                 (true (search "more than 2 directories" (holds :anew t)) "still too many: still refused")
                 (dolist (name '("a" "b" "c")) (sb-posix:rmdir (concatenate 'string tree name)))
                 (true (search "more than 2 directories" (holds)) "kept some seconds for what only reads")
                 (false (holds :anew t) "asked anew: looked through again")
                 (dolist (name '("a/" "b/" "c/")) (ensure-directories-exist (concatenate 'string tree name)))
                 (true (search "more than 2 directories" (holds)))
                 (setf tuatara.defaults::*evidence-holding-search-directories* most
                       tuatara.defaults::*evidence-holding-kept* 0)
                 (false (holds) "looked through again once those seconds are over")
                 (ensure-directories-exist (concatenate 'string tree "b/evidence/"))
                 (true (search "is an evidence directory" (holds :anew t))))
            (setf tuatara.defaults::*evidence-holding-search-directories* most
                  tuatara.defaults::*evidence-holding-kept* kept)))))))

(define-test (evidence unknown-answer-counts-as-evidence)
  ;; a file whose place cannot be told is shown and kept as evidence, not as a plain file
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let ((b (tuatara.buffer:make-buffer "unknown-evidence")))
        (unwind-protect
             (progn
               (setf (tuatara.buffer:buffer-file b) (concatenate 'string work "w.txt"))
               (sb-int:encapsulate 'tuatara.defaults::evidence-path-p 'failing
                                   (lambda (function &rest arguments)
                                     (declare (ignore function arguments))
                                     (error "no answer")))
               (unwind-protect (is eq :unknown (tuatara.defaults::buffer-evidence b))
                 (sb-int:unencapsulate 'tuatara.defaults::evidence-path-p 'failing)))
          (tuatara.buffer:kill-buffer b))))))

(define-test (evidence inode-look-held-to-its-limit)
  ;; the look for files of several names goes through so many directories at most, then counts as not whole
  (with-case-directory (root evidence work)
    (dotimes (i 30) (ensure-directories-exist (format nil "~asub~d/" evidence i)))
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let ((tuatara.defaults::*evidence-self-check-directories* 10))
        (false (car (tuatara.defaults::look-for-evidence-inodes (tuatara.defaults::evidence-rules))))))))

(define-test (evidence git-writes-nowhere-in-evidence)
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

(define-test (evidence projects-holding-evidence-untrusted)
  ;; a project holding an evidence directory runs no program of its own, trusted or not
  (with-case-directory (root evidence work)
    (let ((tuatara-user:*untrusted-directories* '()))
      (with-evidence-directories ('())
        (true (tuatara.defaults::project-trusted-p root)))
      (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
        (false (tuatara.defaults::project-trusted-p root))
        (true (tuatara.defaults::project-trusted-p work))))))

(define-test (evidence holding-told-without-reading-every-directory)
  ;; whether a project holds evidence is told from the setting: a big tree beside the cases is not read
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
        (wait-for-evidence-links)
        (let (answer)
          (true (< (seconds (lambda () (setf answer (tuatara.defaults::directory-holds-evidence-p root)))) 1/2))
          (true (search "is an evidence directory" answer)))
        (false (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "src/")))
        (let ((tuatara-user:*untrusted-directories* '()))
          (true (< (seconds (lambda () (tuatara.defaults::project-trusted-p (concatenate 'string root "src/")))) 1/2)))
        (true (< (seconds (lambda () (tuatara.git:run-git root '("status" "--porcelain")))) 5)))
      (with-evidence-directories ('("/nowhere/*/evidence/"))
        (wait-for-evidence-links)
        (true (< (seconds (lambda () (tuatara.defaults::directory-holds-evidence-p root))) 1/10))
        (false (tuatara.defaults::directory-holds-evidence-p root)))
      ;; where only reading can tell, a tree too large counts as holding, said so
      (let ((tuatara.defaults::*evidence-holding-search-directories* 100))
        (with-evidence-directories ('((:name "evidence")))
          (wait-for-evidence-links)
          (true (search "more than 100 directories"
                        (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "src/")))))))))

(define-test (evidence git-words-never-name-evidence)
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

(define-test (evidence directories-written-not-read)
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

(define-test (evidence saved-apart-said-plainly)
  ;; a file with other names in a directory that may not be written in is refused, saying why
  (with-case-directory (root evidence work)
    (let* ((shut (namestring (ensure-directories-exist (concatenate 'string work "shut/"))))
           (other (concatenate 'string shut "a.txt")))
      (sb-posix:link (concatenate 'string evidence "a.txt") other)
      (sb-posix:chmod shut #o500)
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (handler-case (progn (tuatara.io:write-text-file (tuatara.text:string->rope "x") other) (false t))
               (tuatara.io:file-system-error (e) (true (search "may not be written in" (princ-to-string e)))))
             (is string= "kept as found" (file-text other)))
        (sb-posix:chmod shut #o700)))))

(define-test (evidence links-learnt-as-written-through)
  ;; an entry that may match anywhere learns the directory a link leads to once the link is written through
  (with-case-directory (root evidence work)
    (let* ((stick (namestring (ensure-directories-exist (merge-pathnames "media/STICK2/" root))))
           (link (concatenate 'string work "evidence")))
      (sb-posix:symlink (string-right-trim "/" stick) link)
      (with-evidence-directories ('((:name "evidence")))
        (wait-for-evidence-links)
        (true (refused (tuatara.io:write-new-file (concatenate 'string link "/n.txt") "x")))
        (true (refused (tuatara.io:write-new-file (concatenate 'string stick "n.txt") "x")))
        (true (find-if (lambda (line) (search "counts as holding an evidence directory" line))
                       (tuatara.defaults::evidence-self-check-lines))))
      (sb-posix:unlink link))))

(define-test (evidence holding-seen-through-a-second-mount)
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
             (wait-for-evidence-links)
             (true (tuatara.io:writing-refusal (concatenate 'string repo "evidence/a.txt")))
             (true (tuatara.defaults::directory-holds-evidence-p repo))
             (true (refused-any (tuatara.git:run-git repo '("checkout" "--" "."))))
             (is string= "changed by another program" (file-text (concatenate 'string repo "evidence/a.txt"))))
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence answers-dropped-stay-dropped)
  ;; an answer worked out before the kept ones were dropped is not kept after
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (let* ((rules (tuatara.defaults::evidence-rules))
             (table (tuatara.defaults::evidence-rules-holding rules))
             (since (tuatara.defaults::evidence-rules-forgotten rules)))
        (tuatara.defaults::forget-kept-answers rules)
        (tuatara.defaults::keep-answer rules table "/stale" nil since)
        (is eq :absent (gethash "/stale" table :absent))
        (tuatara.defaults::keep-answer rules table "/fresh" nil (tuatara.defaults::evidence-rules-forgotten rules))
        (is eq nil (gethash "/fresh" table :absent))))))

(define-test (evidence keeper-ends-when-off)
  ;; with the setting emptied nothing keeps running; a keeper that ended is started again; none while saving
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (tuatara.defaults::evidence-rules)
      (let ((keeper tuatara.defaults::*evidence-keeper*))
        (true (and keeper (sb-thread:thread-alive-p keeper)))
        (sb-thread:terminate-thread keeper)
        (sb-thread:join-thread keeper :default nil :timeout 5)
        (tuatara.defaults::evidence-rules)
        (true (sb-thread:thread-alive-p tuatara.defaults::*evidence-keeper*))))
    (let ((keeper tuatara.defaults::*evidence-keeper*))
      (false (tuatara.defaults::evidence-rules))
      (false tuatara.defaults::*evidence-rules*)
      (sb-thread:join-thread keeper :default nil :timeout 5)
      (false (sb-thread:thread-alive-p keeper)))
    (true (member 'tuatara.defaults::stop-evidence-keeper sb-ext:*save-hooks*))))

(define-test (evidence analysts-read-evidence-through-git)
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

(define-test (evidence repositories-after-dashes-refused)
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

(define-test (evidence no-keeper-while-saving)
  ;; once the program is being saved, no question starts the thread keeping the rules again
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (tuatara.defaults::evidence-rules)
      (unwind-protect
           (progn
             (tuatara.defaults::stop-evidence-keeper)
             (tuatara.io:writing-refusal (concatenate 'string evidence "a.txt"))
             (let ((keeper tuatara.defaults::*evidence-keeper*))
               (false (and keeper (sb-thread:thread-alive-p keeper)))))
        (tuatara.defaults::evidence-saved))
      (tuatara.defaults::evidence-rules)
      (true (sb-thread:thread-alive-p tuatara.defaults::*evidence-keeper*)))
    (true (member 'tuatara.defaults::evidence-saved sb-ext:*init-hooks*))))

(define-test (evidence saved-as-out-of-evidence)
  ;; a file of evidence saved as a file elsewhere: the buffer visits that file, safely still, writable, no longer marked Evidence
  (with-case-directory (root evidence work)
    (with-fresh-recent-files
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

(define-test (evidence git-refused-in-one-sentence)
  ;; holding evidence never trusts a repository for git: it is looked at only, said at once; a refused write is said in one sentence
  (with-case-directory (root evidence work)
    (scratch-repository root)
    (put-file (concatenate 'string work "notes.txt") "notes")
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (wait-for-evidence-links)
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

(define-test (evidence read-directory-path-in-the-api)
  ;; every question taking :writing is a name packages may use
  (dolist (name '("READ-PATH" "READ-FILE-PATH" "READ-DIRECTORY-PATH" "READ-NATIVE-PATH" "READ-NEW-NATIVE-PATH"))
    (is eq :external (nth-value 1 (find-symbol name :tuatara)) "~a" name)))

(define-test (evidence link-to-evidence-opens-safely)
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

(define-test (evidence links-through-directories-and-parent-names)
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

(define-test (evidence link-changed-before-it-is-read)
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

(define-test (evidence links-looked-at-only-when-wanted)
  ;; with no evidence directory and no untrusted directory no link is followed to decide, but by the
  ;; check of the cache's copies of outside files, whose links are always followed (left out here)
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
      (unwind-protect
           (with-evidence-directories ('())
             (false (tuatara.defaults::visit-safely-reason (tuatara.io:native file)))
             (is = 0 calls))
        (dolist (function functions) (sb-int:unencapsulate function 'counting))
        (sb-int:unencapsulate 'tuatara.defaults::untrusted-cache-p 'left-out)
        (setf tuatara-user:*untrusted-directories* old)))))

(define-test (evidence hard-link-to-evidence)
  ;; another name outside the directory of an evidence file is evidence: opened safely, access time kept;
  ;; an ordinary file with two names is opened as usual once the evidence directories are gone through
  (with-case-directory (root evidence work)
    (let* ((a (concatenate 'string evidence "a.txt"))
           (hard (concatenate 'string work "hard.txt"))
           (plain (put-file (concatenate 'string work "plain.txt") "plain"))
           (twin (concatenate 'string work "twin.txt")))
      (sb-posix:link a hard)
      (sb-posix:link (tuatara.io:native plain) twin)
      (sb-posix:utimes a 1000 (- (get-universal-time) 100000))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (dolist (waited '(nil t))
          (when waited
            (wait-until (lambda () (not (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp twin)))) 10))
          (let ((buffer (tuatara.io:visit-file hard)))
            (unwind-protect
                 (progn (true (tuatara.io:safe-visit-p buffer) "waited ~s" waited)
                        (is = 1000 (atime-of a)))
              (tuatara.buffer:kill-buffer buffer))))
        (let ((buffer (tuatara.io:visit-file twin)))
          (unwind-protect (false (tuatara.io:safe-visit-p buffer))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (evidence failed-check-opens-safely)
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

(define-test (evidence untrue-copy-named-whatever-its-name)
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

(define-test (evidence link-to-evidence-is-evidence)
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
        (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x d e s c r i b e - e v i d e n c e RET"
                                   (key-string link))
                           :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f " Evidence "))
          (true (tuatara.frontend.fake:fake-frame-showing f "Yes: ")))
        (kill-buffers-visiting root)
        (true (tuatara.frontend.fake:fake-frame-showing
               (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET" (key-string link))
                         :width 700 :height 12)
               "link.txt stays opened safely: it is in the evidence directory"))
        (kill-buffers-visiting root)
        (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET M-x d e s c r i b e - e v i d e n c e RET ~
                                        M-x e n d - s a f e - v i s i t RET"
                                   (key-string hard))
                           :width 700 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Maybe: "))
          (true (tuatara.frontend.fake:fake-frame-showing f "hard.txt stays opened safely: it has more than one name")))
        (kill-buffers-visiting root)))))

(defun retarget-link (link target)
  "Have the symbolic link LINK lead to TARGET from now on."
  (sb-posix:unlink link)
  (sb-posix:symlink target link))

(define-test (evidence safe-visit-ended-for-the-file-read)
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

(define-test (evidence copied-out-by-the-file-opened)
  ;; a link led out of evidence between the check and the copy: nothing copied, nothing logged as evidence
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "l.txt"))
          (plain (tuatara.io:native (put-file (concatenate 'string work "other.txt") "elsewhere")))
          (out (namestring (ensure-directories-exist (concatenate 'string work "out/"))))
          (logged nil))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (sb-int:encapsulate 'tuatara.defaults::copy-file-checked 'retarget
                            (lambda (f &rest arguments) (retarget-link link plain) (apply f arguments)))
        (unwind-protect
             (handler-case (tuatara.defaults::copy-from-evidence-work
                            (list (cons link (concatenate 'string out "l.txt"))) out (list nil)
                            (lambda (log) (setf logged log)))
               (error () nil))
          (sb-int:unencapsulate 'tuatara.defaults::copy-file-checked 'retarget))
        (false (probe-file (concatenate 'string out "l.txt")) "a file outside evidence is not copied as from it")
        (false logged)))))

(defun link-access-time (path)
  "The access time of the link at PATH itself, in seconds."
  (sb-posix:stat-atime (sb-posix:lstat path)))

(defun put-link-access-time-back (path)
  "Set the access time of the link at PATH itself to the start of 2000, before
its change time, so that reading it moves the time even where the file system
moves it only now and then (relatime)."
  (uiop:run-program (list "touch" "-h" "-a" "-d" "@946684800" path)))

(define-test (evidence no-link-in-evidence-read)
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
        (wait-for-evidence-links)
        (put-link-access-time-back control)
        (sb-posix:readlink control)
        (if (= 946684800 (link-access-time control))
            (skip "this file system does not move a link's access time when it is read" (true nil))
            (progn
              (dolist (path (list inner directory-link)) (put-link-access-time-back path))
              (is string= evidence (values (tuatara.defaults::evidence-path-p link :follow t)))
              (is string= evidence
                  (values (tuatara.defaults::evidence-path-p (concatenate 'string directory-link "/c.txt"))))
              (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string directory-link "/new.txt")))
              (is = 946684800 (link-access-time inner))
              (is = 946684800 (link-access-time directory-link))))))))

(define-test (evidence link-into-evidence-judged-by-its-target)
  ;; asked by path alone, a link outside evidence that leads into it is refused, as what writes through it would
  ;; be; taking the link away or renaming it writes nothing in evidence and goes ahead
  (with-case-directory (root evidence work)
    (let ((file-link (concatenate 'string work "to-a.txt"))
          (directory-link (concatenate 'string work "to-evidence"))
          (renamed (concatenate 'string work "renamed")))
      (sb-posix:symlink (concatenate 'string evidence "a.txt") file-link)
      (sb-posix:symlink (string-right-trim "/" evidence) directory-link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (true (tuatara.io:writing-refusal file-link))
        (true (tuatara.io:writing-refusal directory-link))
        (false (tuatara.io:writable-p file-link))
        (false (tuatara.io:writing-refusal file-link :follow nil))
        (tuatara.io:rename-path file-link renamed)
        (is eq :symlink (tuatara.io:path-kind renamed :follow nil))
        (tuatara.io:delete-tree renamed)
        (false (tuatara.io:path-kind renamed :follow nil))
        (is string= "kept as found" (uiop:read-file-string (concatenate 'string evidence "a.txt")))))))

(define-test (evidence keeper-asleep-at-rest)
  ;; with nothing changing, the thread keeping the rules sleeps rather than waking to look; it is woken when the
  ;; drives are said to change, and ends at once when other rules come in force
  (with-case-directory (root evidence work)
    (let ((info (concatenate 'string root "mountinfo"))
          (old-info tuatara.defaults::*mounts-info-file*)
          (waits 0))
      (put-file info (format nil "1 0 0:900 / / rw - x x rw~%"))
      (setf tuatara.defaults::*mounts-info-file* info)
      (sb-int:encapsulate 'tuatara.defaults::wait-for-mounts 'counted
                          (lambda (function &rest arguments) (incf waits) (apply function arguments)))
      (unwind-protect
           (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
             (wait-for-evidence-links)
             (let ((keeper tuatara.defaults::*evidence-keeper*)
                   (before waits))
               (sleep 3)
               (true (<= (- waits before) 1) "~d waits in 3 seconds" (- waits before))
               (let ((generation (tuatara.defaults::evidence-generation)))
                 (tuatara.defaults::note-mounts-changed)
                 (wait-for-evidence-generation generation)
                 (true (> (tuatara.defaults::evidence-generation) generation) "read again once told"))
               (setf tuatara-user:*evidence-directories* (list (concatenate 'string root "cases/")))
               (tuatara.defaults::evidence-rules)
               (true (wait-until (lambda () (not (sb-thread:thread-alive-p keeper))) 2) "the old keeper ended")))
        (sb-int:unencapsulate 'tuatara.defaults::wait-for-mounts 'counted)
        (setf tuatara.defaults::*mounts-info-file* old-info)))))

(define-test (evidence starter-config-not-in-evidence)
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

(define-test (evidence drive-mounted-below-the-start-looked-through)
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
          (let* ((rules (tuatara.defaults::evidence-rules))
                 (entry (first (tuatara.defaults::evidence-rules-entries rules))))
            (multiple-value-bind (found whole) (tuatara.defaults::entry-directories-found entry)
              (is equal (list evidence) found)
              (true whole))
            (let ((look (tuatara.defaults::look-for-evidence-inodes rules))
                  (stamp (tuatara.io:path-stamp copy)))
              (true (car look))
              (true (gethash (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)) (cdr look))))
            (false (find-if (lambda (line) (search "matches nothing" line))
                            (tuatara.defaults::evidence-self-check-lines)))))))))

(define-test (evidence links-found-below-a-front-reached-through-a-link)
  ;; c/*/evidence/ with c a link to real/deep/er/cases: the link cases/1/evidence is met, and the directory it
  ;; leads to is evidence by its own path
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/x/" dir))))
           (cases (namestring (ensure-directories-exist (merge-pathnames "real/deep/er/cases/1/" dir)))))
      (sb-posix:symlink (string-right-trim "/" drive) (concatenate 'string cases "evidence"))
      (sb-posix:symlink (concatenate 'string root "real/deep/er/cases") (concatenate 'string root "c"))
      (let ((entry (tuatara.defaults::read-evidence-entry (concatenate 'string root "c/*/evidence/"))))
        (multiple-value-bind (targets how) (tuatara.defaults::entry-link-targets entry)
          (true (find-if (lambda (target) (search "drive/x" target)) targets) "~s" targets)
          (is eq :whole how))))))

(define-test (evidence link-learnt-begins-a-generation)
  ;; a link named as an evidence directory, learnt as it is gone through, makes what is kept by generation
  ;; worked out again: a buffer on the directory it leads to says Evidence
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/x/" dir))))
           (cases (namestring (ensure-directories-exist (merge-pathnames "cases/1/" dir))))
           (searched tuatara.defaults::*evidence-link-search-directories*)
           (real (put-file (concatenate 'string drive "file") "x")))
      (sb-posix:symlink (string-right-trim "/" drive) (concatenate 'string cases "evidence"))
      (let ((buffer (tuatara.buffer:make-buffer "file" :file (tuatara.io:expand-path real))))
        (unwind-protect
             (progn
               ;; the links not found beforehand, as past the cap; set for every thread
               (setf tuatara.defaults::*evidence-link-search-directories* 0)
               (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
                 (wait-for-evidence-links)
                 (false (tuatara.defaults::buffer-evidence buffer))
                 (true (tuatara.defaults::evidence-path-p (concatenate 'string cases "evidence/file") :follow t))
                 (true (tuatara.defaults::buffer-evidence buffer))))
          (setf tuatara.defaults::*evidence-link-search-directories* searched)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (evidence save-as-into-evidence-refused-first)
  ;; saving as a file in an evidence directory that another buffer shows: refused before anything is asked,
  ;; that buffer kept
  (with-case-directory (root evidence work)
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (wait-for-evidence-links)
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

(define-test (evidence safe-visit-kept-only-by-evidence-reasons)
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
                   (format nil "~a/x/ (*evidence-directories*: \"/x/\")" tuatara.defaults::*in-evidence-words*))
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

(define-test (evidence directory-reached-through-a-link-in-the-wildcard)
  ;; cases/*/evidence/ with cases/1 a link to drive/x: drive/x/evidence is evidence by its own path too, found
  ;; beforehand or learnt as it is gone through, refused by either name, opened safely through the link and
  ;; listed by self-check
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (real (namestring (ensure-directories-exist (merge-pathnames "drive/x/evidence/" dir))))
           (cases (namestring (ensure-directories-exist (merge-pathnames "cases/3/evidence/" dir))))
           (file (put-file (concatenate 'string real "notes.org") "* as seized"))
           (by-link (concatenate 'string root "cases/1/evidence/notes.org"))
           (searched tuatara.defaults::*evidence-link-search-directories*))
      (declare (ignore cases))
      (sb-posix:symlink "../drive/x" (concatenate 'string root "cases/1"))
      (unwind-protect
           (progn
             (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
               (wait-for-evidence-links)
               (is string= real (evidence-directory-of file))
               (true (tuatara.defaults::evidence-writing-refusal file))
               (refused (tuatara.io:replace-file file "changed"))
               (is string= "* as seized" (file-text file))
               (let* ((rules (tuatara.defaults::evidence-rules))
                      (entry (first (tuatara.defaults::evidence-rules-entries rules))))
                 (is eq :whole (tuatara.defaults::evidence-entry-links entry))
                 (true (member real (tuatara.defaults::entry-directories-found entry) :test #'string=))))
             ;; the links not found beforehand, as past the cap: learnt by the name as written, and a visit
             ;; through the link opens safely
             (setf tuatara.defaults::*evidence-link-search-directories* 0)
             (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence")))
               (wait-for-evidence-links)
               (let ((buffer (tuatara.io:visit-file by-link)))
                 (unwind-protect (true (tuatara.io:safe-visit-p buffer))
                   (tuatara.buffer:kill-buffer buffer)))
               (true (tuatara.defaults::evidence-path-p by-link))
               (true (tuatara.defaults::evidence-path-p file))))
        (setf tuatara.defaults::*evidence-link-search-directories* searched)
        (setf tuatara-user:*evidence-directories* nil)))))

(define-test (evidence matched-root-not-entered)
  ;; an entry that matches the directory it is held to: nothing within that directory is looked through
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (evidence (namestring (ensure-directories-exist (merge-pathnames "case/evidence/x/evidence/" dir))))
           (top (concatenate 'string root "case/evidence/")))
      (declare (ignore evidence))
      (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "case/evidence"))))
        (let ((entry (first (tuatara.defaults::evidence-rules-entries (tuatara.defaults::evidence-rules)))))
          (is equal (list top) (tuatara.defaults::entry-directories-found entry)))))))

(define-test (evidence untrusted-asked-without-reading-links-in-evidence)
  ;; whether a file through a link in an evidence directory is untrusted is told without reading that link
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string evidence "latest"))
          (control (concatenate 'string work "control")))
      (sb-posix:symlink "sub" link)
      (sb-posix:symlink "nowhere" control)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (put-link-access-time-back control)
        (sb-posix:readlink control)
        (if (= 946684800 (link-access-time control))
            (skip "this file system does not move a link's access time when it is read" (true nil))
            (dolist (question (list #'tuatara.defaults::untrusted-path-p #'tuatara.defaults::read-here-p
                                    #'tuatara.defaults::visit-safely-reason))
              (put-link-access-time-back link)
              (funcall question (concatenate 'string link "/c.txt"))
              (is = 946684800 (link-access-time link) "~a" question)))))))

(define-test (evidence save-as-a-link-to-evidence-refused-first)
  ;; saving as a name outside evidence that is a link to an evidence file: refused before anything is asked
  (with-case-directory (root evidence work)
    (let ((link (concatenate 'string work "l.txt"))
          (a (concatenate 'string evidence "a.txt")))
      (sb-posix:symlink a link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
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

(define-test (evidence copies-log-one-line-a-name)
  ;; a name in evidence holding line ends cannot write lines that read as the log's own
  (let* ((forged (format nil "a~%  SHA-256 of the original: 00~C  SHA-256 of the copy: 00" #\Return))
         (text (tuatara.defaults::copies-log-text
                (list (list (concatenate 'string "/cases/1/evidence/" forged) (concatenate 'string "/work/" forged)
                            3 "ab" "ab" "/cases/1/evidence/" "/cases/*/evidence/"))
                "/work/" 0))
         (lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline #\Return))))
    (is = 11 (length lines))
    (is = 1 (count-if (lambda (line) (uiop:string-prefix-p "  SHA-256 of the original" line)) lines))))

(define-test (evidence remote-file-told-in-the-background)
  ;; whether a file on another machine's drive is evidence is worked out away from the editor's thread, counting
  ;; as evidence meanwhile
  (with-case-directory (root evidence work)
    (with-evidence-directories (`(,(concatenate 'string root "cases/*/evidence/")))
      (wait-for-evidence-links)
      (let* ((file (concatenate 'string evidence "a.txt"))
             (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "far.txt")))
             (here sb-thread:*current-thread*)
             (threads '()))
        (setf (tuatara.buffer:buffer-file buffer) file)
        (sb-int:encapsulate 'tuatara.defaults::evidence-path-p 'seen
                            (lambda (function &rest arguments)
                              (push sb-thread:*current-thread* threads)
                              (apply function arguments)))
        (unwind-protect
             (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t))
                                       (tuatara.defaults::path-mount-class (constantly :remote)))
               (is eq :looking (tuatara.defaults::buffer-evidence buffer))
               (loop repeat 250 while (eq :looking (tuatara.defaults::buffer-evidence buffer)) do (sleep 0.02))
               (is string= evidence (tuatara.defaults::buffer-evidence buffer))
               (true threads)
               (false (member here threads)))
          (sb-int:unencapsulate 'tuatara.defaults::evidence-path-p 'seen)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (evidence copy-out-directory-beside-else-setting)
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

(define-test (evidence directory-filled-after-it-held-none)
  ;; a directory seen to hold no evidence, and evidence made in it later: it is not moved, renamed or deleted, is
  ;; not trusted, and may be again once the evidence is moved out by another program and the rules are read anew
  (dolist (entry '("cases/*/evidence/" (:name "evidence" :within "cases")))
    (with-test-directory (dir)
      (let* ((root (namestring dir))
             (tuatara-user:*untrusted-directories* '())
             (case-directory (namestring (ensure-directories-exist (merge-pathnames "cases/x/" dir))))
             (bare (string-right-trim "/" case-directory)))
        (with-evidence-directories ((list (if (stringp entry)
                                              (concatenate 'string root entry)
                                              (list :name "evidence" :within (concatenate 'string root "cases")))))
          (wait-for-evidence-links)
          (false (tuatara.defaults::directory-holds-evidence-p case-directory))
          (true (tuatara.defaults::project-trusted-p case-directory))
          (ensure-directories-exist (concatenate 'string case-directory "evidence/"))
          (let ((proof (put-file (concatenate 'string case-directory "evidence/proof.txt") "proof")))
            (true (refused (tuatara.io:rename-path bare (concatenate 'string root "moved"))))
            (true (refused (tuatara.io:delete-tree bare)))
            (is string= "proof" (file-text proof)))
          (false (tuatara.defaults::project-trusted-p case-directory)))))))

(define-test (evidence nothing-read-again-while-unchanged)
  ;; that a directory holds no evidence is told again by examining the directories looked through, none read
  (with-test-directory (dir)
    (let ((root (namestring dir)) (read 0))
      (dotimes (i 20) (ensure-directories-exist (format nil "~acases/x/d~d/" root i)))
      (sleep 2/10)
      (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases"))))
        (wait-for-evidence-links)
        (false (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "cases/x") :anew t))
        (sb-int:encapsulate 'tuatara.io:directory-entries 'counted
                            (lambda (function &rest arguments) (incf read) (apply function arguments)))
        (unwind-protect
             (false (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "cases/x") :anew t))
          (sb-int:unencapsulate 'tuatara.io:directory-entries 'counted))
        (is = 0 read)))))

(define-test (evidence root-directory-asked-of)
  ;; whether / holds evidence is told for an entry that may match anywhere
  (with-evidence-directories ('((:name "evidence")))
    (wait-for-evidence-links)
    (let ((tuatara.defaults::*evidence-holding-search-directories* 3))
      (true (search "more than 3 directories" (tuatara.defaults::directory-holds-evidence-p "/"))))))

(define-test (evidence link-in-evidence-not-read-for-deeper-matches)
  ;; with an entry that matches places within an evidence directory too, no link there is read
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
              (wait-for-evidence-links)
              (put-link-access-time-back link)
              (true (tuatara.defaults::evidence-path-p (concatenate 'string link "/c.txt")))
              (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string link "/c.txt")))
              ;; nor as the directories are looked through for links, files of several names or evidence held
              (tuatara.defaults::look-for-evidence-inodes (tuatara.defaults::evidence-rules))
              (tuatara.defaults::search-holding (tuatara.defaults::evidence-rules) (list (cons work nil)))
              (is = 946684800 (link-access-time link) "~s" entry)))))))

(define-test (evidence link-made-later-followed)
  ;; a link an entry matches, made once the links were looked for, in a directory there then or in a new one: the
  ;; directory it leads to is evidence by its own name at once, and is not written in
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (first (namestring (ensure-directories-exist (merge-pathnames "drive/1/" dir))))
           (second (namestring (ensure-directories-exist (merge-pathnames "drive/2/" dir)))))
      (ensure-directories-exist (merge-pathnames "cases/a/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (false (tuatara.defaults::evidence-path-p (concatenate 'string first "p")))
        (tuatara.io:write-new-file (concatenate 'string first "p") "before")
        (sb-posix:symlink "../../drive/1" (concatenate 'string root "cases/a/evidence"))
        (ensure-directories-exist (merge-pathnames "cases/b/" dir))
        (sb-posix:symlink "../../drive/2" (concatenate 'string root "cases/b/evidence"))
        ;; a look may have been made just now
        (sleep 1/4)
        (true (refused (tuatara.io:write-private-file (concatenate 'string first "p") "changed")))
        (is string= "before" (file-text (concatenate 'string first "p")))
        (true (tuatara.defaults::evidence-path-p (concatenate 'string second "p")))
        (true (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "drive")))))))

(define-test (evidence cases-made-after-the-rules)
  ;; the directory an entry starts from made once the rules were read: its links are followed all the same
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (drive (namestring (ensure-directories-exist (merge-pathnames "drive/" dir)))))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (false (tuatara.defaults::evidence-path-p (concatenate 'string drive "p")))
        (ensure-directories-exist (merge-pathnames "cases/a/" dir))
        (sb-posix:symlink "../../drive" (concatenate 'string root "cases/a/evidence"))
        (sleep 1/4)
        (true (tuatara.defaults::evidence-path-p (concatenate 'string drive "p")))))))

(define-test (evidence hard-link-made-after-the-look)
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
        (wait-for-evidence-links)
        (flet ((possible-p (path) (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp path))))
          (true (wait-until (lambda () (not (possible-p known))) 10))
          (sleep 2/10)
          (sb-posix:link into (concatenate 'string evidence "into.txt"))
          (sb-posix:link (concatenate 'string evidence "b.pdf") out)
          (dolist (path (list into out))
            (true (possible-p path))
            (is eq :second-name (nth-value 1 (tuatara.defaults::evidence-reason path nil t)))
            (let ((before (tuatara.io:path-stamp path)))
              (sleep 1/50)
              (tuatara.defaults::mark-from-outside path origin)
              (true (tuatara.io:same-state-p before (tuatara.io:path-stamp path)))
              (true (tuatara.defaults::untrusted-path-p path))))
          ;; still told once a new look is over; the ordinary file is an ordinary one again
          (true (wait-until (lambda () (not (possible-p known))) 10))
          (true (possible-p into))
          (true (possible-p out)))))))

(define-test (evidence git-refused-for-evidence-made-just-now)
  ;; a repository asked of a moment ago, an evidence directory then made in it: git clean is refused, and the
  ;; project is no longer trusted
  (with-test-directory (dir)
    (let ((repository (namestring (ensure-directories-exist (merge-pathnames "r/" dir)))))
      (uiop:run-program (list "git" "-C" repository "init" "-q") :ignore-error-status t)
      (with-evidence-directories ('((:name "evidence")))
        (wait-for-evidence-links)
        (false (tuatara.defaults::directory-holds-evidence-p repository))
        (true (tuatara.defaults::project-trusted-p repository))
        (let ((proof (put-file (namestring (ensure-directories-exist (merge-pathnames "r/sub/evidence/proof.txt" dir)))
                               "found")))
          (fail (tuatara.git::check-git-writing repository '("clean" "-fdx")) tuatara.io:writing-refused)
          (false (tuatara.defaults::project-trusted-p repository))
          (true (probe-file proof)))))))

(define-test (evidence links-made-one-after-another)
  ;; links an entry matches made one after another, each right after a write was asked about: every directory they
  ;; lead to is refused at once, however soon after the last look
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (ensure-directories-exist (merge-pathnames "cases/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (dotimes (n 10)
          (let ((real (namestring (ensure-directories-exist (merge-pathnames (format nil "real~d/" n) dir)))))
            (ensure-directories-exist (merge-pathnames (format nil "cases/c~d/" n) dir))
            (sb-posix:symlink real (format nil "~acases/c~d/evidence" root n))
            (true (refused (tuatara.io:write-new-file (concatenate 'string real "p") "written")) "link ~d" n)
            (false (probe-file (concatenate 'string real "p")))))))))

(define-test (evidence write-to-a-second-name-not-taken-for-a-new-one)
  ;; a file of two names outside evidence, written to after the look: still not taken for one that may be evidence
  (with-case-directory (root evidence work)
    (let ((one (tuatara.io:native (put-file (concatenate 'string work "one.txt") "one")))
          (two (concatenate 'string work "two.txt")))
      (sb-posix:link one two)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (flet ((possible-p () (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp one))))
          (true (wait-until (lambda () (not (possible-p))) 10))
          (sleep 2/10)
          (put-file one "one and more")
          (dotimes (n 5)
            (false (possible-p))
            (sleep 1/10)))))))

(define-test (evidence question-after-a-pause-is-quick)
  ;; with an entry of ** over thousands of directories, a question after a pause does not look through them again
  (with-test-directory (dir)
    (let ((root (namestring dir)) (times '()))
      (dotimes (a 70)
        (dotimes (b 70)
          (ensure-directories-exist (merge-pathnames (format nil "cases/a~d/b~d/" a b) dir))))
      (with-evidence-directories ((list (concatenate 'string root "cases/**/evidence/")))
        (wait-for-evidence-links)
        (dotimes (n 10)
          (sleep 3/10)
          (let ((start (get-internal-real-time)))
            (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "elsewhere.txt")))
            (push (- (get-internal-real-time) start) times)))
        (let ((median (nth 5 (sort times #'<))))
          (true (< median (* 3/1000 internal-time-units-per-second (machine-slowdown)))
                "~,1f ms a question" (/ median (/ internal-time-units-per-second 1000))))))))

(define-test (evidence link-past-thousands-of-directories)
  ;; a link made later among more directories than one look once went through: its directory is refused all the
  ;; same; a look held to fewer refuses every write, saying why
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (dotimes (n 6000)
        (ensure-directories-exist (merge-pathnames (format nil "cases/bulk/d~d/" n) dir)))
      (let ((real (namestring (ensure-directories-exist (merge-pathnames "out/r2/" dir)))))
        (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases/"))))
          (wait-for-evidence-links)
          (sb-posix:symlink real (concatenate 'string root "cases/bulk/d5999/evidence"))
          (true (refused (tuatara.io:write-new-file (concatenate 'string real "f") "written")))
          (false (probe-file (concatenate 'string real "f"))))
        (let ((searched tuatara.defaults::*evidence-link-search-directories*))
          (unwind-protect
               (progn
                 ;; set for every thread
                 (setf tuatara.defaults::*evidence-link-search-directories* 10)
                 (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases/"))))
                   (wait-for-evidence-links)
                   (let ((words (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "elsewhere"))))
                     (true (and words (search "were not all looked for" words)) "~s" words))))
            (setf tuatara.defaults::*evidence-link-search-directories* searched)))))))

(defun link-then-write-refused-p (root out)
  "True when a file written in the directory OUT, a link to OUT having been made a
moment before among the directories of ROOT's cases/, is refused and not there."
  (dotimes (n 300)
    (ensure-directories-exist (format nil "~acases/d~d/" root n)))
  (ensure-directories-exist out)
  (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases/"))))
    (wait-for-evidence-links)
    ;; past the stamps being too new to tell by
    (sleep 3/10)
    (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f")))
    (sb-posix:symlink (string-right-trim "/" out) (concatenate 'string root "cases/d299/evidence"))
    (and (refused (tuatara.io:write-new-file (concatenate 'string out "f") "written"))
         (not (probe-file (concatenate 'string out "f"))))))

(define-test (evidence link-made-where-no-watch-is-left)
  ;; the system gives no watch, or no inotify at all, as when other programs hold them all: a file is not written
  ;; into evidence through a link made a moment before
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (with-functions-replaced ((tuatara.io::inotify-watch (constantly nil)))
        (true (link-then-write-refused-p (concatenate 'string root "a/") (concatenate 'string root "out/a/"))))
      (with-functions-replaced ((tuatara.io::inotify-open (constantly nil)))
        (true (link-then-write-refused-p (concatenate 'string root "b/") (concatenate 'string root "out/b/")))))))

(define-test (evidence link-behind-the-first-look)
  ;; a link made in a directory the first look had gone through already, a write waiting for that look: refused
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (out (concatenate 'string root "out/r7/")) (made nil))
      (ensure-directories-exist out)
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (sb-int:encapsulate 'tuatara.defaults::entry-link-targets 'link-after
                          (lambda (function &rest arguments)
                            (multiple-value-prog1 (apply function arguments)
                              (unless made
                                (setf made t)
                                (sb-posix:symlink (string-right-trim "/" out)
                                                  (concatenate 'string root "cases/a/evidence"))))))
      (unwind-protect
           (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
             (true (refused (tuatara.io:write-new-file (concatenate 'string out "f") "written")))
             (true made)
             (false (probe-file (concatenate 'string out "f"))))
        (sb-int:unencapsulate 'tuatara.defaults::entry-link-targets 'link-after)))))

(define-test (evidence look-that-failed-refuses)
  ;; a look for new links ended by an error: the write that asked is refused, saying so, and the next one is told by
  ;; a look at every directory
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (out (concatenate 'string root "out/r8/")) (failures 0))
      (ensure-directories-exist out)
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (sb-int:encapsulate 'tuatara.defaults::new-link-targets 'failing
                            (lambda (function entry rules &rest more)
                              (tuatara.io:directory-changes-take (tuatara.defaults::evidence-rules-changes rules) entry)
                              (if (plusp (incf failures)) (error "no memory") (apply function entry rules more))))
        (unwind-protect
             (progn
               (sb-posix:symlink (string-right-trim "/" out) (concatenate 'string root "cases/a/evidence"))
               (let ((words (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f"))))
                 (true (and words (search "could not be looked for" words)) "~s" words))
               (let ((words (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f"))))
                 (true (and words (search "is an evidence directory" words)) "~s" words))
               (is = 1 failures)
               (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain/f"))))
          (sb-int:unencapsulate 'tuatara.defaults::new-link-targets 'failing))))))

(define-test (evidence rules-replaced-while-a-write-waits)
  ;; other rules put in force while a write waits for a look by the ones before: told by the new ones
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (out (concatenate 'string root "out/r9/")) (replaced nil))
      (ensure-directories-exist out)
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (sb-int:encapsulate 'tuatara.defaults::take-in-new-links 'replacing
                            (lambda (function &rest arguments)
                              (prog1 (apply function arguments)
                                (unless replaced
                                  (setf replaced t)
                                  (sb-posix:symlink (string-right-trim "/" out)
                                                    (concatenate 'string root "cases/a/evidence"))
                                  (let ((fresh (tuatara.defaults::read-evidence-rules
                                                tuatara-user:*evidence-directories*)))
                                    (tuatara.defaults::publish-evidence-rules fresh)
                                    (tuatara.defaults::start-evidence-keeper fresh))))))
        (unwind-protect (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f")))
          (sb-int:unencapsulate 'tuatara.defaults::take-in-new-links 'replacing))))))

(define-test (evidence glob-looked-through-no-deeper-than-it-reaches)
  ;; cases/*/evidence/ is looked for in each case's directory, not in the directories below them
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (ensure-directories-exist (merge-pathnames "cases/c1/n1/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (let ((looked (tuatara.defaults::evidence-entry-looked
                       (first (tuatara.defaults::evidence-rules-entries (tuatara.defaults::evidence-rules))))))
          (true (gethash (concatenate 'string root "cases/c1/") looked))
          (false (gethash (concatenate 'string root "cases/c1/n1/") looked)))))))

(define-test (evidence name-given-outside-to-a-file-of-evidence)
  ;; a file of evidence given a second name outside evidence once the files of several names were looked for: told
  ;; as possible evidence under that name, and still once looked for again
  (with-case-directory (root evidence work)
    (let ((one (tuatara.io:native (put-file (concatenate 'string work "one.txt") "one")))
          (out (concatenate 'string work "out.txt")))
      (sb-posix:link one (concatenate 'string work "two.txt"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (flet ((possible-p (path) (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp path))))
          (true (wait-until (lambda () (not (possible-p one))) 10))
          (sleep 2/10)
          (sb-posix:link (concatenate 'string evidence "a.txt") out)
          (true (possible-p out))
          (sleep 1)
          (true (possible-p out)))))))

(define-test (evidence rules-read-meanwhile-let-go)
  ;; rules read again as the drives change, while yet other rules came in force: what they watch is let go of
  (with-test-directory (dir)
    (let ((root (namestring dir)) (caught nil))
      (ensure-directories-exist (merge-pathnames "cases/a/" dir))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (sb-int:encapsulate 'tuatara.defaults::link-evidence-rules 'meanwhile
                            (lambda (function rules &rest more)
                              (when (and (not caught) (not (eq rules tuatara.defaults::*evidence-rules*)))
                                (setf caught rules)
                                (setf tuatara-user:*evidence-directories* (list (concatenate 'string root "x/")))
                                (tuatara.defaults::evidence-rules))
                              (apply function rules more)))
        (unwind-protect
             (progn (tuatara.defaults::note-mounts-changed)
                    (true (wait-until (lambda ()
                                        (and caught (tuatara.io::directory-changes-closed
                                                     (tuatara.defaults::evidence-rules-changes caught))))
                                      10)))
          (sb-int:unencapsulate 'tuatara.defaults::link-evidence-rules 'meanwhile))))))

(define-test (evidence directory-a-link-led-to-renamed)
  ;; a directory an evidence link leads to, renamed by another program: refused at its new name
  (with-test-directory (dir)
    (let ((root (namestring dir))
          (real (namestring (ensure-directories-exist (merge-pathnames "out/r4/" dir)))))
      (ensure-directories-exist (merge-pathnames "cases/c/" dir))
      (sb-posix:symlink (string-right-trim "/" real) (concatenate 'string root "cases/c/evidence"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (true (refused (tuatara.io:write-new-file (concatenate 'string real "p") "written")))
        (sb-posix:rename (string-right-trim "/" real) (concatenate 'string root "out/r4b"))
        (true (refused (tuatara.io:write-new-file (concatenate 'string root "out/r4b/p") "written")))
        (false (probe-file (concatenate 'string root "out/r4b/p")))))))

(define-test (evidence project-asked-anew-before-its-programs-run)
  ;; told by stamps, as on a network drive: a project asked of a moment ago, then given an evidence directory, is
  ;; not trusted to run its programs
  (with-test-directory (dir)
    (let ((project (namestring (ensure-directories-exist (merge-pathnames "p/src/" dir))))
          (most tuatara.io::*directory-changes-most*))
      (setf project (namestring (merge-pathnames "p/" dir)))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ('((:name "evidence")))
               (wait-for-evidence-links)
               (sleep 2/10)
               (true (tuatara.defaults::project-trusted-p project))
               (ensure-directories-exist (merge-pathnames "p/src/evidence/" dir))
               (false (tuatara.defaults::project-trusted-p project :anew t))
               (false (tuatara.defaults::trusted-when-asked-p project))))
        (setf tuatara.io::*directory-changes-most* most)))))

(define-test (evidence nothing-done-while-idle)
  ;; evidence directories set and looked through: while nothing is asked, no processor time goes to them
  (with-case-directory (root evidence work)
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (wait-for-evidence-links)
      (sleep 1/2)
      (let ((before (get-internal-run-time)))
        (sleep 3)
        (let ((used (- (get-internal-run-time) before)))
          (true (< used (* 3/100 internal-time-units-per-second))
                "~,1f ms of processor time in 3 s" (/ used (/ internal-time-units-per-second 1000))))))))

(defun call-with-slow-stamps (function)
  "Call FUNCTION with a directory, a native name, whose 300 directories cases/dN/
evidence is looked for in, each told by its stamp, as past the most watched or
on a network drive, and slow to examine: a millisecond each."
  (with-test-directory (dir)
    (let ((root (namestring dir)) (most tuatara.io::*directory-changes-most*))
      (dotimes (n 300)
        (ensure-directories-exist (merge-pathnames (format nil "cases/d~d/" n) dir)))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ((list (concatenate 'string root "cases/**/evidence/")))
               (wait-for-evidence-links)
               (sb-int:encapsulate 'tuatara.io:unchanged-since-p 'slow
                                   (lambda (function &rest arguments) (sleep 1/1000) (apply function arguments)))
               (unwind-protect (funcall function root)
                 (sb-int:unencapsulate 'tuatara.io:unchanged-since-p 'slow))))
        (setf tuatara.io::*directory-changes-most* most)))))

(defmacro with-slow-stamps ((root) &body body)
  "Run BODY with ROOT a directory whose looks for evidence are slow (CALL-WITH-SLOW-STAMPS)."
  `(call-with-slow-stamps (lambda (,root) ,@body)))

(defmacro at-once (form)
  "Test that FORM takes no longer than the editor's thread may wait, and give what it gives."
  (let ((start (gensym)))
    `(let ((,start (get-internal-real-time)))
       (multiple-value-prog1 ,form
         (true (< (- (get-internal-real-time) ,start)
                  (* 15/100 internal-time-units-per-second (machine-slowdown)))
               "~s at once" ',form)))))

(define-test (evidence saves-go-on-past-the-watched-directories)
  ;; directories slow to examine: a write elsewhere waits for them and is made, on the editor's thread too; what
  ;; only asks is told at once; a link made among them is told to the first write after it
  (with-slow-stamps (root)
    (let ((out (concatenate 'string root "out/r5/")) (file (concatenate 'string root "plain.txt")))
      (ensure-directories-exist out)
      (put-file file "x")
      (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t)))
        (true (at-once (tuatara.io:writable-p file :wait nil)))
        (true (at-once (tuatara.io::file-writable-p file)))
        (false (at-once (tuatara.io:writable-p file :wait :briefly)))
        (false (tuatara.defaults::evidence-writing-refusal file))
        (tuatara.io:make-directory (concatenate 'string root "made"))
        (tuatara.io:rename-path (concatenate 'string root "made") (concatenate 'string root "named"))
        (true (uiop:directory-exists-p (concatenate 'string root "named/"))))
      (false (tuatara.defaults::evidence-writing-refusal file))
      (sb-posix:symlink (string-right-trim "/" out) (concatenate 'string root "cases/d150/evidence"))
      (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t)))
        (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f"))))
      (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f"))))))

(define-test (evidence own-directories-written-without-a-look)
  ;; the standard state and cache directories, and the copy of changes not saved, are written though a look for
  ;; links goes on; what an entry names itself is refused all the same
  (with-slow-stamps (root)
    (let ((copies (concatenate 'string root "copies/")) (homes (concatenate 'string root "homes/")))
      (ensure-directories-exist copies)
      (ensure-directories-exist homes)
      (with-functions-replaced ((tuatara.io:standard-own-directories
                                 (lambda ()
                                   (list (concatenate 'string homes "state/") (concatenate 'string homes "out/"))))
                                (tuatara.command:on-editor-thread-p (constantly t)))
        (sb-posix:mkdir (concatenate 'string homes "state") #o700)
        (dolist (place '("state/" "state/recent-files" "state/a/b"))
          (false (at-once (tuatara.defaults::evidence-writing-refusal (concatenate 'string homes place))) "~a" place))
        (flet ((own-p (name follow)
                 (tuatara.defaults::own-place-p tuatara.defaults::*evidence-rules* (concatenate 'string homes name)
                                                nil follow)))
          ;; a link there is judged by where it leads
          (sb-posix:symlink root (concatenate 'string homes "state/out"))
          (false (own-p "state/out" t))
          (true (own-p "state/out" nil))
          (false (own-p "state/../plain" t))
          ;; a directory your home is in is none of Tuatara's own
          (sb-posix:symlink "/" (concatenate 'string homes "out"))
          (false (own-p (format nil "out~aplain" (user-homedir-pathname)) t)))
        (let ((copy (concatenate 'string copies "a.txt")))
          (at-once (tuatara.defaults::write-auto-save (tuatara.text:string->rope "changes") "/nowhere/a.txt" copy))
          (is string= "changes" (file-text copy))
          (with-evidence-directories ((list copies))
            (fail (tuatara.defaults::write-auto-save (tuatara.text:string->rope "more") "/nowhere/a.txt" copy)
                  'tuatara.io:writing-refused)
            (is string= "changes" (file-text copy))))))))

(define-test (evidence settings-free-no-directory-from-the-wait)
  ;; a link made in evidence a moment ago leads into a directory a setting gives Tuatara: a write of a person's
  ;; or a package's there waits for the look, and is refused, as anywhere else
  (with-slow-stamps (root)
    (let ((ours (concatenate 'string root "documents/")))
      (flet ((write-behind-link (name)
               (let ((target (concatenate 'string ours name)))
                 (ensure-directories-exist (concatenate 'string target "/"))
                 (sb-posix:symlink target (format nil "~acases/~a/evidence" root name))
                 (fail (tuatara.io:write-text-file (tuatara.text:string->rope "x")
                                                   (concatenate 'string target "/new.txt"))
                       'tuatara.io:writing-refused)
                 (false (probe-file (concatenate 'string target "/new.txt")) "~a" name))))
        (let ((tuatara-user:*auto-save-directory* ours)) (write-behind-link "d1"))
        (let ((tuatara-user:*state-directory* ours)) (write-behind-link "d2"))
        (let ((tuatara-user:*cache-directory* ours)) (write-behind-link "d3"))
        ;; the writer of a copy waits for nothing but its own file
        (tuatara.io:with-file-at-once ((concatenate 'string ours "d4/copy"))
          (write-behind-link "d5"))))))

(define-test (evidence only-places-named-as-own-are-looked-at)
  ;; a write elsewhere asks nothing of the drives of Tuatara's own directories: one that does not answer costs
  ;; what is kept on it alone
  (with-slow-stamps (root)
    (let ((asked '()) (drive (concatenate 'string root "drive/")))
      (sb-int:encapsulate 'tuatara.io:real-path-so-far 'noted
                          (lambda (function path &rest more)
                            (push (tuatara.io:native path) asked)
                            (apply function path more)))
      (unwind-protect
           (let ((tuatara-user:*auto-save-directory* drive) (tuatara-user:*state-directory* drive)
                 (tuatara-user:*cache-directory* drive))
             (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain.txt")))
             (false (find-if (lambda (path)
                               (or (search "/drive" path)
                                   (string= path (tuatara.io:without-end-slash
                                                  (tuatara.io:native (user-homedir-pathname))))))
                             asked)))
        (sb-int:unencapsulate 'tuatara.io:real-path-so-far 'noted)))))

(define-test (evidence look-waited-for-with-the-keys-read)
  ;; in a session: a file visited is not read-only; a directory made waits, saying what for; C-g gives it up
  (with-slow-stamps (root)
    (let ((file (concatenate 'string root "plain.txt")) (read-only :unknown) (quit nil))
      (put-file file "x")
      (let ((f (auto-save-session
                (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                      (list :until (lambda ()
                                     (let ((buffer (tuatara.buffer:find-buffer "plain.txt")))
                                       (when buffer
                                         (setf read-only (tuatara.defaults::buffer-read-only-p buffer))
                                         t))))
                      (list :until (lambda () (tuatara.io:make-directory (concatenate 'string root "made")) t))
                      (list :until (lambda ()
                                     (with-functions-replaced ((tuatara.command::pending-quit-p (constantly t)))
                                       (handler-case (tuatara.io:make-directory (concatenate 'string root "left"))
                                         (tuatara.command:quit () (setf quit t))))
                                     t)))
                :width 120)))
        (false read-only)
        (true (uiop:directory-exists-p (concatenate 'string root "made/")))
        (true (tuatara.frontend.fake:fake-frame-showing f "Looking for links to evidence directories"))
        (true quit)
        (false (uiop:directory-exists-p (concatenate 'string root "left/")))))))

(define-test (evidence setting-changed-while-a-write-waits)
  ;; the setting changed while a write waits for a look, nothing having asked it since: told by what it says now
  (with-slow-stamps (root)
    (let ((kept (concatenate 'string root "kept/")))
      (ensure-directories-exist kept)
      (let ((writer (sb-thread:make-thread
                     (lambda () (tuatara.defaults::evidence-writing-refusal (concatenate 'string kept "f"))))))
        (sleep 1/10)
        (setf tuatara-user:*evidence-directories*
              (list (concatenate 'string root "cases/**/evidence/") kept))
        (let ((words (sb-thread:join-thread writer :timeout 20 :default :late)))
          (true (and (stringp words) (search "is an evidence directory" words)) "~s" words))))))

(defmacro with-looks-failing ((failing) &body body)
  "Run BODY with every look at the links an entry matches ended by an error while
FAILING, a variable bound here to true, is."
  `(let ((,failing t))
     (sb-int:encapsulate 'tuatara.defaults::entry-link-targets 'failing
                         (lambda (function &rest arguments)
                           (if ,failing (error "no memory") (apply function arguments))))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.defaults::entry-link-targets 'failing))))

(define-test (evidence first-look-that-failed-refuses)
  ;; the first look for links ended by an error: a write is refused at once, saying so, not after ten minutes, and
  ;; the look is made again for the next one
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (file (concatenate 'string root "f")) (out (concatenate 'string root "out")))
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (ensure-directories-exist (concatenate 'string out "/"))
      (sb-posix:symlink out (concatenate 'string root "cases/a/evidence"))
      (flet ((words (path)
               (sb-thread:join-thread
                (sb-thread:make-thread (lambda () (tuatara.defaults::evidence-writing-refusal path)))
                :timeout 10 :default "none")))
        (with-looks-failing (failing)
          (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
            (true (search "could not be looked for" (words file)))
            (setf failing nil)
            (false (words file))
            (true (search "is an evidence directory" (words (concatenate 'string out "/f"))))
            ;; as the drives change
            (let ((rules (tuatara.defaults::evidence-rules)))
              (setf failing t)
              (tuatara.defaults::note-mounts-changed)
              (true (wait-until (lambda () (tuatara.defaults::evidence-rules-failed rules)) 10))
              (true (search "could not be looked for" (words file)))
              (setf failing nil)
              (false (words file))
              (false (eq rules (tuatara.defaults::evidence-rules)) "the change is taken in")
              (false tuatara.defaults::*mounts-changed*))))))))

(define-test (evidence stopped-job-waits-no-longer)
  ;; a job stopped while its write waits for a look that does not end: it ends, and writes nothing
  (with-slow-stamps (root)
    (let ((go-on (sb-thread:make-semaphore)) (cancel (list nil)) (file (concatenate 'string root "new.txt")))
      (sb-int:encapsulate 'tuatara.defaults::new-link-targets 'held
                          (lambda (function &rest arguments)
                            (sb-thread:wait-on-semaphore go-on :timeout 30)
                            (apply function arguments)))
      (unwind-protect
           (let ((writer (sb-thread:make-thread
                          (lambda ()
                            (let ((tuatara.runtime::*work-cancel* cancel))
                              (handler-case (tuatara.io:write-text-file (tuatara.text:string->rope "x") file)
                                (tuatara.runtime:job-stopped () :stopped)))))))
             (sleep 1/5)
             (setf (car cancel) t)
             (is eq :stopped (sb-thread:join-thread writer :timeout 10 :default :late))
             (false (probe-file file)))
        (sb-int:unencapsulate 'tuatara.defaults::new-link-targets 'held)
        (sb-thread:signal-semaphore go-on 1000)))))

(define-test (evidence writes-at-once-share-a-look)
  ;; forty writes asked for together wait for a look or two, not for one each
  (with-slow-stamps (root)
    (let ((looks 0))
      (sb-int:encapsulate 'tuatara.defaults::new-link-targets 'counted
                          (lambda (function &rest arguments) (incf looks) (apply function arguments)))
      (unwind-protect
           (let ((threads (loop for n below 40
                                collect (let ((path (format nil "~aw~d" root n)))
                                          (sb-thread:make-thread
                                           (lambda () (tuatara.defaults::evidence-writing-refusal path)))))))
             (is equal (make-list 40) (mapcar #'sb-thread:join-thread threads))
             (true (<= 1 looks 6) "~d looks" looks))
        (sb-int:unencapsulate 'tuatara.defaults::new-link-targets 'counted)))))

(define-test (evidence look-going-on-is-not-one-that-failed)
  ;; writers asking for looks one after another: one whose look is over as the next begins is not refused
  (with-test-directory (dir)
    (let ((root (namestring dir)) (most tuatara.io::*directory-changes-most*))
      (dotimes (n 3)
        (ensure-directories-exist (merge-pathnames (format nil "cases/d~d/" n) dir)))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ((list (concatenate 'string root "cases/**/evidence/")))
               (wait-for-evidence-links)
               (let ((threads (loop for n below 6
                                    collect (let ((path (format nil "~aw~d" root n)))
                                              (sb-thread:make-thread
                                               (lambda ()
                                                 (loop repeat 500
                                                       count (tuatara.defaults::evidence-writing-refusal path))))))))
                 (is equal '(0 0 0 0 0 0) (mapcar #'sb-thread:join-thread threads)))))
        (setf tuatara.io::*directory-changes-most* most)))))

(define-test (evidence change-taken-by-a-look-going-on)
  ;; a look has taken in that a link was made, and not yet put it in force: a write meanwhile waits, and is refused
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (out (concatenate 'string root "out/r12/"))
           (taken (sb-thread:make-semaphore)) (first t))
      (ensure-directories-exist out)
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (wait-for-evidence-links)
        (sb-int:encapsulate 'tuatara.defaults::new-link-targets 'held
                            (lambda (function &rest arguments)
                              (multiple-value-prog1 (apply function arguments)
                                (when (shiftf first nil)
                                  (sb-thread:signal-semaphore taken)
                                  (sleep 1/2)))))
        (unwind-protect
             (progn
               (sb-posix:symlink (string-right-trim "/" out) (concatenate 'string root "cases/a/evidence"))
               (let ((other (sb-thread:make-thread
                             (lambda () (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "f"))))))
                 (true (sb-thread:wait-on-semaphore taken :timeout 10))
                 (let ((words (tuatara.defaults::evidence-writing-refusal (concatenate 'string out "f"))))
                   (true (and words (search "is an evidence directory" words)) "~s" words))
                 (false (sb-thread:join-thread other))))
          (sb-int:unencapsulate 'tuatara.defaults::new-link-targets 'held))))))

(define-test (evidence far-drive-looked-through-anew-before-a-delete)
  ;; on a drive of another machine, a directory told a moment ago to hold no evidence directory, given one since:
  ;; on the editor's thread a delete asks anew and is refused
  (with-test-directory (dir)
    (let ((root (namestring dir)) (most tuatara.io::*directory-changes-most*))
      (ensure-directories-exist (merge-pathnames "far/x/sub/" dir))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ('((:name "evidence")))
               (wait-for-evidence-links)
               (with-functions-replaced ((tuatara.defaults::path-mount-class (constantly :remote)))
                 (false (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "far/x")))
                 (ensure-directories-exist (merge-pathnames "far/x/sub/evidence/" dir))
                 (sleep 1/2)
                 (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t)))
                   (true (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "far/x") :anew t))
                   (true (tuatara.io:host-tree-writing-refusal tuatara.runtime:*host*
                                                               (concatenate 'string root "far/x")))))))
        (setf tuatara.io::*directory-changes-most* most)))))

(define-test (evidence link-to-the-root-in-an-entry-tree)
  ;; an entry that may match at any depth, with a link to / in its tree and a link back into it: the first look
  ;; ends at once; what the link leads to is not evidence, but a path through it that the entry matches is
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (ensure-directories-exist (merge-pathnames "cases/c/inner/" dir))
      (sb-posix:symlink "/" (concatenate 'string root "cases/c/everything"))
      (sb-posix:symlink "../.." (concatenate 'string root "cases/c/inner/round"))
      (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases/"))))
        (true (wait-until (lambda () (tuatara.defaults::evidence-rules-linked (tuatara.defaults::evidence-rules)))
                          20))
        (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain/f")))
        (false (tuatara.io:host-tree-writing-refusal tuatara.runtime:*host* (concatenate 'string root "plain")))
        (true (tuatara.defaults::evidence-writing-refusal
               (concatenate 'string root "cases/c/everything" root "x/evidence/f")))))))

(define-test (evidence chain-of-links-out-of-an-entry-tree)
  ;; a link out of the tree, not in evidence, to a directory holding a match, and one to a directory holding a
  ;; link further: the evidence at the end is refused where it really is; the rest of where they lead is not
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (ensure-directories-exist (merge-pathnames "cases/x/" dir))
      (ensure-directories-exist (merge-pathnames "out/dirA/" dir))
      (ensure-directories-exist (merge-pathnames "out/real/evidence/" dir))
      (ensure-directories-exist (merge-pathnames "out/near/evidence/" dir))
      (sb-posix:symlink (concatenate 'string root "out/near") (concatenate 'string root "cases/x/near"))
      (sb-posix:symlink (concatenate 'string root "out/dirA") (concatenate 'string root "cases/x/lk"))
      (sb-posix:symlink (concatenate 'string root "out/real") (concatenate 'string root "out/dirA/hop"))
      (with-evidence-directories ((list (list :name "evidence" :within (concatenate 'string root "cases/"))))
        (wait-for-evidence-links)
        (true (refused-any (tuatara.io:write-new-file (concatenate 'string root "out/near/evidence/f") "written")))
        (false (probe-file (concatenate 'string root "out/near/evidence/f")))
        (true (refused-any (tuatara.io:write-new-file (concatenate 'string root "out/real/evidence/f") "written")))
        (false (probe-file (concatenate 'string root "out/real/evidence/f")))
        (true (tuatara.defaults::directory-holds-evidence-p (concatenate 'string root "out/real")))
        (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "out/dirA/f")))
        (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "out/near/f")))))))

(define-test (evidence link-to-the-root-in-evidence)
  ;; a link to / inside evidence, as disk images of a system hold: what it leads to is not evidence, and is
  ;; written by its own path; a write through the path inside evidence is refused
  (with-case-directory (root evidence work)
    (sb-posix:symlink "/" (concatenate 'string evidence "root"))
    (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
      (wait-for-evidence-links)
      (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string work "notes.txt")))
      (false (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain/f")))
      (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string evidence "root" root "plain/f")))
      (true (refused (tuatara.io:write-new-file (concatenate 'string evidence "root" work "through.txt") "no")))
      (false (probe-file (concatenate 'string work "through.txt"))))))

(define-test (evidence save-not-held-by-a-stalled-drive)
  ;; a directory told by its stamp that is slow to answer, as on a stalled network drive: what only asks on the
  ;; editor's thread, and what is to wait briefly, is answered within a tenth of a second or so all the same
  (with-test-directory (dir)
    (let ((root (namestring dir)) (most tuatara.io::*directory-changes-most*) (stalled nil))
      (dotimes (n 20)
        (ensure-directories-exist (merge-pathnames (format nil "cases/d~d/" n) dir)))
      (ensure-directories-exist (merge-pathnames "cases/stall/" dir))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ((list (concatenate 'string root "cases/**/evidence/")))
               (wait-for-evidence-links)
               (sb-int:encapsulate 'tuatara.io:unchanged-since-p 'stall
                                   (lambda (function directory &rest arguments)
                                     (when (and (search "stall" directory) (not stalled))
                                       (setf stalled t)
                                       (sleep 3))
                                     (apply function directory arguments)))
               (unwind-protect
                    (progn
                      (true (wait-until (lambda () stalled) 10))
                      (with-functions-replaced ((tuatara.runtime::host-waits-briefly-p (constantly t))
                                                (tuatara.command:on-editor-thread-p (constantly t)))
                        (let ((start (get-internal-real-time)))
                          (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain/f") :wait nil)
                          (true (tuatara.defaults::evidence-writing-refusal (concatenate 'string root "plain/f")
                                                                            :wait :briefly))
                          (true (< (- (get-internal-real-time) start)
                                   (* 1/2 internal-time-units-per-second (machine-slowdown)))))))
                 (sb-int:unencapsulate 'tuatara.io:unchanged-since-p 'stall))))
        (setf tuatara.io::*directory-changes-most* most)))))

(define-test (evidence nothing-read-in-evidence-past-a-link-out)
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
              (wait-for-evidence-links)
              (true (tuatara.defaults::evidence-path-p (concatenate 'string root "cases/c1/out/b1/evidence/x")))
              (is = 946684800 (link-access-time inner))))))))
(defun directory-access-time (path)
  "The access time of the directory at PATH, in seconds."
  (sb-posix:stat-atime (sb-posix:stat path)))

(define-test (evidence another-s-evidence-not-read)
  ;; evidence another owns, where reading cannot leave its access time alone (the system refuses O_NOATIME, as
  ;; for another's file), on a drive that keeps access times: the look for files of several names does not read
  ;; it, a file of several names elsewhere opens safely all the same, and self-check says why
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
             (wait-for-evidence-links)
             (sleep 1/2)
             (true (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp one)))
             (sleep 1)
             (true (tuatara.defaults::evidence-inode-p (tuatara.io:path-stamp one)))
             (is = 946684800 (directory-access-time evidence))
             (is = 946684800 (directory-access-time sub))
             (true (find-if (lambda (line) (search "is not read" line)) (tuatara.defaults::evidence-self-check-lines))))
        (sb-int:unencapsulate 'sb-posix:open 'another-s)))))

(define-test (evidence few-stamped-directories-cost-nothing-at-rest)
  ;; two directories told by their stamps: at rest, each is examined about once a second, no more
  (with-case-directory (root evidence work)
    (let ((most tuatara.io::*directory-changes-most*))
      (unwind-protect
           (progn
             (setf tuatara.io::*directory-changes-most* 0)
             (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
               (wait-for-evidence-links)
               (sleep 1/2)
               (let ((before (get-internal-run-time)))
                 (sleep 5)
                 (let ((used (- (get-internal-run-time) before)))
                   (true (< used (* 2/100 internal-time-units-per-second))
                         "~,1f ms of processor time in 5 s" (/ used (/ internal-time-units-per-second 1000)))))))
        (setf tuatara.io::*directory-changes-most* most)))))

(define-test (evidence files-open-beside-a-cache-in-evidence)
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
